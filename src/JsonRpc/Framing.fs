/// Bare JSON-RPC message framing (`Content-Length` headers + body), usable on its own,
/// without a transport: read and write single frames, or own an input stream with a
/// `JsonRpcFrameReader` that can be handed from one consumer to the next.
module JsonRpcFraming

open System
open System.Buffers
open System.IO
open System.Text
open System.Text.Json
open System.Threading
open System.Threading.Tasks

/// Result of reading one frame from an input stream.
type JsonRpcFrameReadResult =
    /// A complete message body.
    | Frame of byte[]
    /// Headers without a usable `Content-Length`; the stream is positioned after them.
    | MalformedFrame of string
    /// The stream has ended (also when it ends mid-frame).
    | EndOfStream

let readBytes (stream: Stream) (buffer: byte[]) (count: int) = async {
    let rec loop pos remaining = async {
        if remaining = 0 then
            return pos
        else
            let! bytesRead = stream.ReadAsync(buffer, pos, remaining) |> Async.AwaitTask

            if bytesRead = 0 then
                return pos // EOF
            else
                return! loop (pos + bytesRead) (remaining - bytesRead)
    }

    return! loop 0 count
}

/// Read a \r\n-terminated line as raw bytes from stream
let readLine (stream: Stream) = async {
    let buf = Array.zeroCreate 1

    let rec loop (acc: byte list) = async {
        let! bytesRead = readBytes stream buf 1

        if bytesRead = 0 then
            if acc.IsEmpty then
                return None // EOF before any data
            else
                return Some(acc |> List.rev |> Array.ofList)
        else
            let b = buf.[0]

            match b with
            | 0xAuy (* \n *) ->
                // strip trailing \r if present
                let bytes =
                    match acc with
                    | 0xDuy :: rest -> rest |> List.rev |> Array.ofList
                    | _ -> acc |> List.rev |> Array.ofList

                return Some bytes
            | c -> return! loop (c :: acc)
    }

    return! loop []
}

/// Read headers until a blank line. Returns None on EOF, or Some map of header name → value.
/// Header names are lowercased per HTTP semantics (header fields are case-insensitive).
let readHeaders (stream: Stream) = async {
    let rec loop (headers: Map<string, string>) = async {
        let! lineOpt = readLine stream

        match lineOpt with
        | None -> return None
        | Some [||] -> return Some headers
        | Some bytes ->
            let line = Encoding.ASCII.GetString(bytes)
            let parts = line.Split(": ", 2, StringSplitOptions.None)

            let headers =
                if parts.Length = 2 then
                    headers |> Map.add (parts.[0].ToLowerInvariant()) parts.[1]
                else
                    headers

            return! loop headers
    }

    return! loop Map.empty
}

/// Read exactly one frame — headers, then `Content-Length` bytes of body — and nothing past
/// it: reads are unbuffered, so the stream is left at the start of the next frame.
let readFrame (stream: Stream) = async {
    let! headers = readHeaders stream

    match headers with
    | None -> return EndOfStream
    | Some headers ->
        let contentLength =
            headers
            |> Map.tryFind "content-length"
            |> Option.bind (fun s ->
                match Int32.TryParse(s) with
                | true, n -> Some n
                | _ -> None)

        match contentLength with
        | None -> return MalformedFrame "missing or invalid Content-Length header"
        | Some n when n <= 0 -> return MalformedFrame(sprintf "Content-Length %d" n)
        | Some contentLength ->
            let buffer = Array.zeroCreate contentLength
            let! bytesRead = readBytes stream buffer contentLength

            if bytesRead < contentLength then
                return EndOfStream // EOF mid-message
            else
                return Frame buffer
}

/// `readFrame` as just the body: None on EOF or a malformed frame.
let readMessage (stream: Stream) = async {
    match! readFrame stream with
    | Frame body -> return Some body
    | MalformedFrame _
    | EndOfStream -> return None
}

/// Write one framed message and flush.
let writeFrame (output: Stream) (payload: JsonElement) = async {
    let jsonBuffer = ArrayBufferWriter<byte>()

    do
        use jsonWriter = new Utf8JsonWriter(jsonBuffer)
        payload.WriteTo(jsonWriter)
        jsonWriter.Flush()

    let header =
        sprintf "Content-Length: %d\r\n\r\n" jsonBuffer.WrittenCount
        |> Encoding.ASCII.GetBytes

    do! output.WriteAsync(header, 0, header.Length) |> Async.AwaitTask
    do! output.WriteAsync(jsonBuffer.WrittenMemory) |> _.AsTask() |> Async.AwaitTask
    do! output.FlushAsync() |> Async.AwaitTask
}

/// Owns an input stream and reads it frame by frame in the background, at most one frame
/// ahead. A consumer pulls one frame at a time with `BeginPull`; `CancelPull` withdraws a
/// pull atomically — either before any frame reached it, or (returning false) after one
/// already did — and `PushBack` returns a frame taken but not used, so it is the next one
/// delivered. Consumers never have a read on the stream itself in flight, so the reader —
/// and the position in the stream — can be handed from one consumer to the next.
///
/// After `EndOfStream` (or a read error, which ends the stream too) every pull gets
/// `EndOfStream`.
type JsonRpcFrameReader(input: Stream) =
    let sync = obj ()
    // frames read ahead or pushed back, next first
    let mutable ready: JsonRpcFrameReadResult list = []
    let mutable ended = false
    let mutable pendingPull: (JsonRpcFrameReadResult -> unit) option = None
    // completed when `ready` empties, so the read loop can read the next frame
    let mutable room = TaskCompletionSource()

    let readLoop: Task = task {
        let mutable reading = true

        while reading do
            let! frame = task {
                try
                    return! readFrame input |> Async.StartAsTask
                with _ ->
                    return EndOfStream
            }

            let waitForRoom =
                lock sync (fun () ->
                    match frame with
                    | EndOfStream -> ended <- true
                    | _ -> ()

                    match pendingPull with
                    | Some deliver ->
                        pendingPull <- None
                        deliver frame
                        None
                    | None ->
                        ready <- ready @ [ frame ]
                        room <- TaskCompletionSource()
                        Some room.Task)

            match frame, waitForRoom with
            | EndOfStream, _ -> reading <- false
            | _, Some roomTask -> do! roomTask
            | _, None -> ()
    }

    /// Ask for the next frame: `deliver` is called exactly once with it — right away if one
    /// is ready, else from the read loop — unless `CancelPull` withdraws it first. It runs
    /// under the reader's lock, so it should only hand the frame on (e.g. post it to an
    /// actor). One pull at a time.
    member _.BeginPull(deliver: JsonRpcFrameReadResult -> unit) =
        lock sync (fun () ->
            if pendingPull.IsSome then
                invalidOp "JsonRpcFrameReader.BeginPull: a pull is already pending"

            match ready with
            | frame :: rest ->
                ready <- rest

                if rest.IsEmpty then
                    room.TrySetResult() |> ignore

                deliver frame
            | [] ->
                if ended then
                    deliver EndOfStream
                else
                    pendingPull <- Some deliver)

    /// Withdraw the pending pull. True if it was withdrawn before a frame reached it; false
    /// if there was none, or its frame was already delivered.
    member _.CancelPull() =
        lock sync (fun () ->
            match pendingPull with
            | Some _ ->
                pendingPull <- None
                true
            | None -> false)

    /// Return a frame taken but not used; it is delivered before anything else.
    member _.PushBack(frame: JsonRpcFrameReadResult) =
        lock sync (fun () ->
            match pendingPull with
            | Some deliver ->
                pendingPull <- None
                deliver frame
            | None -> ready <- frame :: ready)

    /// Pull the next frame as a task. Cancellation withdraws the pull if no frame has
    /// reached it yet; otherwise the frame is returned anyway.
    member this.ReadAsync(ct: CancellationToken) : Task<JsonRpcFrameReadResult> =
        let result =
            TaskCompletionSource<JsonRpcFrameReadResult>(TaskCreationOptions.RunContinuationsAsynchronously)

        this.BeginPull(result.TrySetResult >> ignore)

        if ct.CanBeCanceled && not result.Task.IsCompleted then
            let registration =
                ct.Register(fun () ->
                    if this.CancelPull() then
                        result.TrySetCanceled(ct) |> ignore)

            result.Task.ContinueWith(fun (_: Task<JsonRpcFrameReadResult>) -> registration.Dispose())
            |> ignore

        result.Task

    /// `ReadAsync` as an F# async, cancelled by the async's own cancellation token.
    member this.Read() = async {
        let! ct = Async.CancellationToken
        return! this.ReadAsync(ct) |> Async.AwaitTask
    }

    /// The background read loop; completes once the stream has ended.
    member _.Completion = readLoop
