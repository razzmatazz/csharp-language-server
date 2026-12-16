/// Message framing: `Content-Length` headers, a blank line, then the JSON body. JSON-RPC 2.0
/// itself defines no framing (it is transport-agnostic); this is the header framing of the
/// LSP "base protocol", also used by the Debug Adapter Protocol.
module JsonRpc.Framing

open System
open System.Buffers
open System.IO
open System.IO.Pipelines
open System.Text
open System.Text.Json
open System.Threading.Channels
open System.Threading.Tasks

/// One message body (the JSON, unparsed), in either direction.
type Frame = Frame of body: byte[]

/// What the frame reader found.
type FrameRead =
    | Received of Frame
    /// Headers without a usable `Content-Length`; only the headers were consumed.
    | Malformed of reason: string

let private headerTerminator = "\r\n\r\n"B

/// A header line split on its first `:`, name and value trimmed.
let private parseHeaderLine (line: string) =
    match line.IndexOf(':') with
    | -1
    | 0 -> None
    | colon -> Some(line.Substring(0, colon).Trim(), line.Substring(colon + 1).Trim())

/// `Content-Length` from a header block; header names are case-insensitive.
let private parseContentLength (headers: string) : Result<int, string> =
    let isContentLength (name: string, _) =
        name.Equals("Content-Length", StringComparison.OrdinalIgnoreCase)

    let value =
        headers.Split("\r\n")
        |> Array.choose parseHeaderLine
        |> Array.tryFind isContentLength
        |> Option.map snd

    let parsed = value |> Option.map (fun value -> value, Int32.TryParse(value))

    match parsed with
    | None -> Error "missing Content-Length header"
    | Some(value, (false, _)) -> Error(sprintf "invalid Content-Length '%s'" value)
    | Some(_, (true, length)) ->
        match sign length with
        | 1 -> Ok length
        | _ -> Error(sprintf "invalid Content-Length %d" length)

/// Parse one frame off the front of `buffer`: the frame and the position just past it, or
/// None if `buffer` doesn't hold a complete frame yet.
let private tryParseFrame (buffer: ReadOnlySequence<byte>) : (FrameRead * SequencePosition) option =
    let mutable reader = SequenceReader<byte>(buffer)
    let mutable headerBytes = ReadOnlySequence<byte>()

    let headersFound =
        reader.TryReadTo(&headerBytes, ReadOnlySpan<byte>(headerTerminator), true)

    let contentLength =
        match headersFound with
        | true -> Some(parseContentLength (Encoding.ASCII.GetString(headerBytes.ToArray())))
        | false -> None

    let bodyStart = reader.Position
    let available = reader.Remaining

    let frameLength =
        contentLength
        |> Option.map (Result.map (fun length -> length, available >= int64 length))

    match frameLength with
    | None
    | Some(Ok(_, false)) -> None
    | Some(Error reason) -> Some(Malformed reason, bodyStart)
    | Some(Ok(length, true)) ->
        let body = buffer.Slice(bodyStart, int64 length)
        Some(Received(Frame(body.ToArray())), body.End)

/// Every complete frame at the front of `buffer`, in order, and what is left after them (a
/// partial frame, or nothing).
let rec private parseFrames (buffer: ReadOnlySequence<byte>) (parsed: FrameRead list) =
    let next = tryParseFrame buffer

    match next with
    | Some(frame, rest) -> parseFrames (buffer.Slice rest) (frame :: parsed)
    | None -> List.rev parsed, buffer

/// Start reading frames from `input` into a channel that holds at most one frame, so the
/// input is read only as fast as frames are taken. The reader owns `input` from then on and
/// completes it when done. At the end of the input the channel is completed; if reading
/// throws, the channel is completed with that exception and reading stops.
let startFrameReader (input: PipeReader) : ChannelReader<FrameRead> =
    // one frame read ahead at most; WriteAsync waits while it's taken; transports come and
    // go as readers
    let options = BoundedChannelOptions(1)
    options.FullMode <- BoundedChannelFullMode.Wait
    options.SingleWriter <- true
    options.SingleReader <- false

    let channel = Channel.CreateBounded<FrameRead>(options)

    let readFrames () = task {
        // a loop, not recursion: it runs for the life of the connection, and a recursive
        // `return!` inside `task` keeps every previous round alive
        let mutable reading = true

        while reading do
            let! result = input.ReadAsync()
            let frames, rest = parseFrames result.Buffer []

            for frame in frames do
                do! channel.Writer.WriteAsync(frame) // waits while the channel is full

            // consumed up to the first unparsed byte; examined everything, so the next
            // ReadAsync waits for more input
            input.AdvanceTo(rest.Start, rest.End)

            reading <- not (result.IsCompleted || result.IsCanceled)
    }

    let readLoop () = task {
        try
            try
                do! readFrames ()
                channel.Writer.TryComplete() |> ignore
            with ex ->
                channel.Writer.TryComplete(ex) |> ignore
        finally
            input.Complete()
    }

    readLoop () |> ignore
    channel.Reader

/// One frame onto `output`: its `Content-Length` header, then the body. Not flushed.
let private writeFrame (output: PipeWriter) (Frame body) =
    let header =
        Encoding.ASCII.GetBytes(sprintf "Content-Length: %d\r\n\r\n" body.Length)

    output.Write(ReadOnlySpan<byte>(header))
    output.Write(ReadOnlySpan<byte>(body))

/// Write every frame waiting in `frames` (synchronously; nothing is flushed).
let rec private writeWaitingFrames (frames: ChannelReader<Frame>) (output: PipeWriter) =
    let taken = frames.TryRead()

    match taken with
    | true, frame ->
        writeFrame output frame
        writeWaitingFrames frames output
    | false, _ -> ()

/// Start writing frames to `output` from a channel. Each frame body (the JSON) gets its
/// `Content-Length` header; `output` is flushed whenever the channel is momentarily empty, so
/// a burst shares one flush and no frame waits for a later one. The writer owns `output` and
/// completes it once the channel is completed and drained. If writing fails, the channel is
/// completed with that error, so later writes to it fail. The task completes when the writer
/// stops: everything written to the channel before it was completed has been flushed.
let startFrameWriter (output: PipeWriter) : ChannelWriter<Frame> * Task =
    // unbounded: the transport's actor can't wait on a full channel; transports come and go
    // as writers
    let options = UnboundedChannelOptions()
    options.SingleReader <- true
    options.SingleWriter <- false

    let channel = Channel.CreateUnbounded<Frame>(options)

    let writeFrames () = task {
        // a loop, not recursion, as in startFrameReader
        let mutable writing = true

        while writing do
            let! available = channel.Reader.WaitToReadAsync()

            match available with
            | false -> writing <- false
            | true ->
                writeWaitingFrames channel.Reader output
                let! flushed = output.FlushAsync()

                match flushed.IsCompleted with
                | true -> raise (IOException "output closed by its reader")
                | false -> ()
    }

    let writeLoop () = task {
        try
            try
                do! writeFrames ()
            with ex ->
                channel.Writer.TryComplete(ex) |> ignore
        finally
            output.Complete()
    }

    let written = writeLoop ()
    channel.Writer, (written :> Task)
