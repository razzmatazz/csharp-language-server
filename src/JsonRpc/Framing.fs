/// Message framing: `Content-Length` headers, a blank line, then the JSON body. JSON-RPC 2.0
/// itself defines no framing (it is transport-agnostic); this is the header framing of the
/// LSP "base protocol", also used by the Debug Adapter Protocol.
[<RequireQualifiedAccess>]
module JsonRpc.Framing

open System
open System.Buffers
open System.IO
open System.Text
open System.Text.Json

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

let readMessage (stream: Stream) = async {
    let! headers = readHeaders stream

    let contentLength =
        headers
        |> Option.bind (Map.tryFind "content-length")
        |> Option.bind (fun s ->
            match Int32.TryParse(s) with
            | true, n -> Some n
            | _ -> None)

    match contentLength with
    | None
    | Some 0 -> return None
    | Some contentLength ->
        let buffer = Array.zeroCreate contentLength
        let! bytesRead = readBytes stream buffer contentLength

        if bytesRead < contentLength then
            return None // EOF mid-message
        else
            return Some buffer
}

/// Write one message — `Content-Length` header, then the JSON body — and flush.
let writeMessage (output: Stream) (payload: JsonElement) = async {
    let jsonBuffer = ArrayBufferWriter<byte>()

    do
        use jsonWriter = new Utf8JsonWriter(jsonBuffer)
        payload.WriteTo(jsonWriter)
        jsonWriter.Flush()

    let jsonRpcHeader =
        sprintf "Content-Length: %d\r\n\r\n" jsonBuffer.WrittenCount
        |> Encoding.ASCII.GetBytes

    do! output.WriteAsync(jsonRpcHeader, 0, jsonRpcHeader.Length) |> Async.AwaitTask
    do! output.WriteAsync(jsonBuffer.WrittenMemory) |> _.AsTask() |> Async.AwaitTask
    do! output.FlushAsync() |> Async.AwaitTask
}
