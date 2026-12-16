module JsonRpc.Tests.FramingTests

open System
open System.Buffers
open System.IO
open System.IO.Pipelines
open System.Text
open System.Text.Json
open System.Threading
open System.Threading.Channels
open System.Threading.Tasks

open NUnit.Framework

open JsonRpc.Framing

let private frame (body: string) =
    Encoding.ASCII.GetBytes(sprintf "Content-Length: %d\r\n\r\n" (Encoding.UTF8.GetByteCount body))
    |> Array.append
    <| Encoding.UTF8.GetBytes body

/// Drain the channel until it completes; frames as readable strings.
let private readAllFrames (frames: ChannelReader<Result<JsonDocument, JsonRpcFrameError>>) = task {
    let result = ResizeArray<string>()
    let mutable more = true

    while more do
        let! available = frames.WaitToReadAsync()

        let taken = frames.TryRead()

        match available, taken with
        | false, _ -> more <- false
        | true, (true, Ok message) ->
            result.Add(message.RootElement.GetRawText())
            message.Dispose()
        | true, (true, Error(MalformedHeader reason)) -> result.Add("malformed: " + reason)
        | true, (true, Error(InvalidJson _)) -> result.Add("invalid JSON")
        | true, (false, _) -> ()

    return List.ofSeq result
}

[<Test>]
let testSingleFrameThenEndOfInput () =
    let pipe = Pipe()
    let frames = startFrameReader pipe.Reader

    pipe.Writer.Write(ReadOnlySpan(frame """{"id":1}"""))
    pipe.Writer.Complete()

    let result = (readAllFrames frames).Result
    Assert.That(result, Is.EqualTo(box [ """{"id":1}""" ]))
    Assert.That(frames.Completion.IsCompletedSuccessfully, Is.True)

[<Test>]
let testSeveralFramesInOneWrite () =
    let pipe = Pipe()
    let frames = startFrameReader pipe.Reader

    let bytes = Array.concat [ frame "[1]"; frame "[2]"; frame "[3]" ]
    pipe.Writer.Write(ReadOnlySpan(bytes))
    pipe.Writer.Complete()

    Assert.That((readAllFrames frames).Result, Is.EqualTo(box [ "[1]"; "[2]"; "[3]" ]))

[<Test>]
let testFrameSplitIntoSingleByteWrites () =
    let pipe = Pipe()
    let frames = startFrameReader pipe.Reader

    let bytes = Array.concat [ frame """{"a":"ü"}"""; frame "[2]" ]

    task {
        for b in bytes do
            pipe.Writer.Write(ReadOnlySpan([| b |]))
            let! _ = pipe.Writer.FlushAsync()
            ()

        pipe.Writer.Complete()
    }
    |> ignore

    Assert.That((readAllFrames frames).Result, Is.EqualTo(box [ """{"a":"ü"}"""; "[2]" ]))

[<Test>]
let testHeaderVariantsAreAccepted () =
    let pipe = Pipe()
    let frames = startFrameReader pipe.Reader

    let bytes =
        Array.concat
            [ Encoding.ASCII.GetBytes("Content-Length:3\r\n\r\n[1]")
              Encoding.ASCII.GetBytes("content-length:   3  \r\n\r\n[2]")
              Encoding.ASCII.GetBytes(
                  "Content-Type: application/vscode-jsonrpc; charset=utf-8\r\nContent-Length: 3\r\n\r\n[3]"
              ) ]

    pipe.Writer.Write(ReadOnlySpan(bytes))
    pipe.Writer.Complete()

    Assert.That((readAllFrames frames).Result, Is.EqualTo(box [ "[1]"; "[2]"; "[3]" ]))

[<Test>]
let testBadContentLengthIsMalformedAndReadingContinues () =
    let pipe = Pipe()
    let frames = startFrameReader pipe.Reader

    let bytes =
        Array.concat
            [ Encoding.ASCII.GetBytes("Content-Type: x\r\n\r\n")
              Encoding.ASCII.GetBytes("Content-Length: 0\r\n\r\n")
              Encoding.ASCII.GetBytes("Content-Length: -5\r\n\r\n")
              Encoding.ASCII.GetBytes("Content-Length: abc\r\n\r\n")
              frame "[1]" ]

    pipe.Writer.Write(ReadOnlySpan(bytes))
    pipe.Writer.Complete()

    Assert.That(
        (readAllFrames frames).Result,
        Is.EqualTo(
            box
                [ "malformed: missing Content-Length header"
                  "malformed: invalid Content-Length 0"
                  "malformed: invalid Content-Length -5"
                  "malformed: invalid Content-Length 'abc'"
                  "[1]" ]
        )
    )

[<Test>]
let testInvalidJsonIsReportedAndReadingContinues () =
    let pipe = Pipe()
    let frames = startFrameReader pipe.Reader

    let bytes = Array.concat [ frame "{not json"; frame "[1]" ]
    pipe.Writer.Write(ReadOnlySpan(bytes))
    pipe.Writer.Complete()

    Assert.That((readAllFrames frames).Result, Is.EqualTo(box [ "invalid JSON"; "[1]" ]))

[<Test>]
let testWrittenMessagesReadBackAndAreDisposed () =
    let pipe = Pipe()
    let messages, written = startFrameWriter pipe.Writer

    let first = JsonDocument.Parse """{"id":1}"""
    let second = JsonDocument.Parse """{"a":"x y","b":[1,2]}"""
    messages.TryWrite(first) |> ignore
    messages.TryWrite(second) |> ignore
    messages.Complete()

    Assert.That(written.Wait(TimeSpan.FromSeconds 5.0), Is.True, "the writer finishes")

    let readBack = (readAllFrames (startFrameReader pipe.Reader)).Result

    Assert.That(readBack, Is.EqualTo(box [ """{"id":1}"""; """{"a":"x y","b":[1,2]}""" ]))

    Assert.Throws<ObjectDisposedException>(Action(fun () -> first.RootElement.GetRawText() |> ignore))
    |> ignore

[<Test>]
let testEndOfInputMidFrameCompletesTheChannel () =
    let pipe = Pipe()
    let frames = startFrameReader pipe.Reader

    let bytes =
        Array.append (frame "[1]") (Encoding.ASCII.GetBytes("Content-Length: 10\r\n\r\n[2"))

    pipe.Writer.Write(ReadOnlySpan(bytes))
    pipe.Writer.Complete()

    Assert.That((readAllFrames frames).Result, Is.EqualTo(box [ "[1]" ]))
    Assert.That(frames.Completion.IsCompletedSuccessfully, Is.True)

type private ThrowingStream() =
    inherit MemoryStream()
    member val Reads = 0 with get, set

    override this.ReadAsync(_: Memory<byte>, _: CancellationToken) =
        this.Reads <- this.Reads + 1
        ValueTask<int>(Task.FromException<int>(IOException("test read failure")))

    override this.ReadAsync(_: byte[], _: int, _: int, _: CancellationToken) =
        this.Reads <- this.Reads + 1
        Task.FromException<int>(IOException("test read failure"))

[<Test>]
let testReadErrorCompletesTheChannelWithItOnce () =
    let stream = new ThrowingStream()
    let frames = startFrameReader (PipeReader.Create(stream))

    let error =
        try
            frames.Completion.Wait(TimeSpan.FromSeconds 5.0) |> ignore
            None
        with :? AggregateException as ex ->
            Some ex.InnerException

    Assert.That(error, Is.Not.Null, "the channel completes with the read error")
    Assert.That(error |> Option.toObj, Is.InstanceOf<IOException>())

    Thread.Sleep 100
    Assert.That(stream.Reads, Is.EqualTo(1), "a failed read is not retried")

[<Test>]
let testReadsAtMostOneFrameAheadOfTheConsumer () =
    let pipe = Pipe()
    let frames = startFrameReader pipe.Reader

    let bytes = Array.concat [ for i in 1..5 -> frame (sprintf "[%d]" i) ]
    pipe.Writer.Write(ReadOnlySpan(bytes))
    pipe.Writer.FlushAsync().AsTask().Wait()

    Thread.Sleep 100
    Assert.That(frames.Count, Is.EqualTo(1), "only one frame waits in the channel while nobody reads")

    pipe.Writer.Complete()
    Assert.That((readAllFrames frames).Result, Is.EqualTo(box [ for i in 1..5 -> sprintf "[%d]" i ]))

[<Test>]
let testStreamChannelsReadInputAndFlushOutputOnClose () =
    use input = new MemoryStream(Array.concat [ frame """{"id":1}"""; frame "[2]" ])
    use output = new MemoryStream()
    let channels = openStreamChannels input output

    Assert.That((readAllFrames channels.Input).Result, Is.EqualTo(box [ """{"id":1}"""; "[2]" ]))

    channels.Output.TryWrite(JsonDocument.Parse """{"reply":true}""") |> ignore
    Assert.That(channels.CloseOutput().Wait(TimeSpan.FromSeconds 5.0), Is.True, "the output is flushed")

    // the writer disposes the stream when done; ToArray still works on a disposed MemoryStream
    Assert.That(Encoding.UTF8.GetString(output.ToArray()), Is.EqualTo("Content-Length: 14\r\n\r\n{\"reply\":true}"))
