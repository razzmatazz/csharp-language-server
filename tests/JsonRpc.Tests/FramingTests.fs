module JsonRpc.Tests.FramingTests

open System
open System.Buffers
open System.IO
open System.IO.Pipelines
open System.Text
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
let private readAllFrames (frames: ChannelReader<FrameRead>) = task {
    let result = ResizeArray<string>()
    let mutable more = true

    while more do
        let! available = frames.WaitToReadAsync()

        let taken = frames.TryRead()

        match available, taken with
        | false, _ -> more <- false
        | true, (true, Received(Frame body)) -> result.Add(Encoding.UTF8.GetString body)
        | true, (true, Malformed reason) -> result.Add("malformed: " + reason)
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
