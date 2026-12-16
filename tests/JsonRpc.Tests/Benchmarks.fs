module JsonRpc.Tests.Benchmarks

open System
open System.IO
open System.IO.Pipelines
open System.Text.Json
open System.Threading

open NUnit.Framework

open JsonRpc.Framing
open JsonRpc.Transport

/// Throughput benchmark for the transport, run by hand before/after transport changes:
///   dotnet test tests/JsonRpc.Tests --filter FullyQualifiedName~Benchmarks --logger "console;verbosity=detailed"
/// A client and a server transport talk over two OS pipes, as over stdio.
[<Test; Explicit>]
let benchmarkTransportThroughput () =
    let messageCount = 10_000

    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use serverToClient =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use clientInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, serverToClient.ClientSafePipeHandle)

    let notificationsReceived = new CountdownEvent(messageCount)

    let echo (ctx: JsonRpcRequestContext) = async {
        return Ok(ctx.Params |> Option.defaultValue (JsonSerializer.SerializeToElement(null)))
    }

    let count (_: JsonRpcRequestContext) = async { notificationsReceived.Signal() |> ignore }

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let serverToClientFrames, _ = startFrameWriter (PipeWriter.Create serverToClient)

    let server =
        startJsonRpcTransport serverInputFrames serverToClientFrames None (fun _ ->
            Map.ofList [ "bench/echo", echo ], Map.ofList [ "bench/notify", count ])

    let clientInputFrames = startFrameReader (PipeReader.Create clientInput)

    let clientToServerFrames, _ = startFrameWriter (PipeWriter.Create clientToServer)

    let client =
        startJsonRpcTransport clientInputFrames clientToServerFrames None (fun _ -> Map.empty, Map.empty)

    let payload =
        JsonSerializer.SerializeToElement(
            {| uri = "file:///src/Project/Program.cs"
               position = {| line = 12; character = 34 |} |}
        )

    // warm up JIT and pipes
    for _ in 1..200 do
        sendJsonRpcCall client "bench/echo" payload |> Async.RunSynchronously |> ignore

    let sw = Diagnostics.Stopwatch.StartNew()

    for _ in 1..messageCount do
        sendJsonRpcNotification client "bench/notify" payload |> Async.RunSynchronously

    Assert.That(notificationsReceived.Wait(TimeSpan.FromSeconds 60.0), Is.True, "all notifications received")
    let notificationsMs = sw.ElapsedMilliseconds

    sw.Restart()

    for _ in 1..messageCount do
        sendJsonRpcCall client "bench/echo" payload |> Async.RunSynchronously |> ignore

    let sequentialCallsMs = sw.ElapsedMilliseconds

    sw.Restart()

    let replies =
        [ for _ in 1..messageCount -> sendJsonRpcCall client "bench/echo" payload ]
        |> Async.Parallel
        |> Async.RunSynchronously

    let concurrentCallsMs = sw.ElapsedMilliseconds

    Assert.That(replies |> Array.forall Result.isOk, Is.True, "all calls succeeded")

    let rate ms =
        float messageCount / (float ms / 1000.0)

    printfn "transport throughput, %d messages each:" messageCount
    printfn "  notifications client -> server: %6d ms  (%8.0f msg/s)" notificationsMs (rate notificationsMs)
    printfn "  calls, one at a time:           %6d ms  (%8.0f msg/s)" sequentialCallsMs (rate sequentialCallsMs)
    printfn "  calls, all at once:             %6d ms  (%8.0f msg/s)" concurrentCallsMs (rate concurrentCallsMs)

    shutdownJsonRpcTransport client |> Async.RunSynchronously
    shutdownJsonRpcTransport server |> Async.RunSynchronously
