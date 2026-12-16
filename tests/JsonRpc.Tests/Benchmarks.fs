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
/// A client and a server transport talk over two OS pipes, as over stdio, with params from
/// a small position up to a 1 MB document.
[<Test; Explicit>]
let benchmarkTransportThroughput () =
    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use serverToClient =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use clientInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, serverToClient.ClientSafePipeHandle)

    let notificationsReceived = new CountdownEvent(1)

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

    // a line of C# with quotes and a newline, so large payloads exercise string escaping
    let csharpLine = "        var message = \"hello, world\"; // a typical line of C#\n"

    /// Params of about `size` bytes: a small position for 0, else a `didOpen`-like document.
    let makeParams (size: int) =
        match size with
        | 0 ->
            JsonSerializer.SerializeToElement(
                {| uri = "file:///src/Project/Program.cs"
                   position = {| line = 12; character = 34 |} |}
            )
        | _ ->
            let text = String.replicate (size / csharpLine.Length + 1) csharpLine

            JsonSerializer.SerializeToElement(
                {| textDocument =
                    {| uri = "file:///src/Project/Program.cs"
                       languageId = "csharp"
                       version = 1
                       text = text.Substring(0, size) |} |}
            )

    // warm up JIT and pipes
    for _ in 1..200 do
        sendJsonRpcCall client "bench/echo" (makeParams 0)
        |> Async.RunSynchronously
        |> ignore

    let proc = Diagnostics.Process.GetCurrentProcess()

    /// Wall time, then process-wide CPU time, allocation and GCs: both transports run in this
    /// process, so these cover the client and the server side together.
    let measure (name: string) (messageCount: int) (run: unit -> unit) =
        GC.Collect()
        GC.WaitForPendingFinalizers()
        proc.Refresh()
        let cpuBefore = proc.TotalProcessorTime
        let allocatedBefore = GC.GetTotalAllocatedBytes(true)
        let gcsBefore = [| for gen in 0..2 -> GC.CollectionCount gen |]
        let sw = Diagnostics.Stopwatch.StartNew()

        run ()

        let ms = sw.ElapsedMilliseconds
        proc.Refresh()
        let cpuMs = (proc.TotalProcessorTime - cpuBefore).TotalMilliseconds
        let allocatedKb = float (GC.GetTotalAllocatedBytes(true) - allocatedBefore) / 1024.0
        let gcs = [| for gen in 0..2 -> GC.CollectionCount gen - gcsBefore[gen] |]
        let rate = float messageCount / (float ms / 1000.0)

        printfn
            "  %-31s %6d ms  (%8.0f msg/s)  cpu %6.0f ms  alloc %8.1f KB/msg  gc %d/%d/%d"
            name
            ms
            rate
            cpuMs
            (allocatedKb / float messageCount)
            gcs[0]
            gcs[1]
            gcs[2]

    // the small case keeps 10k messages, so numbers stay comparable with earlier runs
    let cases =
        [ 0, 10_000 // a position: most LSP traffic
          10_000, 5_000
          100_000, 1_000
          1_000_000, 100 ] // a big file opened

    for size, messageCount in cases do
        let payload = makeParams size

        printfn "transport throughput, params of %d bytes, %d messages each:" (payload.GetRawText().Length) messageCount

        notificationsReceived.Reset(messageCount)

        measure "notifications client -> server:" messageCount (fun () ->
            for _ in 1..messageCount do
                sendJsonRpcNotification client "bench/notify" payload |> Async.RunSynchronously

            Assert.That(notificationsReceived.Wait(TimeSpan.FromSeconds 120.0), Is.True, "all notifications received"))

        measure "calls, one at a time:" messageCount (fun () ->
            for _ in 1..messageCount do
                sendJsonRpcCall client "bench/echo" payload |> Async.RunSynchronously |> ignore)

        measure "calls, all at once:" messageCount (fun () ->
            let replies =
                [ for _ in 1..messageCount -> sendJsonRpcCall client "bench/echo" payload ]
                |> Async.Parallel
                |> Async.RunSynchronously

            Assert.That(replies |> Array.forall Result.isOk, Is.True, "all calls succeeded"))

    shutdownJsonRpcTransport client |> Async.RunSynchronously
    shutdownJsonRpcTransport server |> Async.RunSynchronously
