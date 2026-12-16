module JsonRpc.Tests.TransportTests

open System
open System.IO
open System.IO.Pipelines
open System.Text
open System.Text.Json
open System.Threading
open System.Threading.Channels

open NUnit.Framework

open JsonRpc.Framing
open JsonRpc.Transport

/// Unwraps a nullable reference, failing the test with `name` when it is null.
/// NOTE: uses the `'T | null` union annotation rather than the classic `'T when 'T: null`
/// constraint, since only the former actually clears the nullability of the return type
/// under F#'s nullness checker (the constraint form still infers 'T as nullable downstream).
let private nonNull name (value: 'T | null) : 'T =
    match value |> Option.ofObj with
    | Some v -> v
    | None -> raise (Exception(sprintf "A non-null value was expected: %s" name))

/// Helper: encode a JSON-RPC message with Content-Length framing into bytes.
let private encodeMessage (json: string) =
    let body = Encoding.UTF8.GetBytes(json)

    let header =
        sprintf "Content-Length: %d\r\n\r\n" body.Length |> Encoding.ASCII.GetBytes

    Array.append header body

/// Helper: create an anonymous pipe whose write end stays open for the lifetime of the test.
/// Use this when the transport must not see EOF during the test (e.g. when sending multiple
/// outbound messages).  Dispose the returned write-end stream when the test is done.
let private makeOpenInput () =
    let writeEnd = new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    let readEnd =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, writeEnd.ClientSafePipeHandle)

    writeEnd, readEnd :> Stream

type private FailingWriteStream() =
    inherit MemoryStream()

    override _.WriteAsync(_: byte[], _: int, _: int, _: CancellationToken) =
        System.Threading.Tasks.Task.FromException(IOException("test write failure"))

    override _.WriteAsync(_: ReadOnlyMemory<byte>, _: CancellationToken) =
        System.Threading.Tasks.ValueTask(System.Threading.Tasks.Task.FromException(IOException("test write failure")))

/// Helper: write a JSON-RPC request into a stream and return a MemoryStream positioned at 0 for reading.
let private makeInputStream (messages: string list) =
    let ms = new MemoryStream()

    for json in messages do
        let bytes = encodeMessage json
        ms.Write(bytes, 0, bytes.Length)

    ms.Position <- 0L
    ms

/// Helper: poll until a condition is true, with timeout. Returns true if condition was met.
let private waitUntil (timeoutMs: int) (condition: unit -> bool) =
    let deadline = DateTime.UtcNow.AddMilliseconds(float timeoutMs)

    while not (condition ()) && DateTime.UtcNow < deadline do
        Thread.Sleep 50

    condition ()

/// Helper: decode every complete Content-Length-framed message in `bytes`.
let private decodeMessages (bytes: byte[]) =
    let frames = startFrameReader (PipeReader.Create(new MemoryStream(bytes)))
    let messages = ResizeArray<JsonElement>()
    let mutable more = true

    while more do
        let available = frames.WaitToReadAsync().AsTask().Result
        let taken = frames.TryRead()

        match available, taken with
        | false, _ -> more <- false
        | true, (true, Ok message) ->
            use message = message
            messages.Add(message.RootElement.Clone())
        | true, _ -> ()

    List.ofSeq messages

/// Helper: count the number of complete Content-Length-framed messages in a MemoryStream.
let private countMessages (output: MemoryStream) =
    (decodeMessages (output.ToArray())).Length

/// Helper: wait until exactly `n` messages have been written to output, then read and return them all.
let private waitForMessages (output: MemoryStream) (n: int) (timeoutMs: int) =
    waitUntil timeoutMs (fun () -> countMessages output >= n) |> ignore
    // Small extra delay to let the last write fully flush
    Thread.Sleep 100
    decodeMessages (output.ToArray()) |> List.truncate n

/// Helper: wait for the output stream to contain a complete response (with timeout).
let private waitForResponse (output: MemoryStream) (timeoutMs: int) = async {
    waitUntil timeoutMs (fun () -> output.Length > 0L) |> ignore
    // Give a bit more time for the full response to be written
    do! Async.Sleep 100
    return decodeMessages (output.ToArray()) |> List.tryHead
}

[<Test>]
let testBasicMethodInvocationReturnsResponse () =
    let request =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = 1
               ``method`` = "test/echo"
               ``params`` = {| message = "hello" |} |}
        )

    let handler _ctx = async { return Ok(JsonSerializer.SerializeToElement({| echo = "hello" |})) }

    let requestHandlings = Map.ofList [ "test/echo", handler ]

    let writeEnd, input = makeOpenInput ()
    use writeEnd = writeEnd
    let output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let _server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> requestHandlings, Map.empty)

    let requestBytes = encodeMessage request
    writeEnd.Write(requestBytes, 0, requestBytes.Length)
    writeEnd.Flush()

    let responseOpt = waitForResponse output 5000 |> Async.RunSynchronously

    Assert.That(responseOpt.IsSome, Is.True, "Expected a response but got None")

    let response = responseOpt.Value
    Assert.That(response.GetProperty("jsonrpc").GetString(), Is.EqualTo("2.0"))
    Assert.That(response.GetProperty("id").GetInt32(), Is.EqualTo(1))
    Assert.That(response.GetProperty("result").GetProperty("echo").GetString(), Is.EqualTo("hello"))

    // After the handler has completed and the response is written the transport
    // should be quiescent: no running inbound requests and no queued writes.
    let stats = getJsonRpcStats _server |> Async.RunSynchronously
    Assert.That(stats.Phase, Is.EqualTo("Active"))

    Assert.That(
        stats.RunningInboundRequestCount,
        Is.EqualTo(0),
        "No inbound requests should be running after handler completes"
    )


    shutdownJsonRpcTransport _server |> Async.RunSynchronously

[<Test>]
let testWriteFailureStopsTransportOnItsNextWrite () =
    // The frame writer completes the output channel with the write error; the transport
    // notices when it next writes to the channel.
    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new FailingWriteStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, outputWritten = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let replyTask =
        sendJsonRpcCall server "test/write-failure" (JsonSerializer.SerializeToElement({| |}))
        |> Async.StartAsTask

    Assert.That(outputWritten.Wait(TimeSpan.FromSeconds 5.0), Is.True, "the frame writer stops on the error")

    // the next write finds the output channel closed and stops the transport
    sendJsonRpcNotification server "test/after-failure" (JsonSerializer.SerializeToElement({| |}))
    |> Async.RunSynchronously

    Assert.That(
        replyTask.Wait(TimeSpan.FromSeconds 5.0),
        Is.True,
        "stopping the transport fails the pending outbound call"
    )

    match replyTask.Result with
    | Error err ->
        Assert.That(err.GetProperty("code").GetInt32(), Is.EqualTo(-32099))
        Assert.That(err.GetProperty("message").GetString(), Is.EqualTo("Transport shut down"))
    | Ok _ -> Assert.Fail("Expected a transport error after the output write failed")

    let stats = getJsonRpcStats server |> Async.RunSynchronously
    Assert.That(stats.Phase, Is.EqualTo("Stopped"))
    Assert.That(stats.PendingOutboundCallCount, Is.EqualTo(0))

    shutdownJsonRpcTransport server |> Async.RunSynchronously

[<Test>]
let testHandlerReturningEmptyResultProducesResponse () =
    let request =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = 2
               ``method`` = "test/silent"
               ``params`` = {| |} |}
        )

    let handler _ctx = async { return Ok(JsonSerializer.SerializeToElement({| |})) }

    let requestHandlings = Map.ofList [ "test/silent", handler ]

    let input = makeInputStream [ request ]
    let output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let _server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> requestHandlings, Map.empty)

    let responseOpt = waitForResponse output 5000 |> Async.RunSynchronously
    Assert.That(responseOpt.IsSome, Is.True, "Expected a response")
    Assert.That(responseOpt.Value.GetProperty("id").GetInt32(), Is.EqualTo(2))

[<Test>]
let testUnregisteredMethodReturnsMethodNotFoundError () =
    let request =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = 3
               ``method`` = "test/unknown"
               ``params`` = {| |} |}
        )

    // No handlers registered for "test/unknown"
    let input = makeInputStream [ request ]
    let output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let _server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let responseOpt = waitForResponse output 5000 |> Async.RunSynchronously

    Assert.That(responseOpt.IsSome, Is.True, "Expected an error response")

    let response = responseOpt.Value
    Assert.That(response.GetProperty("id").GetInt32(), Is.EqualTo(3))
    Assert.That(response.GetProperty("error").GetProperty("code").GetInt32(), Is.EqualTo(-32601))

    Assert.That(
        response.GetProperty("error").GetProperty("message").GetString()
        |> nonNull "error message"
        |> _.Contains("Method not found"),
        Is.True
    )

[<Test>]
let testMultipleRequestsAreHandledSequentially () =
    let handler ctx = async {
        let id = ctx.WireId.Value.GetInt32()
        return Ok(JsonSerializer.SerializeToElement({| doubled = id * 2 |}))
    }

    let requestHandlings = Map.ofList [ "test/double", handler ]

    let request1 =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = 10
               ``method`` = "test/double"
               ``params`` = {| |} |}
        )

    let request2 =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = 20
               ``method`` = "test/double"
               ``params`` = {| |} |}
        )

    let input = makeInputStream [ request1; request2 ]
    let output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let _server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> requestHandlings, Map.empty)

    let responses = waitForMessages output 2 5000

    Assert.That(responses.Length, Is.EqualTo(2), "Expected 2 responses")

    Assert.That(responses.[0].GetProperty("id").GetInt32(), Is.EqualTo(10))
    Assert.That(responses.[0].GetProperty("result").GetProperty("doubled").GetInt32(), Is.EqualTo(20))

    Assert.That(responses.[1].GetProperty("id").GetInt32(), Is.EqualTo(20))
    Assert.That(responses.[1].GetProperty("result").GetProperty("doubled").GetInt32(), Is.EqualTo(40))

[<Test>]
let testContentLengthFramingIsCorrect () =
    let request =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = 42
               ``method`` = "test/ping"
               ``params`` = {| |} |}
        )

    let handler _ctx = async { return Ok(JsonSerializer.SerializeToElement("pong")) }

    let requestHandlings = Map.ofList [ "test/ping", handler ]

    let input = makeInputStream [ request ]
    let output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let _server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> requestHandlings, Map.empty)

    waitUntil 5000 (fun () -> output.Length > 0L) |> ignore
    Thread.Sleep 100

    // Read raw output to verify Content-Length header
    output.Position <- 0L
    let rawBytes = output.ToArray()
    let rawString = Encoding.UTF8.GetString(rawBytes)

    Assert.That(rawString.StartsWith("Content-Length: "), Is.True, "Response should start with Content-Length header")
    Assert.That(rawString.Contains("\r\n\r\n"), Is.True, "Response should contain header/body separator")

    // Verify the Content-Length value matches the actual body length
    let headerEnd = rawString.IndexOf("\r\n\r\n")
    let headerLine = rawString.Substring(0, headerEnd)
    let clValue = headerLine.Replace("Content-Length: ", "") |> int
    let bodyString = rawString.Substring(headerEnd + 4)
    let bodyBytes = Encoding.UTF8.GetBytes(bodyString)

    Assert.That(bodyBytes.Length, Is.EqualTo(clValue), "Content-Length should match actual body byte length")

    // Verify body parses as valid JSON with expected content
    let parsed = JsonDocument.Parse(bodyString).RootElement
    Assert.That(parsed.GetProperty("id").GetInt32(), Is.EqualTo(42))
    Assert.That(parsed.GetProperty("result").GetString(), Is.EqualTo("pong"))

[<Test>]
let testMessageWithIdButNoMethodIsTreatedAsResponseAndDroppedIfUnmatched () =
    // A message with "id" but no "method" is now classified as a response to an
    // outbound request. Since there are no outstanding outbound requests, it is
    // silently logged and dropped (no output).
    let malformed = JsonSerializer.Serialize({| jsonrpc = "2.0"; id = 99 |})

    let input = makeInputStream [ malformed ]
    let output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let _server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    Async.Sleep 500 |> Async.RunSynchronously
    Assert.That(output.Length, Is.EqualTo(0L), "Expected no output for unmatched response")

[<Test>]
let testMessageWithNoMethodOrIdIsIgnored () =
    // A message with neither "method" nor "id" — not a valid request or notification
    let malformed = JsonSerializer.Serialize({| jsonrpc = "2.0" |})

    let input = makeInputStream [ malformed ]
    let output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let _server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    Async.Sleep 500 |> Async.RunSynchronously
    Assert.That(output.Length, Is.EqualTo(0L), "Expected no output for message with no method or id")

// ---- Notification tests ----

[<Test>]
let testNotificationIsDispatchedToHandler () =
    let received = ref false
    let receivedMethod = ref ""

    let notification =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               ``method`` = "test/notify"
               ``params`` = {| data = "abc" |} |}
        )
    // No "id" — this is a notification

    let handler (ctx: JsonRpcRequestContext) = async {
        received.Value <- true
        receivedMethod.Value <- ctx.MethodName
    }

    let notificationHandlings = Map.ofList [ "test/notify", handler ]

    let input = makeInputStream [ notification ]
    let output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let _server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> Map.empty, notificationHandlings)

    // Wait for the notification to be processed
    waitUntil 5000 (fun () -> received.Value) |> ignore

    Assert.That(received.Value, Is.True, "Notification handler should have been invoked")
    Assert.That(receivedMethod.Value, Is.EqualTo("test/notify"))
    Assert.That(output.Length, Is.EqualTo(0L), "Notifications should produce no output")

[<Test>]
let testNotificationHandlerReceivesCorrectParams () =
    let capturedParams = ref ""

    let notification =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               ``method`` = "test/log"
               ``params`` =
                {| level = "info"
                   message = "hello world" |} |}
        )

    let handler ctx = async {
        capturedParams.Value <- ctx.Params.Value.GetProperty("message").GetString() |> nonNull "message"
    }

    let notificationHandlings = Map.ofList [ "test/log", handler ]

    let input = makeInputStream [ notification ]
    let output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let _server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> Map.empty, notificationHandlings)

    waitUntil 5000 (fun () -> capturedParams.Value <> "") |> ignore

    Assert.That(capturedParams.Value, Is.EqualTo("hello world"))

[<Test>]
let testUnregisteredNotificationDoesNotCrash () =
    let notification =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               ``method`` = "test/unknown_notif"
               ``params`` = {| |} |}
        )

    let input = makeInputStream [ notification ]
    let output = new MemoryStream()

    // No notification handlers registered
    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let _server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    Async.Sleep 500 |> Async.RunSynchronously
    Assert.That(output.Length, Is.EqualTo(0L), "Expected no output for unregistered notification")

[<Test>]
let testMixedRequestsAndNotificationsWork () =
    let notificationReceived = ref false

    let request =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = 1
               ``method`` = "test/echo"
               ``params`` = {| value = "hi" |} |}
        )

    let notification =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               ``method`` = "test/ping"
               ``params`` = {| |} |}
        )

    let requestHandler _ctx = async { return Ok(JsonSerializer.SerializeToElement("ok")) }

    let notificationHandler _ctx = async { notificationReceived.Value <- true }

    let requestHandlings = Map.ofList [ "test/echo", requestHandler ]
    let notificationHandlings = Map.ofList [ "test/ping", notificationHandler ]

    // Send request first, then notification
    let input = makeInputStream [ request; notification ]
    let output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let _server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> requestHandlings, notificationHandlings)

    // Wait for the request response
    let responseOpt = waitForResponse output 5000 |> Async.RunSynchronously
    Assert.That(responseOpt.IsSome, Is.True, "Expected a response for the request")
    Assert.That(responseOpt.Value.GetProperty("id").GetInt32(), Is.EqualTo(1))
    Assert.That(responseOpt.Value.GetProperty("result").GetString(), Is.EqualTo("ok"))

    // Wait for the notification to be processed
    waitUntil 5000 (fun () -> notificationReceived.Value) |> ignore

    Assert.That(notificationReceived.Value, Is.True, "Notification handler should have been invoked")

[<Test>]
let testNotificationWithIdIsRoutedAsRequest () =
    // A message with both "id" and "method" should be treated as a request, not a notification
    let notificationHandlerCalled = ref false
    let requestHandlerCalled = ref false

    let msg =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = 5
               ``method`` = "test/ambiguous"
               ``params`` = {| |} |}
        )

    let requestHandler _ctx = async {
        requestHandlerCalled.Value <- true
        return Ok(JsonSerializer.SerializeToElement(null: obj | null))
    }

    let notificationHandler _ctx = async { notificationHandlerCalled.Value <- true }

    let requestHandlings = Map.ofList [ "test/ambiguous", requestHandler ]
    let notificationHandlings = Map.ofList [ "test/ambiguous", notificationHandler ]

    let input = makeInputStream [ msg ]
    let output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let _server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> requestHandlings, notificationHandlings)

    waitUntil 5000 (fun () -> requestHandlerCalled.Value) |> ignore

    Assert.That(requestHandlerCalled.Value, Is.True, "Request handler should be called for message with 'id'")

    Assert.That(
        notificationHandlerCalled.Value,
        Is.False,
        "Notification handler should NOT be called for message with 'id'"
    )

[<Test>]
let testWriteQueueDrainsAllResponses () =
    // Send many requests at once to exercise the write queue — multiple responses
    // will be enqueued while the first write is still in progress.
    let requestCount = 10

    let handler ctx = async {
        let id = ctx.WireId.Value.GetInt32()
        return Ok(JsonSerializer.SerializeToElement({| seq = id |}))
    }

    let requestHandlings = Map.ofList [ "test/seq", handler ]

    let requests =
        [ for i in 1..requestCount ->
              JsonSerializer.Serialize(
                  {| jsonrpc = "2.0"
                     id = i
                     ``method`` = "test/seq"
                     ``params`` = {| |} |}
              ) ]

    let writeEnd, input = makeOpenInput ()
    use writeEnd = writeEnd
    let output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> requestHandlings, Map.empty)

    // Write all requests into the pipe at once so the transport sees them back-to-back.
    for req in requests do
        let bytes = encodeMessage req
        writeEnd.Write(bytes, 0, bytes.Length)

    writeEnd.Flush()

    // Snapshot stats while the 10 requests are still being handled (if the machine is very
    // fast they may finish before we sample, so we only assert the post-drain state).
    let mutable midFlightStats = getJsonRpcStats server |> Async.RunSynchronously
    let deadline = DateTime.UtcNow.AddSeconds(5.0)

    while midFlightStats.Phase = "Active"
          && midFlightStats.RunningInboundRequestCount = 0
          && DateTime.UtcNow < deadline do
        Thread.Sleep 5
        midFlightStats <- getJsonRpcStats server |> Async.RunSynchronously

    let responses = waitForMessages output requestCount 10000

    Assert.That(
        responses.Length,
        Is.EqualTo(requestCount),
        sprintf "Expected %d responses but got %d" requestCount responses.Length
    )

    let receivedIds =
        responses |> List.map (fun r -> r.GetProperty("id").GetInt32()) |> Set.ofList

    for i in 1..requestCount do
        Assert.That(receivedIds.Contains(i), Is.True, sprintf "Missing response for id %d" i)

    // After all responses are flushed the transport should be fully quiescent.
    let finalStats = getJsonRpcStats server |> Async.RunSynchronously
    Assert.That(finalStats.Phase, Is.EqualTo("Active"))
    Assert.That(finalStats.RunningInboundRequestCount, Is.EqualTo(0), "No handlers should still be running")
    Assert.That(finalStats.PendingOutboundCallCount, Is.EqualTo(0), "No pending outbound calls expected")

    shutdownJsonRpcTransport server |> Async.RunSynchronously

// ---- SendNotification tests ----

[<Test>]
let testSendNotificationWritesProperJsonRpcNotification () =
    // Use an open pipe so input never hits EOF and the transport doesn't shut down
    // before the notification is enqueued.  An empty MemoryStream would EOF
    // immediately and — under a loaded test runner — the transport could enter
    // ShuttingDown before SendNotification is processed, causing a silent drop.
    let writeEnd, input = makeOpenInput ()
    use writeEnd = writeEnd
    let output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let body = JsonSerializer.SerializeToElement({| message = "hello from server" |})

    // sendJsonRpcNotification completes once the message is queued on the output channel;
    // the frame writer flushes it shortly after.
    sendJsonRpcNotification server "window/logMessage" body
    |> Async.RunSynchronously

    let responseOpt = waitForResponse output 5000 |> Async.RunSynchronously

    Assert.That(responseOpt.IsSome, Is.True, "Expected a notification to be written to the output stream")

    let msg = responseOpt.Value
    Assert.That(msg.GetProperty("jsonrpc").GetString(), Is.EqualTo("2.0"))
    Assert.That(msg.GetProperty("method").GetString(), Is.EqualTo("window/logMessage"))
    Assert.That(msg.GetProperty("params").GetProperty("message").GetString(), Is.EqualTo("hello from server"))
    Assert.That(msg.TryGetProperty("id") |> fst, Is.False, "Notification should not have an 'id' field")

[<Test>]
let testSendMultipleNotificationsAllWritten () =
    // Use an open pipe so input never hits EOF while we are sending notifications.
    let writeEnd, input = makeOpenInput ()
    use writeEnd = writeEnd
    let output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let notifCount = 5

    for i in 1..notifCount do
        let body = JsonSerializer.SerializeToElement({| index = i |})

        sendJsonRpcNotification server "test/notif" body |> Async.RunSynchronously

    let messages = waitForMessages output notifCount 5000

    Assert.That(
        messages.Length,
        Is.EqualTo(notifCount),
        sprintf "Expected %d notifications but got %d" notifCount messages.Length
    )

    writeEnd.Dispose()

// ---- SendRequest tests ----

[<Test>]
let testSendRequestWritesRequestAndResolvesOnResponse () =
    // We need input to stay open so the server doesn't shut down before we can
    // interact with it. Use a pipe so we can write the client's response into it.
    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let body = JsonSerializer.SerializeToElement({| items = [| "a"; "b" |] |})

    // Post request asynchronously and capture the reply future
    let replyTask =
        sendJsonRpcCall server "workspace/configuration" body |> Async.StartAsTask

    // Wait for the outbound request to appear on output
    let outboundMessages = waitForMessages output 1 5000

    Assert.That(outboundMessages.Length, Is.EqualTo(1), "Expected an outbound request on the output stream")

    let outbound = outboundMessages.[0]
    Assert.That(outbound.GetProperty("jsonrpc").GetString(), Is.EqualTo("2.0"))
    Assert.That(outbound.GetProperty("method").GetString(), Is.EqualTo("workspace/configuration"))
    Assert.That(outbound.TryGetProperty("id") |> fst, Is.True, "Request should have an 'id' field")

    let outboundId = outbound.GetProperty("id").GetInt32()

    // While the call is still in flight, stats must show exactly one pending outbound
    // call and no timer (sendJsonRpcCall carries no timeout).
    let pendingStats = getJsonRpcStats server |> Async.RunSynchronously
    Assert.That(pendingStats.Phase, Is.EqualTo("Active"))
    Assert.That(pendingStats.PendingOutboundCallCount, Is.EqualTo(1), "One outbound call should be pending")
    Assert.That(pendingStats.TimerArmed, Is.EqualTo(false), "Timer must not be armed for an untimed call")

    // Now simulate the client sending a response back through input
    let clientResponse =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = outboundId
               result = [| "config1"; "config2" |] |}
        )

    let responseBytes = encodeMessage clientResponse
    clientToServer.Write(responseBytes, 0, responseBytes.Length)
    clientToServer.Flush()

    // Wait for the reply to come back
    let completed = replyTask.Wait(TimeSpan.FromSeconds(5.0))
    Assert.That(completed, Is.True, "SendRequest should have received a reply")

    match replyTask.Result with
    | Ok reply ->
        let arr = reply.EnumerateArray() |> Seq.toArray
        Assert.That(arr.[0].GetString(), Is.EqualTo("config1"))
        Assert.That(arr.[1].GetString(), Is.EqualTo("config2"))
    | Error err -> Assert.Fail(sprintf "Expected Ok response but got Error: %s" (string err))

    // Pending call resolved — count must drop back to zero before we shut down.
    let resolvedStats = getJsonRpcStats server |> Async.RunSynchronously

    Assert.That(
        resolvedStats.PendingOutboundCallCount,
        Is.EqualTo(0),
        "Pending call count should be zero after response received"
    )

    shutdownJsonRpcTransport server |> Async.RunSynchronously

    // Transport must be in the Stopped phase after a clean shutdown.
    let stoppedStats = getJsonRpcStats server |> Async.RunSynchronously
    Assert.That(stoppedStats.Phase, Is.EqualTo("Stopped"))

[<Test>]
let testActorRemainsHealthyAfterTimeout () =
    // After a timed-out call, the actor must still process a subsequent call that
    // receives a real response — proves PendingOutboundCalls was cleaned up properly.
    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    // First call — will time out because no response is sent.
    let timedOutTask =
        sendJsonRpcCallWithTimeout
            server
            "test/hang"
            (JsonSerializer.SerializeToElement({| |}))
            (Some(TimeSpan.FromMilliseconds 200.0))
        |> Async.StartAsTask

    // The call itself times out after 200 ms; the outer wait here just needs to be
    // comfortably longer than that so the assertion isn't racing the actor's own
    // timeout-check timer under CPU contention (e.g. a busy, fully parallel test run)
    // — it is not asserting anything about how fast the timeout fires, only that it
    // eventually does.
    let timedOutCompleted = timedOutTask.Wait(TimeSpan.FromSeconds 5.0)
    Assert.That(timedOutCompleted, Is.True, "First call should have timed out")

    match timedOutTask.Result with
    | Error err -> Assert.That(err.GetProperty("code").GetInt32(), Is.EqualTo(-32000))
    | Ok _ -> Assert.Fail("Expected Error(-32000) for first (timed-out) call")

    // Second call — this time we feed a real response back.
    // Wait for the outbound request to appear on output first.
    let outboundMessages = waitForMessages output 1 3000
    Assert.That(outboundMessages.Length, Is.EqualTo(1), "Expected 1 outbound message (first call's request)")

    // NOTE: the first call's outbound request is already on output. Send a second call
    // and immediately respond to it.
    let healthyTask =
        sendJsonRpcCallWithTimeout
            server
            "test/healthy"
            (JsonSerializer.SerializeToElement({| |}))
            (Some(TimeSpan.FromSeconds 5.0))
        |> Async.StartAsTask

    // Wait for the second request to appear on output
    waitUntil 3000 (fun () -> countMessages output >= 2) |> ignore
    Thread.Sleep 50
    output.Position <- 0L
    let allOutbound = waitForMessages output 2 1000
    Assert.That(allOutbound.Length, Is.EqualTo(2), "Expected 2 outbound requests total")

    let secondRequestId = allOutbound.[1].GetProperty("id").GetInt32()

    // Feed back a success response for the second call
    let successResponse =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = secondRequestId
               result = {| alive = true |} |}
        )

    let responseBytes = encodeMessage successResponse
    clientToServer.Write(responseBytes, 0, responseBytes.Length)
    clientToServer.Flush()

    let healthyCompleted = healthyTask.Wait(TimeSpan.FromSeconds 5.0)
    Assert.That(healthyCompleted, Is.True, "Second call should have received a reply")

    match healthyTask.Result with
    | Ok reply -> Assert.That(reply.GetProperty("alive").GetBoolean(), Is.EqualTo(true))
    | Error err -> Assert.Fail(sprintf "Expected Ok for second call but got Error: %s" (string err))

    shutdownJsonRpcTransport server |> Async.RunSynchronously

[<Test>]
let testReplyBeforeDeadlineReturnsOk () =
    // A call with a 5 s timeout that gets a real response in ~50 ms must return Ok,
    // and the actor's Timer must be disarmed (no spurious CheckTimeouts side-effects).
    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let replyTask =
        sendJsonRpcCallWithTimeout
            server
            "test/fast"
            (JsonSerializer.SerializeToElement({| |}))
            (Some(TimeSpan.FromSeconds 5.0))
        |> Async.StartAsTask

    // Wait for the outbound request then reply quickly
    let outboundMessages = waitForMessages output 1 3000
    let outboundId = outboundMessages.[0].GetProperty("id").GetInt32()

    Thread.Sleep 50 // simulate a 50 ms round trip — well before the 5 s deadline

    let successResponse =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = outboundId
               result = {| value = 99 |} |}
        )

    let responseBytes = encodeMessage successResponse
    clientToServer.Write(responseBytes, 0, responseBytes.Length)
    clientToServer.Flush()

    let completed = replyTask.Wait(TimeSpan.FromSeconds 3.0)
    Assert.That(completed, Is.True, "Call should resolve before the 5 s deadline")

    match replyTask.Result with
    | Ok reply -> Assert.That(reply.GetProperty("value").GetInt32(), Is.EqualTo(99))
    | Error err -> Assert.Fail(sprintf "Expected Ok but got Error: %s" (string err))

    shutdownJsonRpcTransport server |> Async.RunSynchronously

[<Test>]
let testTwoConcurrentCallsWithNearEqualDeadlinesBothTimeout () =
    // Two calls with 200 ms / 220 ms timeouts against a peer that never replies.
    // Both should be failed with Error(-32000); the second deadline is close enough
    // that a single CheckTimeouts sweep should catch both.
    let writeEnd, input = makeOpenInput ()
    use writeEnd = writeEnd
    use output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let task1 =
        sendJsonRpcCallWithTimeout
            server
            "test/hang1"
            (JsonSerializer.SerializeToElement({| |}))
            (Some(TimeSpan.FromMilliseconds 200.0))
        |> Async.StartAsTask

    let task2 =
        sendJsonRpcCallWithTimeout
            server
            "test/hang2"
            (JsonSerializer.SerializeToElement({| |}))
            (Some(TimeSpan.FromMilliseconds 220.0))
        |> Async.StartAsTask

    // While both calls are still pending the stats must show two pending outbound calls
    // and the shared timer armed for the earlier of the two deadlines.
    waitForMessages output 2 3000 |> ignore // ensure both requests hit the wire first
    let pendingStats = getJsonRpcStats server |> Async.RunSynchronously
    Assert.That(pendingStats.PendingOutboundCallCount, Is.EqualTo(2), "Both outbound calls should be pending")
    Assert.That(pendingStats.TimerArmed, Is.EqualTo(true), "Timer must be armed when timed calls are pending")

    // Both must complete well within 1 s
    let completed1 = task1.Wait(TimeSpan.FromSeconds 1.0)
    let completed2 = task2.Wait(TimeSpan.FromSeconds 1.0)

    Assert.That(completed1, Is.True, "First call should have timed out within 1 s")
    Assert.That(completed2, Is.True, "Second call should have timed out within 1 s")

    for task, label in [ task1, "first"; task2, "second" ] do
        match task.Result with
        | Error err ->
            Assert.That(
                err.GetProperty("code").GetInt32(),
                Is.EqualTo(-32000),
                sprintf "Expected -32000 for %s call" label
            )

            Assert.That(err.GetProperty("message").GetString(), Is.EqualTo("Call timed out"))
        | Ok _ -> Assert.Fail(sprintf "Expected Error(-32000) for %s call, got Ok" label)

    // After both timeouts fire: no pending calls, timer disarmed, and both IDs stamped
    // into RecentlyTimedOutCalls so that late responses can be distinguished from
    // genuine unknown-id violations.
    let afterStats = getJsonRpcStats server |> Async.RunSynchronously
    Assert.That(afterStats.PendingOutboundCallCount, Is.EqualTo(0), "All pending calls should be gone after timeout")
    Assert.That(afterStats.TimerArmed, Is.EqualTo(false), "Timer should be disarmed once no timed calls remain")

    Assert.That(
        afterStats.RecentlyTimedOutCallCount,
        Is.EqualTo(2),
        "Both timed-out IDs should be in RecentlyTimedOutCalls"
    )

    shutdownJsonRpcTransport server |> Async.RunSynchronously

[<Test>]
let testEarlierDeadlineArrivingMidArmFiresAtCorrectTime () =
    // Schedule a call with a 5 s deadline, then a second call with a 200 ms deadline.
    // The second (shorter) deadline must cause the timer to re-arm via Change() and
    // fire at ~200 ms, not at 5 s.  We assert the 200 ms call times out within 2 s
    // (generous margin so parallel test-worker scheduling contention on CI doesn't
    // cause spurious flakes; the long call's 5 s deadline still bounds correctness).
    let writeEnd, input = makeOpenInput ()
    use writeEnd = writeEnd
    use output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    // Long-deadline call — should still be pending when the short one fires
    let longTask =
        sendJsonRpcCallWithTimeout
            server
            "test/long"
            (JsonSerializer.SerializeToElement({| |}))
            (Some(TimeSpan.FromSeconds 5.0))
        |> Async.StartAsTask

    // Short-deadline call — must fire at ~200 ms regardless of the 5 s timer already armed
    let shortTask =
        sendJsonRpcCallWithTimeout
            server
            "test/short"
            (JsonSerializer.SerializeToElement({| |}))
            (Some(TimeSpan.FromMilliseconds 200.0))
        |> Async.StartAsTask

    let sw = System.Diagnostics.Stopwatch.StartNew()
    let shortCompleted = shortTask.Wait(TimeSpan.FromSeconds 2.0)
    sw.Stop()

    Assert.That(
        shortCompleted,
        Is.True,
        sprintf "Short-deadline call should have timed out within 2 s but took %d ms" sw.ElapsedMilliseconds
    )

    match shortTask.Result with
    | Error err -> Assert.That(err.GetProperty("code").GetInt32(), Is.EqualTo(-32000))
    | Ok _ -> Assert.Fail("Expected Error(-32000) for the short-deadline call")

    // Long call should still be pending (not yet timed out after ~200 ms wall time)
    Assert.That(longTask.IsCompleted, Is.False, "Long-deadline call should still be pending after ~200 ms")

    // Clean up — shutdown will fail the long call with -32099
    shutdownJsonRpcTransport server |> Async.RunSynchronously

    let longCompleted = longTask.Wait(TimeSpan.FromSeconds 3.0)
    Assert.That(longCompleted, Is.True, "Long-deadline call should be failed on shutdown")

    match longTask.Result with
    | Error err -> Assert.That(err.GetProperty("code").GetInt32(), Is.EqualTo(-32099))
    | Ok _ -> Assert.Fail("Expected Error(-32099) for long-deadline call after shutdown")

[<Test>]
let testShutdownDisposesTimerAndFailsPendingTimedCall () =
    // Start a transport with a 30 s timed call (deadline never fires during the test).
    // Shut the transport down; the call must be failed with -32099 (not -32000),
    // proving that shutdown wins over the timer.
    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let replyTask =
        sendJsonRpcCallWithTimeout
            server
            "test/long-hang"
            (JsonSerializer.SerializeToElement({| |}))
            (Some(TimeSpan.FromSeconds 30.0))
        |> Async.StartAsTask

    // Wait for the outbound request so we know the call is registered
    waitForMessages output 1 3000 |> ignore

    // Shut down — timer should be disposed; pending call failed with -32099
    shutdownJsonRpcTransport server |> Async.RunSynchronously

    let completed = replyTask.Wait(TimeSpan.FromSeconds 3.0)
    Assert.That(completed, Is.True, "Pending timed call should be unblocked by shutdown")

    match replyTask.Result with
    | Error err ->
        Assert.That(
            err.GetProperty("code").GetInt32(),
            Is.EqualTo(-32099),
            "Shutdown must return -32099, not the timer's -32000"
        )

        Assert.That(err.GetProperty("message").GetString(), Is.EqualTo("Transport shut down"))
    | Ok _ -> Assert.Fail("Expected Error(-32099) after shutdown, got Ok")

[<Test>]
let testLateResponseAfterTimeoutLogsRpcWarnNotRpcError () =
    // Call with a 100 ms timeout; wait for it to expire; then feed the response back.
    // The rpc-log callback must receive an RpcWarn("late response") and must NOT
    // receive an RpcError for that same id.
    let logEntries = System.Collections.Generic.List<JsonRpcLogEntry>()

    let logCallback (entry: JsonRpcLogEntry) =
        lock logEntries (fun () -> logEntries.Add(entry))

    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames (Some logCallback) (fun _ -> Map.empty, Map.empty)

    let replyTask =
        sendJsonRpcCallWithTimeout
            server
            "test/late-peer"
            (JsonSerializer.SerializeToElement({| |}))
            (Some(TimeSpan.FromMilliseconds 100.0))
        |> Async.StartAsTask

    // Capture the outbound id before the timeout fires
    let outboundMessages = waitForMessages output 1 3000
    let outboundId = outboundMessages.[0].GetProperty("id").GetInt32()

    // Let the 100 ms deadline fire and the call be failed
    let timedOut = replyTask.Wait(TimeSpan.FromMilliseconds 500.0)
    Assert.That(timedOut, Is.True, "Call should have timed out")

    match replyTask.Result with
    | Error err -> Assert.That(err.GetProperty("code").GetInt32(), Is.EqualTo(-32000))
    | Ok _ -> Assert.Fail("Expected Error(-32000)")

    // Now feed back the late response (300 ms after the timeout fired)
    Thread.Sleep 300

    let lateResponse =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = outboundId
               result = {| late = true |} |}
        )

    let responseBytes = encodeMessage lateResponse
    clientToServer.Write(responseBytes, 0, responseBytes.Length)
    clientToServer.Flush()

    // Give the actor time to process the late response
    Thread.Sleep 200

    let entries = lock logEntries (fun () -> logEntries |> Seq.toList)
    let idStr = string outboundId

    let lateWarn =
        entries
        |> List.exists (fun e ->
            match e with
            | RpcWarn msg -> msg.Contains("late") && msg.Contains(idStr)
            | _ -> false)

    let spuriousError =
        entries
        |> List.exists (fun e ->
            match e with
            | RpcError msg -> msg.Contains(idStr) && msg.Contains("unknown")
            | _ -> false)

    Assert.That(lateWarn, Is.True, "Expected an RpcWarn entry about a late response for the timed-out call id")

    Assert.That(
        spuriousError,
        Is.False,
        "Must NOT receive an RpcError for the late response (id is in RecentlyTimedOutCalls)"
    )

    shutdownJsonRpcTransport server |> Async.RunSynchronously

[<Test>]
let testUntimedCallDoesNotTimeOut () =
    // sendJsonRpcCall (no timeout) against a peer that never replies must NOT complete
    // on its own — the infinite-wait behaviour must be preserved.
    // We bound the test itself with a short Task.Wait and assert the call is still pending.
    let writeEnd, input = makeOpenInput ()
    use writeEnd = writeEnd
    use output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let replyTask =
        sendJsonRpcCall server "test/untimed-hang" (JsonSerializer.SerializeToElement({| |}))
        |> Async.StartAsTask

    // Give 500 ms — more than enough for a timer-based timeout to fire if one were armed
    let completedEarly = replyTask.Wait(TimeSpan.FromMilliseconds 500.0)

    Assert.That(completedEarly, Is.False, "An untimed call against a non-responding peer must not complete on its own")

    // Clean up: shut down the transport so the call is released
    shutdownJsonRpcTransport server |> Async.RunSynchronously

    let completedAfterShutdown = replyTask.Wait(TimeSpan.FromSeconds 3.0)
    Assert.That(completedAfterShutdown, Is.True, "Untimed call should be released by shutdown")

    match replyTask.Result with
    | Error err -> Assert.That(err.GetProperty("code").GetInt32(), Is.EqualTo(-32099))
    | Ok _ -> Assert.Fail("Expected Error(-32099) from shutdown, got Ok")

/// Helper: write a framed JSON-RPC message into a writable pipe stream.
let private writeMessageToPipe (pipe: IO.Pipes.AnonymousPipeServerStream) (msg: string) =
    let bytes = encodeMessage msg
    pipe.Write(bytes, 0, bytes.Length)
    pipe.Flush()

// ---- Shutdown drain tests ----

[<Test>]
let testShutdownWaitsForRunningHandlerToFinish () =
    // A slow inbound handler is running when Shutdown arrives.
    // shutdownJsonRpcTransport must not return until the handler has finished.
    use handlerStarted = new ManualResetEventSlim(false)
    use handlerMayFinish = new ManualResetEventSlim(false)
    let handlerFinished = ref false

    let handler _ctx = async {
        handlerStarted.Set()
        handlerMayFinish.Wait() |> ignore
        handlerFinished.Value <- true
        return Ok(JsonSerializer.SerializeToElement(null: obj | null))
    }

    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ ->
            Map.ofList [ "test/slow", handler ], Map.empty)

    writeMessageToPipe
        clientToServer
        (JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = 1
               ``method`` = "test/slow"
               ``params`` = {| |} |}
        ))

    Assert.That(handlerStarted.Wait(5000), Is.True, "Handler should have started")

    // Kick off shutdown asynchronously — it must block until the handler completes
    let shutdownTask = shutdownJsonRpcTransport server |> Async.StartAsTask

    // Shutdown should not complete while the handler is still blocked
    Assert.That(
        shutdownTask.Wait(TimeSpan.FromMilliseconds 500.0),
        Is.False,
        "Shutdown should not complete while handler is still running"
    )

    Assert.That(handlerFinished.Value, Is.False, "Handler should not have finished yet")

    // Let the handler proceed
    handlerMayFinish.Set()

    let completed = shutdownTask.Wait(TimeSpan.FromSeconds 5.0)
    Assert.That(completed, Is.True, "Shutdown should complete after handler finishes")
    Assert.That(handlerFinished.Value, Is.True, "Handler should have finished before shutdown returned")

[<Test>]
let testShutdownCancelsRunningHandlerAndThenReturns () =
    // A handler that sleeps indefinitely (respecting cancellation) should be
    // cancelled by Shutdown, and shutdownJsonRpcTransport should then return.
    use handlerStarted = new ManualResetEventSlim(false)

    let handler _ctx = async {
        handlerStarted.Set()
        do! Async.Sleep 60_000 // would block forever without cancellation
        return Ok(JsonSerializer.SerializeToElement(null: obj | null))
    }

    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ ->
            Map.ofList [ "test/inf", handler ], Map.empty)

    writeMessageToPipe
        clientToServer
        (JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = 1
               ``method`` = "test/inf"
               ``params`` = {| |} |}
        ))

    Assert.That(handlerStarted.Wait(5000), Is.True, "Handler should have started")

    // Shutdown should cancel the handler and return within a few seconds
    let shutdownTask = shutdownJsonRpcTransport server |> Async.StartAsTask
    let completed = shutdownTask.Wait(TimeSpan.FromSeconds 5.0)
    Assert.That(completed, Is.True, "Shutdown should return after cancelling the in-flight handler")

    // The response on the wire should be the -32800 cancellation error
    let msgs = waitForMessages output 1 1000
    Assert.That(msgs.Length, Is.EqualTo(1), "Expected exactly one response (the cancellation error)")
    Assert.That(msgs.[0].GetProperty("error").GetProperty("code").GetInt32(), Is.EqualTo(-32800))

[<Test>]
let testShutdownWithNoRunningHandlersReturnsImmediately () =
    // When there are no in-flight handlers, Shutdown should return without waiting.
    let input = makeInputStream []
    use output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let shutdownTask = shutdownJsonRpcTransport server |> Async.StartAsTask
    let completed = shutdownTask.Wait(TimeSpan.FromSeconds 5.0)
    Assert.That(completed, Is.True, "Shutdown with no running handlers should return immediately")

[<Test>]
let testShutdownDrainsAllConcurrentHandlers () =
    // Three handlers running concurrently when Shutdown arrives.
    // All three must finish (or be cancelled) before shutdownJsonRpcTransport returns.
    let count = 3
    use allStarted = new CountdownEvent(count)
    // Use a TCS so we can release handlers from outside without blocking a thread
    let mayFinishTcs = System.Threading.Tasks.TaskCompletionSource<unit>()
    let finishedCount = ref 0

    let handler _ctx = async {
        allStarted.Signal() |> ignore
        do! mayFinishTcs.Task |> Async.AwaitTask
        System.Threading.Interlocked.Increment(finishedCount) |> ignore
        return Ok(JsonSerializer.SerializeToElement(null: obj | null))
    }

    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ -> Map.ofList [ "test/h", handler ], Map.empty)

    for i in 1..count do
        writeMessageToPipe
            clientToServer
            (JsonSerializer.Serialize(
                {| jsonrpc = "2.0"
                   id = i
                   ``method`` = "test/h"
                   ``params`` = {| |} |}
            ))

    Assert.That(allStarted.Wait(10000), Is.True, "All handlers should have started")

    let shutdownTask = shutdownJsonRpcTransport server |> Async.StartAsTask

    Assert.That(
        shutdownTask.Wait(TimeSpan.FromMilliseconds 500.0),
        Is.False,
        "Shutdown should not complete while handlers are running"
    )

    // During the drain the transport must report ShuttingDown and all three handlers
    // still occupying RunningInboundRequests.
    let drainingStats = getJsonRpcStats server |> Async.RunSynchronously
    Assert.That(drainingStats.Phase, Is.EqualTo("ShuttingDown"))

    Assert.That(
        drainingStats.RunningInboundRequestCount,
        Is.EqualTo(count),
        "All handlers should be listed as running during drain"
    )

    mayFinishTcs.SetResult(())

    let completed = shutdownTask.Wait(TimeSpan.FromSeconds 5.0)
    Assert.That(completed, Is.True, "Shutdown should complete after all handlers finish")
    Assert.That(finishedCount.Value, Is.EqualTo(count), "All handlers should have finished")

    // Once fully stopped, the phase must flip to Stopped and the map be empty.
    let stoppedStats = getJsonRpcStats server |> Async.RunSynchronously
    Assert.That(stoppedStats.Phase, Is.EqualTo("Stopped"))

    Assert.That(
        stoppedStats.RunningInboundRequestCount,
        Is.EqualTo(0),
        "No handlers should remain after shutdown completes"
    )

// ---- Late sendJsonRpc* guard tests ----

[<Test>]
let testSendNotificationAfterShutdownIsDropped () =
    // After shutdown, sendJsonRpcNotification should return immediately without
    // writing anything to the wire.
    let input = makeInputStream []
    use output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    shutdownJsonRpcTransport server |> Async.RunSynchronously

    let bytesBeforeSend = output.Length

    // This must return and must not block or raise
    sendJsonRpcNotification server "window/logMessage" (JsonSerializer.SerializeToElement({| message = "late" |}))
    |> Async.RunSynchronously

    Assert.That(
        output.Length,
        Is.EqualTo(bytesBeforeSend),
        "No bytes should be written for a post-shutdown notification"
    )

[<Test>]
let testSendCallAfterShutdownReturnsError () =
    // After shutdown, sendJsonRpcCall should return Error -32099 immediately.
    let input = makeInputStream []
    use output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    shutdownJsonRpcTransport server |> Async.RunSynchronously

    let result =
        sendJsonRpcCall server "workspace/configuration" (JsonSerializer.SerializeToElement({| |}))
        |> Async.RunSynchronously

    match result with
    | Error err ->
        Assert.That(err.GetProperty("code").GetInt32(), Is.EqualTo(-32099), "Expected error code -32099")
        Assert.That(err.GetProperty("message").GetString(), Is.EqualTo("Transport shut down"))
    | Ok _ -> Assert.Fail("Expected Error -32099 for post-shutdown sendJsonRpcCall, got Ok")

[<Test>]
let testSendCallDuringShutdownDrainReturnsError () =
    // A sendJsonRpcCall that arrives while the transport is in ShuttingDown (draining
    // a slow handler) should be rejected immediately rather than being parked forever
    // in PendingOutboundCalls.
    use handlerStarted = new ManualResetEventSlim(false)
    // Use a TCS so the handler can be released without blocking a thread pool thread;
    // this also means the CancellationToken is observable (not masked by a blocking Wait).
    let mayFinishTcs = System.Threading.Tasks.TaskCompletionSource<unit>()

    let handler (_ctx: JsonRpcRequestContext) = async {
        handlerStarted.Set()
        // Await the TCS — this yields the thread so F# async cancellation can fire.
        do! mayFinishTcs.Task |> Async.AwaitTask
        return Ok(JsonSerializer.SerializeToElement(null: obj | null))
    }

    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ ->
            Map.ofList [ "test/slow", handler ], Map.empty)

    writeMessageToPipe
        clientToServer
        (JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = 1
               ``method`` = "test/slow"
               ``params`` = {| |} |}
        ))

    Assert.That(handlerStarted.Wait(5000), Is.True, "Handler should have started")

    // Begin shutdown — the actor will immediately fire cancellations on all handlers
    let shutdownTask = shutdownJsonRpcTransport server |> Async.StartAsTask

    // The handler awaits a Task (not a blocking Wait), so the actor's thread is free
    // to process the Shutdown event. Give it a short beat to do so.
    Thread.Sleep 200

    // This call arrives while the drain is in progress; it must return Error immediately
    let lateCallTask =
        sendJsonRpcCall server "workspace/configuration" (JsonSerializer.SerializeToElement({| |}))
        |> Async.StartAsTask

    let lateCompleted = lateCallTask.Wait(TimeSpan.FromSeconds 5.0)
    Assert.That(lateCompleted, Is.True, "Late sendJsonRpcCall should return immediately during drain")

    match lateCallTask.Result with
    | Error err ->
        Assert.That(err.GetProperty("code").GetInt32(), Is.EqualTo(-32099), "Expected error code -32099")
        Assert.That(err.GetProperty("message").GetString(), Is.EqualTo("Transport shut down"))
    | Ok _ -> Assert.Fail("Expected Error -32099 for call made during shutdown drain")

    // Unblock the handler so the drain completes and shutdown returns
    mayFinishTcs.SetResult(())

    Assert.That(shutdownTask.Wait(TimeSpan.FromSeconds 5.0), Is.True, "Shutdown should complete after handler finishes")

// ---- Pending outbound call shutdown tests ----

[<Test>]
let testShutdownFailsPendingOutboundCall () =
    // Start a single sendJsonRpcCall that will never receive a response, then shut down
    // the transport. The call should unblock immediately with Error -32099.
    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    // Fire an outbound call and leave it hanging (no response sent)
    let replyTask =
        sendJsonRpcCall server "test/hanging" (JsonSerializer.SerializeToElement({| |}))
        |> Async.StartAsTask

    // Wait for the request to appear on output so we know it was sent
    waitForMessages output 1 5000 |> ignore

    // Shut down — this should immediately fail the pending call
    shutdownJsonRpcTransport server |> Async.RunSynchronously

    let completed = replyTask.Wait(TimeSpan.FromSeconds(5.0))
    Assert.That(completed, Is.True, "Pending sendJsonRpcCall should have unblocked after shutdown")

    match replyTask.Result with
    | Error err ->
        Assert.That(err.GetProperty("code").GetInt32(), Is.EqualTo(-32099), "Expected error code -32099")
        Assert.That(err.GetProperty("message").GetString(), Is.EqualTo("Transport shut down"))
    | Ok _ -> Assert.Fail("Expected Error -32099 but got Ok")

[<Test>]
let testShutdownFailsMultiplePendingOutboundCalls () =
    // Two concurrent sendJsonRpcCalls, neither receiving a response — both should
    // be failed with Error -32099 on shutdown.
    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let reply1Task =
        sendJsonRpcCall server "test/hang1" (JsonSerializer.SerializeToElement({| |}))
        |> Async.StartAsTask

    let reply2Task =
        sendJsonRpcCall server "test/hang2" (JsonSerializer.SerializeToElement({| |}))
        |> Async.StartAsTask

    // Wait for both requests to be written before shutting down
    waitForMessages output 2 5000 |> ignore

    shutdownJsonRpcTransport server |> Async.RunSynchronously

    let completed1 = reply1Task.Wait(TimeSpan.FromSeconds(5.0))
    let completed2 = reply2Task.Wait(TimeSpan.FromSeconds(5.0))

    Assert.That(completed1, Is.True, "First pending call should have unblocked after shutdown")
    Assert.That(completed2, Is.True, "Second pending call should have unblocked after shutdown")

    for replyTask in [ reply1Task; reply2Task ] do
        match replyTask.Result with
        | Error err ->
            Assert.That(err.GetProperty("code").GetInt32(), Is.EqualTo(-32099), "Expected error code -32099")
            Assert.That(err.GetProperty("message").GetString(), Is.EqualTo("Transport shut down"))
        | Ok _ -> Assert.Fail("Expected Error -32099 but got Ok")

[<Test>]
let testEofFailsPendingOutboundCall () =
    // A pending sendJsonRpcCall should also be failed when the transport detects EOF
    // on input (i.e. the client disconnects) rather than an explicit Shutdown event.
    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let replyTask =
        sendJsonRpcCall server "test/hanging" (JsonSerializer.SerializeToElement({| |}))
        |> Async.StartAsTask

    // Wait for the request to be written
    waitForMessages output 1 5000 |> ignore

    // Close the write end of the pipe — this causes the server to read EOF on input
    clientToServer.Dispose()

    let completed = replyTask.Wait(TimeSpan.FromSeconds(5.0))
    Assert.That(completed, Is.True, "Pending sendJsonRpcCall should have unblocked after EOF")

    match replyTask.Result with
    | Error err ->
        Assert.That(err.GetProperty("code").GetInt32(), Is.EqualTo(-32099), "Expected error code -32099")
        Assert.That(err.GetProperty("message").GetString(), Is.EqualTo("Transport shut down"))
    | Ok _ -> Assert.Fail("Expected Error -32099 but got Ok")

[<Test>]
let testEofCancelsRunningHandler () =
    // A handler that is running when EOF is detected should be cancelled.
    // The transport should send a -32800 cancellation error response.
    use handlerStarted = new ManualResetEventSlim(false)

    let handler _ctx = async {
        handlerStarted.Set()
        do! Async.Sleep 60_000 // would block forever without cancellation
        return Ok(JsonSerializer.SerializeToElement(null: obj | null))
    }

    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ ->
            Map.ofList [ "test/slow", handler ], Map.empty)

    writeMessageToPipe
        clientToServer
        (JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = 1
               ``method`` = "test/slow"
               ``params`` = {| |} |}
        ))

    Assert.That(handlerStarted.Wait(5000), Is.True, "Handler should have started")

    // Close the write end of the pipe — triggers EOF on input
    clientToServer.Dispose()

    // The handler should be cancelled and the -32800 response written
    let msgs = waitForMessages output 1 5000
    Assert.That(msgs.Length, Is.EqualTo(1), "Expected exactly one response (the cancellation error)")
    Assert.That(msgs.[0].GetProperty("id").GetInt32(), Is.EqualTo(1))
    Assert.That(msgs.[0].GetProperty("error").GetProperty("code").GetInt32(), Is.EqualTo(-32800))

[<Test>]
let testEofLateCallReturnsError () =
    // After EOF, the transport is in ShuttingDown/Stopped — sendJsonRpcCall should
    // return Error -32099 immediately rather than hanging.
    use handlerStarted = new ManualResetEventSlim(false)
    let mayFinishTcs = System.Threading.Tasks.TaskCompletionSource<unit>()

    let handler _ctx = async {
        handlerStarted.Set()
        do! mayFinishTcs.Task |> Async.AwaitTask
        return Ok(JsonSerializer.SerializeToElement(null: obj | null))
    }

    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ ->
            Map.ofList [ "test/slow", handler ], Map.empty)

    writeMessageToPipe
        clientToServer
        (JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = 1
               ``method`` = "test/slow"
               ``params`` = {| |} |}
        ))

    Assert.That(handlerStarted.Wait(5000), Is.True, "Handler should have started")

    // Trigger EOF; give the actor a moment to process it and move to ShuttingDown
    clientToServer.Dispose()
    Thread.Sleep 200

    // A call made now must be rejected immediately
    let lateCallTask =
        sendJsonRpcCall server "workspace/configuration" (JsonSerializer.SerializeToElement({| |}))
        |> Async.StartAsTask

    let completed = lateCallTask.Wait(TimeSpan.FromSeconds 5.0)
    Assert.That(completed, Is.True, "Late sendJsonRpcCall after EOF should return immediately")

    match lateCallTask.Result with
    | Error err ->
        Assert.That(err.GetProperty("code").GetInt32(), Is.EqualTo(-32099), "Expected error code -32099")
        Assert.That(err.GetProperty("message").GetString(), Is.EqualTo("Transport shut down"))
    | Ok _ -> Assert.Fail("Expected Error -32099 for call made after EOF")

    // Unblock the handler so the drain completes cleanly
    mayFinishTcs.SetResult(())

[<Test>]
let testEofDrainsAllConcurrentHandlers () =
    // Multiple handlers running concurrently when EOF arrives — all should be
    // cancelled and the transport should drain before AwaitShutdown returns.
    let count = 3
    use allStarted = new CountdownEvent(count)
    let mayFinishTcs = System.Threading.Tasks.TaskCompletionSource<unit>()
    let finishedCount = ref 0

    let handler _ctx = async {
        allStarted.Signal() |> ignore
        do! mayFinishTcs.Task |> Async.AwaitTask
        System.Threading.Interlocked.Increment(finishedCount) |> ignore
        return Ok(JsonSerializer.SerializeToElement(null: obj | null))
    }

    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ -> Map.ofList [ "test/h", handler ], Map.empty)

    for i in 1..count do
        writeMessageToPipe
            clientToServer
            (JsonSerializer.Serialize(
                {| jsonrpc = "2.0"
                   id = i
                   ``method`` = "test/h"
                   ``params`` = {| |} |}
            ))

    Assert.That(allStarted.Wait(10000), Is.True, "All handlers should have started")

    // Register a shutdown waiter before triggering EOF
    let awaitTask = awaitJsonRpcTransportShutdown server |> Async.StartAsTask

    // Trigger EOF — all handlers should be cancelled
    clientToServer.Dispose()

    // awaitShutdown should not return while handlers are still blocked
    Assert.That(
        awaitTask.Wait(TimeSpan.FromMilliseconds 500.0),
        Is.False,
        "awaitJsonRpcTransportShutdown should not return while handlers are running"
    )

    // Unblock all handlers
    mayFinishTcs.SetResult(())

    let completed = awaitTask.Wait(TimeSpan.FromSeconds 5.0)
    Assert.That(completed, Is.True, "awaitJsonRpcTransportShutdown should complete after all handlers finish")

[<Test>]
let testAlreadyResolvedCallIsUnaffectedByShutdown () =
    // A call that already received its Ok response before shutdown should retain that
    // result — shutdown must not double-resolve or corrupt it.
    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let replyTask =
        sendJsonRpcCall server "test/will-respond" (JsonSerializer.SerializeToElement({| |}))
        |> Async.StartAsTask

    // Wait for the outbound request, capture its id
    let outboundMessages = waitForMessages output 1 5000
    let outboundId = outboundMessages.[0].GetProperty("id").GetInt32()

    // Send a successful response back — call is now resolved
    let successResponse =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = outboundId
               result = {| value = 42 |} |}
        )

    let responseBytes = encodeMessage successResponse
    clientToServer.Write(responseBytes, 0, responseBytes.Length)
    clientToServer.Flush()

    let resolvedBeforeShutdown = replyTask.Wait(TimeSpan.FromSeconds(5.0))
    Assert.That(resolvedBeforeShutdown, Is.True, "Call should have resolved before shutdown")

    match replyTask.Result with
    | Ok reply -> Assert.That(reply.GetProperty("value").GetInt32(), Is.EqualTo(42))
    | Error _ -> Assert.Fail("Expected Ok response, not an error")

    // Now shut down — the already-resolved call must not be touched
    shutdownJsonRpcTransport server |> Async.RunSynchronously

    // Result must still be Ok with the original value
    match replyTask.Result with
    | Ok reply ->
        Assert.That(reply.GetProperty("value").GetInt32(), Is.EqualTo(42), "Result should be unchanged after shutdown")
    | Error _ -> Assert.Fail("Shutdown should not have overwritten an already-resolved Ok result")

[<Test>]
let testSendRequestAssignsIncrementingIds () =
    // Use an open pipe so input never hits EOF while we are checking outbound IDs.
    let writeEnd, input = makeOpenInput ()
    use writeEnd = writeEnd
    let output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    // Fire two requests (we won't resolve them — just check the outbound IDs)
    let _reply1 =
        sendJsonRpcCall server "test/req1" (JsonSerializer.SerializeToElement({| |}))
        |> Async.StartAsTask

    let _reply2 =
        sendJsonRpcCall server "test/req2" (JsonSerializer.SerializeToElement({| |}))
        |> Async.StartAsTask

    let requests = waitForMessages output 2 5000

    writeEnd.Dispose()

    Assert.That(requests.Length, Is.EqualTo(2), "Expected 2 outbound requests")

    let req1 = requests.[0]
    let req2 = requests.[1]

    let id1 = req1.GetProperty("id").GetInt32()
    let id2 = req2.GetProperty("id").GetInt32()

    Assert.That(id2, Is.EqualTo(id1 + 1), "Outbound request IDs should be sequential")

[<Test>]
let testInboundResponseForUnknownIdIsHandledGracefully () =
    // Send a response with an id that doesn't match any outstanding request
    let unknownResponse =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = 9999
               result = "orphan" |}
        )

    let input = makeInputStream [ unknownResponse ]
    let output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let _server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    // Should not crash and should produce no output
    Async.Sleep 500 |> Async.RunSynchronously
    Assert.That(output.Length, Is.EqualTo(0L), "Expected no output for response with unknown id")

[<Test>]
let testSendCallReturnsErrorOnMethodNotFound () =
    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let replyTask =
        sendJsonRpcCall server "test/unknown" (JsonSerializer.SerializeToElement({| |}))
        |> Async.StartAsTask

    // Wait for the outbound request
    let outboundMessages = waitForMessages output 1 5000
    let outboundId = outboundMessages.[0].GetProperty("id").GetInt32()

    // Simulate client responding with MethodNotFound error
    let errorResponse =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = outboundId
               error =
                {| code = -32601
                   message = "Method not found: 'test/unknown'" |} |}
        )

    let responseBytes = encodeMessage errorResponse
    clientToServer.Write(responseBytes, 0, responseBytes.Length)
    clientToServer.Flush()

    let completed = replyTask.Wait(TimeSpan.FromSeconds(5.0))
    Assert.That(completed, Is.True, "SendCall should have received a reply")

    match replyTask.Result with
    | Error err ->
        Assert.That(err.GetProperty("code").GetInt32(), Is.EqualTo(-32601))

        Assert.That(
            err.GetProperty("message").GetString()
            |> nonNull "error message"
            |> _.Contains("Method not found"),
            Is.True
        )
    | Ok _ -> Assert.Fail("Expected Error but got Ok")

    shutdownJsonRpcTransport server |> Async.RunSynchronously

[<Test>]
let testSendCallReturnsErrorWithData () =
    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let replyTask =
        sendJsonRpcCall server "test/failing" (JsonSerializer.SerializeToElement({| |}))
        |> Async.StartAsTask

    let outboundMessages = waitForMessages output 1 5000
    let outboundId = outboundMessages.[0].GetProperty("id").GetInt32()

    // Simulate client responding with an error that includes data
    let errorResponse =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = outboundId
               error =
                {| code = -32603
                   message = "Internal error"
                   data =
                    {| details = "something went wrong"
                       retry = false |} |} |}
        )

    let responseBytes = encodeMessage errorResponse
    clientToServer.Write(responseBytes, 0, responseBytes.Length)
    clientToServer.Flush()

    let completed = replyTask.Wait(TimeSpan.FromSeconds(5.0))
    Assert.That(completed, Is.True, "SendCall should have received a reply")

    match replyTask.Result with
    | Error err ->
        Assert.That(err.GetProperty("code").GetInt32(), Is.EqualTo(-32603))
        Assert.That(err.GetProperty("message").GetString(), Is.EqualTo("Internal error"))
        Assert.That(err.GetProperty("data").GetProperty("details").GetString(), Is.EqualTo("something went wrong"))
        Assert.That(err.GetProperty("data").GetProperty("retry").GetBoolean(), Is.EqualTo(false))
    | Ok _ -> Assert.Fail("Expected Error but got Ok")

    shutdownJsonRpcTransport server |> Async.RunSynchronously

[<Test>]
let testSendCallSuccessAndErrorForDifferentRequests () =
    // Send two outbound calls; one succeeds, one fails — verify each gets the right result
    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let reply1Task =
        sendJsonRpcCall server "test/ok" (JsonSerializer.SerializeToElement({| |}))
        |> Async.StartAsTask

    let reply2Task =
        sendJsonRpcCall server "test/fail" (JsonSerializer.SerializeToElement({| |}))
        |> Async.StartAsTask

    let outboundMessages = waitForMessages output 2 5000
    Assert.That(outboundMessages.Length, Is.EqualTo(2), "Expected 2 outbound requests")

    let id1 = outboundMessages.[0].GetProperty("id").GetInt32()
    let id2 = outboundMessages.[1].GetProperty("id").GetInt32()

    // Send success for first, error for second
    let successResponse =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = id1
               result = {| status = "ok" |} |}
        )

    let errorResponse =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = id2
               error =
                {| code = -32600
                   message = "Invalid request" |} |}
        )

    // Send both responses
    for resp in [ successResponse; errorResponse ] do
        let bytes = encodeMessage resp
        clientToServer.Write(bytes, 0, bytes.Length)

    clientToServer.Flush()

    let completed1 = reply1Task.Wait(TimeSpan.FromSeconds(5.0))
    let completed2 = reply2Task.Wait(TimeSpan.FromSeconds(5.0))
    Assert.That(completed1 && completed2, Is.True, "Both calls should have received replies")

    match reply1Task.Result with
    | Ok reply -> Assert.That(reply.GetProperty("status").GetString(), Is.EqualTo("ok"))
    | Error _ -> Assert.Fail("Expected Ok for first call")

    match reply2Task.Result with
    | Error err ->
        Assert.That(err.GetProperty("code").GetInt32(), Is.EqualTo(-32600))
        Assert.That(err.GetProperty("message").GetString(), Is.EqualTo("Invalid request"))
    | Ok _ -> Assert.Fail("Expected Error for second call")

    shutdownJsonRpcTransport server |> Async.RunSynchronously

[<Test>]
let testMixedInboundRequestsAndOutboundNotifications () =
    // Server handles an inbound request while also sending outbound notifications
    let handler _ctx = async { return Ok(JsonSerializer.SerializeToElement("handled")) }

    let inboundRequest =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = 1
               ``method`` = "test/handle"
               ``params`` = {| |} |}
        )

    let requestHandlings = Map.ofList [ "test/handle", handler ]

    let writeEnd, input = makeOpenInput ()
    use writeEnd = writeEnd
    let output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> requestHandlings, Map.empty)

    // Write the inbound request into the open pipe
    let requestBytes = encodeMessage inboundRequest
    writeEnd.Write(requestBytes, 0, requestBytes.Length)
    writeEnd.Flush()

    // Also send a notification from the server side
    let notifBody = JsonSerializer.SerializeToElement({| kind = "info" |})

    sendJsonRpcNotification server "window/logMessage" notifBody
    |> Async.RunSynchronously

    // Wait for both messages to be written (response + notification)
    let allMsgs = waitForMessages output 2 5000

    Assert.That(allMsgs.Length, Is.EqualTo(2), "Expected 2 messages on the output stream (1 response + 1 notification)")

    let responses = allMsgs |> List.filter (fun m -> m.TryGetProperty("result") |> fst)

    let notifications =
        allMsgs |> List.filter (fun m -> m.TryGetProperty("method") |> fst)

    Assert.That(responses.Length, Is.EqualTo(1), "Expected 1 response")
    Assert.That(notifications.Length, Is.EqualTo(1), "Expected 1 notification")

    Assert.That(responses.[0].GetProperty("id").GetInt32(), Is.EqualTo(1))
    Assert.That(responses.[0].GetProperty("result").GetString(), Is.EqualTo("handled"))

    Assert.That(notifications.[0].GetProperty("method").GetString(), Is.EqualTo("window/logMessage"))
    Assert.That(notifications.[0].GetProperty("params").GetProperty("kind").GetString(), Is.EqualTo("info"))

// ---- $/cancelRequest tests ----

[<Test>]
let testCancelRequestCancelsRunningHandler () =
    // Start a request with a slow handler, send $/cancelRequest, verify cancellation response
    use handlerStarted = new ManualResetEventSlim(false)

    let handler _ctx = async {
        handlerStarted.Set()
        // Simulate a long-running operation that respects cancellation
        do! Async.Sleep 30000
        // Should not reach here if cancelled
        return Ok(JsonSerializer.SerializeToElement("should-not-see"))
    }

    let requestHandlings = Map.ofList [ "test/slow", handler ]

    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ -> requestHandlings, Map.empty)

    // Send the slow request
    let request =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = 1
               ``method`` = "test/slow"
               ``params`` = {| |} |}
        )

    writeMessageToPipe clientToServer request

    // Wait for the handler to start
    Assert.That(handlerStarted.Wait(5000), Is.True, "Handler should have started")

    // Send $/cancelRequest
    let cancelNotification =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               ``method`` = "$/cancelRequest"
               ``params`` = {| id = 1 |} |}
        )

    writeMessageToPipe clientToServer cancelNotification

    // Wait for the cancellation error response
    let responseOpt = waitForResponse output 5000 |> Async.RunSynchronously

    Assert.That(responseOpt.IsSome, Is.True, "Expected a cancellation error response")

    let response = responseOpt.Value
    Assert.That(response.GetProperty("id").GetInt32(), Is.EqualTo(1))

    Assert.That(
        response.GetProperty("error").GetProperty("code").GetInt32(),
        Is.EqualTo(-32800),
        "Expected RequestCancelled error code (-32800)"
    )

    Assert.That(
        response.GetProperty("error").GetProperty("message").GetString()
        |> nonNull "error message"
        |> _.Contains("cancel", StringComparison.OrdinalIgnoreCase),
        Is.True
    )

    shutdownJsonRpcTransport server |> Async.RunSynchronously

[<Test>]
let testCancelRequestForUnknownIdIsIgnored () =
    // Send $/cancelRequest for an ID that was never sent — should not crash or produce output
    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let cancelNotification =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               ``method`` = "$/cancelRequest"
               ``params`` = {| id = 999 |} |}
        )

    writeMessageToPipe clientToServer cancelNotification

    Async.Sleep 500 |> Async.RunSynchronously
    Assert.That(output.Length, Is.EqualTo(0L), "Expected no output for cancel of unknown request id")

    shutdownJsonRpcTransport server |> Async.RunSynchronously

[<Test>]
let testCancelRequestForAlreadyCompletedRequestIsIgnored () =
    // Send a request, wait for it to complete, then send $/cancelRequest for same ID
    let handler _ctx = async { return Ok(JsonSerializer.SerializeToElement("done")) }

    let requestHandlings = Map.ofList [ "test/fast", handler ]

    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ -> requestHandlings, Map.empty)

    // Send the request
    let request =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = 42
               ``method`` = "test/fast"
               ``params`` = {| |} |}
        )

    writeMessageToPipe clientToServer request

    // Wait for the response
    let responseOpt = waitForResponse output 5000 |> Async.RunSynchronously
    Assert.That(responseOpt.IsSome, Is.True, "Expected a response")
    Assert.That(responseOpt.Value.GetProperty("id").GetInt32(), Is.EqualTo(42))
    Assert.That(responseOpt.Value.GetProperty("result").GetString(), Is.EqualTo("done"))

    // Now send $/cancelRequest for the same ID — should be silently ignored
    let cancelNotification =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               ``method`` = "$/cancelRequest"
               ``params`` = {| id = 42 |} |}
        )

    writeMessageToPipe clientToServer cancelNotification

    // Give time for the cancel to be processed
    Async.Sleep 500 |> Async.RunSynchronously

    // Should still only have the one original response
    output.Position <- 0L
    let allMessages = waitForMessages output 1 1000

    Assert.That(
        allMessages.Length,
        Is.EqualTo(1),
        "Expected exactly 1 message (the original response, not a cancellation error)"
    )

    shutdownJsonRpcTransport server |> Async.RunSynchronously

[<Test>]
let testHandlerObservesCancellationToken () =
    // Verify that a handler's ambient CancellationToken gets cancelled when $/cancelRequest arrives.
    // We use CancellationToken.Register to observe cancellation directly, since F# async
    // cancellation bypasses try/catch and goes through the cancellation continuation.
    use handlerStarted = new ManualResetEventSlim(false)
    use tokenWasCancelled = new ManualResetEventSlim(false)

    let handler
        (_ctx: JsonRpcRequestContext)
        : Async<Result<System.Text.Json.JsonElement, System.Text.Json.JsonElement>> =
        async {
            let! ct = Async.CancellationToken
            ct.Register(fun () -> tokenWasCancelled.Set()) |> ignore
            handlerStarted.Set()

            // Block until cancelled
            do! Async.Sleep 30000
            return Ok(JsonSerializer.SerializeToElement(null: obj | null))
        }

    let requestHandlings = Map.ofList [ "test/cancellable", handler ]

    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ -> requestHandlings, Map.empty)

    // Send the request
    let request =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = 7
               ``method`` = "test/cancellable"
               ``params`` = {| |} |}
        )

    writeMessageToPipe clientToServer request

    Assert.That(handlerStarted.Wait(5000), Is.True, "Handler should have started")

    // Cancel
    let cancelNotification =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               ``method`` = "$/cancelRequest"
               ``params`` = {| id = 7 |} |}
        )

    writeMessageToPipe clientToServer cancelNotification

    // Wait for the cancellation error response
    let responseOpt = waitForResponse output 5000 |> Async.RunSynchronously

    Assert.That(responseOpt.IsSome, Is.True, "Expected a cancellation error response")
    Assert.That(responseOpt.Value.GetProperty("error").GetProperty("code").GetInt32(), Is.EqualTo(-32800))

    // Verify the handler's CancellationToken was actually cancelled
    Assert.That(tokenWasCancelled.Wait(2000), Is.True, "Handler's CancellationToken should have been cancelled")

    shutdownJsonRpcTransport server |> Async.RunSynchronously

[<Test>]
let testOtherRequestsStillWorkAfterCancellation () =
    // Cancel one request, then send another — second should complete normally
    use handlerStarted = new ManualResetEventSlim(false)

    let slowHandler _ctx = async {
        handlerStarted.Set()
        do! Async.Sleep 30000
        return Ok(JsonSerializer.SerializeToElement(null: obj | null))
    }

    let fastHandler _ctx = async { return Ok(JsonSerializer.SerializeToElement("ok")) }

    let requestHandlings =
        Map.ofList [ "test/slow", slowHandler; "test/fast", fastHandler ]

    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ -> requestHandlings, Map.empty)

    // Send a slow request (will be cancelled)
    let slowRequest =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = 1
               ``method`` = "test/slow"
               ``params`` = {| |} |}
        )

    writeMessageToPipe clientToServer slowRequest

    Assert.That(handlerStarted.Wait(5000), Is.True, "Slow handler should have started")

    // Cancel the slow request
    let cancelNotification =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               ``method`` = "$/cancelRequest"
               ``params`` = {| id = 1 |} |}
        )

    writeMessageToPipe clientToServer cancelNotification

    // Wait for the cancellation response
    let cancelResponse = waitForResponse output 5000 |> Async.RunSynchronously
    Assert.That(cancelResponse.IsSome, Is.True, "Expected cancellation response")
    Assert.That(cancelResponse.Value.GetProperty("error").GetProperty("code").GetInt32(), Is.EqualTo(-32800))

    // Now send a fast request — should complete normally
    let fastRequest =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = 2
               ``method`` = "test/fast"
               ``params`` = {| |} |}
        )

    // Reset output position tracking — need to read from current position
    let outputBefore = output.Length
    writeMessageToPipe clientToServer fastRequest

    // Wait for the second response
    waitUntil 5000 (fun () -> countMessages output >= 2) |> ignore
    Thread.Sleep 100

    let allMessages = waitForMessages output 2 1000

    // Find the fast response (id=2)
    let fastResponse =
        allMessages
        |> List.tryFind (fun m -> m.TryGetProperty("id") |> fst && m.GetProperty("id").GetInt32() = 2)

    Assert.That(fastResponse.IsSome, Is.True, "Expected a response for the fast request (id=2)")
    Assert.That(fastResponse.Value.GetProperty("result").GetString(), Is.EqualTo("ok"))

    shutdownJsonRpcTransport server |> Async.RunSynchronously

// ---- jsonrpc version field validation tests ----

[<Test>]
let testRequestWithMissingJsonRpcFieldReturnsInvalidRequest () =
    // A request without "jsonrpc": "2.0" must be rejected with -32600 Invalid Request.
    // The id is recoverable so must be echoed in the error response.
    let request =
        JsonSerializer.Serialize(
            {| id = 1
               ``method`` = "test/echo"
               ``params`` = {| |} |}
        )
    // Deliberately no "jsonrpc" field

    let input = makeInputStream [ request ]
    let output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let _server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let responseOpt = waitForResponse output 5000 |> Async.RunSynchronously

    Assert.That(responseOpt.IsSome, Is.True, "Expected an error response for missing jsonrpc field")

    let response = responseOpt.Value
    Assert.That(response.GetProperty("id").GetInt32(), Is.EqualTo(1), "Error response must echo the request id")

    Assert.That(
        response.GetProperty("error").GetProperty("code").GetInt32(),
        Is.EqualTo(-32600),
        "Expected -32600 Invalid Request"
    )

[<Test>]
let testRequestWithWrongJsonRpcVersionReturnsInvalidRequest () =
    // A request with "jsonrpc": "1.0" (wrong version) must be rejected with -32600.
    let request =
        JsonSerializer.Serialize(
            {| jsonrpc = "1.0"
               id = 2
               ``method`` = "test/echo"
               ``params`` = {| |} |}
        )

    let input = makeInputStream [ request ]
    let output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let _server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let responseOpt = waitForResponse output 5000 |> Async.RunSynchronously

    Assert.That(responseOpt.IsSome, Is.True, "Expected an error response for wrong jsonrpc version")

    let response = responseOpt.Value
    Assert.That(response.GetProperty("id").GetInt32(), Is.EqualTo(2), "Error response must echo the request id")

    Assert.That(
        response.GetProperty("error").GetProperty("code").GetInt32(),
        Is.EqualTo(-32600),
        "Expected -32600 Invalid Request"
    )

[<Test>]
let testNotificationWithMissingJsonRpcFieldIsSilentlyDropped () =
    // A notification (no id) with a missing "jsonrpc" field must be silently dropped.
    // No response is ever sent for notifications, so the only observable effect is
    // that the handler must NOT be called.
    let handlerCalled = ref false

    let notification =
        JsonSerializer.Serialize(
            {| ``method`` = "test/notify"
               ``params`` = {| |} |}
        )
    // Deliberately no "jsonrpc" field

    let handler _ctx = async { handlerCalled.Value <- true }

    let input = makeInputStream [ notification ]
    let output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let _server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> Map.empty, Map.ofList [ "test/notify", handler ])

    Async.Sleep 500 |> Async.RunSynchronously

    Assert.That(output.Length, Is.EqualTo(0L), "Dropped notification must produce no output")
    Assert.That(handlerCalled.Value, Is.False, "Handler must not be called for invalid notification")

// ---- Per-call timeout tests ----

[<Test>]
let testSingleCallTimeoutWithNoResponseReturnsError () =
    // A call made with a 200 ms timeout against a peer that never replies must
    // return Error(-32000, "Call timed out") well before the 5 s wall-clock guard.
    let writeEnd, input = makeOpenInput ()
    use writeEnd = writeEnd
    use output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let sw = System.Diagnostics.Stopwatch.StartNew()

    let result =
        sendJsonRpcCallWithTimeout
            server
            "test/hang"
            (JsonSerializer.SerializeToElement({| |}))
            (Some(TimeSpan.FromMilliseconds 200.0))
        |> Async.StartAsTask

    // The call must complete within 500 ms of its deadline firing
    let completed = result.Wait(TimeSpan.FromMilliseconds 500.0)

    sw.Stop()

    Assert.That(
        completed,
        Is.True,
        sprintf "Call should have timed out within 500 ms but took %d ms" sw.ElapsedMilliseconds
    )

    match result.Result with
    | Error err ->
        Assert.That(
            err.GetProperty("code").GetInt32(),
            Is.EqualTo(-32000),
            "Expected error code -32000 (Call timed out)"
        )

        Assert.That(err.GetProperty("message").GetString(), Is.EqualTo("Call timed out"))
    | Ok _ -> Assert.Fail("Expected Error(-32000) for a timed-out call, got Ok")

    shutdownJsonRpcTransport server |> Async.RunSynchronously

// ---- getJsonRpcStats tests ----

[<Test>]
let testGetRpcStatsIdleTransportIsActiveWithEmptyCounters () =
    // A freshly started transport with no messages in flight must report Active phase
    // and zero counts across all counters.
    let writeEnd, input = makeOpenInput ()
    use writeEnd = writeEnd
    use output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport inputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let stats = getJsonRpcStats server |> Async.RunSynchronously

    Assert.That(stats.Phase, Is.EqualTo("Active"))
    Assert.That(stats.PendingOutboundCallCount, Is.EqualTo(0), "Idle transport should have no pending outbound calls")

    Assert.That(
        stats.RunningInboundRequestCount,
        Is.EqualTo(0),
        "Idle transport should have no running inbound requests"
    )

    Assert.That(stats.TimerArmed, Is.EqualTo(false), "Timer should not be armed when there are no timed calls")
    Assert.That(stats.RecentlyTimedOutCallCount, Is.EqualTo(0), "No recently timed-out calls on a fresh transport")

    shutdownJsonRpcTransport server |> Async.RunSynchronously

[<Test>]
let testGetRpcStatsRunningHandlerIsVisible () =
    // While a slow inbound handler is executing, RunningInboundRequestCount must be 1.
    // Once it completes and the response is flushed, the count must drop back to 0.
    use handlerStarted = new ManualResetEventSlim(false)
    use handlerMayFinish = new ManualResetEventSlim(false)

    let handler _ctx = async {
        handlerStarted.Set()
        // Use AwaitWaitHandle so the thread-pool thread is released while waiting,
        // leaving the pool free for the actor mailbox and getJsonRpcStats to run.
        do! Async.AwaitWaitHandle(handlerMayFinish.WaitHandle) |> Async.Ignore
        return Ok(JsonSerializer.SerializeToElement(null: obj | null))
    }

    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ ->
            Map.ofList [ "test/slow", handler ], Map.empty)

    writeMessageToPipe
        clientToServer
        (JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = 1
               ``method`` = "test/slow"
               ``params`` = {| |} |}
        ))

    Assert.That(handlerStarted.Wait(5000), Is.True, "Handler should have started")

    let duringStats = getJsonRpcStats server |> Async.RunSynchronously
    Assert.That(duringStats.Phase, Is.EqualTo("Active"))
    Assert.That(duringStats.RunningInboundRequestCount, Is.EqualTo(1), "Exactly one handler should be running")
    Assert.That(duringStats.PendingOutboundCallCount, Is.EqualTo(0))

    // Unblock the handler, then wait for its response to appear in output before
    // checking the counters — this ensures HandlerCompleted has been processed.
    handlerMayFinish.Set()
    let gotResponse = waitForMessages output 1 5000
    Assert.That(gotResponse.Length, Is.EqualTo(1), "Handler should have produced a response")
    Thread.Sleep 50 // let the actor process HandlerCompleted

    let afterStats = getJsonRpcStats server |> Async.RunSynchronously

    Assert.That(
        afterStats.RunningInboundRequestCount,
        Is.EqualTo(0),
        "Running count should be zero after handler finishes"
    )

    shutdownJsonRpcTransport server |> Async.RunSynchronously

[<Test>]
let testGetRpcStatsTimedCallArmsAndDisarmsTimer () =
    // Issuing a timed outbound call must arm the timer (TimerArmed = true).
    // Receiving the response before the deadline must disarm it (TimerArmed = false).
    use clientToServer =
        new IO.Pipes.AnonymousPipeServerStream(IO.Pipes.PipeDirection.Out)

    use serverInput =
        new IO.Pipes.AnonymousPipeClientStream(IO.Pipes.PipeDirection.In, clientToServer.ClientSafePipeHandle)

    use output = new MemoryStream()

    let serverInputFrames = startFrameReader (PipeReader.Create serverInput)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport serverInputFrames outputFrames None (fun _ -> Map.empty, Map.empty)

    let replyTask =
        sendJsonRpcCallWithTimeout
            server
            "test/timed"
            (JsonSerializer.SerializeToElement({| |}))
            (Some(TimeSpan.FromSeconds 30.0))
        |> Async.StartAsTask

    // Wait for the outbound request so the call is registered in PendingOutboundCalls.
    let outbound = waitForMessages output 1 3000
    Assert.That(outbound.Length, Is.EqualTo(1))

    let pendingStats = getJsonRpcStats server |> Async.RunSynchronously
    Assert.That(pendingStats.PendingOutboundCallCount, Is.EqualTo(1), "One timed call should be pending")
    Assert.That(pendingStats.TimerArmed, Is.EqualTo(true), "Timer must be armed for a timed call")

    // Feed back a success response — the call resolves and the timer should be disarmed.
    let outboundId = outbound.[0].GetProperty("id").GetInt32()

    let response =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               id = outboundId
               result = "ok" |}
        )

    writeMessageToPipe clientToServer response

    let completed = replyTask.Wait(TimeSpan.FromSeconds 5.0)
    Assert.That(completed, Is.True, "Call should have resolved")

    match replyTask.Result with
    | Ok v -> Assert.That(v.GetString(), Is.EqualTo("ok"))
    | Error e -> Assert.Fail(sprintf "Expected Ok but got Error: %s" (string e))

    // Give the actor a beat to process the response and reschedule the timer.
    Thread.Sleep 50

    let resolvedStats = getJsonRpcStats server |> Async.RunSynchronously
    Assert.That(resolvedStats.PendingOutboundCallCount, Is.EqualTo(0), "Call should be gone from PendingOutboundCalls")
    Assert.That(resolvedStats.TimerArmed, Is.EqualTo(false), "Timer must be disarmed after all timed calls resolve")

    shutdownJsonRpcTransport server |> Async.RunSynchronously

[<Test>]
let testFailedNotificationHandlerIsLoggedAsRpcError () =
    let logEntries = System.Collections.Concurrent.ConcurrentQueue<JsonRpcLogEntry>()

    let handler _ctx = async { return failwith "boom" }

    let writeEnd, input = makeOpenInput ()
    use writeEnd = writeEnd
    use output = new MemoryStream()

    let inputFrames = startFrameReader (PipeReader.Create input)

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let server =
        startJsonRpcTransport inputFrames outputFrames (Some logEntries.Enqueue) (fun _ ->
            Map.empty, Map.ofList [ "test/notify", handler ])

    let notification =
        JsonSerializer.Serialize(
            {| jsonrpc = "2.0"
               ``method`` = "test/notify"
               ``params`` = {| |} |}
        )

    let bytes = encodeMessage notification
    writeEnd.Write(bytes, 0, bytes.Length)
    writeEnd.Flush()

    let isHandlerFailure entry =
        match entry with
        | RpcError msg -> msg.Contains("test/notify") && msg.Contains("boom")
        | _ -> false

    Assert.That(
        waitUntil 5000 (fun () -> logEntries |> Seq.exists isHandlerFailure),
        Is.True,
        "A notification handler's exception must be logged as RpcError with the method name"
    )

    shutdownJsonRpcTransport server |> Async.RunSynchronously

[<Test>]
let testFrameArrivingAfterShutdownIsLeftForTheNextTransport () =
    let input = Channel.CreateUnbounded<Result<JsonDocument, JsonRpcFrameError>>()
    let echo _ctx = async { return Ok(JsonSerializer.SerializeToElement("pong")) }
    use output1 = new MemoryStream()
    use output2 = new MemoryStream()

    let output1Frames, _ = startFrameWriter (PipeWriter.Create output1)

    let transport1 =
        startJsonRpcTransport input.Reader output1Frames None (fun _ -> Map.ofList [ "test/echo", echo ], Map.empty)

    // uses outbound id 1 on transport1; failed by the shutdown
    let pendingCall =
        sendJsonRpcCall transport1 "test/peer" (JsonSerializer.SerializeToElement({| |}))
        |> Async.StartAsTask

    shutdownJsonRpcTransport transport1 |> Async.RunSynchronously
    Assert.That(pendingCall.Wait(TimeSpan.FromSeconds 5.0), Is.True)

    let request = """{"jsonrpc":"2.0","id":7,"method":"test/echo","params":{}}"""
    input.Writer.TryWrite(Ok(JsonDocument.Parse request)) |> ignore

    Thread.Sleep 200
    Assert.That(input.Reader.Count, Is.EqualTo(1), "a stopped transport must not take the frame")

    let output2Frames, _ = startFrameWriter (PipeWriter.Create output2)

    let transport2 =
        startJsonRpcTransport input.Reader output2Frames None (fun _ -> Map.ofList [ "test/echo", echo ], Map.empty)

    let call2 =
        sendJsonRpcCall transport2 "test/peer" (JsonSerializer.SerializeToElement({| |}))
        |> Async.StartAsTask

    let messages = waitForMessages output2 2 5000
    let response = messages |> List.find (fun m -> m.TryGetProperty("result") |> fst)
    let outbound = messages |> List.find (fun m -> m.TryGetProperty("method") |> fst)

    Assert.That(response.GetProperty("id").GetInt32(), Is.EqualTo(7), "the next transport handles the frame")
    Assert.That(outbound.GetProperty("id").GetInt32(), Is.EqualTo(1), "the next transport's request ids start from 1")

    shutdownJsonRpcTransport transport2 |> Async.RunSynchronously
    call2.Wait(TimeSpan.FromSeconds 5.0) |> ignore

[<Test>]
let testFrameReadDirectlyBetweenTransportsIsNotSeenByTheNext () =
    let input = Channel.CreateUnbounded<Result<JsonDocument, JsonRpcFrameError>>()
    let seen = Collections.Concurrent.ConcurrentQueue<string>()

    let notify (ctx: JsonRpcRequestContext) = async {
        seen.Enqueue(
            ctx.Params.Value.GetProperty("n").GetString()
            |> Option.ofObj
            |> Option.defaultValue ""
        )
    }

    use output = new MemoryStream()

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let transport1 =
        startJsonRpcTransport input.Reader outputFrames None (fun _ -> Map.empty, Map.ofList [ "test/notify", notify ])

    shutdownJsonRpcTransport transport1 |> Async.RunSynchronously

    let notification (n: string) =
        Ok(JsonDocument.Parse(sprintf """{"jsonrpc":"2.0","method":"test/notify","params":{"n":"%s"}}""" n))

    input.Writer.TryWrite(notification "owner") |> ignore
    let takenByOwner, _ = input.Reader.TryRead()
    Assert.That(takenByOwner, Is.True, "the owner can read the channel between transports")

    input.Writer.TryWrite(notification "next") |> ignore

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let transport2 =
        startJsonRpcTransport input.Reader outputFrames None (fun _ -> Map.empty, Map.ofList [ "test/notify", notify ])

    Assert.That(waitUntil 5000 (fun () -> seen.Count >= 1), Is.True)
    Thread.Sleep 100
    Assert.That(List.ofSeq seen, Is.EqualTo(box [ "next" ]))

    shutdownJsonRpcTransport transport2 |> Async.RunSynchronously

[<Test>]
let testMalformedFrameIsSkippedAndInvalidJsonGetsParseError () =
    let input = Channel.CreateUnbounded<Result<JsonDocument, JsonRpcFrameError>>()
    let logEntries = Collections.Concurrent.ConcurrentQueue<JsonRpcLogEntry>()
    let echo _ctx = async { return Ok(JsonSerializer.SerializeToElement("pong")) }
    use output = new MemoryStream()

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let transport =
        startJsonRpcTransport input.Reader outputFrames (Some logEntries.Enqueue) (fun _ ->
            Map.ofList [ "test/echo", echo ], Map.empty)

    input.Writer.TryWrite(Error(MalformedHeader "missing Content-Length header"))
    |> ignore

    input.Writer.TryWrite(Error(InvalidJson(JsonException "'n' is an invalid start of a value.")))
    |> ignore

    input.Writer.TryWrite(Ok(JsonDocument.Parse """{"jsonrpc":"2.0","id":1,"method":"test/echo","params":{}}"""))
    |> ignore

    let responses = waitForMessages output 2 5000

    Assert.That(responses.Length, Is.EqualTo(2), "a parse error reply, then the echo reply")

    let parseError = responses[0]
    Assert.That(parseError.GetProperty("id").ValueKind, Is.EqualTo(JsonValueKind.Null))
    Assert.That(parseError.GetProperty("error").GetProperty("code").GetInt32(), Is.EqualTo(-32700))

    Assert.That(responses[1].GetProperty("id").GetInt32(), Is.EqualTo(1), "the frame after the bad ones is handled")

    let errors =
        logEntries
        |> Seq.choose (fun entry ->
            match entry with
            | RpcError msg -> Some msg
            | _ -> None)
        |> List.ofSeq

    Assert.That(errors |> List.exists _.Contains("malformed frame"), Is.True)
    Assert.That(errors |> List.exists _.Contains("invalid JSON"), Is.True)

    shutdownJsonRpcTransport transport |> Async.RunSynchronously

[<Test>]
let testInputErrorStopsTheTransport () =
    let input = Channel.CreateUnbounded<Result<JsonDocument, JsonRpcFrameError>>()
    let logEntries = Collections.Concurrent.ConcurrentQueue<JsonRpcLogEntry>()
    use output = new MemoryStream()

    let outputFrames, _ = startFrameWriter (PipeWriter.Create output)

    let transport =
        startJsonRpcTransport input.Reader outputFrames (Some logEntries.Enqueue) (fun _ -> Map.empty, Map.empty)

    input.Writer.TryComplete(IOException("test read failure")) |> ignore

    let stopped () =
        (getJsonRpcStats transport |> Async.RunSynchronously).Phase = "Stopped"

    Assert.That(waitUntil 5000 stopped, Is.True, "a failed input stops the transport")

    let readErrors =
        logEntries
        |> Seq.filter (fun entry ->
            match entry with
            | RpcError msg -> msg.Contains("read error") && msg.Contains("test read failure")
            | _ -> false)
        |> Seq.length

    Assert.That(readErrors, Is.EqualTo(1), "the read error is logged once, not retried")
