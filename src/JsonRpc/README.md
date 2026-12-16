# JsonRpc

A [JSON-RPC 2.0](https://www.jsonrpc.org/specification) transport in F#, written for the
[Language Server Protocol](https://microsoft.github.io/language-server-protocol/). It works on
either end of a connection: as a language server answering an editor, or as a client (a test,
a driver process) talking to a server.

It has two modules:

- **`JsonRpc.Framing`** reads and writes messages on a byte stream, using the
  `Content-Length` headers LSP puts around each message.
- **`JsonRpc.Transport`** is the JSON-RPC part: it dispatches requests and notifications to
  your handlers and sends your own. It reads and writes messages through channels and never
  touches a stream itself.

Only JSON-RPC 2.0 is supported; LSP requires it.

## Quick start

Open channels on stdin and stdout, start the transport on them, and register your handlers:

```fsharp
open System.Text.Json
open JsonRpc.Framing
open JsonRpc.Transport

let stdio = openStreamChannels (Console.OpenStandardInput()) (Console.OpenStandardOutput())

let transport =
    startJsonRpcTransport stdio.Input stdio.Output None (fun transport ->
        let requests =
            Map.ofList [
                "greet", (fun ctx -> async {
                    return Ok(JsonSerializer.SerializeToElement {| greeting = "hello" |})
                })
            ]

        let notifications =
            Map.ofList [
                "log", (fun ctx -> async { () })
            ]

        requests, notifications)
```

The callback gets the transport before any message is handled, so handlers can capture it to
send messages of their own.

Before the process exits, wait for the transport to stop, then close the output. Closing
waits until everything is written; skip it and the last messages may be lost.

```fsharp
do! awaitJsonRpcTransportShutdown transport
do! stdio.CloseOutput() |> Async.AwaitTask
```

The channels belong to you, not to the transport: after one transport stops, another can be
started on the same channels.

## Handling requests and notifications

A request handler is a `JsonRpcCallHandler`: it takes a `JsonRpcRequestContext` and returns
`Ok result` or `Error error`, both `JsonElement`s. The error is a JSON-RPC error object
(`code`, `message`).

```fsharp
let greet : JsonRpcCallHandler = fun ctx -> async {
    match ctx.Params with
    | Some p ->
        let name = p.GetProperty("name").GetString()
        return Ok(JsonSerializer.SerializeToElement {| greeting = $"hello {name}" |})
    | None ->
        return Error(JsonSerializer.SerializeToElement {| code = -32602; message = "Invalid params" |})
}
```

A notification handler is a `JsonRpcNotificationHandler`: it takes the same context and
returns nothing, as notifications get no reply.

The context has:

| Field | Meaning |
|---|---|
| `MethodName` | The method called. |
| `Params` | The `params`, if any. |
| `WireId` | The request's `id` (`None` for a notification). |
| `RequestOrdinal` | A number counting up with each message received, for logs and ordering. |

Handlers run on the thread pool, many at once. The transport doesn't limit how many: a
`$/cancelRequest`, or the reply to one of your own requests, must never wait behind other
work. Limit concurrency in your handlers if you need to (csharp-ls does it in
`Runtime/RequestScheduling.fs`).

What happens when a handler doesn't simply return:

- **The peer cancels the request** with `$/cancelRequest`: the handler's async is cancelled,
  and the peer gets `-32800 Request cancelled`.
- **The handler throws:** the peer gets `-32603 Internal error`, with the exception's type
  name, and an `RpcError` is logged. A notification handler that throws is only logged.
- **No handler for the method:** a request gets `-32601 Method not found`; a notification is
  dropped and logged.

## Sending requests and notifications

```fsharp
do! sendJsonRpcNotification transport "window/logMessage" (JsonSerializer.SerializeToElement {| ``type`` = 3; message = "hi" |})

let! result = sendJsonRpcCall transport "workspace/configuration" parameters

match result with
| Ok value -> ()   // the peer's result
| Error err -> ()  // the peer's error object, e.g. err.GetProperty("code").GetInt32()
```

`sendJsonRpcNotification` returns once the message is queued for writing. `sendJsonRpcCall`
returns when the peer replies.

To stop waiting after a while, use `sendJsonRpcCallWithTimeout` with `Some timeout`. A call
that times out returns `-32000 Call timed out`. If the reply arrives later, it is dropped
with an `RpcWarn`.

## Shutting down

The transport shuts down when you call `shutdownJsonRpcTransport`, when the input ends (the
peer exited or closed the pipe), or when the output fails. Either way:

1. Your calls still waiting for a reply return `-32099 Transport shut down`.
2. Running handlers are cancelled.
3. No more input is taken. A message that arrives now stays in the input channel, for
   whatever reads it next.
4. Once every handler has finished, the transport has stopped. The replies of handlers that
   finished in the meantime are in the output channel.

`shutdownJsonRpcTransport` returns after step 4. To wait for the same point after the input
ends, use `awaitJsonRpcTransportShutdown`. Messages sent after shutdown began are dropped:
calls return `-32099` at once, and an `RpcWarn` is logged.

If writing the output fails, the frame writer stops and closes its channel. The transport
notices on its next write, logs an `RpcError` and shuts down. The writer's `Task` completes
as soon as the writer stops, if you'd rather watch that.

## Framing

```fsharp
type JsonRpcFrameError =
    | MalformedHeader of reason: string  // no usable Content-Length
    | InvalidJson of JsonException       // the body isn't JSON

type JsonRpcStreamChannels =
    { Input: ChannelReader<Result<JsonDocument, JsonRpcFrameError>>
      Output: ChannelWriter<JsonDocument>
      CloseOutput: unit -> Task }  // complete the output, then wait for the flush

openStreamChannels : input: Stream -> output: Stream -> JsonRpcStreamChannels

startFrameReader : PipeReader -> ChannelReader<Result<JsonDocument, JsonRpcFrameError>>
startFrameWriter : PipeWriter -> ChannelWriter<JsonDocument> * Task
```

`openStreamChannels` is the usual way in: it mounts a reader on one stream and a writer on
the other (stdio, a socket, a named pipe), and they dispose the streams when done. Use
`startFrameReader` and `startFrameWriter` directly when you already have `System.IO.Pipelines`
types, or need only one direction.

**The reader** parses each message on its own task and puts it in a channel that holds one
message at a time. It reads the stream only as fast as messages are taken, so a busy
transport slows the peer down instead of buffering without limit.

- Header names are case-insensitive. A header block without a usable `Content-Length`
  (missing, zero, negative, not a number) gives `MalformedHeader`, and only the headers are
  skipped.
- A body that isn't valid JSON gives `InvalidJson`, and the whole message is skipped.
- When the stream ends, the channel completes. If reading fails, the channel completes with
  that error.

**The writer** takes messages from a channel, serialises each one on its own task, and writes
it with its header. It flushes whenever the channel runs empty, so a burst of messages shares
one flush. To finish, complete the channel and await the `Task`.

**Who disposes a document:** whoever takes it from a channel. The transport disposes the
messages it reads, and the writer disposes the messages it writes. A message left in a
channel that nobody reads again isn't disposed. That's harmless: the garbage collector takes
its buffers.

## Errors and logging

Error replies the transport sends, or returns to your calls:

| Code | Meaning | When |
|---|---|---|
| -32700 | Parse error | A message isn't valid JSON. The reply's `id` is `null`, as the id can't be read. |
| -32600 | Invalid Request | A request has no `"jsonrpc": "2.0"`. (A notification without it is dropped and logged.) |
| -32601 | Method not found | No handler for a request's method. |
| -32603 | Internal error | A request handler threw. |
| -32800 | Request cancelled | A request handler was cancelled: by `$/cancelRequest`, or by shutdown. |
| -32000 | Call timed out | Returned to you: your call's timeout passed. |
| -32099 | Transport shut down | Returned to you: the transport shut down before the reply came, or had already. |

To see what the transport is doing, pass a callback as the third argument of
`startJsonRpcTransport`. It receives a `JsonRpcLogEntry`:

| Case | When |
|---|---|
| `RpcRead` | A message was received. |
| `RpcWrite` | A message was queued for writing. |
| `RpcError` | Something is wrong: an invalid message, a handler that threw, a reply to an unknown call. |
| `RpcWarn` | Something to know about: a late reply, a message dropped after shutdown. |
| `RpcDebug` | Detail. |

`RpcRead` and `RpcWrite` carry the message as a `JsonElement`, which is only valid during the
callback: call `.Clone()` or `.GetRawText()` to keep it.

## Testing

You can test the transport without a process, in two ways:

- **On channels:** create a `Channel<Result<JsonDocument, JsonRpcFrameError>>` for input and
  a `Channel<JsonDocument>` for output, write `Ok(JsonDocument.Parse ...)` messages in, and
  read the replies out (dispose them).
- **Through the framing:** open `MemoryStream`s with `openStreamChannels`, or mount a
  `System.IO.Pipelines.Pipe()` with `startFrameReader` / `startFrameWriter`, and write and
  read `Content-Length`-framed text.

```fsharp
let input = Channel.CreateUnbounded<Result<JsonDocument, JsonRpcFrameError>>()
let output = Channel.CreateUnbounded<JsonDocument>()

let transport =
    startJsonRpcTransport input.Reader output.Writer None (fun _ ->
        Map.ofList [ "ping", ping ], Map.empty)

input.Writer.TryWrite(Ok(JsonDocument.Parse """{"jsonrpc":"2.0","id":1,"method":"ping"}""")) |> ignore
```

## How it works

The transport is a `MailboxProcessor` actor: every state change happens on it, one event at a
time, so there are no locks. Handlers run on the thread pool and post their outcome back to
the actor. Parsing and serialising happen on the frame reader's and writer's tasks, not on
the actor.

The transport is in one of three phases:

| Phase | Meaning |
|---|---|
| `Active` | Reading, writing and running handlers. |
| `ShuttingDown` | Shutdown has begun: no input is taken, and handlers are being cancelled and waited for. |
| `Stopped` | Every handler has finished, and everyone waiting for shutdown has been told. |

`getJsonRpcStats transport` returns a `JsonRpcStats` snapshot, for diagnostics:

| Field | Meaning |
|---|---|
| `Phase` | `"Active"`, `"ShuttingDown"` or `"Stopped"`. |
| `PendingOutboundCallCount` | Your calls waiting for a reply. |
| `RunningInboundRequestCount` | Request handlers running. |
| `TimerArmed` | Whether a call with a timeout is waiting. |
| `RecentlyTimedOutCallCount` | Calls that timed out in the last 60 seconds; a reply to one of them is a late reply (`RpcWarn`), not an unknown one (`RpcError`). |
