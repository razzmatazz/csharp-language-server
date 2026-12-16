# JsonRpc

An F# implementation of a [JSON-RPC 2.0](https://www.jsonrpc.org/specification) transport layer for use with the [Language Server Protocol](https://microsoft.github.io/language-server-protocol/). It is symmetric by design and can be used on **either end** of an LSP connection — as the language server receiving requests from an editor, or as the client (e.g. in tests or a driver process) sending requests to a server.

The library has two modules:

- **`JsonRpc.Framing`** turns bytes into message frames and back (`Content-Length` header framing) over `System.IO.Pipelines`, so stdio, a socket or a named pipe can carry it.
- **`JsonRpc.Transport`** is the JSON-RPC transport. It reads frames from a `ChannelReader` and writes them to a `ChannelWriter`, so it never touches a stream.

> **JSON-RPC version:** This implementation is **JSON-RPC 2.0 only**. JSON-RPC 1.0 messages (which lack the `jsonrpc` field and use `"id": null` for notifications) are not supported. This is intentional — LSP mandates JSON-RPC 2.0 exclusively.

## How it works

The transport runs as a `MailboxProcessor` actor. All I/O and state transitions go through this single actor, keeping state mutation serialised without manual locking. Inbound request and notification handlers run on the thread pool and report back to the actor via events when complete.

Inbound frames arrive on a `ChannelReader<FrameRead>`. The transport waits for one without taking it, and takes it only while it is `Active`, so a frame that arrives during shutdown stays in the channel for whoever reads it next. Each frame body is parsed as JSON; a malformed frame is logged as `RpcError` and skipped, and invalid JSON is logged as `RpcError` and answered with `-32700 Parse error` (with a `null` id, as the id can't be read). When the input channel completes, that is end of input; if it completes with an error (the frame reader failed), the error is logged once and treated as end of input.

Outbound messages are serialised and written to a `ChannelWriter<Frame>` in the order they are produced; whoever owns the channel (normally a frame writer) writes them out.

### Transport lifecycle

The transport moves through three phases, tracked by the `TransportPhase` discriminated union:

| Phase | Meaning |
|---|---|
| `Active` | Normal operation — reading, writing, dispatching handlers. |
| `ShuttingDown` | `Shutdown` received or end of input; no more input is taken, handler cancellations fired, waiting for all in-flight handlers to finish. |
| `Stopped` | All handlers have drained; every `ShutdownWaiters` channel has been notified. |

In `ShuttingDown` and `Stopped`, any new `sendJsonRpcNotification` or `sendJsonRpcCall` is rejected immediately — the caller is unblocked with a failure response and a `RpcWarn` log entry is emitted. This prevents callers from blocking indefinitely or leaking reply channels into `PendingOutboundCalls` after the peer has gone away.

## Starting the transport

Mount the input and output streams with `JsonRpc.Framing`, then start the transport on the channels:

```fsharp
open System.IO.Pipelines
open JsonRpc.Framing
open JsonRpc.Transport

let input = startFrameReader (PipeReader.Create(Console.OpenStandardInput()))
let output, outputWritten = startFrameWriter (PipeWriter.Create(Console.OpenStandardOutput()))

let transport =
    startJsonRpcTransport input output rpcLogCallback (fun transport ->
        let callHandlers =
            Map.ofList [
                "myMethod", (fun ctx -> async {
                    // ctx.Params contains the request params as JsonElement option
                    let node = System.Text.Json.Nodes.JsonObject()
                    node["result"] <- System.Text.Json.Nodes.JsonValue.Create("hello")
                    return Ok (System.Text.Json.JsonSerializer.SerializeToElement(node))
                })
            ]

        let notificationHandlers =
            Map.ofList [
                "myNotification", (fun ctx -> async {
                    // fire-and-forget, no response needed
                    ()
                })
            ]

        callHandlers, notificationHandlers
    )
```

Before the process exits, flush the output: once the transport has stopped, complete the output channel and wait for the writer.

```fsharp
do! awaitJsonRpcTransportShutdown transport
output.Complete()
do! outputWritten |> Async.AwaitTask
```

The `configure` callback receives the transport actor before any messages are processed, so it is safe to capture it (e.g. to call `sendJsonRpcNotification` or `sendJsonRpcCall` from within handlers).

The `rpcLogCallback` is invoked on every `JsonRpcLogEntry` — reads, writes, errors, warnings, and debug messages. Pass `None` to disable logging.

The DU cases are:

| Case | Payload | When emitted |
|---|---|---|
| `RpcRead` | `string` — raw JSON text of the inbound message | Every successfully parsed inbound message |
| `RpcWrite` | `string` — raw JSON text of the outbound message | Every message queued on the output channel |
| `RpcError` | `string` — human-readable description | Protocol violations, handler exceptions, unknown response IDs |
| `RpcWarn` | `string` — human-readable description | Late responses after timeout, dropped post-shutdown sends |
| `RpcDebug` | `string` — human-readable description | Verbose diagnostic events |

You can combine multiple callbacks by composing them into one:

```fsharp
let combined =
    Some (fun entry ->
        fileCallback entry
        loggerCallback entry)
```

## Version validation

Every inbound message must carry `"jsonrpc": "2.0"`. Messages that fail this check are rejected before any dispatch:

| Message shape | Behaviour |
|---|---|
| Has `id` (request-shaped) | Replied to immediately with `-32600 Invalid Request`, echoing the `id` from the message so the caller can correlate the error. No handler is invoked. |
| No `id` (notification-shaped) | Silently dropped. A `RpcError` log entry is emitted. No response is sent. |

This applies to both a missing `jsonrpc` field and a wrong value (e.g. `"1.0"`).

## Receiving requests

Register an async function of type `JsonRpcCallHandler` per method name. The function receives a `JsonRpcRequestContext` and must return `Async<Result<JsonElement, JsonElement>>` — `Ok` for a successful response, `Error` for a JSON-RPC error object.

The context includes a `RequestOrdinal` — a monotonically increasing `int64` assigned to each inbound message (both requests and notifications) in the order it was received. This can be used for logging or to reason about ordering.

`ctx.Params` and `ctx.WireId` are `System.Text.Json.JsonElement option`. Use standard `JsonElement` navigation methods — `.GetProperty(...)`, `.TryGetProperty(...)`, `.GetString()`, `.GetInt32()`, etc. — to inspect them.

```fsharp
open System.Text.Json
open System.Text.Json.Nodes

let handler : JsonRpcCallHandler = fun ctx -> async {
    match ctx.Params with
    | Some p ->
        let name = p.GetProperty("name").GetString()
        let result = JsonObject()
        result["greeting"] <- JsonValue.Create($"hello {name}")
        return Ok (JsonSerializer.SerializeToElement(result))
    | None ->
        let err = JsonObject()
        err["code"] <- JsonValue.Create(-32602)
        err["message"] <- JsonValue.Create("Invalid params")
        return Error (JsonSerializer.SerializeToElement(err))
}
```

Handlers support **cancellation** — if the client sends a `$/cancelRequest` notification, the handler's `CancellationTokenSource` is cancelled. The transport automatically sends a `-32800` error response if cancellation is observed.

If a handler throws an **unhandled exception**, the transport catches it and automatically sends a `-32603` (Internal error) response to the client. The exception type name is included in the error message. A `RpcError` log entry is emitted.

## Receiving notifications

Register an async function of type `JsonRpcNotificationHandler` per method name. No response is sent.

```fsharp
let handler : JsonRpcNotificationHandler = fun ctx -> async {
    ctx.Params |> Option.iter (fun p -> doSomethingWith p)
}
```

If an inbound notification arrives for a method with no registered handler, it is silently dropped and a `RpcError` log entry is emitted. No response is sent (per the JSON-RPC spec, notifications never receive responses).

If a notification handler throws an unhandled exception, a `RpcError` log entry is emitted. No response is sent.

## Sending notifications

```fsharp
let body = JsonObject()
body["message"] <- JsonValue.Create("hello")
do! sendJsonRpcNotification transport "window/showMessage" (JsonSerializer.SerializeToElement(body))
```

The params argument is `JsonElement`. Build it with `System.Text.Json.Nodes.JsonObject` / `JsonValue`, or use `JsonSerializer.SerializeToElement` to convert any serialisable value.

Returns `Async<unit>` that completes once the message is queued on the output channel. The frame writer writes it out shortly after, in order with everything else.

## Sending requests (outbound calls)

```fsharp
let! result =
    sendJsonRpcCall transport "client/registerCapability"
        (JsonSerializer.SerializeToElement(payload))

match result with
| Ok value  -> // value : JsonElement — use .GetProperty(...), .GetString(), etc.
| Error err -> // err   : JsonElement — e.g. err.GetProperty("code").GetInt32()
```

The params argument is `JsonElement`. Returns `Async<Result<JsonElement, JsonElement>>` that completes when the peer's response arrives.

## Shutdown sequence

Both an explicit `shutdownJsonRpcTransport` call and end of input trigger the same shutdown sequence:

1. All pending outbound calls are failed immediately with error `-32099`.
2. A `CancelRequest` event is posted for every entry in `RunningInboundRequests`, which cancels each handler's `CancellationTokenSource`.
3. The phase moves to `ShuttingDown`; from now on no input is taken.
4. As each handler posts `HandlerCancelled`, `HandlerCompleted`, or `HandlerFailed` back to the actor, it is removed from `RunningInboundRequests`.
5. Once the map is empty, all parked waiter channels are notified and the phase moves to `Stopped`. The replies of handlers that finished during the drain are already in the output channel.

If there are no running handlers at the moment shutdown begins, steps 4–5 happen immediately.

**Pending outbound calls are failed immediately.** Any `sendJsonRpcCall` that is still awaiting a response will be unblocked with an `Error` result carrying code `-32099` and the message `"Transport shut down"`. This prevents callers from hanging indefinitely when the peer disappears.

**Late `sendJsonRpc*` calls are rejected.** Once the phase is `ShuttingDown` or `Stopped`, any new `sendJsonRpcNotification` or `sendJsonRpcCall` is dropped: the notification caller is unblocked immediately, and the call caller receives the same `-32099` error. A `RpcWarn` log entry is emitted in both cases.

### Explicit shutdown

```fsharp
do! shutdownJsonRpcTransport transport
```

The call **does not return until all in-flight inbound handlers have finished** — it parks a reply channel that is fired at step 5 above.

### End of input

When the input channel completes (e.g. the peer process exits or the pipe is closed, and the frame reader completes the channel), the same sequence runs automatically. The only difference is that there is no caller reply channel — use `awaitJsonRpcTransportShutdown` if you need to wait for the drain to complete after end of input.

### Output failures

If writing fails, the frame writer completes the output channel with the error and stops. The transport notices on its next write (posts `OutputClosed`, logs `RpcError`) and shuts down. To react sooner, the owner can await the writer's `Task`. In practice a broken output means the peer has gone, and end of input follows.

## Framing

`JsonRpc.Framing` implements `Content-Length` header framing, the LSP "base protocol" (JSON-RPC 2.0 itself defines none):

```fsharp
type Frame = Frame of body: byte[]                               // one message body, either direction
type FrameRead = Received of Frame | Malformed of reason: string  // what the reader found

startFrameReader : PipeReader -> ChannelReader<FrameRead>
startFrameWriter : PipeWriter -> ChannelWriter<Frame> * Task
```

- **`startFrameReader`** reads frames into a channel that holds at most one frame: the pipe is read only as fast as frames are taken, so a stalled transport stops reads and the peer blocks on the OS pipe. Header names are case-insensitive and split on the first `:`. Headers without a usable `Content-Length` (missing, zero, negative, not a number) give a `Malformed` item; only the headers are consumed. End of input completes the channel; a read error completes it with that error and stops reading. The reader owns the `PipeReader` and completes it when done.
- **`startFrameWriter`** writes each frame with its header and flushes whenever the channel is momentarily empty, so a burst shares one flush and no frame waits for a later one. The channel is unbounded (the transport's actor can't wait on a full channel). The writer owns the `PipeWriter`: complete the channel to finish, then await the `Task` for the flush.

The transport doesn't limit how many inbound handlers run at once: `$/cancelRequest` and responses to its own calls share the input with requests and must never wait behind them. Limit concurrency above the transport (csharp-ls does it in `Runtime/RequestScheduling.fs`).

## Waiting for shutdown

```fsharp
do! awaitJsonRpcTransportShutdown transport
```

Parks a waiter that is notified when the transport reaches the `Stopped` phase — i.e. after the shutdown sequence (triggered by either an explicit `shutdownJsonRpcTransport` call or end of input) has drained all in-flight handlers. Use this as the main wait at the end of your server's entry point.

## Inspecting runtime state (`getJsonRpcStats`)

```fsharp
let! stats = getJsonRpcStats transport
```

Sends a `GetRpcStats` event to the actor and returns a `JsonRpcStats` snapshot assembled from the current state, without blocking any other processing. The record contains:

| Field | Type | Meaning |
|---|---|---|
| `Phase` | `string` | Current `TransportPhase` as a string — `"Active"`, `"ShuttingDown"`, or `"Stopped"`. |
| `PendingOutboundCallCount` | `int` | Number of `sendJsonRpcCall` calls awaiting a response from the peer. |
| `RunningInboundRequestCount` | `int` | Number of inbound request handlers currently executing on the thread pool. |
| `TimerArmed` | `bool` | Whether the shared deadline timer is currently armed (i.e. at least one timed outbound call is pending). |
| `RecentlyTimedOutCallCount` | `int` | Number of call IDs in the 60-second grace window used to distinguish late responses from genuine unknown-ID protocol violations. |

This is intended for diagnostics and debug dumps rather than operational control. The snapshot is consistent with the actor's state at the moment the event is processed, but may be stale by the time the caller acts on it.

## Testing

The transport can be exercised in unit tests without spawning a process, at two levels:

- **Channels directly:** write `Received(Frame(...))` items into a `Channel<FrameRead>` and read `Frame`s from a `Channel<Frame>`. No framing involved.
- **Through the framing:** mount in-memory streams or a `System.IO.Pipelines.Pipe()` with `startFrameReader` / `startFrameWriter`, write `Content-Length`-framed JSON into the input and read responses from the output.

```fsharp
let input = Channel.CreateUnbounded<FrameRead>()
let output = Channel.CreateUnbounded<Frame>()

let transport =
    startJsonRpcTransport input.Reader output.Writer None (fun _ ->
        Map.ofList [ "ping", pingHandler ],
        Map.empty
    )
```

## Error codes

| Code    | Meaning             | When sent                                                                                         |
|---------|---------------------|---------------------------------------------------------------------------------------------------|
| -32700  | Parse error         | Inbound frame body that is not valid JSON; the reply's `id` is `null`                            |
| -32600  | Invalid Request     | Inbound message with a missing or non-`"2.0"` `jsonrpc` field (request-shaped, i.e. has `id`)    |
| -32099  | Transport shut down | Pending `sendJsonRpcCall` on shutdown or end of input; late `sendJsonRpcCall` in `ShuttingDown`/`Stopped` |
| -32601  | Method not found    | Inbound request for an unregistered method                                                        |
| -32603  | Internal error      | Inbound handler threw an unhandled exception                                                      |
| -32800  | Request cancelled   | Inbound handler was cancelled via `$/cancelRequest`, transport shutdown, or end of input           |
