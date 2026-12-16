# JSON-RPC transport rework

Status: **in progress**. One PR: `src/JsonRpc`, plus its callers moving to the new API.

## Goal

Give `src/JsonRpc` an idiomatic F# library shape (namespace, opaque transport, small public
surface), then have the transport read and write frames through channels instead of
streams. This fixes the problems found in `JsonRpc.fs`, makes I/O faster, and lets a
transport be shut down without losing input or output so a new one can be started on the
same channels. The latter is needed to reuse a server process across LSP sessions (#454,
branch `reuse-server-process-in-tests`: reset handshake, test process pool, ~3× faster
suite). Reset protocol and server/test reuse are out of scope here. The library stays
generic: nothing about reset or stdio.

## Problems

1. **Read in flight across shutdown.** The transport always has a read on the input stream.
   After shutdown that read eats the next session's first message, and it can't be cancelled
   safely mid-frame. `Stream` has no portable "wait until readable" either (zero-byte reads
   return EOF on redirected stdin), so something longer-lived than a transport has to own the
   reads.
2. **`Stopped` before output is flushed.** Shutdown doesn't wait for the write queue, so
   final replies can be lost (e.g. a process exiting right after shutdown).
3. **Bad `Content-Length` = EOF.** A missing, zero, negative or unparsable `Content-Length`
   makes `readMessage` return `None` (or throw, for negative), and the transport shuts down.
4. **Read errors spin.** A read exception is logged and the read retried right away. On a
   stream that keeps throwing (e.g. disposed) this loops forever; after an exception
   mid-frame the stream position is unknown anyway.
5. **Strict header split.** `readHeaders` splits on `": "` exactly, so `Content-Length:123`
   (no space, valid HTTP) is dropped and the frame hits problem 3.
6. **Failed notification handlers are silent.** `HandlerTerminated` logs `HandlerFailed`
   only for calls (which also get an error reply); a notification handler's exception is
   dropped without a trace (the "silent notification failures" trap in `AGENTS.md`).
7. **Slow reads.** Headers are read one byte per `ReadAsync` call, accumulated in an F# list.
   Unbuffered reads were needed only because nothing outlived a single read to hold
   buffered bytes. A `PipeReader` holds them and lets the parser look without consuming.
8. **Quadratic write queue.** `enqueueOutboundMessage` appends with `WriteQueue @ [msg]`,
   O(n) per message, so a slow peer (e.g. a diagnostics or log flood) makes queuing
   quadratic. Every write is also flushed on its own.
9. **Not a library shape.** One top-level `module JsonRpc` with everything public: the
   transport's state, events, `processEvent` and read helpers are all API. The handle is a
   `MailboxProcessor<JsonRpcTransportEvent>`, so the event type has to be public too. Names
   carry a `JsonRpc` prefix instead of living in a namespace.

## API

Following the [F# component design guidelines](https://learn.microsoft.com/dotnet/fsharp/style-guide/component-design-guidelines)
and FSharp.Core's own pattern (`List` + `List.map`): a namespace, a type plus a module of the
same name, qualified short names, signature files for the public surface.

```fsharp
namespace JsonRpc

// Transport.fsi — shared types
type Frame = Body of byte[] | Malformed of reason: string
[<RequireQualifiedAccess>]
type LogEntry = Read of JsonElement | Write of JsonElement | Error of string | Warn of string | Debug of string
type RequestContext = { … }                     // as today
type CallHandler = RequestContext -> Async<Result<JsonElement, JsonElement>>
type NotificationHandler = RequestContext -> Async<unit>
type TransportStats = { … }                     // as today

// HeaderDelimited.fsi — Content-Length framing over pipes
[<RequireQualifiedAccess>]
module HeaderDelimited =
    val startReader : PipeReader -> ChannelReader<Frame>
    val startWriter : PipeWriter -> ChannelWriter<byte[]> * Task   // Task: writer loop done

// Transport.fsi — opaque handle + its functions
type Transport
[<RequireQualifiedAccess>]
module Transport =
    val start : input: ChannelReader<Frame> -> output: ChannelWriter<byte[]>
                -> log: (LogEntry -> unit) option
                -> configure: (Transport -> Map<string, CallHandler> * Map<string, NotificationHandler>)
                -> Transport
    val sendNotification    : Transport -> method: string -> JsonElement -> Async<unit>
    val sendCall            : Transport -> method: string -> JsonElement -> Async<Result<JsonElement, JsonElement>>
    val sendCallWithTimeout : Transport -> method: string -> JsonElement -> TimeSpan option -> Async<…>
    val shutdown            : Transport -> Async<unit>
    val awaitShutdown       : Transport -> Async<unit>
    val getStats            : Transport -> Async<TransportStats>
```

| Today | New |
|---|---|
| `module JsonRpc` (top-level) | `namespace JsonRpc` |
| `MailboxProcessor<JsonRpcTransportEvent>` | `Transport` (opaque) |
| `startJsonRpcTransport`, `sendJsonRpcNotification`, `sendJsonRpcCall`, `sendJsonRpcCallWithTimeout`, `shutdownJsonRpcTransport`, `awaitJsonRpcTransportShutdown`, `getJsonRpcStats` | `Transport.start`, `.sendNotification`, `.sendCall`, `.sendCallWithTimeout`, `.shutdown`, `.awaitShutdown`, `.getStats` |
| `JsonRpcLogEntry` (`RpcRead`, `RpcError`, …) | `LogEntry` (`LogEntry.Read`, `LogEntry.Error`, …; qualified, so `Error` doesn't clash with `Result.Error`) |
| `JsonRpcRequestContext`, `JsonRpcCallHandler`, `JsonRpcNotificationHandler`, `JsonRpcStats` | `RequestContext`, `CallHandler`, `NotificationHandler`, `TransportStats` |
| `JsonRpcCallHandlerMap`, `JsonRpcNotificationHandlerMap` | dropped: `Map<string, CallHandler>` etc. |
| state, events, `processEvent`, `readMessage`, `nullJE`, … | not in the `.fsi`: invisible outside the library |

Files, in compile order: `Transport.fsi`/`.fs` (shared types, the transport and its
actor), then `HeaderDelimited.fsi`/`.fs`. `Frame` lives in `Transport.fs`, not
`HeaderDelimited`, so another framing (e.g. `NewlineDelimited`, WebSocket messages) can
produce it without depending on this one.
Consumers write only `open JsonRpc` and call through the module name
(`Transport.sendCall t …`, `HeaderDelimited.startReader …`). As with FSharp.Core's
`List`/`Option`/`Result`, both modules are `[<RequireQualifiedAccess>]`: generic names like
`start`/`shutdown`/`startReader` never land in a caller's scope, and call sites read the same
everywhere.

## Design

- **Transport input (1):** waits with `WaitToReadAsync()` (takes nothing) and calls
  `TryRead()` only while `Active`. During shutdown the frame stays in the channel for the
  next transport — nothing to cancel or hand back.
- **Transport output (2, 8):** serialises each message and `TryWrite`s it to an unbounded
  channel, in order. The channel replaces `WriteQueue`, `PendingWrite` and
  `MessageWriteComplete`. A completed channel (the writer failed) shuts the transport down,
  as a write error does today. `Transport.sendNotification` returns once the message is
  queued.
- **One transport at a time** per pair of channels, started after the previous one has
  stopped. Each has its own request ids (from 1), handlers and state. Between transports
  the owner may read and write frames on the channels directly (e.g. a reset handshake):
  a stopped transport never takes input, so nothing races it.
- **Disposal:** a stopped transport's actor is disposed, so a process carrying many sessions
  doesn't keep one actor per past session (optional, small).
- **Guarantee:** once `Transport.shutdown` returns, every message the transport produced is
  in the output channel, after everything earlier and before anything a later transport
  writes, and every unhandled frame is still in the input channel. To flush on exit, the
  owner completes the output channel and awaits the writer's `Task`.
- **Frames:** `Malformed` frames (3) are logged and skipped. The input channel completing =
  EOF; completing with an exception = read error, logged and treated as EOF (4).
- **`HeaderDelimited` (3, 4, 5, 7, 8):** the two loops are the LSP framing every client
  needs, not convenience wrappers. No `Stream` in the API: callers mount one with
  `PipeReader.Create(stream)` / `PipeWriter.Create(stream)`; callers already on
  `System.IO.Pipelines` (sockets, an in-memory `Pipe()` in tests) plug in directly. Pipes
  parse bytes into frames; channels hand frames around. Both ship in the base runtime, no
  package needed.
  - Reader: one loop over the `PipeReader`, parsing headers from its buffer (split on the
    first `:`, value trimmed, names case-insensitive), copying the body out, and
    `AdvanceTo` past the frame; a partial frame is left unconsumed until more bytes arrive.
    Frames go into a channel of capacity 1. Bytes read ahead stay in the pipe, which only
    this loop reads. Replaces `readBytes`/`readLine`/`readHeaders`/`readMessage`.
  - Writer: one loop that writes header + body per frame into the `PipeWriter` and calls
    `FlushAsync` once the channel is momentarily empty, so bursts share a flush. A write
    exception completes the channel with it. **Guaranteed:** a frame never waits in the
    writer for a later one; the last frame before a pause (e.g. a reset handshake's final
    message) reaches the output right away.
- **Backpressure:** input is bounded at one frame, so a stalled transport stops reads and
  the peer blocks on the OS pipe. The transport doesn't cap running handlers: cancellations
  and responses to our own calls share the FIFO input and must never wait behind a blocked
  request. Concurrency limits belong above the transport (csharp-ls has
  `RequestScheduling.fs`). Output is unbounded, as today: the actor can't wait on a full
  channel.
- **Notification failures (6):** log `LogEntry.Error` with the method name and exception, as
  for calls. Once fixed, drop the workaround paragraph from `AGENTS.md`.
- **Callers:** `Lsp/Server.fs`, `Program.fs`, `Runtime/ServerStateLoop.fs`,
  `Runtime/DebugInfo.fs`, the test client (`Tooling.fs`) and `JsonRpc.Tests` move to the new
  names (step 2), then mount their streams with `PipeReader.Create` / `PipeWriter.Create`
  and pass channels (steps 4–5); the server completes the output channel and awaits the
  writer before exiting. New framing tests use an in-memory `Pipe()`; the benchmark keeps
  OS pipes (mounted the same way) so numbers stay comparable.

## Tests

- a frame arriving during shutdown goes to the next transport
- a second transport on the same channels continues, request ids from 1, its output after
  the first transport's
- shutdown puts replies of handlers that finish during it in the output channel; completing
  the writer flushes them to the output
- between transports, a frame written directly to the output channel goes out after the
  stopped transport's output, and a frame read directly isn't seen by the next transport
- a single frame reaches the output without any later write
- EOF stops the transport; a failing output stops it too
- a malformed frame (bad `Content-Length`) is skipped and the next frame handled
- an input that throws stops the transport once, without spinning
- `Content-Length:123` without a space is accepted; frames split across reads and several
  frames in one read are parsed correctly
- a throwing notification handler produces a `LogEntry.Error`
- before/after: time to push ~10k small messages through a transport pair (recorded in the
  PR, not a test)

## Steps

Commits on this branch, each green and reviewed before the next; plan updates in their own
`docs(plans)` commits.

0. ✅ **Baseline:** `benchmarkTransportThroughput` (`[<Explicit>]`,
   `tests/JsonRpc.Tests/Benchmarks.fs`) — client and server transports over two OS pipes,
   10k messages per case.
1. ✅ **Notification failures logged** (6), drop the `AGENTS.md` workaround.
2. **Library shape** (9), no behaviour change; four commits:
   1. `JsonRpc.fs` → `Transport.fs` as `[<AutoOpen>] module JsonRpc.Transport` (a pure
      rename; callers compile unchanged).
   2. `namespace JsonRpc`, with the transport internals indented under a module —
      whitespace only (`git diff -w` is empty apart from the header).
   3. Opaque `Transport` type + `[<RequireQualifiedAccess>] module Transport`, the renames
      above, `AutoOpen` removed; callers updated.
   4. `Transport.fsi`: only the API above is public. Tests stop using `readMessage`
      (test-local frame decoding instead).
3. **`HeaderDelimited.startReader`**, tested on its own with an in-memory `Pipe()`;
   transport untouched (3, 4, 5, 7).
4. **Transport input from the channel** (1); callers updated in a separate commit.
5. **`HeaderDelimited.startWriter` and the output channel** (2, 8); server flushes the
   writer on exit.
6. **Polish:** actor disposal, README, CHANGELOG, mark ready.
7. *(optional, local only)* rebase #454's handshake and test pool onto the new API and run
   the suite, to validate the design.

### Benchmark

`dotnet test tests/JsonRpc.Tests --filter FullyQualifiedName~Benchmarks --logger "console;verbosity=detailed"`
— milliseconds for 10k messages, median of 3 runs, M1 Pro, SDK 11.0.100:

| Case | Baseline | After 4 | After 5 |
|---|---|---|---|
| notifications client → server | 614 | | |
| calls, one at a time | 1418 | | |
| calls, all at once | 8904 | | |

"All at once" being 6× slower than one at a time is the quadratic write queue (8): 10k calls
queue up on the client.

## Docs

README: the namespace and `Transport` API, channel I/O, "mounting a `Stream`" example
(`PipeReader.Create` / `PipeWriter.Create`, `HeaderDelimited` reader and writer, flushing on
exit), using channels with other sources, the shutdown guarantee, backpressure, and read
errors now ending the input (it currently says they're retried). CHANGELOG: one `Fixed` line
for the transport fixes (the API change isn't user-visible).
