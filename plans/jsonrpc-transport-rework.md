# JSON-RPC transport rework

Status: **planned**. One PR: `src/JsonRpc`, plus its callers moving to the new API.

## Goal

The transport reads and writes frames through channels instead of streams. This fixes the
problems found in `JsonRpc.fs`, makes I/O faster, and lets a transport be shut down without
losing input or output so a new one can be started on the same channels. The latter is
needed to reuse a server process across LSP sessions (#454, branch
`reuse-server-process-in-tests`: reset handshake, test process pool, ~3× faster suite).
Reset protocol and server/test reuse are out of scope here. The library stays generic:
nothing about reset or stdio.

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

## Design

```fsharp
startJsonRpcTransport (input: ChannelReader<JsonRpcFrame>) (output: ChannelWriter<byte[]>) …

// Framing.fs: bytes <-> frames
startJsonRpcFrameReader : PipeReader -> ChannelReader<JsonRpcFrame>
startJsonRpcFrameWriter : PipeWriter -> ChannelWriter<byte[]> * Task   // Task: writer loop done
```

No `Stream` in the API. Callers mount one with `PipeReader.Create(stream)` /
`PipeWriter.Create(stream)`; callers already on `System.IO.Pipelines` (sockets, an in-memory
`Pipe()` in tests) plug in directly. Pipes parse bytes into frames; channels hand frames
around.

- **Transport input (1):** waits with `WaitToReadAsync()` (takes nothing) and calls
  `TryRead()` only while `Active`. During shutdown the frame stays in the channel for the
  next transport — nothing to cancel or hand back.
- **Transport output (2, 8):** serialises each message and `TryWrite`s it to an unbounded
  channel, in order. The channel replaces `WriteQueue`, `PendingWrite` and
  `MessageWriteComplete`. A completed channel (the writer failed) shuts the transport down,
  as a write error does today. `sendJsonRpcNotification` returns once the message is queued.
- **One transport at a time** per pair of channels, started after the previous one has
  stopped. Each has its own request ids (from 1), handlers and state. Between transports
  the owner may read and write frames on the channels directly (e.g. a reset handshake):
  a stopped transport never takes input, so nothing races it.
- **Disposal:** a stopped transport's actor is disposed, so a process carrying many sessions
  doesn't keep one actor per past session (optional, small).
- **Guarantee:** once `shutdownJsonRpcTransport` returns, every message the transport
  produced is in the output channel, after everything earlier and before anything a later
  transport writes, and every unhandled frame is still in the input channel. To flush on
  exit, the owner completes the output channel and awaits the writer's `Task`.
- **Frames:** `JsonRpcFrame = Body of byte[] | Malformed of reason` (3: logged and skipped).
  The input channel completing = EOF; completing with an exception = read error, logged and
  treated as EOF (4).
- **Framing (3, 4, 5, 7, 8):** the two loops are the LSP framing every client needs, not
  convenience wrappers. Clients with other sources or sinks (WebSocket messages, tests) use
  channels directly.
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
- **Notification failures (6):** log `RpcError` with the method name and exception, as for
  calls. Once fixed, drop the workaround paragraph from `AGENTS.md`.
- **Callers:** `Lsp/Server.fs`, the test client (`Tooling.fs`) and `JsonRpc.Tests` mount
  their streams with `PipeReader.Create` / `PipeWriter.Create`, start a frame reader and
  writer and pass the channels; the server completes the output channel and awaits the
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
- a throwing notification handler produces an `RpcError` log entry
- before/after: time to push ~10k small messages through a transport pair (recorded in the
  PR, not a test)

## Steps

Commits on this branch, each green and reviewed before the next.

0. ✅ **Baseline:** `benchmarkTransportThroughput` (`[<Explicit>]`, `tests/JsonRpc.Tests/Benchmarks.fs`) — client
   and server transports over two OS pipes, 10k messages per case.
1. ✅ **Notification failures logged** (6), drop the `AGENTS.md` workaround.
2. **Frame reader** in `Framing.fs`, tested on its own; transport untouched (3, 4, 5, 7).
3. **Transport input from the channel** (1); callers updated in a separate commit.
4. **Frame writer and output channel** (2, 8); server flushes the writer on exit.
5. **Polish:** actor disposal, README, CHANGELOG, mark ready.
6. *(optional, local only)* rebase #454's handshake and test pool onto the new API and run
   the suite, to validate the design.

### Benchmark

`dotnet test tests/JsonRpc.Tests --filter FullyQualifiedName~Benchmarks --logger "console;verbosity=detailed"`
— milliseconds for 10k messages, median of 3 runs, M1 Pro, SDK 11.0.100:

| Case | Baseline | After 3 | After 4 |
|---|---|---|---|
| notifications client → server | 614 | | |
| calls, one at a time | 1418 | | |
| calls, all at once | 8904 | | |

"All at once" being 6× slower than one at a time is the quadratic write queue (8): 10k calls
queue up on the client.

## Docs

README: channel I/O, "mounting a `Stream`" example (`PipeReader.Create` / `PipeWriter.Create`,
frame reader and writer, flushing on exit), using channels with other sources, the shutdown guarantee, backpressure, and read
errors now ending the input (it currently says they're retried). CHANGELOG: one `Fixed` line
for the transport fixes.
