# JSON-RPC transport rework

Status: **in progress**. One PR: `src/JsonRpc`, plus its callers moving to the new API.

## Goal

Have the transport read and write frames through channels instead of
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
10. **Quadratic call timer.** `rescheduleTimer` scans every pending outbound call for the
    earliest deadline, and ran on every send and reply, so many calls in flight made it
    O(n²). Fixed: reschedule only when the call added or removed has a deadline (calls
    without one can't move it). Timed calls still scan; a `Set` of deadlines would make that
    O(log n) too, not needed while few timed calls are in flight.
11. **Large messages are copied several times, into unpooled arrays.** Found by profiling
    large documents (see "Profiling large documents" below). Per message: the reader copies
    the body with `ToArray()`; `makePayload` grows an `ArrayBufferWriter` by doubling (256 B
    to 2 MB for a 1 MB message) and the `JsonDocument` keeps the last array; the frame writer
    serialises into its scratch buffer, then `PipeWriter.Write(span)` splits it into 4 KB
    segments (256 `BufferSegment`s for 1 MB). Every array of 85 KB and more lands on the LOH,
    so large messages drive gen2 GCs, and zeroing new arrays shows up as CPU.
12. **Strings are escaped twice.** `JsonElement.WriteTo` unescapes each string and escapes it
    again (`TryUnescape` + `WriteStringEscapeValue`). It runs in `makePayload` (params,
    results) and again in the frame writer, though the bytes are already valid JSON.
13. **Header parsing allocates.** `parseContentLength` decodes the headers to a `string`,
    then `Split`, `Array.choose`, tuples and `Substring` per frame. Small, but per message.

## API

One module per file, in `namespace JsonRpc` (via dotted module names), compile order:

```fsharp
// Framing.fs — Content-Length framing (LSP base protocol; JSON-RPC 2.0 defines none)
module JsonRpc.Framing
type JsonRpcFrameError =                // why a frame couldn't be read as a message
    | MalformedHeader of reason: string  // no usable Content-Length; headers consumed
    | InvalidJson of JsonException       // body isn't JSON; whole frame consumed
// parses on the reader's task; whoever takes a document disposes it
val startFrameReader : PipeReader -> ChannelReader<Result<JsonDocument, JsonRpcFrameError>>
// serialises and disposes on the writer's task; Task: writer loop done
val startFrameWriter : PipeWriter -> ChannelWriter<JsonDocument> * Task
// both on a pair of streams; CloseOutput completes the output and waits for the flush
type JsonRpcStreamChannels = { Input: …; Output: …; CloseOutput: unit -> Task }
val openStreamChannels : Stream -> Stream -> JsonRpcStreamChannels

// Transport.fs — the transport; callers `open JsonRpc.Transport` explicitly (no AutoOpen)
module JsonRpc.Transport
val startJsonRpcTransport :
    ChannelReader<Result<JsonDocument, JsonRpcFrameError>> -> ChannelWriter<JsonDocument> -> log -> configure -> …
// send/shutdown/stats functions as today
```

Callers `open JsonRpc.Framing` and `open JsonRpc.Transport` and call `startFrameReader` /
`startJsonRpcTransport` directly (the names are specific enough to open). Names, the `MailboxProcessor` handle and public internals stay
as they are until the API cleanup (step 6):

| Today | Target |
|---|---|
| `startJsonRpcTransport`, `sendJsonRpcCall`, `shutdownJsonRpcTransport`, … | `Transport.start`, `Transport.sendCall`, `Transport.shutdown`, … (`[<RequireQualifiedAccess>]`) |
| `MailboxProcessor<JsonRpcTransportEvent>` | opaque `Transport` handle (layout to decide then: it needs a type and a module of the same name) |
| `JsonRpcLogEntry` (`RpcRead`, `RpcError`, …), `JsonRpcRequestContext`, `JsonRpcStats`, … | `LogEntry` (`LogEntry.Error`, …), `RequestContext`, `TransportStats`, … |
| `JsonRpcCallHandlerMap`, `JsonRpcNotificationHandlerMap` | dropped: `Map<string, CallHandler>` etc. |
| state, events, `processEvent`, … public | hidden by `Transport.fsi` / `Framing.fsi` |

## Design

- **Transport input (1):** waits with `WaitToReadAsync()` (takes nothing) and calls
  `TryRead()` only while `Active`. During shutdown the frame stays in the channel for the
  next transport — nothing to cancel or hand back.
- **Transport output (2, 8):** serialises each message and `TryWrite`s it to an unbounded
  channel, in order. The channel replaces `WriteQueue`, `PendingWrite` and
  `MessageWriteComplete`. If the frame writer fails, it completes the channel with the error;
  the transport notices on its next `TryWrite` (posts `OutputClosed`) and shuts down. Owners
  that want to react sooner await the writer's `Task`. In practice a broken output means the
  peer is gone and end of input follows. `sendJsonRpcNotification` returns once the message
  is queued.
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
- **Frames:** `MalformedHeader` frames (3) are logged and skipped; `InvalidJson` is logged and
  answered with `-32700 Parse error` (null id). JSON is parsed and serialised on the frame
  reader's and writer's tasks, not on the actor. The input channel completing =
  EOF; completing with an exception = read error, logged and treated as EOF (4).
- **`Framing` (3, 4, 5, 7, 8):** the two loops are the LSP framing every client
  needs, not convenience wrappers. `openStreamChannels` mounts both on a pair of streams
  and hands back `CloseOutput`, since forgetting to flush on exit loses the last messages;
  it opens channels, not a transport, so channels still outlive transports. Callers already
  on `System.IO.Pipelines` (sockets, an in-memory `Pipe()` in tests) use the loops directly. Pipes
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
  `Runtime/DebugInfo.fs`, the test client (`Tooling.fs`) and `JsonRpc.Tests` `open JsonRpc.Transport`
  explicitly (step 2), then open their streams with `openStreamChannels` and pass channels
  (steps 4–5); the server calls `CloseOutput` and waits before exiting. New framing tests use an in-memory `Pipe()`; the benchmark keeps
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
2. ✅ **Library shape, conservative** (9, partly), no behaviour change:
   1. `JsonRpc.fs` → `Transport.fs` as `module JsonRpc.Transport`.
   2. `Framing.fs` (`module JsonRpc.Framing`): today's
      `readMessage` helpers and the framing half of `writeMessage` move there unchanged;
      `AutoOpen` dropped, callers `open JsonRpc.Transport`; `JsonRpcTests.fs` →
      `TransportTests.fs`.
3. ✅ **`startFrameReader`** on a `PipeReader`, tested on its own in `FramingTests.fs` with
   an in-memory `Pipe()`; transport untouched (3, 4, 5, 7).
4. ✅ **Transport input from the channel** (1); old read helpers removed; callers updated in a
   separate commit.
5. ✅ **`startFrameWriter` and the output channel** (2, 8); server flushes the writer on
   exit.
6. **Polish:** actor disposal, README, CHANGELOG; API cleanup per the table above (9) here
   or as a follow-up PR; mark ready.
7. *(optional, local only)* rebase #454's handshake and test pool onto the new API and run
   the suite, to validate the design.

### Benchmark

`dotnet test tests/JsonRpc.Tests --filter FullyQualifiedName~Benchmarks --logger "console;verbosity=detailed"`
— milliseconds for 10k messages, median of 3 runs, M1 Pro, SDK 11.0.100:

| Case | Baseline | After 4 | After 5 | Timer fix (10) |
|---|---|---|---|---|
| notifications client → server | 614 | 311 | 245 | 240 |
| calls, one at a time | 1418 | 868 | 845 | 860 |
| calls, all at once | 8904 | 8957 | 5470 | 195 |

"All at once" was 6× slower than one at a time: 10k calls queue up on the client. Step 5
removed the quadratic write queue (8), 1.6× faster; the rest was the quadratic call timer
(10). With both fixed it is faster than one at a time, as calls overlap: 45× the baseline.

### Profiling large documents

Release build, the benchmark traced with EventPipe (`DOTNET_EnableEventPipe=1`, CPU sampling
plus `GCAllocationTick`), analysed with TraceEvent in an F# script (CPU samples with blocked
threads filtered out, sampled allocations by type and by first `JsonRpc` frame). Benchmark
columns now include process CPU, allocation per message and GCs per generation (both
transports share the process). Before fixes, M1 Pro:

| Params | Case | ms | CPU ms | KB alloc/msg | GCs 0/1/2 |
|---|---|---|---|---|---|
| 78 B ×10k | notifications | 209 | 1372 | 7.7 | 12/0/0 |
| 78 B ×10k | calls, one at a time | 870 | 3228 | 13.0 | 21/0/0 |
| 12 KB ×5k | notifications | 533 | 2299 | 32.8 | 33/0/0 |
| 12 KB ×5k | calls, one at a time | 1149 | 3307 | 72.9 | 71/0/0 |
| 118 KB ×1k | notifications | 475 | 1379 | 366 | 28/16/9 |
| 118 KB ×1k | calls, one at a time | 1629 | 2568 | 622 | 48/41/41 |
| 1.2 MB ×100 | notifications | 406 | 1304 | 4387 | 16/8/3 |
| 1.2 MB ×100 | calls, one at a time | 1393 | 2382 | 6118 | 7/2/2 |

A large notification allocates ~3.7× its size, a large echo call ~5×.

Where the on-CPU time goes: ~55% in native runtime frames and ~12% `Buffer.ZeroMemoryInternal`
(GC and zeroing new arrays); ~25% inside `JsonDocument.WriteElementTo`, of which ~13% is
the double escaping (12); ~7% `JsonDocument.Parse`, which is the work that has to happen.

Sampled allocations, whole run (~5.3 GB, ~3.7 GB of it `byte[]`):

| Site | Sampled | What |
|---|---|---|
| `Framing.parseBody` | ~1.44 GB | `body.ToArray()` per inbound message |
| `Transport.makePayload` (sends, handler replies) | ~1.35 GB | doubling `ArrayBufferWriter`, last array kept by the document |
| `Transport.handleInboundResponse` | 618 MB | `result.Clone()`, needed: the result outlives the response document |
| frame writer, `PipeWriter.Write(span)` | ~460 MB | 4 KB `BufferSegment`s for a large body |
| header parsing | ~100 MB | strings, `Split`, tuples (13) |

Small messages also show thread-pool spinning; that is the benchmark's own
`Async.RunSynchronously` per message, not the transport.

### Fixes for 11–13

One commit each, benchmark re-run after each and recorded here:

1. **Writer writes the raw bytes** (11, 12): `JsonMarshal.GetRawUtf8Value(doc.RootElement)`
   (.NET 9+) gives the document's UTF-8 without a copy; write the header and those bytes
   into one `output.GetSpan(n)` / `Advance(n)`. No scratch buffer, no re-escaping, no 4 KB
   segment split.
2. **`makePayload` writes params and results raw, into a buffer sized up front** (11, 12):
   `WriteRawValue(GetRawUtf8Value el, skipInputValidation = true)`, buffer sized to the raw
   length plus the envelope. No doubling, no re-escaping.
3. **Reader parses into a pooled buffer** (11): parse so the document rents its buffer from
   `ArrayPool` and returns it on `Dispose` (as `JsonDocument.Parse(Stream)` does), instead of
   `ToArray()`. Inbound requests and notifications then allocate no new arrays.
4. **Headers parsed from the span** (13): find `Content-Length` and parse the number with
   `Utf8Parser`, no strings.
5. Keep the reply `Clone()`: one copy for a value the caller keeps is the honest cost.

Expected: a large notification allocates ~1× its size (the outbound payload), most gen2
GCs go away, the double-escaping CPU disappears.

## Docs

README: the namespace and `Transport` API, channel I/O, a quick start on stdio
(`openStreamChannels`, `CloseOutput` on exit), the `Framing` reader and writer, using channels with other sources, the shutdown guarantee, backpressure, and read
errors now ending the input (it currently says they're retried). CHANGELOG: one `Fixed` line
for the transport fixes (the API change isn't user-visible).
