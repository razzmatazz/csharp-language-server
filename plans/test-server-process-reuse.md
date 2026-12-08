# Test suite: one fluid pool of reusable server processes

## Idea

Every server boot in the tests pays process start + JIT (Roslyn/MSBuild/F# core) + SDK
resolution before any real work. Goal: **minimize process startups.** Instead of killing
the server when a test client is done with it, end the LSP session with a reset and reuse
the live process for whatever needs a server next — another ad-hoc test, or a pooled
fixture. The process becomes the pooled unit; a loaded fixture is just a state it is in.

## Measurement (2026-12-08, macOS, 10 cores, SDK 11)

Cold = new process; warm = same process, workspace folder swapped to a fresh fixture copy
(also pays for tearing down the old workspace). Both time copy → load → first `hover` →
first `textDocument/diagnostic`.

| Fixture | Cold | Warm | Saved |
|---|---|---|---|
| small console project | 3.9–4.5 s | 2.2–2.5 s | ~1.9 s (~45 %) |
| Razor MVC project | 5.5–6.0 s | 2.9–3.2 s | ~2.7 s (~48 %) |

A full run (404 tests, ~3 min wall) boots 204 servers (116 of the small console fixture, 42
Razor). ~2 s × 204 over 10 slots ≈ 40 s off wall time; the same share on smaller CI runners.
With a fluid pool the floor is ≈ the process cap (~10 locally) + one family per rare key
(below) + recycles, instead of 204.

## Transport (`src/JsonRpc`)

Model: a transport can be **detached** from its streams at any moment and a new one
**attached** to the same streams. The reset handshake itself is a small protocol owned by
csharp-ls and the harness, written with bare frames; the library stays generic and
stream-agnostic and knows nothing about `$/csharp/reset`.

- Today: reads are unbuffered (`readLine` takes a byte at a time, the body exactly
  `Content-Length`), but the next read starts in `InboundMessage` as soon as a message is
  dispatched (`JsonRpc.fs:721`), so a transport reading a `Stream` always has a read in
  flight: it can't let go of the stream without that read either eating the next session's
  bytes or being cancelled mid-frame. Streams are never disposed by the transport.
- The existing shutdown can't serve as detach: `Shutdown` clears `Input` but leaves the
  in-flight read running, and `Stopped` is reached once handlers drain, without waiting
  for the write queue to flush (plain exit has the same race).

Changes:

1. **Bare frame reader/writer**, its own public module, usable without a transport (the
   handshake markers here; any tool that just wants LSP frames). Mostly existing code
   moved out of `JsonRpc.fs` into a framing module (e.g. `Framing.fs`, compiled before it),
   which the transport then uses:
   - reading: `readBytes`/`readLine`/`readHeaders`/`readMessage` already read exactly one
     frame, unbuffered, as `byte[] option` — move them as is. New on top: the frame reader,
     a loop of `readMessage` that owns the input `Stream` and puts whole frames (or EOF)
     into a capacity-1 channel; consumers pull with a cancellation token. A cancelled pull
     leaves the frame for the next consumer — never half-read — so whoever owns the reader
     can hand it from one transport to the next. It outlives any transport.
   - `readMessage` returns `None` for EOF and for a missing / zero `Content-Length` alike,
     and the transport treats both as EOF (shutdown). The reader should tell them apart:
     a bad header is a read error (logged, next frame), only EOF ends the stream.
   - writing: the framing inside `writeMessage` (serialize the payload, `Content-Length`
     header, body, flush) becomes a standalone `writeFrame output payload`; `writeMessage`
     keeps only the logging and `MessageWriteComplete` posting around it.
2. **Transport on a frame reader**: `startJsonRpcTransport` takes a reader + output; the
   current `Stream` overload creates a private reader, so existing callers are unchanged.
3. **`detachJsonRpcTransport`**: stop pulling from the reader, fail pending outbound calls,
   cancel and drain running handlers (their replies are still written), wait for the write
   queue to flush, `Stopped`. Reader and output stay usable. Sends after detach are rejected
   as in `ShuttingDown` today.
4. **`Stopped` waits for the write queue** in the regular shutdown path too.

Neither side ever re-attaches the *same* transport: a new one gets fresh request ids,
handler maps and (server) state actor; "reattach" = a new transport on the same reader and
output, on both ends.

## Server

- Reset handshake, behind a hidden `--allow-reset` option of `server`:
  1. `$/csharp/reset` **notification**, sendable any time (no `shutdown` first). Its
     handler is a plain transport notification handler that only signals `startCore` — it
     bypasses the state actor and request scheduling, so it works in any phase.
  2. `startCore` detaches transport N (cancelled handlers' `-32800` replies and anything
     already queued are flushed), then tears down session N (workspace as in
     `ClientShutdown`, tick timer, state actor).
  3. Writes a bare `$/csharp/resetDone` frame: everything session N wrote precedes it.
  4. Attaches transport N+1 + a new state actor to the same stdin reader and stdout, with
     the CLI-derived `Config` and startup warnings.

  It ends the whole session instead of resetting fields, so "known 0" is whatever a fresh
  boot builds. `$/logTrace` sent from the process-wide provider during teardown goes to the
  detached transport N and is dropped.
- `startCore` owns the stdin frame reader and stdout for the process's lifetime. EOF on the
  reader still ends the process, so a parked server exits when the test host dies without
  cleaning up.
- Teardown must be complete before `resetDone`: `workspaceTeardown` cancels `LoadingCts`
  but doesn't wait for the load to stop — a load still running into the next session would
  break "as bare as a fresh boot". Await it (or its cancellation) first.
- Parked = as bare as a fresh boot before its first read: transport N+1 and a fresh state
  actor attached, waiting on stdin.
  Carried over: JIT'd code, loaded assemblies, the MSBuildLocator registration, and
  (fine) a live MSBuild BuildHost — if session teardown kills it, keep it process-wide.
- `initializeMSBuild` runs on every `initialize` and `RegisterInstance` throws the second
  time: skip when `MSBuildLocator.IsRegistered`.
- Re-establish per session: `Logging` trace client and level. `ServerStarted` already sets
  the client and `initialize` the level, but the level must go back to `Off` on reset — a
  fresh process sends no `$/logTrace` before `initialize`, a reused one at `Verbose` would.
  `CultureInfo` comes from CLI args and env, both in the process key, so it carries over.
- Already safe across sessions: the analyzer cache (`ConditionalWeakTable` on `Solution`)
  and the Razor reflection cache (keyed by type).

## SDK selection

Only part of the server takes its SDK from the CWD:

| Part | Runs in | SDK picked by |
|---|---|---|
| design-time build (`MSBuildWorkspace`) | Roslyn's out-of-proc BuildHost | the project dir — `global.json` honored (the hostfxr error `describeSolutionLoadFailure` parses names the project's `global.json`) |
| `dotnet restore` | child process | `WorkingDirectory` = solution dir, MSBuildLocator env vars removed |
| Razor source generator | server, as an analyzer | the SDK the BuildHost picked; analyzer loading is isolated per assembly and the Razor reflection cache is keyed by type, so generators of two SDKs coexist |
| in-proc MSBuild (`ProjectCollection`: TFM evaluation, restore checks in `Solution.fs`) | server | MSBuildLocator, **once per process**, from the CWD at the first `initialize` |

The last row is the only process-wide one: MSBuild assemblies can't be swapped after
registration. So the CWD a process is spawned in fixes its in-proc SDK for life.

Pinned fixtures are more than `rentFixtureWithSdk` (6 tests: hover, completion and
semantic tokens × SDK 10.0.100/10.0.300): three fixtures ship their own `global.json`
(`razorProject` → 10.0.1xx `latestFeature`, `razorPagesProject` → `latestMajor`,
`projectWithEditorConfigAnalyzers` → 10.0.100 `minor`), used by ~50 tests across 16 files.
Today all of them get the pinned in-proc SDK because the fixture dir is the CWD.

**Checked (2026-12-09, macOS, SDKs 8.0–11.0.100 installed):** full suite with every
LSP server spawned in one shared empty temp dir, so the in-proc MSBuild always registered
the default SDK (11.0.100) while the BuildHost followed each fixture's `global.json`: 350
of 351 passed, all pinned and `global.json` fixtures included, none skipped. The one failure
is `DiagnoseCommandTests`, which runs `diagnose` on the CWD by design and shares
`makeServerProcessInfo` — not an LSP session, never pooled.

So:

- All LSP servers spawn in one stable empty temp dir (not under the repo, whose
  `global.json` would switch every test's SDK). The fixture dir can't be the CWD any more
  — it's deleted on dispose and the process outlives it. The CWD is also used for relative
  `--solution` and the workspace root fallback when `initialize` has no `rootUri` (tests
  always send one).
- The SDK stays out of the process key: pinned fixtures share the common pool, no
  exclusion, no per-SDK families.
- Keep `makeServerProcessInfo`'s CWD parameter for `DiagnoseCommandTests`; only the pool's
  spawns use the stable dir.
- If a future test needs the in-proc MSBuild on the pinned SDK (e.g. it asserts on TFM
  evaluation of an SDK-specific project), give it a key carrying the `global.json`
  contents and a per-key CWD holding that file.

## Process pool (test harness)

### Ownership

Split what `LspTestClient` owns today into:

- **Server process** — owned by `poolManager`: the `Process`, its stdin, the **stdout
  frame reader** (persistent, see Transport), the stderr pump (today a loop of
  `ServerStderrLineRead` posts into the owning client's mailbox; it moves here, with a sink
  each new session swaps in), the key, the CWD, a session count.
- **Session** — owned by an `LspTestClient`: a new client transport attached to the
  process's stdout reader and stdin, the fixture dir, per-test state (rpc log, progress,
  diagnostics). `Dispose` ends the session with the reset handshake and hands the process
  back to the pool; it never kills it.

`poolManager` owns every process, so the process cap becomes a count inside it and
`activeClientsSemaphore` goes away, together with the separate-gate starvation cases its
doc comment guards against. Ad-hoc boots (`activateFixture*`) go through the same pool.

### Process key

(server args, extra env) — no SDK, see above — args as finally assembled:
`server --stdio --allow-reset …` plus `ExtraArgs` and the mirrored `--debug`. A process only
serves its own key. Fewer keys = fewer startups: `--debug` is on the CLI only because of a
race with early `debugInfo` calls; if debug mode can arrive per session (e.g.
`initializationOptions`, applied before the first request) it drops out of the key.
Locale/extra-env tests stay separate families, but they are few.

### States

```
              spawn (only when every process of the key is busy, below cap)
                     │
                     ▼
               ┌───────────┐  ad-hoc boot            ┌───────────────────┐
     ┌────────►│   bare    │────────────────────────►│ ad-hoc session    │
     │         │ (parked)  │                         │ (one test)        │
     │         └─────┬─────┘                         └─────────┬─────────┘
     │               │ rent X: load X                          │ Dispose
     │               ▼                                         │
     │         ┌───────────┐  lease / check-in                 │
     │         │ loaded X  │◄────────────────► pooled lease    │
     │         │ idle      │                   (read-only test)│
     │         └─────┬─────┘                                   │
     │               │ repurpose / idle TTL                    │
     │               ▼                                         │
     │         ┌───────────┐◄────────────────────────────────── ┘
     └─────────│ resetting │
               └─────┬─────┘
                     │ reset failed / timed out / process exited
                     ▼
               ┌───────────┐  also: recycle limit, cap trim for another key, end of run
               │  killed   │
               └───────────┘
```

### State transitions

| From | Event | Action | To |
|---|---|---|---|
| — | request, nothing reusable for the key, below cap | spawn in the stable CWD | bare |
| bare | ad-hoc boot | new client transport on its stdout reader + stdin, swap stderr sink, `initialize` | ad-hoc session |
| bare | rent fixture X | as above, then load X | loaded X (leased) |
| loaded X idle | rent X | lease | loaded X (leased) |
| loaded X leased | lease ends (`CheckIn`) | reset client-side per-test state | loaded X idle |
| loaded X idle | needed by another request of the same key, nothing bare | reset (`Dispose` of the pooled client) | resetting → bare → adopted |
| loaded X idle | idle TTL | reset | resetting → bare |
| ad-hoc session | `Dispose` | `$/csharp/debugInfo` (debug mode); detach client transport; bare-write `$/csharp/reset` | resetting |
| ad-hoc session | test sends `exit` | server calls `Environment.Exit` | killed (discarded at `Dispose`) |
| resetting | bare-read frames, discarding, until `$/csharp/resetDone` | server has attached transport N+1, waiting on stdin | bare |
| resetting | no `resetDone` within the timeout, EOF, process exited | kill | killed |
| bare | session count / memory over the recycle limit | kill (a request may then spawn) | killed |
| bare / loaded idle | a request of another key needs a slot at the cap | kill the least-popular of another key | killed |
| any but leased | end of run (`disposeAll`) | kill | killed |

No kill on test failure: a reset ends the whole session, so the process after it is
meant to be indistinguishable from a fresh one, and killing would add startups and need
the outcome, which `Dispose` can't see (NUnit records the failure only after `Dispose`
returns). That guarantee is tested directly (step 3) and by shuffled runs (step 6). An env
var turns reuse off for debugging a suspected leak. A pooled lease whose test failed is
reset instead of checked back in loaded.

### Choosing a process

| Request | Order |
|---|---|
| rent fixture X | idle loaded X → bare → repurpose least-popular idle loaded Y → spawn (all busy, below cap) → wait |
| ad-hoc boot | bare → repurpose least-popular idle loaded Y → spawn (all busy, below cap) → wait |

Reusing beats spawning even below the cap: a reset (~2 s warm path) is cheaper than a cold
start (~4 s), and the process count grows only as concurrency actually demands.
Repurposing replaces today's evict-then-spawn: `evictIfSaturated`/`evictLeastPopularIdle`
and the `CheckIn` eviction become "repurpose an idle loaded process"; nothing has to be
freed to make room. The idle TTL reverts an idle loaded process to bare (memory), and only
kills above a floor.

### Stdio traffic

One process across two sessions, as the test client sees it (`→` = to server on stdin,
`←` = from server on stdout; tests send `trace: verbose`, so `$/logTrace` is interleaved
throughout and not shown). Every session uses a totally new transport instance on both
ends, so request ids start at 1 on each side every session.

```
 session 1 (cold)              client transport 1 ⇄ server transport 1
 → initialize                         id c1
 ← window/logMessage ×2  (+ startup warnings, none under `server --stdio`)
 ← result                             id c1
 → initialized
 ← workspace/configuration            id s1     (client advertises configuration)
 → result                             id s1
 ← client/registerCapability          id s2
 → result                             id s2
 ← window/workDoneProgress/create … $/progress … (solution load)
   … test requests / publishDiagnostics …
 → $/csharp/debugInfo                 id cN     (debug mode only, from Dispose)
 ← result                             id cN
                                       ── client detaches transport 1: pending calls
                                          failed, handlers drained (their replies still
 → result                             id sK       written, server is still in session 1),
                                          writes flushed; nothing more from client 1
 → $/csharp/reset   (bare frame, notification)
                                       ── server handler signals startCore; server
                                          detaches transport 1: cancel + drain handlers
 ← error -32800 / queued notifications    (written, flushed), tear down session 1
 ← $/csharp/resetDone (bare frame)     ── last byte from session 1
   client bare-reads and discards everything up to resetDone
                                       ── server attaches transport 2 + state actor 2
 ═══════ idle: bare; frame readers held by startCore (stdin) and the pool (stdout) ═══════
 session 2 (adopted)           client transport 2 ⇄ server transport 2  (new instances)
 → initialize                         id c1     ── first frame pulled by server transport 2
 ← window/logMessage ×2
 ← result                             id c1
 → initialized
 ← workspace/configuration            id s1
   …
```

Ordering is what makes it safe: before the client writes `reset`, everything it wrote
belongs to session 1; before the server writes `resetDone`, everything it wrote belongs to
session 1. Between the two markers neither side has anything of session 2 to send.

### Edge cases at reset

| In flight | What happens on the wire | Why it's safe |
|---|---|---|
| client→server request (test timed out on it) | server cancels it at detach, `← -32800` before `resetDone` | client bare-reads and discards up to `resetDone` |
| server→client request (`workspace/configuration`, `workDoneProgress/create`) at client detach | client handler drains and its reply is written before `reset` | server still in session 1, matches it or logs an unknown id; nothing reaches session 2 |
| server→client request arriving after client detach | not pulled by any client transport; discarded by the bare read | server fails it at its own detach |
| server→client notification (`$/logTrace`, `publishDiagnostics`, `$/progress`) | written before `resetDone` if queued before server detach, else rejected | discarded by the bare read |
| `$/logTrace` emitted during teardown (process-wide provider, `Async.Start`) | rejected: transport 1 detached | provider repointed by `ServerStarted` of session 2 |
| solution load still running | teardown awaits its cancellation before `resetDone` | nothing from session 1 runs on into session 2 |
| test already sent `shutdown` | normal reset: the reset handler bypasses the state actor | reset is valid in any phase |
| test already sent `exit` | process gone: bare write fails or bare read hits EOF | killed, never reused |
| server never answers | bare read times out | killed |

## Steps

1. ~~Measure~~ — done, worth it.
2. `src/JsonRpc`: framing module (existing read helpers + `writeFrame` moved out of
   `JsonRpc.fs`, frame reader on top), transport on a frame reader, detach,
   `Stopped` waiting for writes; tested in `tests/JsonRpc.Tests` over in-memory streams:
   a cancelled pull loses no frame, detach at any moment leaves the reader positioned at
   the next frame, everything queued before detach is flushed, and a second transport
   attached to the same reader and output starts with fresh ids. Document both in
   `src/JsonRpc/README.md`.
3. Server reset handshake (+ `IsRegistered` guard, awaited load cancellation, trace level
   back to `Off`, exit on EOF) + test: load fixture A, reset, load B; B shows nothing from A, and
   `debugInfo` after reset + `initialize` matches a fresh process (modulo timestamps/paths).
4. ~~SDK check~~ — done: a shared empty CWD passes every pinned fixture; the SDK stays out
   of the key.
5. Harness, in two stages, each with full-suite wall time and spawn count before/after,
   locally on SDK 10 (step 1 measured on SDK 11):
   1. split process from session; ad-hoc sessions return their process to a bare list that
      ad-hoc boots take from;
   2. `poolManager` manages processes: pooled fixtures as a loaded state, repurposing
      instead of eviction, semaphore replaced by the in-pool cap, recycling.
6. Run the suite a few times in shuffled order to catch cross-test leakage.

## Risks

- State leaking between sessions → order-dependent failures. One process now sees many
  fixtures over a whole run, and failures no longer kill it; mitigated by the step 3
  fresh-process equivalence test, step 6, and the env var opt-out for debugging.
- Memory growth from path-keyed MSBuild/Roslyn caches in processes that live the whole run;
  bounded by the recycle limit (memory, set high — every recycle is a startup).
- In-proc MSBuild SDK fixed per process, always the default SDK: today's suite doesn't
  depend on it (step 4), but a new test that does would pass or fail depending on which
  SDK is installed as default, not on its `global.json`; such a test needs its own key.
