# Interactive Latency vs Background Diagnostics

Completion should feel immediate, also while background diagnostics run: it is the first
thing users notice about how the server feels. Today, typing in a large solution regularly
stalls the whole server for 1–2 s, and completion, signature help, inlay hints and
semantic tokens all wait behind the stall.

This is a companion to `plans/interactive-request-latency-vs-analyzers.md`, which bounded
the *analyzer* fan-out (one project at a time). The problem here remains with analyzers
**off**: the plain compiler diagnostics pass is enough to saturate every core.

---

## Observed symptom

A live VS Code session on a large multi-project solution with Razor views
(`analyzersEnabled: false`), typing in one controller file:

- Every ~6.5 s while typing, the server neither reads nor writes anything for 1.1–1.7 s,
  then handles 20+ queued client messages (keystrokes, cancels, completion requests) in
  the same millisecond. 17 such stalls in ~9 min of typing.
- `textDocument/completion` p50 166 ms, p90 840 ms, max 1.8 s; a completion request typed
  during a stall is not even *read* until the stall ends.

## Root cause

A 75 s `dotnet-trace` (thread-time sampling + GC/ThreadPool events) of the live process:

- **Not GC**: pauses are 20–50 ms.
- **Not a blocked transport**: the JSON-RPC event loop has almost no samples during stalls,
  so it is waiting for a ThreadPool thread, not stuck on a lock.
- **ThreadPool saturated by `workspace/diagnostic`**: in stall windows ~12 threads (on a
  10-core machine) are in Roslyn's `MethodCompiler.CompileNamedType`/`BindMethodBody`,
  i.e. `compilation.GetDiagnostics()` in `Handlers/Diagnostic.fs`. Roslyn builds
  concurrently (`ConcurrentBuild`), so one project's diagnostics pass floods the shared
  ThreadPool queue. The transport's next step and every interactive handler's continuation
  then wait FIFO behind hundreds of method-compile work items, and all run at once when the
  burst drains.
- Every `didChange` changes the solution, which wakes the held `workspace/diagnostic` poll
  (`waitForWorkspaceChange`) and starts a new sweep, hence the periodic stalls while typing.
- The ThreadPool oscillates 11 ↔ 31 threads with frequent `CooperativeBlocking` injections,
  so there are also sync-over-async waits (`Task.Wait`) on pool threads (not yet located).

The first full sweep after the solution loads takes ~52 s of all-core work, so the same
starvation hits the first minute after startup.

## Measurements (replay bench)

A bench replays the client side of a recorded `--rpclog` session against a fresh Release
server with the original timing, answering server requests itself and rewriting
`previousResultIds` with the resultIds the new server returned (as the real client does).
A full warm-up `workspace/diagnostic` sweep runs before the measured window, so both runs
start from built compilations. The window is a 90 s typing slice.

| run (ms, answered requests)      | completion p50 / p90 / max | inlayHint p90 / max | semanticTokens p90 / max |
|----------------------------------|----------------------------|---------------------|--------------------------|
| baseline                          | 212 / 852 / 2193           | 559 / 1976          | 1047 / 2128              |
| no `workspace/diagnostic`         | 137 / 242 / 368            | 127 / 444           | 268 / 354                |
| no `workspace/` nor `textDocument/diagnostic` | 123 / 264 / 384 | 116 / 425           | 194 / 342                |

The workspace sweep accounts for essentially all of the tail; per-document pull diagnostics
for the open file do not matter. Target: the "no `workspace/diagnostic`" row, with
workspace diagnostics still on.

## Plan

Interactivity comes first; diagnostics should still be fast when the user is idle. Each
step is measured on the bench before the next.

### Why not just cancel, or just go sequential

- **Cancel the whole-compilation pass on interactive work**: Roslyn observes the token
  quickly, but `compilation.GetDiagnostics()` caches no method-body results, so a
  cancelled pass loses all its work. A project whose pass is longer than the pauses
  between keystrokes never finishes while the user types. The first keystroke of a burst
  still waits behind the hundreds of work items already queued.
- **Diagnose one document at a time**: no queue flood, but a single core instead of ten;
  the ~52 s first sweep would take minutes, also when the user is idle.

### 1. Per-document units: parallel when idle, cancelled on interactive work

Replace `compilation.GetDiagnostics()` in `getWorkspaceDiagnosticReports` with
`SemanticModel.GetDiagnostics()` per document, each document one unit of work, which
binds on one thread:

- **Idle**: run up to N units at once (start with cores − 1), only when there has been no
  interactive activity for a quiet period (start with ~1 s).
- **Interactive activity** (completion, resolve, hover, signature help, code actions,
  inlay hints, semantic tokens, `didChange`, …): cancel the running units and start no
  new ones until the quiet period has passed again. The `RequestQueue` knows which
  requests are pending and their modes, so it can expose this signal.
- **Keep finished work**: cache each document's diagnostics under the project version
  (`projectResultId`) they were computed for, so a cancel loses only the units in flight
  and the sweep resumes where it stopped instead of restarting.
- At most N units sit in the ThreadPool queue, not hundreds of method-compile work items,
  so an interactive request gets a thread almost at once even before the cancel lands.

Debounce the held-poll wake-up in `waitForWorkspaceChange` on the same quiet period, so a
burst of keystrokes starts one sweep, not one per keystroke.

To check first: `SemanticModel.GetDiagnostics()` may not report the warnings Roslyn only
computes over the whole compilation, such as unused fields (CS0169, CS0414, CS0649). A test
comparing both on a fixture tells; if so, add them from a project-level pass run last.
The analyzer path (`getCompilationDiagnosticsWithAnalyzers`) needs the same per-document
units, or at least the same cancellation and concurrency cap.

### 2. Skip clean projects whose version has not changed

The `plans/TODO.md` item "clean projects are re-checked on every poll": cache server-side
the `projectResultId` last found clean and skip those projects until it changes. After an
edit, only the edited project and its dependents are re-checked.

### 3. Defer the first sweep until the server settles after startup

Do not start the first full sweep until: the solution is loaded, the open documents'
`textDocument/diagnostic` requests have been answered, and there has been no interactive
activity for the quiet period of step 1. Report the open documents' projects first. With
step 1 the sweep then runs only in idle gaps instead of competing with the first
minute of editing.

### 4. Optional: lower the OS priority of background work

The ThreadPool has no priorities, but a dedicated background thread can be lowered at the
OS level: macOS `pthread_set_qos_class_self_np(QOS_CLASS_UTILITY)` (preferring efficiency
cores on Apple silicon), Linux per-thread `setpriority`, Windows `Thread.Priority`. Only
useful with the per-document units of step 1: Roslyn's concurrent build would otherwise
escape the threads.

### Also seen, separate follow-ups

- Completion on the first typed character returns the full unfiltered list (~325 KB of
  JSON); the client then filters locally, so this one response sets the felt latency.
- Find the `Task.Wait` sites behind the `CooperativeBlocking` thread injections.

## Verification

`perf/replay/replay-rpclog.py` runs before/after each step on the same recorded slice.
Success is completion p90 under ~250 ms and max under ~400 ms with workspace diagnostics
on, and no stalls (a gap > 0.5 s followed by a burst of reads) in the server's rpc log.

Interactivity must not be bought by making diagnostics much slower, so also measure:
the warm-up sweep's time (idle, all cores), and how long after the last keystroke of the
window the last `workspace/diagnostic` report arrives (the bench should report this too).

Tests: a clean project is not re-diagnosed on a second poll (step 2); a sweep yields to a
pending interactive request and resumes without redoing finished documents (step 1); the
per-document diagnostics equal the whole-compilation ones on a fixture (step 1).
