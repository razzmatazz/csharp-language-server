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

Interactivity comes first, without regressions in what diagnostics report (compiler,
including compilation-wide warnings such as CS0169/CS0414/CS0649, and analyzers) and with
as little code as possible. Each step is measured on the bench before the next.

### What Roslyn's LSP server does

- Full-solution analysis is opt-in: compiler diagnostics default to open files, analyzers
  to visible/open files.
- When on, each project is analysed as a whole (one `CompilationWithAnalyzers` pass per
  project, cached per `Project` snapshot), projects of the active and visible files first;
  workspace pull reports closed files only, open ones come from document pull.
- `concurrentAnalysis` is always false: "otherwise, we can get into thread starvation due
  to async being used with synchronous blocking concurrency". csharp-ls passes true.
- Its compiler diagnostics come from a compiler analyzer that works per semantic model
  (`GetDeclarationDiagnostics` + `GetMethodBodyDiagnostics`), so it does not report
  CS0169/CS0414/CS0649 live; those come from a build.
- Polls are held until the solution or a text changes, as csharp-ls does.

### Findings that shape the options

- With `CompilationOptions.ConcurrentBuild` off, `compilation.GetDiagnostics()` runs on the
  calling thread: 0 ThreadPool work items instead of ~800 for one pass, same diagnostics.
- Per-document `SemanticModel.GetDiagnostics()` misses CS0169/CS0414/CS0649, so per-document
  units would regress workspace diagnostics. (`textDocument/diagnostic` already misses them
  for open files.)
- OS thread priority from .NET is weak or unavailable: `Thread.Priority` works on Windows,
  `Lowest` still gets ~82% of a normal thread's CPU on macOS, and is likely ignored under
  Linux's default scheduler. macOS QoS (`pthread_set_qos_class_self_np`) fails with EPERM on
  .NET-created threads. `Process.PriorityClass` works everywhere, but for a whole process.

### Options

1. **Concurrent build off, pass on dedicated threads** (in-process). Run each project's
   pass on a copy of its compilation with `ConcurrentBuild` off
   (`compilation.WithOptions(...WithConcurrentBuild false)`), or the analyzer pass with
   `concurrentAnalysis = false`, on a dedicated thread; when idle, a few projects at once,
   capped so cores stay free for interactive work. No ThreadPool flood, nothing cancelled,
   same diagnostics. `Thread.Priority = BelowNormal` costs one line where it helps. (Not
   by changing the projects' own options: see the prototype results.)
   Cost: one large project is checked on one core, so sweeps of solutions dominated by a
   few big projects get slower.
2. **A separate diagnostics process** at lower priority (`Process.PriorityClass`): full
   isolation (CPU, GC) and parallelism, but double memory and a second workspace to keep
   in sync. The fallback if 1 is not enough.
3. **Keep the concurrent pass, gate and cancel it**: start a project only after a quiet
   period without interactive requests (needs an activity signal from the `RequestQueue`),
   cancel it on interactive activity and restart it later. Cancelled work is lost
   (method-body diagnostics are not cached), a project longer than the pauses between
   keystrokes never finishes while typing, and the first keystroke after a pause still
   meets a flooded queue.

### 1. Prototype option 1, compare with option 3

Smallest first: concurrent build off and one dedicated thread, no activity signal; measure.
Add a cap of a few projects in parallel if the idle sweep gets too slow, and a quiet-period
gate (shared with option 3) only if stalls remain. Prototype option 3 on the same bench
slice to compare. Debounce the held-poll wake-up in `waitForWorkspaceChange` on the quiet
period if a gate is added. Options 1 and 3 combine: the gate keeps a project's pass from
starting during typing, option 1 keeps a started one from starving the pool.

**Prototype results so far** (replay bench, 90 s typing slice, analyzers off; ms; "polls" is
the p50 of the window's `workspace/diagnostic` polls):

| build | completion p90 / max | inlayHint p90 / max | semanticTokens p90 / max | polls | warm-up sweep | same diagnostics |
|---|---|---|---|---|---|---|
| before (2 runs) | 773–820 / 1500–2001 | 375–429 / 1354–1913 | 895–1012 / 1623–2499 | 3.9 s | 50–54 s | — |
| option 1, projects' options changed (2 runs) | 314–351 / 422–428 | 163 / 497 | 265–277 / 341–350 | 6.2 s | 65–66 s | **no** |
| A: option 1 on a compilation copy | 307 / 373 | 155 / 514 | 277 / 387 | 6.3 s | 66 s | yes |
| B: option 3, gate + cancel | 652 / 7566 | 541 / 7541 | 657 / 7584 | 61 s | 52 s | yes |
| C: A + quiet-period gate | 360 / 428 | 179 / 550 | 290 / 452 | 14.7 s | 66 s | yes |
| D: A without the dedicated thread | 311 / 545 | 146 / 339 | 269 / 440 | 6.2 s | 66 s | **no** |
| no `workspace/diagnostic` at all | 242 / 368 | 127 / 444 | 268 / 354 | | | |

"Same diagnostics" compares the warm-up sweep's reports with before: same files, same
diagnostics in each, for that one run (but see the repeated warm-ups below).

- **Option 1 works**: latency close to the no-sweep floor, without an activity signal. The
  idle sweep is ~25% slower (one core per project) and polls during typing take longer.
- **Not by changing the projects' options**: `WithProjectCompilationOptions` re-runs source
  generators, and the Razor generator's re-run output is worse: false errors in 3 views
  (script blocks and custom tag-helper attributes parsed as C#), deterministically. The pass
  runs on `compilation.WithOptions(...WithConcurrentBuild false)` instead: it shares the
  generated trees, leaves the solution untouched, and costs nothing measurable.
- **Option 3 is worse than doing nothing**: a cancelled concurrent pass leaves its queued
  work items in the pool, so the keystroke that cancels it still waits behind them (worst
  completion 7.6 s), and passes restarted again and again make polls take ~1 min. Dropped,
  and with it the activity signal.
- **The gate adds nothing to option 1** (C vs A) and makes polls slower. Dropped.
- **The dedicated thread adds nothing either** (D vs A). Dropped: the pass runs on the
  non-concurrent copy where it is.
- **But the non-concurrent pass reports false Razor errors, intermittently.** Repeated
  warm-up sweeps (files with diagnostics; before: 557):

  | build | warm-up runs |
  |---|---|
  | before | 557 ×7 |
  | A (copy + dedicated thread) | 557, 560, 651 |
  | D (copy, no thread) | 638, 560, 651 |

  The extra files are views with false errors (script blocks and custom tag-helper
  attributes parsed as C#: CS0103, CS1002, CS1010, …), a different set from run to run.
  A single-threaded pass is deterministic, so its input or something during the slower
  pass varies; the concurrent pass never showed it, also after saves (which make the
  generators run again). With the projects' own options changed (no copy) it happened
  every time. Not understood yet; see "Known issue" below.

**Decision:** ship D, the smallest change: the workspace pass on
`compilation.WithOptions(compilation.Options.WithConcurrentBuild false)` at the call site,
plus `concurrentAnalysis = false` for analyzers. Interactivity comes first; the Razor issue
below is accepted for now.

**Known issue (follow-up):** with the non-concurrent pass, workspace diagnostics
intermittently report false errors in Razor views (script blocks and custom tag-helper
attributes parsed as C#), a different set of views from run to run. Open documents are not
affected (`textDocument/diagnostic` does not use this pass). To investigate: compare the
Razor-generated syntax trees of the original compilation and the copy in a bad run, and
which project reports the false errors; check whether memory pressure from the copy (a
second set of symbols per project during the pass) makes Roslyn rebuild compilation state
and re-run generators.

Still to do: measure with analyzers enabled; a fixture test with CS0169/CS0414/CS0649.

The bench's "stalls" (~6 per run even for A, and ~8 with no `workspace/diagnostic` at all)
were the recording's, not the server's: the recorded session logged client input in bursts
whenever the old server stalled, and the replay sends those bursts again. The bench now
reports each message's read delay (sent → taken off the server's input) instead; with the
fix, all messages in a typing window are read within ~15 ms.

### 2. Skip clean projects whose version has not changed (done)

The `plans/TODO.md` item "clean projects are re-checked on every poll": cache server-side
the `projectResultId` last found clean and skip those projects until it changes. After an
edit, only the edited project and its dependents are re-checked.

### 3. Defer the first sweep until the server settles after startup (not needed; ordering done)

Measured with step 1 in place, replaying the first 90 s of editing right after the solution
load (no warm-up, so the first full sweep runs during the window; ms):

| | completion p90 / max | semanticTokens p90 / max | inlayHint p90 / max |
|---|---|---|---|
| sweeps on | 222 / 240 | 415 / 5377 | 116 / 5327 |
| no `workspace/diagnostic` | 195 / 236 | 338 / 5177 | 91 / 5147 |

The first sweep no longer hurts interactivity, so it is not deferred. The ~5 s worst cases
are there without sweeps too: the first requests after the load build compilations cold
(a separate follow-up). What remains of this step is done: the sweep checks the projects
of open documents first, the most recently touched first, as Roslyn does, so their
diagnostics arrive first; the rest keep their solution order.

### 4. Where completion's own time goes (analysed; done)

The first character of a word gets the whole list (~1700 items, ~330 KB): with nothing
typed yet Roslyn returns everything in scope, and csharp-ls sends it all with
`isIncomplete: false` so the client filters locally as the user types. The size is not
what makes completion slow. Timed per request on the replay bench (typing slice, workspace
diagnostics off; ms):

| | p50 | p90 | max |
|---|---|---|---|
| end to end (request sent → response read) | 135 | 246 | 362 |
| the document's semantic model | 11 | 20 | 27 |
| Roslyn completion, model already cached | 99 | 145 | 247 |
| csharp-ls conversion + per-item caching | 1.4 | 5.2 | 7.2 |
| JSON serialization of the ~330 KB lists | 1.3 | 10.8 | 11.4 |

A 45-item list after `.` costs about as much as a 1700-item one: the cost is per request.
A profile of the typing slice puts most of it in nullable analysis: recommending symbols
remaps them to their nullability-annotated versions, which runs `NullableWalker` over the
whole enclosing method body after every keystroke (`EnsureNullabilityAnalysisPerformedIfNecessary`
~59% of the busy samples under completion). That is inside Roslyn (Visual Studio pays it
too); turning nullable analysis off would drop nullable warnings, so it stays.

Possible follow-ups, not needed now (the build feels fine in VS Code):

- Code actions run a second completion pass per keystroke: while an identifier is half
  typed it is an error (CS0103), and Roslyn's spell-check code fix runs a full completion to
  find near names (~28% of the samples above). Skipping that fix in automatically
  triggered code-action requests would remove the duplicate work.
- Roslyn's IDE reuses a speculative semantic model for edits inside a method body; worth a
  look for completion, though nullable analysis of the edited member likely remains.
- The payload: `insertText` always equals `label`, `filterText` nearly always does, and each
  item carries a GUID with its own cache entry. Roslyn's LSP server omits both when equal
  and uses one list-level resolve key. A cleanup worth ~3 ms, not a latency fix. Roslyn also
  caps lists at 1000 items with `isIncomplete`, which trades bytes for a request per
  keystroke.

### 5. Cold first requests in a project (outline and code lens done)

The ~5 s worst cases in step 3's startup window are not right after the load (the open
file's project is compiled first, ~2 s), but the first file opened later in a project
nothing has compiled yet: every request for it (document symbols, diagnostics, semantic
tokens, inlay hints, references) waits for that project's compilation and the metadata of
the projects it references, ~5–6 s in the replay, and they finish together. Later files in
the same project are fast.

- **Done: the outline from syntax.** `textDocument/documentSymbol` used the semantic model
  only for names and details (`GetDeclaredSymbol`); it now builds them from the syntax tree.
  On a file opened in a project not compiled yet: 8878 ms before, 15 ms after. On 9 files
  from the replayed solution, the same symbols, kinds, ranges and nesting; 157 of 161 names
  and details identical, the rest show types as written instead of Roslyn's minimal form
  (e.g. a qualified type kept qualified, `string?` kept in a method's name).
- **Done: code lens positions from syntax.** `textDocument/codeLens` used the semantic model
  only to check `GetDeclaredSymbol` was not null, then discarded the symbol; `codeLens/resolve`
  finds it again from the lens position. Lenses now come from the declarations' syntax:
  9044 ms → 13 ms on the same cold file, the same lens positions on all 9 files. The
  reference counts (`codeLens/resolve`) still need the compilation.
- **The other handlers need semantics**: inlay hints, hover, signature help, definitions,
  references, highlights, call hierarchy, code actions and `textDocument/diagnostic` are
  about symbols or compiler errors; semantic tokens colour identifiers by symbol kind.
  Folding and selection ranges, formatting, linked editing, document links and colours were
  syntax-only already.
- **Options for the semantic requests**:
  - Compile projects ahead of time after the load, open documents' projects first, without
    diagnostics, so a project is usually ready before a file in it is opened. Little code,
    but CPU right after startup; needs measuring.
  - ~~Frozen partial semantics~~ for display-only requests (tried, dropped): answer semantic
    tokens and inlay hints from `Document.WithFrozenPartialSemantics` (internal in Roslyn
    5.12, by reflection) when the project's references are not compiled and the client
    supports `refreshSupport`, then refresh once the project compiles. On the cold file:
    semantic tokens 8.9 s before, 9.3 s with it. With no compilation state at all there is
    nothing to freeze: the frozen copy still builds the project and its references from
    source (in a small fixture it even resolved types from the uncompiled referenced
    project). It helps when compilations are partly built (during load, after edits), not
    for a project nothing has compiled.

### 6. Requests sent during the solution load wait for all of it (~15 s)

First thought to be a stall after the load: in the comparison runs every first request took
~15 s, syntax-only ones too. It was the comparison client, which sent its requests right
after `initialized` instead of waiting for `Loaded`. Polling `$/csharp/debugInfo` meanwhile
shows the workspace `Loading` for 15 s, `didOpen` (`ReadWrite`) running and the request
pending behind it, answered right after the load. Once loaded, the first request takes
milliseconds (syntax-only) or ~2 s (semantic, cold project).

So for ~15 s after opening this solution nothing is answered, not even requests that need
only the file's text. Options:

- Answer syntax-only requests during the load (document symbols, folding and selection
  ranges, code lens positions, formatting) from a standalone parse of the open document,
  before its project exists. `didOpen` and these handlers would have to work without a
  loaded project.
- Make the load faster: projects load one at a time (`MSBuildWorkspace`), ~57 × ~220 ms of
  evaluation and design-time builds. A separate PR: see `plans/faster-solution-load.md`.

### Also seen, separate follow-ups

- The `Task.Wait` behind the `CooperativeBlocking` thread injections is Roslyn's concurrent
  build, not csharp-ls code: a diagnostics pass compiles method bodies on the pool and the
  calling thread waits synchronously for them. In the live trace before step 1: the
  workspace sweep's `CSharpCompilation.GetDiagnostics` (7.2k samples), one file's
  `GetDiagnosticsForSyntaxTree` (5.9k) and concurrent declaration checks (~1.2k). After
  step 1 only the per-file one remains (`textDocument/diagnostic`, ~5k samples in the
  typing slice); a non-concurrent copy would not suit it, as the copy rebuilds the
  project's declarations on every request. csharp-ls's own blocking waits are at startup
  and shutdown, plus one on the rare path to a source-generated document
  (`Async.RunSynchronously` in `workspaceFolderDocumentDetails`).

## Verification

`perf/replay/replay-rpclog.py` runs before/after each step on the same recorded slice.
Success is completion p90 under ~250 ms and max under ~400 ms with workspace diagnostics
on, and no stalls (a gap > 0.5 s followed by a burst of reads) in the server's rpc log.

Interactivity must not be bought by making diagnostics much slower or different, so also
measure the warm-up sweep's time (an idle full sweep), and check that the reported
diagnostics are unchanged: the existing workspace diagnostics tests, with and without
analyzers, plus a fixture with CS0169/CS0414/CS0649.
