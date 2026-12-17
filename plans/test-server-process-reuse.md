# Test suite: one fluid pool of reusable server processes

Status: **implemented, experimental** (draft PR). Full suite on a 10-core macOS machine went
from **2:43 to 0:53** wall time, and from one server process per session (~200 per run) to
~20. This document records the design as built, every experiment along the way with its
result, and the decisions taken. Open items are at the end.

## Idea

Every server boot in the tests paid process start + JIT (Roslyn/MSBuild/F# core) + SDK
resolution before any real work. Goal: **minimize process startups.** Instead of killing
the server when a test client is done with it, end the LSP session with a reset and reuse
the live process for whatever needs a server next — another ad-hoc test, or a pooled
fixture. The process became the pooled unit; a loaded fixture is a state it is in.

Along the way the measurements showed process startup was only the first bottleneck; the
rest of this work followed the profile: per-session `dotnet restore`, a double solution
load, a pool that blocked on boots, and the process cap.

## Results at a glance

10 cores, macOS, SDK 11.0.100 default, 351-352 tests, all passing in every run listed.

| Step | Wall | User CPU | Processes started / sessions | First request (load) avg |
|---|---|---|---|---|
| Before (one process per session) | 2:43 | — | ~200 / ~200 | — |
| Process pool + reset handshake | 1:31 | 687 s¹ | 20 / 154 | 5.1 s |
| + restore before first load, pool policy tweaks | 1:31 | 616 s | 17 / 161 | 4.0 s |
| + restored fixture templates (A) + in-process restore (B) | 1:22 | 439 s | 17 / 150 | 2.0 s |
| + pooled preload, boots off the pool thread, 3 boots/fixture | 1:02 | 422 s | 17 / 149 | 1.8 s |
| + process cap 1.4× cores (14) | **0:53** | 384 s | 22 / 111 | 1.8 s |

¹ measured in a run with a CPU sampler attached (1:50 wall in that run).

The initial measurement that justified the work (same process, workspace swapped to a fresh
fixture copy vs a new process, copy → load → first `hover` → first `textDocument/diagnostic`):
small console project 3.9-4.5 s cold vs 2.2-2.5 s warm, Razor MVC project 5.5-6.0 s vs
2.9-3.2 s — ~45 % saved per boot.

A second profiling round (after rebasing onto the channel-based transport) found the
remaining cost is mostly JIT, not solution loading: see
[JIT and runtime settings](#jit-and-runtime-settings-profiling-round-2) — server test project
47 s → 35 s with two runtime settings, 31 s with a ReadyToRun server on top.

## Transport (`src/JsonRpc`)

JsonRpc is treated as an independent library: API changes are fine as long as they stay
generic — it knows nothing about `$/csharp/reset` or about stdio.

### Problem

- Reads are unbuffered (one byte at a time for headers, exactly `Content-Length` for the
  body), but a transport reading a `Stream` always has a read in flight: the next read
  starts as soon as a message is dispatched. It can't let go of the stream without that
  read either eating the next session's bytes or being cancelled mid-frame.
- `Shutdown` cleared `Input` but left the in-flight read running, and `Stopped` was reached
  once handlers drained, without waiting for the write queue to flush (plain process exit
  had the same race).

### Tried: a "final message" mode in the transport — rejected (design only)

The first plan had the transport learn "final" methods/calls: stop reading at dispatch of a
marked message, drop client writes after a final call, make the final reply the last byte.
Rejected before implementing: it put session protocol into the library, needed decisions at
dispatch time, and a separate "stay quiet" mode for the client.

### Built: detach/attach over a persistent frame reader

- **`Framing.fs` (module `JsonRpcFraming`)**, usable without a transport:
  - `readFrame` → `Frame of byte[] | MalformedFrame of string | EndOfStream`. The existing
    read helpers moved here unchanged. Fixed on the way: a missing/zero `Content-Length`
    used to be reported like EOF and shut the transport down; it is now `MalformedFrame`,
    logged and skipped.
  - `readMessage` kept (body or None) for existing callers/tests; `writeFrame` = the
    framing part of the old `writeMessage`, which now wraps it.
  - **`JsonRpcFrameReader`**: owns the input stream and a background read loop that reads at
    most one frame ahead. Consumers pull with `BeginPull(deliver)`; `CancelPull()` withdraws
    a pull atomically under the reader's lock and returns whether it was withdrawn before a
    frame reached it; `PushBack` returns a taken-but-unused frame so it is delivered next.
    `ReadAsync(ct)`/`Read()` wrap this for bare use.
- **Transport on a reader**: `attachJsonRpcTransport reader output …`; the old
  `startJsonRpcTransport input output …` creates a private reader, so existing callers are
  unchanged.
- **Shutdown is detach**: fail pending outbound calls, withdraw the pending pull (or push
  back a frame that was delivered just as the shutdown began), cancel and drain handlers
  (their replies are still written), wait for the write queue to flush, `Stopped`. The
  reader and output stay usable, positioned at the next unconsumed frame. No separate
  `detach` function was needed.
- Every session uses a totally new transport instance on both ends — fresh request ids
  (from 1), handler maps and state; "reattach" = a new transport on the same reader/output.

### Tried: cancelling pulls through a `Channel` read token — replaced

First version of the reader put frames in a `Channel` and cancelled pulls with a
`CancellationToken`. `testWriteFailureStopsTransportAndFailsPendingOutboundCall` failed: the
cancellation completes asynchronously, so the transport couldn't know at shutdown time
whether the pull would still deliver a frame, and `Stopped` raced it. **Decision:** the
reader manages pulls itself (`BeginPull`/`CancelPull` under a lock), so cancellation is
synchronous and conclusive.

### Tests (`tests/JsonRpc.Tests`)

All 56 existing tests pass unchanged (plus `open JsonRpcFraming`); new: push-back order and
`EndOfStream` stickiness, a cancelled pull loses no frame, a malformed frame is skipped,
shutdown flushes the replies of cancelled handlers before returning, and a second transport
attached to the same reader picks up the next frame with fresh ids.

## Server

### Reset handshake (behind hidden `server --allow-reset`)

```
 client                                         server
 shut down its transport N
   (fail pending calls, drain handlers —
    their replies are still written:
    the server is still in session N —
    flush writes)
 write bare  $/csharp/reset (notification) ──►  handler signals startCore (bypasses the
                                                state actor: works in any phase, even
                                                after `shutdown`)
                                                shut down transport N (cancel + drain
                                                handlers, flush their replies)
                                                SessionReset → state actor: trace client
                                                cleared, trace level Off, tick timer
                                                disposed, workspace torn down, a solution
                                                load still running awaited (≤30 s)
 read bare frames, discarding them,        ◄──  write bare  $/csharp/resetDone
 until $/csharp/resetDone                       attach transport N+1 + a new state actor to
 hand the process back to the pool              the same stdin reader and stdout
```

Ordering makes it safe: before the client writes `reset`, everything it wrote belongs to
session N; before the server writes `resetDone`, everything it wrote belongs to session N.
Between the two markers neither side has anything of session N+1 to send. A server→client
request that arrives after the client shut its transport down is never answered; the server
fails it itself when it shuts its own transport down, and the client discards it with the
other frames before `resetDone`.

Details as built:

- `startCore` owns the stdin frame reader and stdout for the process lifetime and loops only
  after a reset; EOF on stdin still ends the process, so pooled servers exit if the test
  host dies.
- `CultureInfo.DefaultThread*Culture` is restored to the CLI-derived value at each session
  start: `workspace/didChangeConfiguration` with a `locale` changes it process-wide.
- `Workspace.LoadingTask` (new) keeps the solution-load task so `SessionReset` can wait for
  a cancelled load to stop; `workspaceTeardown` only cancels it.
- `initializeMSBuild` is a no-op once `MSBuildLocator.IsRegistered` (it runs on every
  `initialize`, and `RegisterInstance` throws the second time).
- Already safe across sessions: the analyzer cache (`ConditionalWeakTable` on `Solution`)
  and the Razor reflection cache (keyed by type).

### Restore before the first load (product change)

Finding (one isolated cold session): load 1.1 s → assets missing → `dotnet restore` 1.1 s →
load again 0.65 s. Every fresh fixture copy (no `obj/`) loaded twice and started two
BuildHosts. **Built:** if a C# project of the solution the load would pick has **no `obj`
directory at all**, run the restore first and load once (`solutionNeverRestored`). Skipped
when an `artifacts/` directory sits next to the solution (`UseArtifactsOutput` projects never
have `obj/`). The post-load check (`solutionProjectsNeedingRestore`) stays as the safety net.
Helps real users opening a fresh clone too. Test:
`testNeverRestoredSolutionIsRestoredBeforeItsOnlyLoad` (exactly one "Finished loading
solution").

Result in the suite: load avg 5.1 s → 4.0 s, BuildHosts 265 → 205, server CPU 313 s → 278 s.

### In-process restore (option B, product change, shipped in #467)

Finding: `dotnet restore` of a fixture takes **0.8 s wall / 0.73 s CPU, of which the NuGet
restore itself is 37 ms**; a no-op restore at the same path also takes 0.79 s. Nearly all of
it is CLI startup (host, SDK resolution, MSBuild startup + JIT, restore-target evaluation).
So giving fixture copies stable paths (no-op restores) would not have helped.

Prototype (fsi, `BuildManager`, `Restore` target, global properties
`MSBuildRestoreSessionId`/`MSBuildIsRestoring`/`ExcludeRestorePackageImports`, flags
`ClearCachesAfterBuild | SkipNonexistentTargets | IgnoreMissingEmptyAndInvalidImports`):
376 ms cold, **~100 ms warm**; `project.assets.json` identical to the CLI's modulo the path.

**Built:** `runDotnetRestore` restores in-process when the target directory resolves to the
SDK registered in this process — checked with `MSBuildLocator.QueryVisualStudioInstances`
with `WorkingDirectory` set (hostfxr `hostfxr_resolve_sdk2`, no process) — under a lock
(`BuildManager.DefaultBuildManager` is process-wide), errors collected by an MSBuild logger;
otherwise, or on failure, falls back to the CLI. Observed 445 ms in a cold server.
`CSHARP_LS_INPROC_RESTORE=0` turned it off; the switch was dropped when it shipped in #467.

Caveats: projects pinned to another SDK must keep using the CLI
(restoring with a different SDK than the design-time build is the "targeting pack missing"
case the server already works around); NuGet task assemblies stay loaded in the server.
For users restore is rare (fresh clone, package change), so the benefit is mostly the tests'
— and with option A the tests rarely restore at all.

Also considered: MSBuild node reuse (`-nodeReuse:true`) for the CLI restore — no help, a
one-project restore runs in the CLI process itself, and the server turns node reuse off on
purpose (worker nodes inherit its pipes).

## SDK selection

Only part of the server takes its SDK from the CWD:

| Part | Runs in | SDK picked by |
|---|---|---|
| design-time build (`MSBuildWorkspace`) | Roslyn's out-of-proc BuildHost | the project dir — `global.json` honored |
| `dotnet restore` | child process | `WorkingDirectory` = solution dir, MSBuildLocator env vars removed |
| Razor source generator | server, as an analyzer | the SDK the BuildHost picked; analyzer loading is isolated, the Razor reflection cache keyed by type |
| in-proc MSBuild (`ProjectCollection`: TFM evaluation, restore checks; in-process restore) | server | MSBuildLocator, **once per process**, from the CWD at the first `initialize` |

**Experiment:** full suite with every LSP server spawned in one shared empty temp dir, so the
in-proc MSBuild always registered the default SDK (11.0.100) while BuildHosts followed each
fixture's `global.json`: 350/351 passed — all `rentFixtureWithSdk` tests (6) and the ~50
tests on fixtures that ship a `global.json` included. The one failure was
`DiagnoseCommandTests`, which runs `diagnose` on its CWD by design and is not pooled.
**Decision:** one stable empty CWD for every pooled server, the SDK stays out of the process
key, pinned fixtures share the pool. A future test that depends on the in-proc SDK needs its
own key (args/env) with a per-key CWD holding its `global.json`.

## Process pool (test harness)

### Ownership

- **`ServerProcess`** (`Tooling.fs`), owned by `poolManager` (`Fixtures.fs`): the `Process`,
  stdin, the persistent stdout frame reader, the stderr pump (with a sink each session swaps
  in), the key, a session count, `Reset(timeout)` (bare `reset` write + read-and-discard up to
  `resetDone`) and `Kill`.
- **`LspTestClient`** = one session on a `ServerProcess`: attaches a new transport to the
  process's reader/stdin, owns the fixture dir and per-test state; `Dispose` shuts its
  transport down, resets the process and hands it back (`releaseProcess reusable`). It never
  kills.
- `activeClientsSemaphore` is gone: `poolManager` owns every process, so the cap is a count
  inside it. Ad-hoc boots go through the same pool.

### Process key and CWD

Key = assembled args (`server --stdio --features razor-support --allow-reset` + `ExtraArgs`
+ mirrored `--debug`) + extra env. All pooled servers run in one stable empty temp dir
(`CSharpLanguageServer.Tests.cwd`) — fixture dirs are deleted while the process lives on.
`makeServerProcessInfo`'s CWD parameter stays for `DiagnoseCommandTests`.

### Process lifetime

```
              spawn (nothing reusable, below the cap)
                     │
                     ▼
               ┌───────────┐  ad-hoc boot            ┌───────────────────┐
     ┌────────►│   bare    │────────────────────────►│ ad-hoc session    │
     │         └─────┬─────┘                         └─────────┬─────────┘
     │               │ pooled boot: load X, preload            │ Dispose
     │               ▼                                         │
     │         ┌───────────┐  lease / check-in                 │
     │         │ loaded X  │◄────────────────► pooled lease    │
     │         │ idle      │                                   │
     │         └─────┬─────┘                                   │
     │               │ repurposed at the cap / idle TTL        │
     │               ▼                                         │
     │         ┌───────────┐◄──────────────────────────────────┘
     └─────────│ resetting │
               └─────┬─────┘
                     │ reset failed / timed out / exited / over the working-set limit
                     ▼
               ┌───────────┐  also: bare TTL, room for another key at the cap, end of run
               │  killed   │
               └───────────┘
```

### Choosing a process (`drainProcessWaiters`, as built)

1. a bare process with the same key;
2. start a new one if below the cap (keys other than the default profile's may go
   `maxExtraProcessesForOtherKeys` = 2 over it);
3. at the cap: repurpose an idle pooled instance with the same key (reset in the background;
   the freed process serves the waiter);
4. at the cap: kill a bare process of another key, or repurpose an idle instance of another
   key, then start one;
5. else wait.

Other rules: no kill on test failure (a reset is meant to be indistinguishable from a fresh
process; the outcome isn't visible in `Dispose` anyway — NUnit records it only after
`Dispose` returns — so the planned "pending until `AfterTest`" state was dropped); kill when
a reset fails, when the working set is over 4 GB, after 2 min bare, and at the end of the
run. Idle pooled instances are reset to bare after 2 min. `CSHARP_LS_TESTS_PROCESS_REUSE=0`
kills every released process (debugging a suspected leak between sessions).

### Pool experiments and decisions

| Tried | Result | Decision |
|---|---|---|
| Two layers: fixture pool + a separate park of bare processes | design only | one pool owning processes — a second component sharing the slot semaphore is the starvation pattern the old pool was built to avoid |
| Repurpose an idle loaded instance **before** starting a new process (minimize startups literally) | 94 repurposes per run, each discarding a loaded solution that a later rent reloads (~5 s) | start new processes first while below the cap; repurpose only at the cap |
| Strict cap for rare keys (locale, extra env, `--features ""`) | 8 default-key processes killed and re-started for 4 rare-key sessions | rare keys may go 2 over the cap: kills 8 → 2, processes 20 → 17 |
| Pooled boots handed out unloaded (first lessee loads) | decompilation tests "took" 8-10 s; their requests take 47 ms-0.9 s — the rest was waiting to rent while the first lessee held the lease through the load | **preload** in the pooled boot (`workspace/symbol` matching nothing loads every folder) |
| Preload alone | rent wait got *worse* (avg 6.7 s → 13.2 s in a subset) | found a bug: `Async.StartWithContinuations` runs the boot synchronously on the caller — the pool actor — until its first async point; the old boot started with `semaphore.WaitAsync`, the new one blocked the actor for the whole `initialize` + preload. **Fix:** `Async.SwitchToThreadPool()` first |
| One boot per fixture at a time | — | up to 3 concurrent boots per fixture (no measurable change in a boot-dominated subset, kept); full run with all three: **1:22 → 1:02**, rent wait p50 94 ms |
| Process cap 1.0× cores (10) | 1:02, 149 sessions, 97 preloads | |
| cap 14 | **0:53**, 111 sessions, 59 preloads, 22 processes | |
| cap 20 | 0:56, 99 sessions, 25 processes, peak 22 alive | flattens above ~1.4× |
| | | **default cap 1.5× cores**, `CSHARP_LS_TESTS_MAX_PROCESSES` overrides |

### Restored fixture templates (option A, test-only)

Each fixture is restored once per run into a template copy (`dotnet restore` of its one
root solution, else of every `.csproj`, in the template so its `global.json` picks the SDK).
Every copy of the fixture gets the template's `obj/` directories with the template's path
rewritten to the copy's (only `project.assets.json`, `*.nuget.dgspec.json` and
`project.nuget.cache` contain it; both `/private/var/…` and `/var/…` forms are replaced on
macOS). The server then finds the copy restored and skips its own restore.

- Verified by hand first: a copy with a rewritten `obj/` builds with `--no-restore` past
  package resolution (no `NETSDK` errors).
- Not applied to `projectNotRestored` / `projectRestoredWithoutTargetingPack` (restore is
  what their tests are about), nor to copies whose patch changed a restore input (`.csproj`,
  `.props`, `.targets`, solution files, `global.json` — `patchFixtureWithTfm`,
  `rentFixtureWithSdk`), compared by content before/after the patch.
- First attempt ran `dotnet restore` in the template root only: failed for fixtures with no
  root solution or two of them (MSB1003/MSB1011) — hence the per-project fallback.
- Bug found on the way: templates still failed silently for 19 sessions — the test host has
  MSBuildLocator's `MSBUILD_EXE_PATH`/`MSBuildSDKsPath`/`MSBuildExtensionsPath` set, which
  made the CLI run the wrong SDK's MSBuild. Removed for the child, as the server already does.
- `CSHARP_LS_TESTS_FIXTURE_RESTORE_CACHE=0` turns it off; templates are deleted at teardown.

Result with B: 133 of 150 sessions got a restored copy, `dotnet restore` processes per run
152 → 31 (mostly template restores), first request avg 4.0 s → 2.0 s, user CPU 616 → 439 s,
and the suite stopped being CPU-bound (~600 % of 1000 %).

### Stats

At teardown the pool prints (console verbosity `normal`) processes started vs sessions, peak
alive, cap and CPU count, then counters and timings: sessions on new/reused processes,
repurposes, kills by reason, processes started per key, fixture restore-output use, and
timings for waiting for a process, waiting to rent, preload, `initialize` (new vs reused
process), reset, the first request of a session, and every later request by method.
Representative (cap 10): `initialize` 451 ms new / 4 ms reused; reset 7 ms avg.

## Profiling findings

- CPU per process type (ps sampler, 1 s, run before options A/B): servers 313 s, `dotnet
  restore` 61 s (138 procs), Roslyn BuildHost 34 s (265 procs), test host 10 s. The suite
  was CPU-bound (~780 % of 1000 %) until A/B (600 %).
- `dotnet-trace` attached to a long-lived server for 30 s (`dotnet-sampled-thread-time` —
  `cpu-sampling` is a `collect-linux` profile in dotnet-trace 10): ~90 % of samples blocked
  in waits, Roslyn compilation ~1 %. A server mostly waited on its children (restore,
  BuildHost) and on the test client, which pointed at restore/BuildHost, not at the server.
- Process startup after reuse: `initialize` 450-500 ms on a new process vs 3-7 ms on a reused
  one; reset 7-9 ms.
- Keeping Roslyn's BuildHost alive across loads was considered: it is tied to each
  `MSBuildWorkspace`, so it would need non-public API — not pursued.

## JIT and runtime settings (profiling round 2)

Measured on the same 10-core machine, server test project only (`dotnet test
tests/CSharpLanguageServer.Tests`, 357 tests; "Duration" as reported by the test run, user
CPU from `time` around the whole `dotnet test` including the build); single runs, ±3 s.

### Where the time goes

Per-test durations (TRX): all 10 workers stay busy until ~44 s, then a ~6 s tail of three
source-generator tests that start late (~36 s) and take 12-16 s each. ~100 of 357 tests
account for 434 s of the 460 s summed test time.

Pool stats (`TestRunStats`) for one run, summed over sessions: first request (solution load)
204 s over 110 sessions, waiting to rent a pooled instance 180 s, pooled preloads 118 s, all
other requests ~100 s, process start/`initialize`/reset ~11 s. 41 same-key repurposes at the
cap each discarded a loaded solution that a later rent reloaded.

More NUnit workers make it worse: 20 workers → 63 s (vs 46 s), 176 sessions (vs 110), rent
waits 643 s (vs 180 s) — the limit is the process cap and the load work, not worker slots.

CPU by process type (`ps` sampler, CPU used during the run): servers 243 s (23 processes),
BuildHost 64 s (129), `dotnet restore` 30 s (33), test host 10 s. The suite runs at ~8.7 of
10 cores: CPU-bound, so only less CPU makes it faster.

### EventPipe traces of every process

`DOTNET_EnableEventPipe=1` with `DOTNET_EventPipeOutputPath=…/trace_{pid}.nettrace` and
`DOTNET_EventPipeConfig=Microsoft-DotNETCore-SampleProfiler:0:5,Microsoft-Windows-DotNETRuntime:0x4c14fccbd:5`
set on `dotnet test` traces every process it starts (320 traces, ~7 GB; the run takes ~2×
as long). Two harness details: servers are killed at teardown, which leaves a trace without
rundown (no method names), so for this run the pool closed their stdin and waited for a
clean exit first; and samples were aggregated with a TraceEvent F# script (managed samples
only: `Thread/Sample` payload `Type = Managed`), classified by frames — a server's own stacks
include `MSBuild.BuildHostProcessManager`, so classify servers first.

- **Servers**: ~23 % of managed samples under `GeneratorDriver.RunGenerators` (Razor and the
  SDK's own generators, run on every compilation); visible reflection cost
  (`GetDefinedTypes`, custom attributes — analyzer/generator loading).
- **BuildHost**: MSBuild evaluation (`Evaluator.Evaluate`, SDK imports) and the design-time
  targets, from a cold process every time.
- **Restore**: MSBuild evaluation again.
- **JIT and GC** (native, so not in the managed samples): 22 servers JIT-compiled 1.5 M
  methods (~70 k each) and spent long in GC pauses (~58 k suspensions in one server). One
  server's tiers: 67 k quick-jitted, 18 k quick-jitted instrumented, 7 k tier-1
  instrumented, 14 k tier 1. 19 k methods from `Microsoft.CodeAnalysis.CSharp` alone: the
  NuGet Roslyn is IL-only. Re-JIT of the same method in the first tier is only ~1.5× —
  mostly generic instantiations — so per-session reloading of analyzers is not the cost.

### Experiments

| Run | Duration | User CPU |
|---|---|---|
| Baseline (with least-recently-rented repurposing, below) | 47 s | 382 s |
| `DOTNET_TieredPGO=0` | 41 s | 287 s |
| `DOTNET_TieredPGO=0` + `DOTNET_TC_CallCounting=0` | **35 s** | **224 s** |
| `DOTNET_TieredPGO=0` + `DOTNET_TC_CallCountThreshold=1000` | 37 s | 247 s |
| `DOTNET_GCgen0size=0x4000000` (64 MB gen0) | 48 s | 384 s — no effect |
| ReadyToRun server (`dotnet publish -r osx-arm64 -p:PublishReadyToRun=true`) | 46 s | 396 s |
| ReadyToRun server + `TieredPGO=0` + `TC_CallCounting=0` | **31 s** | **192 s** |

Set on `dotnet test`, the variables reach every server and, through them, BuildHost and
restore. The gain is from not recompiling: with call counting off a method stays at its
first (quick) JIT. ReadyToRun alone doesn't help in a long-lived server because tiering
recompiles hot ReadyToRun code all the same; it helps once tier-up is off, and at startup:
`initialize` on a new process 409 ms → 305 ms (→ 233 ms with both settings). First request
(solution load) avg: 1.77 s baseline, 1.31 s with both settings, 1.22 s with ReadyToRun too.

Pool change, measured alongside: repurposing the idle instance of the fixture rented
**least recently** (instead of least often in total, which keeps fixtures popular early on
warm after their tests are done) — 101 sessions / 34 repurposes vs 110 / 41; wall within
noise.

### Decisions

- Test servers get `DOTNET_TieredPGO=0` and `DOTNET_TC_CallCounting=0`
  (`makeServerProcessStartInfo`): tests don't need steady-state code quality.
- Repurpose by least recent rent.
- `CSHARP_LS_TESTS_STATS_FILE=<path>` writes the pool stats to a file at teardown: console
  output at assembly teardown is often dropped, even at `normal` verbosity.

### The slowest tests: source generators

With the JIT settings in, the run was 37 s: all workers busy until ~30 s, then a tail of the
source-generator tests (6-13 s each, 60 s summed for 8 tests). Modules start in alphabetical
order, so these started at ~23 s. Each of them built the generator (`dotnet build
Generator/`, a few seconds) for its fixture copy — every ad-hoc test and every pooled
"prebuilt" boot — and a global semaphore ran `dotnet build`/`restore` one at a time (added
to speed up Windows CI), so they also queued behind each other.

Now the generator is built **once per run**, in a fixture copy of its own, and each fixture
copy gets that `Generator/bin` copied in before the server starts (the build copy is
deleted in the module's `OneTimeTearDown`); the semaphore is gone — what remains are one
generator build and two restores in tests per run. Module alone: 8 s. Suite: **37 s → 33 s**,
workers busy until ~30 s, ~3 s tail. Ordering modules (`[<Order>]`) wasn't needed.

The tail now is the Razor tests on pinned SDK variants (semantic tokens, completion with
SDK 10.0.100/10.0.300, 4-7 s each): their fixture copies are patched, so each pays its own
restore and loads twice.

### Patched variants, process cap, in-process restore, Windows

**Restored templates for patched fixture variants.** A patch that changes a copy's restore
inputs (`.csproj`, `global.json`: TFM or SDK pins) used to leave the copy unrestored, to
restore and load twice. Now a template is kept per fixture and patched restore inputs
(relative paths + contents), made by applying the same patch to a fresh copy and restoring
it; copies patched alike share it. Suite **33 s → 29-30 s** (two runs); 8 copies per run use
a patched template, none left unrestored except 3 without one; first-request load avg
1.33 s → 1.19 s (max 12.6 s → 4.1 s), rent waits 154 s → 97 s. A patch writing a
copy-specific path into a `.csproj` would get a template per copy (an extra restore, not a
saving); none does today.

**Process cap, re-measured with the JIT settings** (`CSHARP_LS_TESTS_MAX_PROCESSES`, one run
each): 10 → 37 s (108 repurposes), 12 → 33 s (66), 15 → 29-30 s (35), 20 → 32 s (33, 28
processes started), 25 → 30 s (22, 32 started). Keep 1.5× cores: below it repurposing
dominates, above it is noise plus more processes.

**In-process restore (B) is still used**: `CSHARP_LS_INPROC_RESTORE=0` → 34-35 s vs 30 s,
over runs with comparable session counts. Tests that restore through the server (the
fixtures excluded from templates, restore after adding a package) still pay it. Kept.

**Windows: the generator DLL is locked.** The first CI run with the generator built once
failed on Windows only, in "rebuilding a loaded source generator does not fail due to DLL
locking": with the server holding the generator loaded, the rebuild couldn't overwrite
`bin\…\Generator.dll` (MSB3027, "the process cannot access the file"). Most likely the test
never exercised this before: building the generator in the copy itself left `bin` up to date,
so the rebuild copied nothing; with `bin` copied in and no `obj` output, the rebuild compiles
and must overwrite the DLL. So the bug the test guards (issue #312) is very likely still
there: the server loads analyzers through the default host services, and those don't
shadow-copy them on Windows. To do: make the test change `Generator.cs` before rebuilding (so
it can't pass vacuously), and load analyzers through Roslyn's shadow-copying loader;
verified only on Windows CI.

### ReadyToRun, re-measured: tests and a cold load

**Test runtime** (current code, JIT settings in, two runs each; the server built with
`dotnet publish -r osx-arm64 -p:PublishReadyToRun=true` and run in place of the IL build):
IL 30-31 s, user CPU 226 s; ReadyToRun 28-30 s, 199 s. ~12 % less CPU, first-request load
avg 1.19 s → 1.07-1.11 s, but the suite time is within noise: with tier-up off, what is
left to save is each method's first quick JIT, paid once per process (~20 processes for
~100 sessions). The publish takes 14 s after a code change (1.8 s unchanged), more than
it saves locally. Not pursued for the tests.

**Cold load in production terms**: a fresh process, tiered compilation on, loading a
~70-project solution with `csharp-ls diagnose --solution <file>` (the flag was added for
this; `diagnose` loads the solution and exits, no compilation), after one warm-up run
(OS file cache, restore), alternating builds:

| Run | IL | ReadyToRun |
|---|---|---|
| 1 | 14.3 s | 14.7 s |
| 2 | 16.7 s | 14.2 s |
| 3 | 14.9 s | 14.1 s |

Median 14.9 s vs 14.2 s — at most ~0.5 s, within noise. A load is dominated by MSBuild
design-time builds in BuildHost processes and MSBuild evaluation, not by JIT in the server.
Not measured: the first compilation after the load (first diagnostics, hover), which runs
compiler code in the server and is where ReadyToRun could still help.

**Native AOT** is not an option: the server loads analyzers and source generators —
users' own among them — as assemblies at runtime, which Native AOT can't do; Roslyn's
workspace layer also relies on MEF and reflection.

## Remaining / open

1. ~~Shuffled-order runs, a direct test of a reused process~~ — done: NUnit can't shuffle
   across modules, so session order was varied instead (cap 4: 193 sessions on 12
   processes; 3 and 16 workers), all passing; and a test runs two identical sessions on one
   process, the first leaving German culture and an edited document behind, and checks the
   second sees what the first saw (it fails with the culture reset removed). Request stats
   aren't compared: each periodic debug dump clears them, so they depend on timing.
2. ~~Decide on in-process restore (B)~~ — kept: still worth ~4 s to the suite (see above).
3. ~~Docs~~ — done: `docs/codebase-architecture.md` (test infrastructure: process pool,
   templates, stats, env switches); restore before first load and in-process restore, with
   their CHANGELOG entry, shipped separately in #467.
4. `--debug` out of the process key (per session via `initializationOptions`) would merge
   key families; rare keys cost ~4 processes per run today.
5. ~~A pooled lease whose test failed is checked back in loaded~~ — done: leases wait for
   the test's outcome (an assembly-wide NUnit test action) and are reset if it failed.
6. ~~Slowest tests: source-generator tests, serialized by the global `dotnet build` lock~~ —
   done: generator built once per run, lock dropped (see above).
7. CI: measure on the smaller runners; the cap is 1.5× cores there too.
8. ReadyToRun for users (product): a cold load of a ~70-project solution gains at most
   ~0.5 s (see above) — not worth a second package on that alone. Still open: the first
   compilation after the load (first diagnostics/hover). If shipped: .NET 10 RID-specific
   tool packages (`ToolPackageRuntimeIdentifiers`, with `any` for the IL fallback), ~3×
   larger. Native AOT is out (see above).
9. ~~Run the slowest tests first~~ — not needed once the generator tests got fast.
10. Source generators are ~23 % of server managed CPU; most fixtures don't need the SDK's
    generators, but tests of generated documents do — no cheap switch found.
11. ~~Restored templates for patched fixture variants~~ — done: 33 s → 29-30 s (see above).
12. ~~Re-measure the process cap~~ — done: keep 1.5× cores (see above).
13. ~~Windows: the generator DLL stays locked while loaded (#312)~~ — fixed: the test now
    overwrites the DLL (and names the processes holding it on failure; it was the server),
    and `MSBuildWorkspace`'s `IAnalyzerService` now hands out Roslyn's shared
    shadow-copying loader instead of a plain `AnalyzerAssemblyLoader`. Windows CI passes.
14. Rent waits are still ~150 s summed (p90 2.7 s): the first rents of a fixture wait for its
    boot (load ~1.3 s). Booting popular fixtures early (at assembly setup) would only move
    work while all cores are busy — likely no gain; measure before building.
15. BuildHost: ~240 cold starts per run (MSBuild evaluation of the SDK imports each time).
    Keeping one alive across loads needs non-public Roslyn API (see profiling findings);
    revisit if Roslyn exposes it.
