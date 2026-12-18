# Faster Solution Load

Requests sent while the solution loads wait for all of it: on a ~57-project solution with
Razor views that is ~15 s at every start, with no answer even for requests that need only
the open file's text (see step 6 of `plans/interactive-latency-vs-background-diagnostics.md`).

## Where the time goes

Measured from the `ProjectLoadProgress` events `MSBuildWorkspace.OpenSolutionAsync` reports
(`SolutionLoadProgressObserver` in `Roslyn/Solution.fs` uses only `Resolve` for the progress
percentage; logging every operation with its `ElapsedTime` gave this):

| step | projects | total | median per project | slowest |
|---|---|---|---|---|
| MSBuild evaluation | 57 | 2.9 s | 41 ms | 0.3 s |
| design-time build | 57 | 9.5 s | 132 ms | 0.8 s |
| resolve references | 59 | (mostly waiting) | 0 ms | 2.1 s |

- Projects load strictly one after another: no two design-time builds ever overlap.
  Evaluation plus build is ~12.4 s of the ~12.8 s between the first and last progress event.
- No project dominates (slowest build 0.8 s): it is ~57 × ~220 ms in sequence.
- The remaining ~1.5 s is starting the build host before the first project and building the
  `Solution` after the last.

## Why it is sequential

`MSBuildWorkspace` is Roslyn's general-purpose loading API, written for simplicity and
determinism:

- `MSBuildProjectLoader.Worker.LoadAsync` loops over the projects and awaits each one's
  `LoadProjectInfosFromPathAsync` before the next; referenced projects load depth-first
  inside that chain.
- `BuildHostProcessManager` keeps one build host process per kind
  (`Dictionary<BuildHostProcessKind, BuildHostProcess>`), and the loader creates it without
  `maxNodeCount`, so MSBuild builds on one node.

Roslyn's language server does not use it. Its `LanguageServerProjectLoader`:

- runs `MaxNodeCount = Math.Max(Environment.ProcessorCount / 2, 1)` workers in parallel
  over a priority queue of projects ("Don't overload the machine, so leave some CPU cores
  open"), sharing a `BuildHostProcessManager` created with the same `maxNodeCount`;
- caches project info: each project is first a `LoadFromCache` work item, and when the
  cached info applies, the design-time build is demoted to a background refresh
  (`ProjectReloadPriority.BackgroundRefresh`).

## Options

1. **Load projects in parallel.** csharp-ls would drive the load itself instead of
   `OpenSolutionAsync`, and build the `Solution` from the `ProjectInfo`s:
   - the public `MSBuildProjectLoader.LoadProjectInfoAsync` per project, concurrently;
     each call probably starts its own build host (more memory, but parallel); or
   - Roslyn's internal `BuildHostProcessManager` with `maxNodeCount`, by reflection, as
     Roslyn's language server does.

   With half the cores, ~12 s might become ~3–4 s on the solution above, if the build host
   is not the bottleneck. Measure first.
2. **Cache project info between sessions** (files, references, options per project): apply
   it at startup in well under a second, then re-run design-time builds in the background
   and reload only projects whose inputs changed. The largest win on restart (~15 s → ~1 s),
   and the most complex: invalidation has to be right. Builds on 1, which already assembles
   the `Solution` from `ProjectInfo`s.
3. **The open document's project first.** No shorter in total, but the file being looked at
   works once its project and references are in. Needs control of the load order, so it
   comes with 1.

Separately, syntax-only requests (document symbols, folding and selection ranges, code
lens positions, formatting) could be answered during the load from a standalone parse of
the open document.

## Findings (Roslyn 5.12)

What csharp-ls needs from the `MSBuildWorkspace`:

- Only the `Solution`. The workspace object is kept just to be disposed: csharp-ls holds the
  `Solution` as an immutable value, never calls `TryApplyChanges` and doesn't use the
  workspace's events or file watching. Reloads on `.csproj`/`.sln(x)` changes are csharp-ls's
  own (`Handlers/Workspace.fs`), and restore detection (`solutionProjectsNeedingRestore`) only
  reads the `Solution`.
- `OpenSolutionAsync` is `loader.LoadSolutionInfoAsync`, then `OnSolutionAdded` and
  `UpdateReferencesAfterAdd()` (protected: a small `Workspace` subclass can call it).
  `LoadSolutionInfoAsync` also sets `SolutionDir` in the global properties.

Why the public API can't be parallelised from outside:

- Each `MSBuildProjectLoader.LoadProjectInfoAsync` call creates its own
  `BuildHostProcessManager`, i.e. its own build host process, and loads the transitive
  references again. The `ProjectMap` that would share them is a plain `Dictionary`, not safe
  across concurrent calls. Concurrent calls would duplicate work and leave project ids to
  stitch together.

How Roslyn's language server loads:

- One `BuildHostProcessManager` with `maxNodeCount = ProcessorCount / 2`, and that many
  workers calling `LoadProjectFileAsync` / `GetProjectFileInfosAsync` concurrently on the same
  build host (which queues them with `BuildManager.PendBuildRequest`, `MaxNodeCount` set).
- Results go through its own project system (`ProjectSystemProjectFactory`), not
  `MSBuildProjectLoader`: too much internal code to borrow.
- Priorities: cached state, then projects the user waits on (opened files), then regular
  loads, then background refreshes. A newer `OnDemandProjectLoader` loads an opened file's
  projects on demand.
- The cache is `.lscache` files written by real builds that opt in (`EnableProjectDataOnBuild`,
  Roslyn's `src/ProjectData`); applied first, the design-time build then runs as a background
  refresh. For csharp-ls, a snapshot of its own written after each design-time build is more
  practical than relying on opted-in builds.

## Approach: parallel design-time builds behind Roslyn's own loader

Roslyn's Hot Reload workspace (`HotReloadMSBuildWorkspace`) calls the internal
`MSBuildProjectLoader.LoadInfosAsync(paths, IProjectFileInfoProvider, projectMap, …)` with a
provider of its own. All the pieces exist in 5.12: `BuildHostProcessManager(…, maxNodeCount,
…)`, `BuildHostProjectFileInfoProvider`, `IProjectFileInfoProvider`, `LoadInfosAsync`.

1. By reflection, one `BuildHostProcessManager` with `maxNodeCount = ProcessorCount / 2` and
   Roslyn's `BuildHostProjectFileInfoProvider` over it (progress and diagnostics unchanged).
2. A prefetching provider around it (`DispatchProxy`, the interface is internal): starts the
   design-time builds of all solution projects at once, capped at the node count, and hands
   the `Worker` the running task when it asks; projects outside the solution go straight to
   the inner provider.
3. `LoadInfosAsync` with all project paths: Roslyn's sequential `Worker` still builds the
   `ProjectInfo`s and resolves references as today, but finds each build done or under way.
4. `SolutionInfo` into a small `Workspace` subclass, then `UpdateReferencesAfterAdd()`.

The reflection is four internal types or members; reference resolution, multi-targeting,
Razor and analyzers stay Roslyn's. Tests that load fixture solutions catch breakage on a
Roslyn upgrade. The cache (option 2) builds on this: hand the `Worker` cached results at
startup, refresh in the background.

The load time is measured on the replay bench, which reports `solution loaded after …`.

## Results: parallel design-time builds (done)

`Roslyn/Load.fs` (`loadSolution`, `loadProjects`) replaces `MSBuildWorkspace` for both the
solution load and the load of project files without a solution, with 5 builds at a time on a
10-core machine. Two details the reflection needed: the internal interface is implemented by a
subclass emitted at runtime over a generic F# base class (`DispatchProxy` failed: its generated
method body names the internal `ProjectFileInfo` type, which the runtime refused), and the
emitted assembly needs access to Roslyn's `…MSBuild.Contracts` assembly too, where
`ProjectFileInfo` lives.

Time from `initialized` to `Loaded` on the ~57-project solution above (Release builds,
alternating runs; s):

| build | runs |
|---|---|
| before (`MSBuildWorkspace`) | 14.8, 14.3, 14.6, 14.7 |
| parallel design-time builds | 7.9, 7.7, 7.8, 8.1 |

The loaded solution is the same: per project (59, with the multi-targeted ones), the same
documents, project and metadata references, analyzers and options as before.

What may limit it further, to measure next:

- The node count: half the cores, after Roslyn's language server; `ProcessorCount` is worth a
  try.
- Fixed costs: starting the build host, assembling the `Solution`, and the `Worker` resolving
  references one project at a time (cheap once the builds are done).
- The longest design-time builds and how the projects pack into the slots: log each
  operation's `ElapsedTime` from the progress events.
- The design-time builds themselves: only the cache (option 2) avoids them at startup.
