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

## Before starting

- How csharp-ls uses the `MSBuildWorkspace` beyond `OpenSolutionAsync` (file watching,
  `LoadMetadataForReferencedProjects`, restore detection in `solutionProjectsNeedingRestore`,
  the reload on project file changes), since a self-driven load replaces it.
- Whether concurrent `MSBuildProjectLoader.LoadProjectInfoAsync` calls work and how many build
  host processes they start.
- A bench for load time: the replay bench already reports `solution loaded after …`.
