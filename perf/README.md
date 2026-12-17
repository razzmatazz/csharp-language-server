# Performance benches

| Bench | What it measures |
|---|---|
| [Scenario harness](#scenario-harness) (`CSharpLanguageServer.Perf`) | Scripted editor scenarios (typing, navigation, workspace diagnostics, …), A/B compared between builds, with profiling |
| [rpclog replay](replay/README.md) (`replay/`) | A recorded editor session replayed with its original timing: interactive latency while background diagnostics run |

`build-snapshot.sh` builds a fixed Release copy of the server for either bench.

## Scenario harness

Drives a Release build of csharp-ls over stdio the way an editor does, against a real
solution, and measures what a user waits for. It compares two builds run against the same
solution (A/B), and uses [perfectionist](#profiling) to find where the time and allocations go.

An F# console project (`CSharpLanguageServer.Perf`), kept out of the solution so it does not
slow the server build. Linux only: `/proc` is read for CPU and memory.

```sh
alias bench='dotnet run --project perf/CSharpLanguageServer.Perf -c Release --'
bench --help
```

### Files

| File | What it does |
|---|---|
| `CSharpLanguageServer.Perf/Program.fs` | CLI: `run`, `compare`, `profile`, `analyze` |
| `CSharpLanguageServer.Perf/Scenarios.fs` | The editor scenarios and the response digests |
| `CSharpLanguageServer.Perf/LspClient.fs` | Minimal stdio LSP client |
| `CSharpLanguageServer.Perf/Bench.fs` | Server start-up and the `run` command |
| `CSharpLanguageServer.Perf/Compare.fs` | The `compare` command and its statistics |
| `CSharpLanguageServer.Perf/Profile.fs` | The `profile` and `analyze` commands |
| `CSharpLanguageServer.Perf/ProcStats.fs` | CPU and memory of the server's process tree |
| `CSharpLanguageServer.Perf/Json.fs` | JSON helpers |
| `build-snapshot.sh` | Build Release and copy the output to a fixed folder |

### Workload

A workload is a JSON file describing a restored solution and where in it each scenario
works. Keep workload files for private code out of this repository.

```json
{
  "name": "my-solution@<commit>",
  "root": "/abs/path/to/checkout",
  "solution": "My.slnx",
  "typing": {
    "file": "src/Api/Controllers/OrdersController.cs",
    "anchor": "a line, unique in the file, that the statement is typed above",
    "text": "var probe = request.Name.Trim();"
  },
  "openFiles": ["src/..."],
  "navigationFiles": ["src/..."],
  "navigationSamplesPerFile": 12,
  "symbolQueries": ["Order", "Repository"],
  "crossProjectEdit": {
    "file": "src/Shared/Models/Order.cs",
    "anchor": "a line, unique in the file, the insert goes above",
    "insert": "    public string? PerfProbe { get; set; }",
    "dependents": ["files in projects that reference the edited one"]
  },
  "largeFile": "src/.../SomeGeneratedClient.cs"
}
```

Pin the checkout to a commit (a detached git worktree) and run `dotnet restore` on it first.

### Scenarios

Each run starts a fresh server, initializes it, opens `typing.file` and pulls its
diagnostics, which is what makes csharp-ls load the solution. That start-up is timed as
`setup: solution_load_ms` and `setup: first_diagnostic_ms` in every scenario. The scenario
then runs its measured rounds.

| Scenario | Measured round |
|---|---|
| `load` | Nothing: start-up metrics only |
| `open-burst` | Open each of `openFiles` and send documentSymbol, foldingRange, semanticTokens, codeLens, inlayHint and diagnostic at once |
| `typing` | Type `typing.text` one keystroke at a time: completion (and resolve), signature help, and diagnostics and semantic tokens at word boundaries; then undo, save and pull diagnostics again |
| `navigation` | hover, definition, documentHighlight, references and implementation at evenly spaced identifiers of `navigationFiles` |
| `workspace-diagnostics` | A full `workspace/diagnostic` poll, then a poll sending every resultId back |
| `workspace-diagnostics-analyzers` | The same with analyzers enabled |
| `workspace-symbol` | `workspace/symbol` for every prefix of each query |
| `cross-project-edit` | Insert a member into a shared project, pull diagnostics in its dependents, undo, save, pull again |
| `large-file` | Whole-document requests on `largeFile` |

Ops from a scenario's first round are recorded as `first:<op>`, which is first use after
the load with caches cold. Later rounds are recorded as `<op>`, the steady state.

Per run the harness records each op's latencies, the wall time and CPU time of the measured
rounds (the server and its child processes, such as the MSBuild build host), and peak RSS. It also stores a
digest of every response with `resultId` and `data` removed and lists of objects sorted, so
`compare` can show that a change left the answers unchanged. Set `PERF_DUMP_RESPONSES=<dir>`
to also write every response, one file per op, and diff two builds' answers.

### A/B comparison

```sh
P=/path/to/private/perf-dir
perf/build-snapshot.sh baseline $P/builds <worktree-at-base-commit>
perf/build-snapshot.sh my-change $P/builds          # this checkout

bench run --workload $P/workload.json \
  --server baseline=$P/builds/baseline --server my-change=$P/builds/my-change \
  --scenarios typing,navigation --reps 5 --out $P/results/my-change.json

bench compare $P/results/my-change.json --base baseline --cand my-change
```

Runs alternate between builds in ABBA order. `compare` prints, per metric, the medians, the
change, a bootstrap 95% interval of the ratio of medians, and a Mann-Whitney p-value. It
marks a change *faster* or *slower* only when p < 0.05 and the change is at least 3%. With 5
reps per build the smallest possible p is 0.008.

Before trusting a difference, run the baseline against itself (`--server a=... --server b=...`
on the same build) to see how much the metrics move by chance on the machine.

### Profiling

```sh
bench profile --workload $P/workload.json --server $P/builds/baseline \
  --scenario typing --duration 40 --out $P/profiles/typing-baseline
```

This starts the server and runs the scenario setup. It then runs
`perfectionist attach <pid> -d 40s` and repeats the scenario's rounds until the capture ends.
The trace is written as `trace.nettrace`, alongside JSON and markdown output from perfectionist's
`hotspots`, `allocations` (by type and by stack), `gc`, `contention`, `exceptions`, `blocking`,
`async` and `report`. For `load` the capture starts as soon as the server process exists.

`perfectionist diff <before.nettrace> <after.nettrace>` shows how each method's CPU time changed
between two profiles.

### Method

1. Profile the scenario and read the hotspots and allocations: they say where to look.
2. Make one change. Snapshot it.
3. A/B it against the previous accepted build on the scenarios it should affect, plus one it
   should not.
4. Keep it only if `compare` shows a significant improvement, no significant regression,
   no new errors, and `dotnet test` passes. Response digests must match, unless the change
   alters answers on purpose. Then dump the responses of both builds and check that only the
   intended answers changed.
