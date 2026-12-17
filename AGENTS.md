# AGENTS.md

This project is an F# LSP server (`csharp-ls`). Agents and humans share the same docs —
prefer adding new content under `docs/` and linking here rather than duplicating it.

**Before exploring the codebase, read the Key Docs below.** They cover architecture,
conventions, and test infrastructure in full — reading them first is faster than inferring
the same from source files.

## Setup

See [CONTRIBUTING.md](CONTRIBUTING.md) for prerequisites, build/test commands, code style, and local install.

## Project Structure & Architecture

See [docs/codebase-architecture.md](docs/codebase-architecture.md) for a full walkthrough of:
- Source layout (`src/CSharpLanguageServer/`, `tests/`)
- LSP message handling, request scheduling
- Handler module pattern (`provider`, `registration`, `handle`)
- Test infrastructure (`LspTestClient`, `LspDocumentHandle`, fixtures)
- Checklist for adding a new LSP feature

## Debugging server-side data flow from tests

1. Swap `activateFixture` for `activateFixtureWithLoggingEnabled` in the failing test —
   this forwards server stderr to `Console.Error`.
2. Add `eprintfn "[DEBUG ...]"` calls at points of interest in the server source.
3. Run `dotnet test --filter FullyQualifiedName~<TestName> --logger "console;verbosity=detailed"`
   and read the interleaved `[+NNNms logger]` timeline.
4. Remove the `eprintfn` calls and revert to `activateFixture` when done.

**Read `$/csharp/debugInfo` first** — it's printed to Standard Output of every failing
test that disposed its own client (not pooled `rentFixture` leases), and often pinpoints the problem without any code changes.  Key fields:
`workspace.phase` (`"Uninitialized"` = `initialized` never completed),
`requestQueue.stats` (suspiciously short `avgDurationMs` on a notification = it crashed
silently before doing any work), `workspace.folders` (empty = no solution loaded).

**Notification failures:** notification handlers (`initialized`, `textDocument/didOpen`,
…) have no reply, so a crash sends no wire error. It is logged instead, as
`RPC error: processEvent: handler failed for notification '<method>'` on server stderr.

## Iteration Style

DON'T OVER-THINK SYNTAX OR MINOR DETAILS UPFRONT — make structural changes then let
`dotnet test` drive the fixes.

Always run tests as `dotnet test` (or `dotnet test --filter ...`) — never `dotnet test --no-build`.
The `--no-build` flag skips recompiling the test project, which means type errors in test
code are silently ignored and the stale binary from a previous build is used instead.
There is no meaningful performance win from skipping the build step.

## Code Style & Commit Conventions

See [CONTRIBUTING.md](CONTRIBUTING.md#code-style).

Commit messages should be a short single-line summary — no bullet lists of individual changes.

CHANGELOG.md entries should be as short as possible — ideally one line saying what changed
for the user, followed by the usual `- By @… in <PR link>` line. Leave details to the PR.
Put each entry under the matching `### Added` / `Changed` / `Deprecated` / `Removed` / `Fixed`
/ `Security` subsection of `## [Unreleased]`; the build fails on entries outside one
(see [docs/releasing.md](docs/releasing.md)).

## Plans

Plans live under `plans/` (indexed in `plans/TODO.md`) and are checked in, so keep them
free of references to the private projects they were investigated against: no solution,
project, file or type names from that code, and no local paths (e.g. `~/…` logs). Describe
the setup generically instead ("a ~60-project solution with Razor views").

## Releasing

See [docs/releasing.md](docs/releasing.md): the version comes from the top `CHANGELOG.md`
heading (no `[Unreleased]` above it), tag the release commit with the bare version, then run
the manual `Build` workflow to produce the `.nupkg` artifact.

## Key Docs

| Topic | File |
|-------|------|
| Features & customization | [docs/features.md](docs/features.md) |
| Troubleshooting / `--diagnose` | [docs/troubleshooting.md](docs/troubleshooting.md) |
| JSON-RPC transport internals | [src/JsonRpc/README.md](src/JsonRpc/README.md) |
| Contributing / build / test / code style & commits | [CONTRIBUTING.md](CONTRIBUTING.md) |
| Architecture deep-dive | [docs/codebase-architecture.md](docs/codebase-architecture.md) |
| Releasing a new version | [docs/releasing.md](docs/releasing.md) |
