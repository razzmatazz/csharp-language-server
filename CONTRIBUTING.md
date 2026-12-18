# Contributing

## Prerequisites

- [.NET 11 SDK](https://dotnet.microsoft.com/en-us/download) (version 11.0.100 or later,
  as specified in `global.json`)

## Build

```
dotnet build
```

## Nix development environment

Enter the reproducible development shell with:

```
nix develop
```

The regular `dotnet build` workflow does not require a Nix build. Build the Nix package when
you need to verify or produce the packaged application:

```
nix build .#csharp-ls
```

After changing NuGet dependencies, update the Nix dependency lock with:

```
nix run .#update-deps
```

## Run tests

```
dotnet test
```

`dotnet test` will build the project automatically before running the tests.
To run only the unit tests (request scheduling, JSON-RPC transport, etc.) without starting
a server process, filter by category:

```
dotnet test --filter "FullyQualifiedName~RequestScheduling|FullyQualifiedName~JsonRpc|FullyQualifiedName~ProgressReporter"
```

## Test Guidelines

Inside `async {}` handler lambdas passed to the transport or scheduler, never use
blocking calls (`mre.Wait()`, `Async.RunSynchronously`, `task.Result`, `Thread.Sleep`).
They starve the thread pool and deadlock the `MailboxProcessor` event loop.
Use async equivalents (`Async.AwaitWaitHandle`, `let!`, `Async.AwaitTask`, `Async.Sleep`) instead.
This restriction does not apply to the test body itself, which runs on a dedicated thread.

## Code Style

- **Language is F#**, not C#. File order in `.fsproj` matters — new files must be inserted at the correct position.
- Every handler in `Handlers/` must export `provider`, `registration`, and `handle`, and return `Async<LspResult<'T> * LspWorkspaceUpdate>`.
- Prefix a module's functions with the module's name where possible, so a call site shows where a function lives: `workspaceFolderDocument` in `Lsp/WorkspaceFolder.fs`, `solutionFindReferences` in `Roslyn/Solution.fs`. Put a function in the module of the value it works on, not of its caller.
- Tag every handler with the correct `RequestMode` (`ReadOnly`, `ReadWrite`, or `ReadOnlyBackground`) when registering in `Lsp/Server.fs`.
- Test functions use top-level `[<Test>]` let bindings inside a module — not `[<TestFixture>]` classes.
- Formatter: **Fantomas** (declared in `.config/dotnet-tools.json`). Set up with `dotnet tool restore`, then run on any F# files you modify before committing:
  ```
  dotnet fantomas <file-or-dir>
  ```

## Git Hooks

A pre-commit hook (`.githooks/pre-commit`) runs `dotnet fantomas --check` on staged F#
files and blocks the commit if any aren't formatted. Opt in once per clone with:

```
git config core.hooksPath .githooks
```

Requires `dotnet tool restore` to have been run at least once. Skip it for a single
commit with `git commit --no-verify`.

## Commit Messages

Use [Conventional Commits](https://www.conventionalcommits.org/) style:

```
<type>(<scope>): <short summary>
```

Examples:

```
feat(hover): include XML doc summary for property symbols
fix(completion): avoid NullReferenceException on empty import list
refactor(diagnostics): extract analyzer helper into Roslyn/Analyzers.fs
test(codeaction): add integration test for organize-imports action
docs(contributing): add conventional commits guidance
chore(deps): bump Fantomas to 7.0.3
```

## Install locally

```
dotnet pack src/CSharpLanguageServer
dotnet tool install --global --add-source src/CSharpLanguageServer/nupkg csharp-ls
```
