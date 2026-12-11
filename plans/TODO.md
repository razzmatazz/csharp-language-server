# TODO

## Roslyn-from-SDK runtime loading (architecture question, planning only)

See `plans/roslyn-from-sdk-runtime-loading.md` for the full plan. Tracks whether csharp-ls
should load Roslyn assemblies from the installed .NET SDK at runtime (like it already does for
`Microsoft.Build*` via `MSBuildLocator`) instead of a NuGet-pinned `RoslynPackageVersion`, to
stop future SDK upgrades from silently breaking already-released csharp-ls builds (the
recurring Razor source-generator breakage in `plans/razor-sdk-300-investigation.md` is the
concrete symptom). Not started — gated on trigger criteria in the plan file before even a
spike is scheduled.

## Bump Microsoft.Build.Locator version

## Razor markup support

**Status:** in progress. #437 covers Razor's code document (`Roslyn/Razor.fs`), semantic
tokens for C#, Razor and tag helpers, and tag helper completion, hover, definition, references
and highlights. Left for a follow-up PR: HTML data with markup completion and hover, typing
extras (closing tags, linked editing, folding), and inline JS/CSS colouring.

See `plans/razor-markup-support.md` for the full plan: Razor directives and tag helpers,
HTML completion and hover, and semantic tokens for `.cshtml`, built on the Razor compiler's
`RazorCodeDocument` (in-process, via reflection), moving existing Razor code onto it.

---

## Workspace diagnostics: projects that never report "unchanged"

See `plans/workspace-diagnostics-unchanged-check.md`: `.cshtml` URIs are missing from the
project's document set and shared files ping-pong between projects, so some projects are
recompiled and re-sent in full on every `workspace/diagnostic` poll.

---

## Workspace diagnostics: clean projects are re-checked on every poll

A project with no diagnostics sends no reports, so the client never holds a resultId for it and
`clientHasCurrentProjectVersion` in `Handlers/Diagnostic.fs` is always false: every
`workspace/diagnostic` poll (about every 2 s in VS Code) rebuilds its compilation and reruns
`GetDiagnostics()`, only to send nothing. Invisible in the rpc log, but likely much of the
background CPU on large solutions. Fix idea: cache server-side the project versions
(`projectResultId`) last found clean and skip those projects until the version changes.

---

## JSON-RPC: cancel an outbound call

See `plans/jsonrpc-outbound-call-cancellation.md`: the transport can't cancel a call it sent,
so tests of long-running requests send `$/cancelRequest` by hand.

---

## Workspace diagnostics: hold the poll open until something changes

See `plans/workspace-diagnostics-long-poll.md`: like Roslyn, answer a `workspace/diagnostic` poll
only once the solution changes, and stream only changed reports.

---

## Diagnostics actor

See `plans/diagnostics-actor.md`: wake held `workspace/diagnostic` polls from the server loop,
share one per-document computation between push and pull, then move push and pulls into a
diagnostics actor with a shared cache and content-based resultIds.

---

## Razor folding without waiting for the solution or the generator

See `plans/razor-folding-without-generator.md`: the first `foldingRange` on a `.cshtml` waits
15–23 s for the solution load and the Razor generator; parse the open file on its own instead.

---

## Parity with Microsoft's Roslyn language server

See `plans/roslyn-parity.md`: selection ranges, found by running eglot-csharp's tests against
both servers (go to implementation on a source-generated partial member is done).

---

## Test performance improvements

See `plans/test-performance-improvements.md` for the full plan.

---

## Reduce superfluous inlay hints

See `plans/inlay-hint-reduction.md` for the full plan. Exact suppression rules are still to be
defined during design; the plan file tracks the goal and candidate ideas gathered so far
(e.g. suppressing `var` type hints when the type is already apparent from the initializer).

---

## `completionItem/resolve` crash on sentinel `-1` positions (Neovim et al.)

**Affects:** `completionItem/resolve` when a client sends `"line": -1, "character": -1` in the
echoed `textEdit` field (reproducible with Neovim's built-in LSP client).

### What happens

The server crashes with `-32603 Internal error: JsonSerializationException`. The blame chain is:

1. `Position.Line` / `Position.Character` are typed as `uint32` in Ionide's generated
   `Types.cg.fs` (faithfully following the LSP meta model's `uinteger` primitive).
2. Newtonsoft.Json throws an overflow exception deserializing `-1` into `uint32`.
3. `ErasedUnionConverter.tryReadAllMatchingFields` in Ionide's `JsonUtils.fs` wraps the entire
   `json.ToObject` call in a `with _ -> None` catch-all, so the overflow is silently swallowed.
4. Both union cases of `U2<TextEdit, InsertReplaceEdit>` return `None` → converter throws
   "Could not create an instance of the type 'U2\`2'" → surfaces as `-32603` to the client.

Note: the LSP spec is self-contradictory here — it types the field as `uinteger` but
simultaneously states *"If a line number is negative, it defaults to 0."*

### Recommended fix (short term — no upstream changes needed)

Add a `sanitize: JToken -> JToken` pre-processing step to the `wrapHandler` call for
`completionItem/resolve` in `Server.fs`. The sanitizer walks into `textEdit.range` and clamps
any negative `line`/`character` integers to `0` before deserialization, matching the defaulting
behaviour the spec describes in prose.

See `plans/completion-resolve-textedit-crash.md` for the full design, code sketches, and
discussion of the upstream Option 2 fix (changing Ionide to use `int` instead of `uint32`
and splitting the `try/with` in `tryReadAllMatchingFields`).

## Upstream bug: `memoriseByHash` hash collision in Ionide.LanguageServerProtocol

**Affects:** test ordering in `CSharpLanguageServer.Tests.fsproj`

### Background

`Ionide.LanguageServerProtocol` uses a process-level memoization cache (`UnionInfo.get` in
`OptionConverter.fs`) to avoid re-computing F# union reflection data for each type. The cache is
backed by a `ConcurrentDictionary<int, UnionInfo>` keyed on `Type.GetHashCode()` — **without
ever verifying equality on lookup**:

```fsharp
// Ionide.LanguageServerProtocol/src/OptionConverter.fs
let inline memoriseByHash (f: 'a -> 'b) : 'a -> 'b =
  let d = ConcurrentDictionary<int, 'b>()
  fun key ->
    let hash = key.GetHashCode()
    match d.TryGetValue(hash) with
    | (true, value) -> value          // <-- returns cached value for ANY type with this hash
    | _ ->
      let value = f key
      d.TryAdd(hash, value) |> ignore
      value
```

This is also used for `OptionConverter.canConvert` and `OptionConverter.getInnerType`.

### The failure

When `JsonRpcTests.fs` is compiled before `SourceGeneratorTests.fs` in the `.fsproj`, the two
test modules run in parallel (the assembly is marked `[<Parallelizable(ParallelScope.All)>]`).
`JsonRpcTests.fs` exercises `Newtonsoft.Json` directly with `JObject`/`JToken` types, which
causes those types to be hashed and inserted into the shared `memoriseByHash` caches. Some of
those hashes collide with LSP union types (specifically `U2<Location, Location[]>` — the
`Declaration` type returned by `textDocument/definition`).

When `SourceGeneratorTests.fs` later calls `deserialize<Declaration option>`, `UnionInfo.get`
returns the wrong cached `CaseInfo` for the colliding type, causing a
`JsonSerializationException` server-side, which surfaces in the tests as:

```
Internal error: JsonSerializationException
```

When `SourceGeneratorTests.fs` is compiled first the collision does not occur in practice
because the source generator tests populate the cache with LSP types before the JSON-RPC tests
can insert colliding entries for Newtonsoft types.

### Workaround

Keep `SourceGeneratorTests.fs` before `JsonRpcTests.fs` in the `.fsproj` compile order. This
is the current order and it avoids the collision in practice.

### Proper fix

The fix belongs upstream in `Ionide.LanguageServerProtocol`. `memoriseByHash` should be
replaced with `memorise` (which uses the full `Type` reference as the dictionary key, giving
correct equality semantics) everywhere it is called with `Type` arguments:

- `UnionInfo.get`
- `OptionConverter.canConvert`
- `OptionConverter.getInnerType`
- `ErasedUnionConverter.canConvert`
- `SingleCaseUnionConverter.canConvert`

**Upstream repo:** https://github.com/ionide/Ionide.LanguageServerProtocol

## Upstream `src/JsonRpc`

The `JsonRpc.fs` transport implementation and its companion documentation (`src/JsonRpc/README.md`) are
general-purpose and not specific to `csharp-ls`. They should be extracted and contributed upstream
— either to `Ionide.LanguageServerProtocol` or as a standalone NuGet package — so that other F#
LSP server authors can benefit from the symmetric JSON-RPC 2.0 transport without duplicating it.

**Upstream repo:** https://github.com/ionide/Ionide.LanguageServerProtocol

## Merge `Runtime/RequestScheduling.fs` into `Lsp/Workspace.fs`

### Context

`RequestScheduling.fs` defines `RequestQueue`, `RequestContext`, `RequestMode`,
`RequestInfo`, and `processRequestQueue`. The queue is held as a field on `ServerState`
inside `ServerStateLoop.fs`, and the lifecycle events that advance it
(`EnterRequestContext`, `LeaveRequestContext`, `ProcessRequestQueue`,
`RequestQueueDrained`) are handled in the same state loop alongside all other server
events.

Draining is triggered from the `PeriodicTimerTick` branch of the state loop, which calls
`enterDrainingMode` when a `WorkspaceReloadPending` deadline has passed. The
`RequestQueueDrained` event then performs `workspaceTeardown` and re-enters dispatching
mode. This means the drain/teardown/reinitialise cycle is spread across three locations:
`RequestScheduling.fs`, `ServerStateLoop.fs`, and `WorkspaceFolder.fs`.

### What to do

Move `RequestQueue` ownership and the drain coordination logic into `Lsp/Workspace.fs`
(or `Lsp/WorkspaceFolder.fs`), so the workspace layer directly controls when to freeze
the queue, wait for it to drain, tear itself down, and restart. The state loop would then
delegate queue advancement to a method on the workspace rather than pattern-matching on
scheduling events itself.

### Benefits

- **Simpler state loop** — `ServerState` sheds the `RequestQueue` field and several
  event arms (`EnterRequestContext`, `LeaveRequestContext`, `ProcessRequestQueue`,
  `RequestQueueDrained`). The state loop becomes a thinner orchestrator.
- **Collocated drain/reload logic** — draining before a workspace folder reload, clearing
  `SolutionReadyAwaiters` on teardown (Race 5 in `plans/server-state-improvement.md`),
  and resetting workspace folder state all live in the same module, making the sequencing
  explicit and easier to audit.
- **Simpler startup wiring** — `Lsp/Server.fs` (`configureRpcTransport`) currently
  plumbs `EnterRequestContext` / `LeaveRequestContext` events to the state actor by hand
  inside `wrapHandler`. With the queue owned by the workspace, `wrapHandler` could call
  workspace methods directly.
- **Foundation for the race-condition fixes** in `plans/server-state-improvement.md` —
  the generation-counter fix (Race 1) and the `SolutionReadyAwaiters` teardown fix
  (Race 5) both touch the reload boundary; having queue and workspace in the same scope
  makes those fixes more natural to implement.

### Considerations

- `RequestScheduling.fs` has its own unit-test file (`RequestSchedulingTests.fs`) that
  tests `RequestQueue` directly without a server process. The public API of `RequestQueue`
  should be preserved (or the tests updated) so that isolation is not lost.
- Care is needed around the `ReadOnlyBackground` scheduling mode used by the push-diagnostics
  pipeline (`PushDiagnostics.fs`) — it must continue to never block other requests after
  the refactor.

---

## Abstract and upstream `RequestScheduling.fs`

`RequestScheduling.fs` implements LSP request-queue semantics (read-only vs. read-write
concurrency, per-document and per-workspace locking, cancellation propagation) in a way that is
reusable by any F# LSP server. Before upstreaming, the module should be reviewed for
`csharp-ls`-specific assumptions (e.g. Roslyn `Solution` references) and abstracted over them so
the scheduling logic itself is dependency-free.

**Upstream repo:** https://github.com/ionide/Ionide.LanguageServerProtocol

## Replace Newtonsoft.Json with System.Text.Json for LSP serialization/deserialization

`csharp-ls` currently uses `Newtonsoft.Json` (via `Ionide.LanguageServerProtocol`) for all LSP
message serialization and deserialization. Several bugs in `TODO.md` and `plans/` trace directly
to Newtonsoft quirks (`uint32` overflow, `memoriseByHash` hash collision, `ErasedUnionConverter`
catch-all swallowing errors, etc.).

The goal is to reimplement (or adopt an upstream reimplementation of) the `serialize` /
`deserialize` helpers — and the converters they depend on (`OptionConverter`, `ErasedUnionConverter`,
`SingleCaseUnionConverter`) — using `System.Text.Json` instead of `Newtonsoft.Json`. Key
considerations:

- `System.Text.Json` is already a .NET runtime dependency (no extra NuGet weight).
- F# discriminated-union and option handling requires custom `JsonConverter<'T>` implementations
  equivalent to the existing Ionide converters — these should be written to avoid the
  `memoriseByHash` collision class of bugs (use exact `Type` equality as dictionary key, not hash).
- The `JToken`/`JObject`/`JValue` API surface used in `JsonRpc.fs` and handlers must be replaced
  with `JsonElement` / `JsonDocument` or a thin wrapper.
- The change is best done in a branch that keeps the Newtonsoft path alive behind a compile flag
  until the new path has full test coverage.
- If Ionide upstream adopts `System.Text.Json` first, prefer pulling that in rather than
  maintaining a fork.

**Upstream tracker:** https://github.com/ionide/Ionide.LanguageServerProtocol

## Analyzer support improvements

See `plans/analyzer-support.md` for the full design. Three specific improvements are needed on
top of the base implementation:

### Analyzer-supplied code fixes and other analyzer features

Roslyn analyzers can ship paired `CodeFixProvider` implementations that offer fixes for their
diagnostics (e.g. "add accessibility modifier" for IDE0040, "remove unused member" for IDE0051).
These fixes surface in editors as `textDocument/codeAction` responses. Investigate whether the
current code-action handler already picks them up via the Roslyn host services layer, or whether
it only sees compiler-supplied fixes. If analyzer code fixes are absent, wire them in — the
mechanism is `CodeFixContext` / `ICodeFixProvider.RegisterCodeFixesAsync`, driven by the same
`CompilationWithAnalyzers` diagnostic results used in the diagnostic pipeline. Also check whether
any other analyzer-adjacent features (e.g. `CodeRefactoringProvider`-based refactorings,
`ICodeStyleService` suggestions) are missing and worth adding at the same time.
