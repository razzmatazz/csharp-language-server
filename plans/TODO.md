# TODO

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

## Razor: option to leave HTML out of `.cshtml` semantic tokens (0.31)

`Handlers/SemanticTokens.fs` sends HTML elements as `type`, attributes as `property` and
attribute values as `string`. Clients that colour HTML themselves (Emacs's web-mode, tree-sitter
modes) lose their colours to these: in Emacs, eglot's `face` hides web-mode's `font-lock-face`.
Add a setting (e.g. `csharp.razor.htmlSemanticTokens`, default on) to drop the `html - element`,
`html - attribute` and `html - attribute value` tokens while keeping C#, Razor directives,
comments and tag helpers, so editors like web-mode work as before with 0.31.

---

## Workspace diagnostics: clean projects are re-checked on every poll

A project with no diagnostics sends no reports, so the client never holds a resultId for it and
`clientHasCurrentProjectVersion` in `Handlers/Diagnostic.fs` is always false: every
`workspace/diagnostic` poll (about every 2 s in VS Code) rebuilds its compilation and reruns
`GetDiagnostics()`, only to send nothing. Invisible in the rpc log, but likely much of the
background CPU on large solutions. Fix idea: cache server-side the project versions
(`projectResultId`) last found clean and skip those projects until the version changes.
Step 2 of `plans/interactive-latency-vs-background-diagnostics.md`.

---

## Interactive latency: background diagnostics starve completion

While typing in a large solution, each `workspace/diagnostic` sweep's
`compilation.GetDiagnostics()` floods the ThreadPool (Roslyn's concurrent build) and stalls
the whole server for 1–2 s every few seconds; completion p90 is ~850 ms instead of ~250 ms.
See `plans/interactive-latency-vs-background-diagnostics.md`: per-document units, parallel
when idle and cancelled on interactive work, skip unchanged clean projects, defer the first
sweep after startup.

---

## JSON-RPC transport rework

See `plans/jsonrpc-transport-rework.md`: the transport reads and writes frames through channels
instead of streams, with buffered framing; fixes shutdown not flushing writes, bad
`Content-Length` treated as EOF, read errors spinning, strict header parsing, silent
notification handler failures and a quadratic write queue; lets a process carry several
sessions on the same streams (needed for reusing server processes in tests, #454).

---

## JSON-RPC: cancel an outbound call

See `plans/jsonrpc-outbound-call-cancellation.md`: the transport can't cancel a call it sent,
so tests of long-running requests send `$/cancelRequest` by hand.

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
