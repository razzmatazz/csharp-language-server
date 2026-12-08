# Workspace diagnostics: hold the poll open until something changes

## Findings (2026-12-08, a ~60-project solution with Razor views, VS Code)

From an rpc log and a 60 s `dotnet-trace` while opening/closing a `.cshtml`:

- VS Code re-polls `workspace/diagnostic` 2 s after each poll completes, forever
  (see `plans/workspace-diagnostics-flood.md`). Polls start every ~2.1 s, ~28/min.
- Almost every poll is all-`unchanged`: 556 `$/progress` messages, one item each
  (~228 KB), ~15k messages/min. Server CPU per poll is ~25 ms.
- With timestamps (842 polls): a poll lasts ~194 ms on average, apart from the first full
  pass (~79 s). Client requests keep arriving while a poll streams (215 did), so the poll
  does not block the transport; the cost is constant traffic and CPU, not queueing.
- Server-side latency is fine once warm: `foldingRange` median 16 ms, `documentSymbol`
  3 ms. The process is ~94% idle between polls.

Separate issue, not covered here: the first `foldingRange` on a `.cshtml` takes 15–23 s; see
`plans/razor-folding-without-generator.md`.

## What the spec and other servers do

- LSP 3.17: the workspace request "can be long running"; clients should support partial
  results "to allow servers to keep the request open for a long time. If a server closes a
  workspace diagnostic pull request the client should re-trigger the request." So the
  intended model is a long poll; answering at once is legal but makes the client loop.
- Roslyn (`AbstractPullDiagnosticHandler`, `AbstractWorkspacePullDiagnosticsHandler`):
  computes and streams the reports, then `WaitForChangesAsync` waits until the solution
  changes, an open document's text changes, or a diagnostics refresh is requested, or until
  the request is cancelled. Then it closes the request. The first poll after startup is not
  held. The source gives the reason: clients "will re-open requests as soon as we close
  them, spamming the server."
- Pyright/basedpyright: never closes the request. It streams `full` reports as analysis
  produces them, and closes the old request only when a new one arrives or on shutdown.
- rust-analyzer, gopls, typescript-go, typescript-language-server, FsAutoComplete: no
  workspace diagnostics, so their clients never poll.

We follow Roslyn. Pyright's model needs a streaming client and drops resultIds.

## Plan

### 1. Timestamps in `--rpclog` (done)

Prefix each line with a UTC time and the elapsed ms since the previous line, e.g.
`09:17:03.412 +12ms READ  {...}` (`Program.fs`, `makeRpcLogCallback`). The callback is
called from both the read and the write path, so take a lock around the write.

### 2. Hold the poll until the solution changes

In `handleWorkspaceDiagnostic` (`Handlers/Diagnostic.fs`), compute and stream the reports
as now, then wait before sending the final response:

- Wait only for a poll that carries `previousResultIds`. A first poll (no resultIds) is
  answered at once, as in Roslyn.
- Without a `partialResultToken`, only wait when every report is `unchanged`. Otherwise the
  client would not see new diagnostics until the next change.
- Wait until any workspace folder's `Solution` is a different instance from the one the
  poll used (edit, file change, reload), or the folder list changes. If it already changed
  while the poll ran, answer at once. Check every ~500 ms via
  `context.GetWorkspaceFolderList()`. Switch to a change event if one is added to the
  workspace later.
- On cancellation (`$/cancelRequest`, shutdown), answer at once with what was computed.

This is safe for scheduling: `workspace/diagnostic` is `ReadOnlyBackground`, so it never
blocks other requests or a workspace reload. It also removes the per-poll re-check of
clean projects (`plans/TODO.md`), because nothing is re-checked while idle.

### 3. Stream only changed reports

Send `full` reports via `$/progress` as now; put `unchanged` reports only in the final
response instead of one `$/progress` each. That turns ~556 messages per poll into ~1.

## Tests (`DiagnosticTests.fs`, SDK 10)

- A streaming second poll carrying the current resultIds is still pending after ~2 s, other
  requests are answered meanwhile, it is answered after a `didChange`, and the next poll
  streams the changed document.
- A held poll answers at once when cancelled. The test sends `$/cancelRequest` by hand
  until the transport can cancel calls (`plans/jsonrpc-outbound-call-cancellation.md`).
- An all-`unchanged` streaming poll sends no `$/progress` and lists every document in the
  final response.
- Existing second-poll tests (e.g. `testWorkspaceDiagnosticsReturnUnchangedOnSecondPoll`)
  would now be held; end the hold in them with a `didChange` or a cancel.

## Done when

- Idle VS Code session: no `workspace/diagnostic` traffic between edits in a timestamped
  rpc log.
- After an edit, changed diagnostics arrive in one poll, within ~0.5 s plus compile time.
