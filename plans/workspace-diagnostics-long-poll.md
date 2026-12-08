# Workspace diagnostics: hold the poll open while nothing changed

## Findings (2026-12-08, a ~60-project solution with Razor views, VS Code)

From an rpc log and a 60 s `dotnet-trace` while opening/closing a `.cshtml`:

- VS Code re-polls `workspace/diagnostic` 2 s after each poll completes, forever
  (see `plans/workspace-diagnostics-flood.md`). Polls start every ~2.1 s, ~28/min.
- Almost every poll is all-`unchanged`: 556 `$/progress` messages, one item each
  (~228 KB), ~15k messages/min. Server CPU per poll is ~25 ms; the poll lasts 100–700 ms.
- No client request reaches the server while a poll is streaming: `didOpen`/`foldingRange`
  and others queue behind it (up to ~0.7 s).
- Server-side latency is fine: `foldingRange` 2–16 ms, `documentSymbol` 2–41 ms. The
  process is ~94% idle.
- The RPC log has no timestamps, so latency had to be inferred from message order and a
  profiler.

Separate issue, not covered here: the first `foldingRange` on a `.cshtml` takes ~10 s
because it waits for the solution load and the Razor generator run.

## Plan

### 1. Timestamps in `--rpclog` (done)

Prefix each line with a UTC time and the elapsed ms since the previous line, e.g.
`09:17:03.412 +12ms READ  {...}` (`Program.fs`, `makeRpcLogCallback`). The callback is
called from both the read and the write path, so take a lock around the write.

### 2. Hold an all-unchanged poll open

In `handleWorkspaceDiagnostic` (`Handlers/Diagnostic.fs`), if every report in a poll is
`unchanged` (or there are none), don't respond yet:

- Remember the `Solution` instance of each workspace folder used for the poll.
- Every ~500 ms, re-read `context.GetWorkspaceFolderList()`. Once any folder's
  `Solution` is a different instance (edit, file change, reload), or the folder list
  changes, run the poll again and respond.
- On cancellation (`$/cancelRequest`, shutdown), return the unchanged result.

This is safe for scheduling: `workspace/diagnostic` is `ReadOnlyBackground`, so it never
blocks other requests or a workspace reload. It also removes the per-poll re-check of
clean projects (`plans/TODO.md`), because nothing is re-checked while idle.

### 3. Stream only changed reports

Send `full` reports via `$/progress` as now; put `unchanged` reports only in the final
response instead of one `$/progress` each. That turns ~556 messages per poll into ~1.

## Tests (`DiagnosticTests.fs`, SDK 10)

- A second poll carrying the current resultIds is still pending after ~1 s, and completes
  after a `didChange` of a document in the solution.
- A held poll returns when cancelled, and the server keeps answering other requests
  (e.g. `hover`) while it is held.
- An all-`unchanged` poll sends no `$/progress` and lists every document in the final
  response.

## Done when

- Idle VS Code session: no `workspace/diagnostic` traffic between edits in a timestamped
  rpc log.
- After an edit, changed diagnostics arrive in one poll, within ~0.5 s plus compile time.
