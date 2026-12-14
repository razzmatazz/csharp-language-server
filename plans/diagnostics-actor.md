# Diagnostics actor

## Status

Done: step 0 (except 0.6, moved to `document-versions.md` 3a, and the 0.8 follow-up), step 1
(held polls released by events), step 2 (`Roslyn/Diagnostics.fs`), step 3 (push in its own
loop, `Runtime/DiagnosticsLoop.fs`), step 4 (pulls through the same loop; its result cache
moved to step 5). Next: step 5.

## Starting point

Diagnostics went out two ways that shared only `Roslyn/Analyzers.fs` (and its
`AnalyzerDiagnosticsCache`, one analyzer run per solution snapshot and project):

- **Pull** (`Handlers/Diagnostic.fs`): `textDocument/diagnostic` per document;
  `workspace/diagnostic` sweeps projects one at a time, with resultIds, and holds the poll in
  `waitForWorkspaceChange`, which re-reads the folder list every 500 ms.
- **Push** (`Runtime/PushDiagnostics.fs`), only for clients without pull support. A
  single-worker queue spread over `ServerStateLoop`: doc open/close/touch sets a per-folder
  flag → `PushDiagnosticsBacklogUpdate` (after every request) rebuilds the backlog → a 250 ms
  timer tick and each finished document post `ProcessPendingDocuments` → one `StartChild` job
  → `DocumentDiagnosticsResolution` publishes.

The per-document work (semantic model → analyzers or compiler only → convert → filter) is
written three times, and the copies have drifted: push skips the `.cshtml` and generated-code
filters, and runs no analyzers on `.cshtml`.

## Problems

1. **Push can stall for good.** If the job throws or is cancelled, no resolution is posted,
   `CurrentDocTask` stays `Some`, and nothing is pushed again.
2. **Razor push blocks the server loop.** Its branch runs inside the event handler, not in the
   job.
3. **Stale pushes.** Jobs aren't cancelled when their document changes, and `Version` is
   always `None`, though `OpenDocs` has it.
4. **`.Value` on options inside the loop** (`wf.Value`, `uriToPath … _.Value`): an exception
   stops the whole server loop, since `serverEventLoop` logs and re-raises it.
5. **Polling instead of events.** The 250 ms push tick and the 500 ms held-poll check both
   wait for "workspace changed", which the loop already knows when it happens.
6. **Push stops after a reload**, because the reload forgets open documents. Not a diagnostics
   problem: moved to `document-versions.md` problem 2 / step 3a.
7. **Doc drift:** `docs/codebase-architecture.md` says `concurrentAnalysis = false` and
   doesn't mention the cache.
8. **Any exception in the server loop stops the server.** `serverEventLoop` re-raises, so one
   failing event handler takes everything down. Not diagnostics-specific.
9. **Push misses most solution changes.** Only doc open/close/touch trigger a push, so open
   documents keep stale diagnostics after a disk change, a generator rerun on save, or an
   `analyzersEnabled` toggle, until the next edit. Fixed by step 3.

## Steps

Each numbered step is its own PR; tests stay green after each one. A test listed under a
substep is written with it.

### 0. Quick fixes in place

- 0.1 **Done.** Wrap the push job in `try/with` that always posts a resolution, `Error`
  included (fixes 1). Cancellation isn't caught by `try/with`: 0.4 handles it. No test: a job
  can't be made to throw through LSP, and a fault-injection setting isn't worth adding for it.
- 0.2 **Done.** Move the Razor branch into the `StartChild` job (fixes 2): push's per-document
  work is now `documentDiagnostics` and `razorDocumentDiagnostics` in `PushDiagnostics.fs`,
  and `processPendingPushDiagnostics` only pops the backlog and starts the job.
- 0.3 **Done.** Send the open document's version from `OpenDocs`, read from the same snapshot the job
  ran on (fixes 3). Test: a push carries the document version.
- 0.4 **Done.** Cancel the job when its document changes: keep a `CancellationTokenSource` next
  to `CurrentDocTask` (fixes 3). The backlog update cancels it when the document's version moved
  on or it closed; `Async.TryCancelled` posts the resolution for a cancelled job. No test: a
  cancelled job leaves nothing a test client can see apart from timing.
- 0.5 **Done.** Turn the `.Value`s in `processPendingPushDiagnostics` into matches
  (fixes 4).
- 0.6 Moved: `document-versions.md` step 3a.
- 0.7 **Done.** Fix `docs/codebase-architecture.md`: `concurrentAnalysis = true`, the
  `AnalyzerDiagnosticsCache`, no `ct` argument (fixes 7).
- 0.8 Follow-up, outside this plan (fixes 8): decide whether `serverEventLoop` should log and
  keep the previous state instead of re-raising, so one bad event can't stop the server.

### 1. Event-driven wake-up for held polls — done

- 1.1 **Done.** `LspWorkspace.ChangeAwaiters: (LspWorkspaceSnapshot * TaskCompletionSource) list`,
  a snapshot being each folder's uri and `Solution` instance. A `TaskCompletionSource`, not an
  `AsyncReplyChannel`: waiting on `PostAndAsyncReply` can't be cancelled, and a held poll must be.
- 1.2 **Done.** `AwaitWorkspaceChange(snapshot, tcs)` in `ServerEvent` parks the awaiter.
- 1.3 **Done.** `workspaceChangeAwaitersProcessed` (`Lsp/Workspace.fs`) releases awaiters whose
  snapshot is stale. Called once after every event in `serverEventLoop` instead of at each place
  that changes the workspace, so none can be missed; this also releases an awaiter that is
  already stale when it arrives.
  `workspaceSnapshotIsCurrent current snapshot` compares two snapshots, so the actor (step 3)
  can reuse it with the snapshots it is sent.
- 1.4 **Done.** Teardown releases all awaiters. A cancelled request's awaiter stays parked
  until the next change, which is harmless.
- 1.5 **Done.** `RequestContext.AwaitWorkspaceChange folders` replaces `waitForWorkspaceChange`
  and its 500 ms loop.
- No new tests: the existing held-poll tests cover holding, release on change and
  cancellation; a latency assertion would be timing-dependent.

### 2. One per-document computation — done

- 2.1 **Done.** `Roslyn/Analyzers.fs` became `Roslyn/Diagnostics.fs`, which now holds all of
  the computation: analyzer cache and runs, per-document and per-project diagnostics,
  resultIds. Its functions take Roslyn values (`Project`, `SemanticModel`, the cache, a
  `pathToUri`), not `wf`, so it compiles before `Lsp/`; push and pull each look up the
  semantic model and project from `wf` (~5 lines each).
- 2.2 **Done.** `diagnosticsProjectResultId`.
- 2.3 **Done, narrower than planned.** The generated / `obj/` / no-location filter stays
  workspace-sweep only. Applying it to documents would hide all diagnostics of a document the
  user opened from `obj/` or a generated file. Also, the `.cshtml` own-file check compares
  the client's URI with one rebuilt from the path (`document-versions.md` problem 3), so
  extending it to `.cs` would drop everything for paths with spaces.
- 2.4 **Done.** `diagnosticsForDocument`: analyzers when enabled and the project is known
  (not for `.cshtml`: a `.cshtml` has no `Document`, so push and pull both give compiler
  diagnostics only, as before), `.cshtml` own-file filter.
- 2.5, 2.6 **Done.** Document pull and the push job call it; push's own two functions are gone.
- 2.7 **Done.** `diagnosticsForProjectByUri`: compile, analyzers, filter, group by uri.
- No visible change, contrary to the earlier note: push and pull already computed the same
  document diagnostics (pull has no analyzers on `.cshtml` either). No new tests: existing
  push, pull, Razor and analyzer tests cover both paths.

### 3. Actor owns push — done

Push is spread over `ServerState` (`PushDiagnosticsState`), a per-folder flag
(`PushDiagnosticsBacklogUpdatePending`, set by doc open/close/touch), three server events, the
250 ms timer and the backlog rebuild after every request. Because only open/close/touch set the
flag, open documents are not re-pushed when a file changes on disk, source generators rerun on
save, or `analyzersEnabled` is toggled (problem 9).

- 3.1 **Done.** `Runtime/PushDiagnostics.fs` became `Runtime/DiagnosticsLoop.fs` (alongside
  `ServerStateLoop.fs`, named for step 4 already): a `MailboxProcessor` owning the backlog, the
  current job (uri, version, cancellation), config, client capabilities and the LSP client.
- 3.2, 3.3 **Done, simplified:** one message, `InputsChanged` (workspace, config, client
  capabilities, LSP client), posted by step 1's per-event check in `serverEventLoop` whenever any
  of them changed; plus `JobDone` and `QueryDebugInfo`. No per-handler forwarding, no flag.
- 3.4 **Done.** Re-push rule: a folder whose `Solution` changed (edit, disk change, generator rerun,
  reload) queues all its open documents, most recently touched first; a config change queues
  all. The running job is cancelled only if its own document's version changed or it closed.
- 3.5 **Done.** No timer: the next job starts when the previous one reports `JobDone`, or on a change while
  idle. Jobs compute off the actor's loop, as now.
- 3.6 **Done.** The server loop starts the loop on `ServerStarted` and keeps it in `ServerState`;
  after shutdown there is no client, so it stops pushing; `$/csharp/debugInfo` shows its backlog length and current job.
- 3.7 **Done.** Removed: `PushDiagnosticsState`, the three push events, the timer's push call, and the flag
  (`WorkspaceFolder.fs`, `Workspace.fs`, `DebugInfo.fs`).
- Tests: existing push tests stay green (`testPushDiagnosticsWork`, analyzer and Razor push).
  New (failed before): `testPushDiagnosticsAreResentWhenAnalyzersAreEnabled` and
  `testPushDiagnosticsAreResentWhenAnotherFileChangesOnDisk`. Problem 9 fixed.

### 4. Pulls go through the loop — done

Pulls computed inside their requests and nothing coordinated them: a document pull ran
alongside a sweep, and overlapping polls each swept separately.

- 4.1 **Done.** `DocumentPull`: the request sends its own folder, so ordering after a
  `didChange` stays what the request scheduler guarantees.
- 4.2 **Done.** `WorkspaceSweep`: the sweep (moved from `Handlers/Diagnostic.fs`) runs as a job,
  sending each report to the request's `Stream` as it is made, and returns them all. The
  handler still decides about holding and builds the response.
- 4.3 **Done.** `AwaitWorkspaceChange` parks a reply in the loop, answered on the
  `InputsChanged` that makes its snapshot stale (`workspaceSnapshotIsCurrent`), or at once if it
  already is. Step 1's `ChangeAwaiters`, server event and `workspaceChangeAwaitersProcessed` are
  gone. Requests reach the loop through `RequestContext` closures, which keeps the compile order.
- 4.4 **Done, as two lanes where the sweep yields.** Interactive: document pulls, each a job of
  its own (concurrent, as before), and the push job. Background: one sweep at a time, the rest
  queued. Before each project the sweep asks the loop (`SweepYield`) and waits until the
  interactive lane is idle, so a pull never waits behind more than the project already running.
- 4.5 **Done, for sweeps.** A sweep whose snapshot goes stale is cancelled and answered with
  the reports so far; the held-poll check then answers at once and the client polls again.
  Document pulls aren't dropped: they are short, and the client asked about that snapshot.
- 4.6 **Done.** Every job runs with a token linked to its request's, and reports back exactly
  once (`runJob`, a task continuation, so even a job cancelled before it starts). A cancelled
  held poll is removed via its token's registration. A reload makes every snapshot stale;
  shutdown (no client) answers all held polls and cancels the sweep.
- 4.7 Moved to step 5: a cache keyed by resultId returns stale diagnostics after a save reruns
  source generators, which leaves the project's dependent version unchanged.
- `$/csharp/debugInfo`: `diagnosticsLoop` (was `pushDiagnostics`) also shows running document
  pulls, the sweep, queued sweeps and held polls.
- Tests: existing pull, held-poll (including cancellation) and push tests stay green. New:
  `diagnostics pulled before a save are not reused after the save reruns generators`, a guard
  for the cache in step 5. Not written: a document pull answered during a sweep, which can't be
  made deterministic without a way to slow a sweep down.

### 5. Content-based resultIds

- 5.0 (was 4.7) Cache the last result per document and per project, shared by push, document
  pull and workspace pull. Not keyed by the project's dependent version alone: a save that
  reruns source generators doesn't change it (`SourceGeneratorTests`, "diagnostics pulled
  before a save …"). The current resultId has the same flaw: after such a save, a client holding
  it is told `unchanged`.
- 5.1 Keep each file's last reported diagnostics in the 5.0 cache.
- 5.2 Derive the resultId from those diagnostics instead of the project's dependent version
  alone.
- 5.3 Report `unchanged` when a dependent project recompiles to the same diagnostics.
- Tests: an edit that leaves a dependent project's diagnostics unchanged makes the next poll
  report its files `unchanged`.
