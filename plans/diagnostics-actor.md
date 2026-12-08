# Diagnostics actor

## Problem

Diagnostics are computed in three places that have drifted apart:

- `Diagnostic.handle` (`textDocument/diagnostic`): one document, `.cs` or `.cshtml` via
  `workspaceFolderDocumentSemanticModel`, analyzers if enabled, `.cshtml` filter, resultId.
- `processPendingPushDiagnostics` (`Runtime/PushDiagnostics.fs`): the same per-document work,
  copied, with its own Razor lookup, no analyzers on `.cshtml`, and without the generated-code
  and no-location filters.
- `getWorkspaceDiagnosticReports` (`workspace/diagnostic`): per project, with resultIds.

Push is already half an actor, driven through `ServerStateLoop` by three events
(`PushDiagnosticsBacklogUpdate`, `...ProcessPendingDocuments`, `...DocumentDiagnosticsResolution`)
and a `PushDiagnosticsBacklogUpdatePending` flag on every workspace folder.

A held `workspace/diagnostic` poll (`plans/workspace-diagnostics-long-poll.md`) waits in
`waitForWorkspaceChange` by re-reading `context.GetWorkspaceFolderList()` every 500 ms: a poll
inside a long poll, with up to 500 ms extra latency after an edit.

## Plan

### 1. Workspace change awaiters (no actor yet)

Follow the existing `LspWorkspace.ReadyAwaiters` / `ProcessSolutionAwaiters` pattern:

- `LspWorkspace.ChangeAwaiters: list<WorkspaceSnapshot * AsyncReplyChannel<unit>>`, the
  snapshot being each folder's uri and loaded `Solution` instance.
- `RequestContext.AwaitWorkspaceChange(folders)` posts `AwaitWorkspaceChange(snapshot, rc)`;
  reply at once if the workspace already differs, otherwise park it.
- `workspaceChangeAwaitersProcessed` (pure, `Lsp/Workspace.fs`) replies to awaiters whose
  snapshot no longer matches; run it wherever the loop changes the workspace, next to the
  `ProcessSolutionAwaiters` posts. Shutdown and folder teardown reply to all.
- A cancelled request leaves a stale channel, replied to harmlessly on the next change.
- `waitForWorkspaceChange` becomes `do! context.AwaitWorkspaceChange(workspaceFolders)`.

### 2. One per-document computation

New `Lsp/Diagnostics.fs` (after `Workspace.fs`, before `Runtime/`):

- `documentDiagnostics config wf uri : Async<Diagnostic[] option>`;
- `projectDiagnosticsByUri config wf project` (the per-project part of workspace pull);
- `isUserDiagnostic`: generated files, `obj/`, no location, `.cshtml` `#line` rule;
- `projectResultId`.

`Diagnostic.handle` and push both call `documentDiagnostics`; push loses its Razor branch.
Visible change: push clients get analyzer diagnostics on `.cshtml`.

### 3. `DiagnosticsActor` takes over push

A `MailboxProcessor` owning the push backlog. In: `WorkspaceChanged folders` (from the
server loop, via the step 1 hook) and `ConfigChanged`. Out: `publishDiagnostics`, open
documents most recently touched first. Removes the three push events from `ServerStateLoop`
and the per-folder flag.

### 4. Pulls go through the actor

- `DocumentPull (uri, snapshot, reply)` and `WorkspacePoll (knownIds, snapshot, stream, reply)`.
  Requests send their own snapshot, so ordering after a `didChange` stays what the request
  scheduler guarantees today.
- A held poll is a parked reply, released by `WorkspaceChanged`.
- A cache per project version / document shared by push, document pull and workspace pull.
- The actor never compiles in its own loop: it starts jobs and receives results as messages,
  in two lanes: interactive (document pull, push for the active document) and background
  (workspace sweep, one project at a time as now). Work on a superseded solution is dropped.
- `Cancel requestId` drops a parked reply or job; reload and shutdown answer everything.

### 5. Content-based resultIds

With the last diagnostics per file cached, answer `unchanged` when a dependent project
recompiles to the same diagnostics, instead of keying resultIds on the project's dependent
version only.

## Tests

- Step 1: the held-poll tests stay green; a held poll is answered within ~100 ms of a
  `didChange`, and on shutdown.
- Step 2: existing push tests (`testPushDiagnosticsWork`, Razor push tests in
  `DocumentSyncTests.fs`) and pull tests stay green; push and pull return the same
  diagnostics for a `.cshtml`.
- Steps 3–4: actor tests for ordering (pull after `didChange` sees it), cancellation, and
  that a document pull is answered while a background sweep runs.
- Step 5: after an edit that leaves a dependent project's diagnostics unchanged, the next
  poll reports its files `unchanged`.
