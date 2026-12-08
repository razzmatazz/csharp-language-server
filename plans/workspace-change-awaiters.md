# Workspace change awaiters: wake a held poll from the server loop

## Problem

A held `workspace/diagnostic` poll (`plans/workspace-diagnostics-long-poll.md`) waits for the
solution to change in `waitForWorkspaceChange` (`Handlers/Diagnostic.fs`): every 500 ms it
re-reads `context.GetWorkspaceFolderList()` and compares each folder's `Solution` instance
with the one the poll used. That is a poll inside a long poll: up to 500 ms of extra latency
after an edit, and a server-loop round trip every 500 ms per held request.

The server loop already knows when the workspace changes, since it applies every update,
and it already parks reply channels for a similar case: `LspWorkspace.ReadyAwaiters`, released
by `ProcessSolutionAwaiters` / `workspaceReadyAwaitersProcessed` (`Lsp/Workspace.fs`) once a
folder finishes loading.

## Plan

1. `LspWorkspace.ChangeAwaiters: list<WorkspaceSnapshot * AsyncReplyChannel<unit>>`, where
   the snapshot is each folder's uri and loaded `Solution` instance.
2. `RequestContext.AwaitWorkspaceChange(folders)` posts `AwaitWorkspaceChange(snapshot, rc)`
   to the server loop. If the workspace already differs from the snapshot (it changed while
   the poll streamed), reply at once; otherwise park it.
3. `workspaceChangeAwaitersProcessed` (pure, in `Lsp/Workspace.fs`) replies to every awaiter
   whose snapshot no longer matches. Run it wherever the loop changes the workspace: after
   applying a request's `LspWorkspaceUpdate`, after a folder is replaced or reloaded, i.e.
   next to the existing `ProcessSolutionAwaiters` posts.
4. Shutdown and folder teardown reply to all parked awaiters.
5. A cancelled request stops waiting on its reply; its channel stays parked until the next
   change, where replying to it is harmless (same as `ReadyAwaiters`).
6. `waitForWorkspaceChange` becomes `do! context.AwaitWorkspaceChange(workspaceFolders)`.

A later diagnostics actor can register an awaiter the same way, or take `WorkspaceChanged`
messages from the loop.

## Tests

- The existing held-poll tests (`testWorkspaceDiagnosticsStreamingPollIsHeldUntilSolutionChanges`,
  `testHeldWorkspaceDiagnosticsPollIsAnsweredWhenCancelled`) stay green.
- A held poll is answered within ~100 ms of a `didChange` (today up to 500 ms).
- A held poll is answered on server shutdown.
