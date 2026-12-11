# Document versions and open-document ownership

## Spec in short

While a document is open, the client owns its content: the server must work from `didOpen` +
`didChange` and not read the file. Each change carries a version. The server echoes that
version back:

- in `TextDocumentEdit` (rename, code actions), so the client can reject edits computed
  against an older text; `null` means the document isn't open;
- in `publishDiagnostics` and workspace diagnostic reports, so the client can drop stale
  results; `null` only for documents that aren't open.

## Today

`OpenDocs` (`LspWorkspaceFolder`) maps the URI the client sent to `{ Version; Touched }`.
`didOpen` and `didChange` record the version together with the new text, in the same workspace
update, so an edit's version always matches the snapshot it was computed on. That part is
correct, and so are the `null` version for documents that aren't open and
`WorkspaceEdit.Create`'s fallback to `changes`.

## Problems

1. **A file changing on disk overwrites the open buffer.** `didChangeWatchedFiles` →
   `tryReloadDocumentOnUri` (`Handlers/Workspace.fs`) replaces the document's text with the
   file's whenever it changes, open or not. Watcher events arrive late, so "save at v5, type
   v6, then the event for the save arrives" rolls the server back to v5. Every later
   incremental `didChange` then lands on the wrong text, until the document is closed. The same
   happens with a `git checkout` while a buffer has unsaved edits. `.cshtml` has the same path.
2. **A reload drops open documents.** `workspaceFolderTeardown` empties `OpenDocs`, and the new
   solution is read from disk. `workspaceFolderDocTouched` ignores documents it doesn't know, so
   until a document is reopened: push diagnostics stop for it, edits for it go out unversioned,
   and its unsaved edits are lost, so the next incremental `didChange` lands on the disk text.
   (The first load is fine: `didOpen` waits for it.)
3. **URI lookups miss.** `OpenDocs` keys are the client's URI as sent; lookups build one with
   `Uri(path).ToString()`, which unescapes it (`my%20proj` → `my proj`) and uppercases the
   drive letter. For paths with spaces or non-ASCII characters, and on Windows (`c%3A` vs
   `C:`), the version lookup fails and edits go out with `null` version, so the client applies
   them without checking. Code actions undo `%3a` only; rename does nothing. The same
   unescaped form is also sent as the edit's URI.
4. **Diagnostics have no versions.** `publishDiagnostics` and workspace reports always send
   `null`, even for open documents (`diagnostics-actor.md` problem 3 covers push only).
5. **Smaller things:**
   - `didChange` on a document the solution doesn't know doesn't record its version.
   - A code action that creates a file sends a `TextDocumentEdit` to a file that doesn't
     exist, with no `CreateFile` operation; clients may refuse it.

## Steps

1. **One canonical URI.** A single `normalizeUri` (decode `%3a`, lowercase the drive, one
   escaping) used for `OpenDocs` keys and every lookup; sent URIs properly escaped. Drop the
   ad-hoc `workspaceFolderUriUnescape` calls in code actions.
2. **Open documents win over disk.** Skip watched-file `Changed` for open documents; `didClose`
   already re-reads the file from disk. `Deleted` for an open document is also ignored until it
   is closed.
3. **Open documents survive a reload.**
   - 3a. Keep `OpenDocs` across teardown, and set `PushDiagnosticsBacklogUpdatePending` once the
     new solution loads, so every open document is pushed again. Fixes pushes and versions.
   - 3b. Replay unsaved text: keep each open document's `SourceText` in `OpenDocs` (it is
     already in the solution, so this costs no extra memory) and apply the stored texts once
     the new solution loads.
4. **Versions on diagnostics.** Push and workspace reports take the version from `OpenDocs`, read
   from the same snapshot the diagnostics were computed on. Push is done
   (`diagnostics-actor.md` 0.3); workspace reports remain.
5. **Smaller things:** record the version even when the solution doesn't know the document; emit
   `CreateFile` + edit when the client supports `resourceOperations`, otherwise leave the
   action out.

## Tests

- 1: rename and code action on a file under a path with a space return the open version.
- 2: open, edit (unsaved), send a watched-file `Changed` for it, edit again: the server's text
  matches the client's (check via hover or diagnostics at the edited spot).
- 3a: open, wait for a push, trigger a reload, edit: a push arrives for the new version.
- 3b: open, edit (unsaved), trigger a reload, edit again: the text still matches.
- 4: a pushed or workspace-pulled report for an open document carries its version.
- 5: a "move type to file" code action yields `CreateFile` then an edit.
