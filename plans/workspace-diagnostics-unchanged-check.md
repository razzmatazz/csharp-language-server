# Workspace diagnostics: projects that never report "unchanged"

Follow-up to `plans/workspace-diagnostics-flood.md`. With resultId caching in place, most
projects answer a repeated `workspace/diagnostic` poll with `"unchanged"` stubs, but some never
do: every poll recompiles them, reruns `compilation.GetDiagnostics()` and streams their full
reports again. VS Code polls about every 2 seconds, so this runs for the whole session.

---

## Observed symptom

Reported as "requests on `.cshtml` files (outline, highlights, …) take long to respond in VS
Code". `~/csharp-ls-rpc.log` (2026-12-07, `printlog.slnx`, 57 projects, 126 MB):

- `textDocument/documentSymbol` on `.cshtml` is not slow itself: every request is answered
  immediately with `null` (no Razor outline support yet).
- 303 `workspace/diagnostic` polls, back to back, about 165k `$/progress` messages in total.
- Every poll after the first sends `previousResultIds` (about 555 entries) and still gets
  about 48 `"full"` reports back, about 325 KB of JSON per poll, alongside about 493
  `"unchanged"` ones.
- Interactive requests queue behind it, e.g. a `documentHighlight` on `Blog.cshtml` was
  answered only after about 1,600 progress messages (about 1 MB) had been written.

The 48 reports that are always full come from two cases.

## Root cause 1: `.cshtml` URIs are not part of the project's document set

`getWorkspaceDiagnosticReports` in `Handlers/Diagnostic.fs` decides whether the client is up
to date with a project like this:

```fsharp
let projectDocumentUris =
    project.Documents |> Seq.choose (fun d -> d.FilePath |> Option.ofObj) |> ...

let clientKnownResultsForProject =
    knownResultIds |> Map.toSeq |> Seq.filter (fun (uri, _) -> projectDocumentUris.Contains uri)

let clientHasCurrentProjectVersion =
    clientKnownResultsForProject.Length > 0
    && clientKnownResultsForProject |> Array.forall (fun (_, knownId) -> knownId = resultId)
```

Razor diagnostics are reported against the `.cshtml` URI (via `#line` and
`GetMappedLineSpan()`), but `.cshtml` files are `project.AdditionalDocuments`, not
`project.Documents`. For a project whose only diagnostics are in views,
`clientKnownResultsForProject` is always empty, so `clientHasCurrentProjectVersion` is always
false, even though the client already holds the current resultId for each of those URIs.

Projects affected in the log: `Printlog.AccountWeb` (`Views/_ViewImports.cshtml`),
`Printlog.OmnigetApp` (`Views/_ViewImports.cshtml` with 95 diagnostics, plus 5 other views),
`Printlog.Web.UserPart`. All are re-reported as `full` with the same resultId the client sent.

The empty-report pass below it has the same blind spot: a `.cshtml` that becomes clean is
never sent an empty `full` report, so its stale diagnostics stay in VS Code.

## Root cause 2: files compiled into more than one project

About 40 `src/third-party/SharpSnmpLib/*.cs` files belong to two projects. Each project emits
a report for the URI with its own resultId; the client keeps one resultId per URI (the last
one received). On the next poll the other project sees a resultId that is not its own,
considers the client stale and re-emits. This repeats on every poll, which is the
`known-diff` ping-pong for `third-party` in the log.

---

## Proposed fixes

### Fix 1: include additional documents in the project's URI set (do first)

Build `projectDocumentUris` from `project.Documents` plus `project.AdditionalDocuments`
(or only the `.cshtml` ones among them). That makes the client's known resultIds for views
count towards `clientHasCurrentProjectVersion`, and lets the empty-report pass clear
diagnostics on views that became clean.

### Fix 2: report a shared file from a single owning project

Pick one owner per URI for the sweep (e.g. the first project in solution order that contains
the document) and skip the URI in other projects, both when emitting reports and when
checking `clientKnownResultsForProject`. Alternative: accept a known resultId as current if it
matches the resultId of *any* project containing the URI. Single ownership is simpler and also
stops duplicate diagnostics for the same file.

---

## Tests

In `DiagnosticTests.fs`, against the `aspnetProject` fixture (or a Razor fixture with a
diagnostic in a view):

- poll `workspace/diagnostic`, collect resultIds, poll again with them as `previousResultIds`:
  the second poll has only `"unchanged"` items, including for the `.cshtml` URI;
- a project fixture with a file linked into two projects: the second poll is all
  `"unchanged"` too.

## Acceptance criteria

- In steady state (no edits), every `workspace/diagnostic` poll against `printlog.slnx` is
  made of `"unchanged"` items only.
- Interactive requests on `.cshtml` files are no longer delayed by diagnostic streaming.
