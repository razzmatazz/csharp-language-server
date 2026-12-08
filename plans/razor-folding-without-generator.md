# Razor folding without waiting for the solution or the generator

## Findings (2026-12-08, a ~60-project solution with Razor views, VS Code, timestamped rpc log)

- Opening a `.cshtml` right after startup: `foldingRange` took 15–23 s, and so did every other
  request on the file. VS Code's sticky scroll stays empty until `foldingRange` answers.
- 15 s of that is the solution load: `FoldingRange.handle` waits on `LoadWorkspaceFolder`.
- The remaining ~7 s is the Razor source generator running over the whole project:
  `razorFoldingSpans` (`Roslyn/Razor.fs`) gets its syntax tree from `razorCodeDocument`, i.e.
  from the generator's output.
- Once the generator output is cached, `foldingRange` takes 2–16 ms.

Folding needs only the Razor syntax tree of one file. It needs no project, compilation or
generator run.

## Plan

### 1. Parse the `.cshtml` on its own

Add `razorParseSyntaxTree (text: SourceText) (filePath: string)` to `Roslyn/Razor.fs`. It
calls the Razor compiler's parser (`RazorSourceDocument.Create` + `RazorSyntaxTree.Parse`)
through reflection, like the rest of the module. Keep the result per document version.

Open question: the Razor compiler assembly only gets loaded when the generator first runs.
Load it ourselves from the SDK (`Sdks/Microsoft.NET.Sdk.Razor/source-generators/`, found via
the MSBuild locator) if it isn't loaded yet. Spike this first, on SDK 9 and 10.

### 2. Answer `foldingRange` for `.cshtml` from the open text

In `FoldingRange.handle`, for a `.cshtml` that is open, take the text the client sent and
fold from `razorParseSyntaxTree`. Don't wait for the workspace load or the generator. The
span walk in `razorFoldingSpans` stays as it is, run over the new tree.

Open question: check that the open document's text is available before the solution has
loaded. If it isn't, keep it from `didOpen` next to the workspace.

### 3. Fallback if the parser can't be loaded

If step 1's spike fails, return no `.cshtml` ranges until the workspace and generator are
ready, as today, and drop this plan. A hand-written HTML/`@{}` matcher would drift from
Razor's own rules, so don't build one.

## Tests (`FoldingRangeTests.fs`, SDK 10)

- `foldingRange` on an open `.cshtml` returns the same ranges as today (existing tests stay
  green on the new path).
- `foldingRange` answers on a `.cshtml` opened while the solution is still loading, without
  waiting for the load to finish.

## Done when

- In a timestamped rpc log, the first `foldingRange` on a `.cshtml` right after startup is
  answered in well under a second.
