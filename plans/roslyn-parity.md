# Plan: Close the Gaps With Microsoft's Roslyn Language Server

## Motivation

[eglot-csharp](https://github.com/razzmatazz/eglot-csharp) now supports two
servers: csharp-ls (its default) and Microsoft's Roslyn language server
(`roslyn-language-server`, the server behind VS Code's C# extension). Its
integration tests run the same scenarios against both on one fixture, so
any case where Roslyn works and csharp-ls doesn't shows up as a failing
csharp-ls test. This plan lists those gaps and how to close them.

Versions compared (2026-12-04): csharp-ls 0.29.0 and
`roslyn-language-server` 5.12.0-1.26426.8, both on .NET SDK 11, driven by
Emacs 31.1's eglot.

---

## How the comparison was made

eglot-csharp's tests live in that repo:

- `test/eglot-csharp-csharp-ls-integration-tests.el` and
  `test/eglot-csharp-roslyn-integration-tests.el`, sharing
  `test/eglot-csharp-itest-common.el`;
- the fixture `test/fixtures/hello`, a Razor Pages app (`net10.0`) with a
  `[GeneratedRegex]` method in `Patterns.cs`;
- run with `make csharp-ls-image integration-csharp-ls` and
  `make roslyn-image integration-roslyn` (Docker or Podman).

A csharp-ls test marked `:expected-result :failed` there is a known gap
from this list. When one is fixed here, that test passes unexpectedly
(ERT reports it), and the marker can go.

---

## Gap 1: go to implementation on a partial member skips generated code (fixed)

Fixed in [#442](https://github.com/razzmatazz/csharp-language-server/pull/442).

### Repro

`Patterns.cs` in the eglot-csharp fixture:

```csharp
using System.Text.RegularExpressions;

partial class Patterns
{
    [GeneratedRegex("h+")]
    public static partial Regex Hs();
}
```

`textDocument/implementation` with the cursor on `Hs`:

- **Roslyn** returns the declaration and the generated implementation,
  as `roslyn-source-generated://<guid>/RegexGenerator.g.cs?documentId=...`.
  The client fetches its text with LSP 3.18's
  `workspace/textDocumentContent`.
- **csharp-ls** returned nothing. Eglot showed the declaration in
  `Patterns.cs`, apparently as its own fallback for an empty result.

The same applies to any partial method (or C# 13 partial property, or C#
14 partial event) whose implementing part a source generator writes: the
Regex, `LoggerMessage`, `LibraryImport` and JSON generators, and
user-written ones.

### What already works

csharp-ls already serves generated documents (CHANGELOG: "Add
go-to-definition and `csharp/metadata` support for source-generated
documents"). `workspaceFolderResolveSymbolLocation` in
`Lsp/WorkspaceFolder.fs` turns a location in a `SourceGeneratedDocument`
into `csharp:/<projectFile>/generated/<hintName>` (when `useMetadataUris`
is on), and `Handlers/CSharpMetadata.fs` returns its text. eglot-csharp
already opens those URIs. So only the symbol lookup is missing; see
`plans/source-generator-support.md` §2 for how generated documents are
exposed.

### Cause

`Implementation.findImplLocationsOfSymbol` (`Handlers/Implementation.fs`)
collects `SymbolFinder.FindImplementationsAsync`,
`FindDerivedClassesAsync` and `FindOverridesAsync`. None of them return a
partial member's other part: `FindImplementationsAsync` is about
interface members. The implementing part is on the symbol itself:
`IMethodSymbol.PartialImplementationPart` (and
`IPropertySymbol.PartialImplementationPart`,
`IEventSymbol.PartialImplementationPart` on newer Roslyn).

With no implementations found, the `[] when sym.Locations |> Seq.exists
_.IsInSource -> []` branch returned an empty result: the server never sent
the declaration (confirmed through the test client).

### Fix

`findImplLocationsOfSymbol` now adds the symbol's partial implementation
part (method, property or event), when there is one and it differs from
the symbol, to `impls` before resolving locations. Its location goes
through `workspaceFolderResolveSymbolLocation`, which produces the
`csharp:/.../generated/...` URI. Unlike Roslyn, the declaration itself
isn't returned as well.

### Test

`projectWithSourceGenerator` has a `[GeneratedRegex]` method in
`Project/Patterns.cs` (the Regex generator ships with the SDK). Two tests
in `SourceGeneratorTests.fs` check that `textDocument/implementation` on
it returns the `csharp:/.../generated/RegexGenerator.g.cs` location, and
that `csharp/metadata` on that location returns text with `Hs` on the
returned line.

The eglot-csharp csharp-ls test for this can drop its
`:expected-result :failed` marker once a release includes the fix.

---

## Gap 2: capabilities Roslyn has and csharp-ls doesn't

Compared from each server's `initialize` reply on the same fixture.
Roslyn advertises three providers csharp-ls doesn't:

| Capability | Roslyn | csharp-ls | Worth adding? |
|---|---|---|---|
| `selectionRangeProvider` | yes | no | **Yes.** Expand/shrink selection by syntax. Clients use it (eglot has no command of its own yet, but `expreg` and others can use it; VS Code and Neovim do). The Ionide types and the `TextDocumentSelectionRange` server member already exist. Walk from the token at each position up its `SyntaxNode` ancestors, one range per distinct span, much as Roslyn's `SelectionRangeHandler` does. |
| `executeCommandProvider` | yes | no | Probably not. Roslyn uses it for its own code-lens and refactoring commands; csharp-ls's code actions and code lenses work without it. Revisit only if a feature needs a server-side command. |
| `_vs_onAutoInsertProvider` | yes | no | No. A Visual Studio extension (e.g. `///` doc-comment expansion), not standard LSP. |

Everything else both servers advertise: completion, hover, signature
help, definition, type definition, implementation, references, document
highlight, document and workspace symbols, code actions, code lens,
formatting (document, range, on-type), rename, folding, call and type
hierarchy, semantic tokens, inlay hints and pull diagnostics.

---

## Where csharp-ls is ahead (keep it that way)

- **Unrestored projects.** Roslyn restores a project itself but then
  waits for a `workspace/didChangeWatchedFiles` event for
  `obj/project.assets.json` before reloading, which eglot doesn't send, so
  the project stays without references. csharp-ls copes. Don't regress
  this (`RestoreTests.fs`, fixture `projectNotRestored`).
- **Finding the solution.** Roslyn's `--autoLoadProjects` only finds a
  single solution at the workspace root; with the solution in a
  subdirectory or several solutions it loads nothing useful, and clients
  have to send `solution/open` themselves.
- **`.cshtml`.** csharp-ls serves Razor files; Roslyn's Razor support
  (cohosting) is untested with eglot.

---

## Order

1. ~~Gap 1, partial members~~: done in #442.
2. Selection ranges.
3. Re-run eglot-csharp's comparison after each csharp-ls release, and add
   any new gap here.
