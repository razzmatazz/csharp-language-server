# Sync to LSP 3.18

LSP 3.18 was released on 2026-06-04 ("3.18 (Current)" on the spec site). This plan covers
bringing csharp-ls's protocol types up to 3.18 and picking which new features to use.
The main reason is `workspace/textDocumentContent`. It gives clients a standard way to
fetch the decompiled and source-generated documents that csharp-ls currently serves
only through the custom `csharp/metadata` request.

**Constraint:** existing clients must keep working. Every 3.18 feature is used only
when the client advertises the matching capability. `csharp/metadata` and the
`metadata-uris` feature stay as they are.

References:
- Spec: https://microsoft.github.io/language-server-protocol/specifications/lsp/3.18/specification/
- Meta model: https://raw.githubusercontent.com/microsoft/language-server-protocol/gh-pages/_specifications/lsp/3.18/metaModel/metaModel.json
- Roslyn (`~/src/roslyn`, `src/LanguageServer/Protocol`) for comparison
- eglot-csharp (`~/src/eglot-csharp/eglot-csharp.el`), which already calls
  `workspace/textDocumentContent` for Roslyn's `roslyn-source-generated://` URIs

---

## 0 — Regenerate `Ionide.LanguageServerProtocol` from the 3.18 meta model

The vendored `src/Ionide.LanguageServerProtocol/data/3.17.0/metaModel.json` is a pre-3.18
snapshot. Its `metaData.version` is `3.17.0`, and it already contains some 3.18 items
marked `proposed`: `inlineCompletion`, `rangesFormatting` and `foldingRange/refresh`.
`MetaModelGenerator` skips proposed items (`Proposed.skipProposed = true`), so none of
them are generated today. The snapshot has no `textDocumentContent` at all.

Steps:
1. Add `data/3.18.0/metaModel.json` from the URL above, point the generator at it, and
   regenerate `Types.cg.fs` and `ClientServer.cg.fs`.
2. Fix what breaks. These property types changed in a way that affects generated F#:

   | Property | 3.17 | 3.18 |
   |---|---|---|
   | `Diagnostic.message` | `string` | `string \| MarkupContent` |
   | `SignatureHelp.activeParameter`, `SignatureInformation.activeParameter` | `uinteger` | `uinteger \| null` |
   | `TextDocumentEdit.edits` | `(TextEdit \| AnnotatedTextEdit)[]` | adds `SnippetTextEdit` |
   | `TextDocumentItem.languageId` | `string` | `LanguageKind` (open string enum) |
   | `SetTraceParams.value`, `InitializeParams.trace` | `TraceValues` | `TraceValue` (rename) |
   | `RegularExpressionsClientCapabilities.engine` | `string` | `RegularExpressionEngineKind` |
   | `FileCreate`/`FileDelete`/`FileRename` URIs | `string` | `DocumentUri` |

   The 3.18 meta model also gives names to many types that were anonymous literals before.
   Examples are `TextDocumentContentChangePartial`/`WholeDocument`, `ClientInfo`,
   `ServerInfo`, `CompletionItemDefaults`, `LocationUriOnly`, `WorkspaceOptions` and the
   `Client*Options` capability types. Code that uses the generated `...C1`/`...C2` names
   will need renaming.
3. Check the open enums. `LanguageKind` must still accept any string, because clients
   send `razor`, `aspnetcorerazor` and others. The `null` in `activeParameter` must
   round-trip as JSON `null` and stay distinct from an omitted field. Both go through
   the STJ converters (see `docs/jsonrpc.md`).
4. Run the full suite. No behaviour change is expected from this step.

**Done.** What came up:
- `TextDocumentFilter` is now `U3<…Language, …Scheme, …Pattern>`, which makes
  `DocumentSelector` a nested erased union. The STJ `ErasedUnionConverter` couldn't read a
  union nested in a union, so it gained a last-resort `tryReadNestedUnion` step. All three
  filter cases have the same fields, so reading always picks `TextDocumentFilterLanguage`.
  csharp-ls's filters always set a language, so they use that case.
- `StringValue` (`{kind: "snippet"; value}`) has the same field names as `MarkupContent`.
  Record literals now need a `MarkupContent.Kind = …` annotation.
- `Diagnostic.Message` is `U2.C1 <string>`. Tests read it via the `Diagnostic.MessageText`
  extension in `Tooling.fs`.
- `LanguageKind` is generated as a plain `string` alias, so open values like `razor` still work.
- `activeParameter` was first generated as `uint32 option`, because the generator dropped
  `| null`. A follow-up fixed this: required nullable properties are now sent as `null`
  when `None`, and optional nullable ones are `T option option`, so omitted, `null` and a
  value are all distinct.

## 1 — `workspace/textDocumentContent` for `csharp:/` URIs (main goal)

What the spec defines:
- Client capability `workspace.textDocumentContent: { dynamicRegistration? }`.
- Server capability `workspace.textDocumentContent: { schemes: string[] }`, or
  registration options with an `id`.
- Request `workspace/textDocumentContent` takes `{ uri }` and returns `{ text }`.
  Clients treat the content as read-only.
- Server-to-client request `workspace/textDocumentContent/refresh` takes `{ uri }` and
  asks the client to fetch the document again.

What Roslyn does: `DefaultCapabilitiesProvider.cs` advertises `schemes` only when the
client sends `workspace.textDocumentContent`. Its only provider is for source-generated
documents (`roslyn-source-generated://`). `SourceGeneratorRefreshQueue` sends `/refresh`
when generator output changes. Decompiled code (MetadataAsSource) is still written to a
temp folder and returned as `file://`, so Roslyn does not use 3.18 for decompiled code.

Plan for csharp-ls:
1. Add a `workspace/textDocumentContent` handler (new `Handlers/TextDocumentContent.fs`,
   `ReadOnly`). It serves the same `csharp:/<proj>/decompiled/...` and
   `csharp:/<proj>/generated/...` URIs as `CSharpMetadata.handle` and shares that code,
   but returns `{ text }`.
2. Registration: advertise `{ schemes = [| "csharp" |] }` only when the client sends
   `workspace.textDocumentContent`. Support dynamic registration if the client asks for
   it, following the other handlers' `registration` functions.
3. Metadata URIs are currently opt-in (`metadata-uris` feature or
   `csharp.useMetadataUris`). If the client advertises `workspace.textDocumentContent`
   and the user has not set the option, turn `csharp:/` URIs on by default. **Open
   decision:** this changes behaviour for 3.18 clients that rely on the current
   temp-file fallback today.
4. Later, optionally: send `workspace/textDocumentContent/refresh` for an open
   `csharp:/.../generated/...` document when its generator output changes. This needs
   the server to track which generated URIs the client has fetched. It fits with
   `plans/source-generator-support.md`.
**Done** except for item 4 (refresh) and the auto-enable decision in item 3: `csharp:/`
URIs stay opt-in, and `workspace/textDocumentContent` is advertised to any client that
sends the 3.18 capability. `Handlers/TextDocumentContent.fs` holds the lookup;
`CSharpMetadata.fs` is now a thin wrapper around it, ready to be removed later.

5. Tests go in the handler's test file. Cover decompiled and generated URIs, the
   capability being present or absent, and `csharp/metadata` still working.
6. Docs: update `docs/features.md` (metadata URIs section) and the CHANGELOG.

Clients: eglot-csharp could then use `workspace/textDocumentContent` for both servers and
fall back to `csharp/metadata` when the server does not advertise `csharp` in `schemes`.

## 2 — Other 3.18 additions: triage

From the 3.18.0 change log and the meta model diff.

| 3.18 addition | Relevance to csharp-ls | Action |
|---|---|---|
| `textDocument/rangesFormatting` + `DocumentRangeFormattingOptions.rangesSupport` | Easy: loop the existing range-formatting code over several ranges and merge the edits | **Do**, gated on `textDocument.rangeFormatting.rangesSupport` |
| `SignatureHelp`/`SignatureInformation.activeParameter = null` | `SignatureHelp.fs:183` uses the index of the first comma at or after the cursor. On the last argument there is no such comma, so the field is left out and clients highlight parameter 0. Separate bug: it should be `Separators.Length` there | **Do**: fix the last-argument index. Send `null` only when the argument index is past the active signature's parameters (and not `params`) |
| `workspace/foldingRange/refresh` | Folding is syntax-only. Could be useful for `.cshtml` once the Razor workspace finishes loading | Maybe: only if a concrete stale-folding case shows up. Mirror `workspace/semanticTokens/refresh` in `Lsp/Client.fs` |
| `CodeActionKind.RefactorMove` | Roslyn's "Move type to file" / "Move to namespace" fit `refactor.move` | **Do** (cheap): map in `CodeAction.fs` |
| `CodeActionOptions.documentation` (`CodeActionKindDocumentation`) | Low value | Skip for now |
| `CodeAction.tags` (`LLMGenerated`) | Not applicable | Skip |
| `DiagnosticClientCapabilities.markupMessageSupport` / `Diagnostic.message: MarkupContent` | Roslyn messages are plain text | Skip (keep sending strings) |
| `CodeLensClientCapabilities.resolveSupport.properties` | We resolve `command` lazily already. Could check that the client lists `command` before deferring | Low: maybe when touching CodeLens |
| `Command.tooltip` | Could add tooltips to code lens commands (e.g. "Show references") | Low, trivial |
| `CompletionList.applyKind` (`ApplyKind.Replace`/`Merge`) | `Completion.fs` uses `itemDefaults`. Only matters if we start setting `commitCharacters`/`data` both in defaults and per item | Check only; no change expected |
| `SnippetTextEdit` in `TextDocumentEdit` / `WorkspaceEditClientCapabilities.snippetEditSupport` | Could place the cursor after code actions (e.g. generated members). Roslyn doesn't use it | Later / skip |
| `WorkspaceEditMetadata.isRefactoring` / `metadataSupport` | Only for `workspace/applyEdit`, which we barely use | Skip |
| `textDocument/inlineCompletion` | Roslyn only implements a VS-internal variant (`textDocument/_vs_inlineCompletion`, XML snippets) | Skip |
| Notebook filters, `TextDocumentFilter*`, relative patterns in document filters, `LanguageKind`, `MessageType.Debug` (already generated) | Types only | Covered by step 0 |

## Order

1. Step 0 (regenerate types). One PR, no behaviour change.
2. Step 1 (`textDocumentContent`). One PR, plus a CHANGELOG line.
3. Small follow-ups, one PR each: `rangesFormatting`, `activeParameter = null`,
   `refactor.move`.

**Done.** All three follow-ups have shipped, each with a CHANGELOG line:
- `activeParameter` is set on the last argument and sent as `null` past the active
  signature's last parameter, unless that parameter is `params`.
- Move refactorings such as "Move type to file" use the `refactor.move` kind.
- `textDocument/rangesFormatting` is advertised through `rangesSupport` when the client
  sends `textDocument.rangeFormatting.rangesSupport`. `DocumentRangeFormatting.fs` formats
  each range and merges the edits.

## Still open

None of these block the sync. They were left open on purpose.

- **Turn `csharp:/` URIs on by default for 3.18 clients (step 1, item 3).** If a client
  sends `workspace.textDocumentContent`, it can fetch `csharp:/` documents, so we could
  stop writing decompiled and generated code to temp files for it. The downside: a client
  that sends the capability but gives `csharp:` no special handling, or that depends on
  the `file://` temp paths, would change behaviour without opting in. For now the URIs
  stay opt-in via `metadata-uris` / `csharp.useMetadataUris`. Revisit once a few clients
  are known to handle the scheme. Then it's a one-line default change.
- **`workspace/textDocumentContent/refresh` for generated documents (step 1, item 4).**
  When source-generator output changes, an open `csharp:/.../generated/...` buffer goes
  stale until the client fetches it again. Fixing this means tracking which generated URIs
  each client has fetched and sending `/refresh` for them after a recompile, the way
  Roslyn's `SourceGeneratorRefreshQueue` does. This belongs with
  `plans/source-generator-support.md`, not this sync.
- **`workspace/foldingRange/refresh`.** Folding is syntax-only, so ranges don't go stale
  for C#. It might matter for `.cshtml` before the Razor workspace has finished loading.
  Do it only if someone sees stale folding there. It would mirror
  `workspace/semanticTokens/refresh` in `Lsp/Client.fs`.
- **CodeLens `resolveSupport.properties`.** We always defer `command` to
  `codeLens/resolve`. A careful server would defer it only if the client lists `command`
  among the properties it can resolve. No known client is affected. Pick it up next time
  CodeLens is touched.
- **`Command.tooltip`.** Code lens commands, such as the references count, could have a
  tooltip. Trivial, but it only helps clients that show tooltips.

Triaged as skip or check-only, and not tracked further: `CodeActionOptions.documentation`,
`CodeAction.tags`, markup diagnostic messages, `CompletionList.applyKind`,
`SnippetTextEdit`, `WorkspaceEditMetadata`, `textDocument/inlineCompletion`.
