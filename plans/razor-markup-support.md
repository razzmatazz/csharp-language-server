# Razor Markup Support

Make `.cshtml` editing cover more than the C# inside it:

1. **Razor constructs:** directives (`@page`, `@model`, `@inject`, `@section`, ...), Razor
   comments (`@* *@`), and tag helpers (`<partial>`, `<environment>`, `asp-for`,
   `asp-page`, `<vc:*>` view components, custom ones from `@addTagHelper`).
2. **HTML:** completion and hover for elements, attributes, attribute values and comments.
3. **Highlighting:** semantic tokens for `.cshtml`: C# coloured as in `.cs` files, plus
   Razor and tag helper constructs, and later inline JavaScript and CSS.

Along the way, move the existing custom Razor code onto the Razor compiler's own data
where it maps cleanly.

All of it stays behind `razorSupport`, and targets .NET SDK 10 and later: SDK 8 and 9 are
out of support and no longer tested.

---

## Before #437

What this plan started from; see "Steps" for what has changed since. With `razorSupport`,
`.cshtml` files are `AdditionalDocument`s. Every feature goes through the Razor source
generator's output:

- `solutionGetRazorDocumentForPath` (`Roslyn/Solution.fs`) finds the generated tree by
  guessing its hint name, in two layouts that differ between SDKs;
- positions map through the generated tree's `#line` directives (`GetMappedLineSpan`), and
  handlers scan every token to find the one at the cursor;
- completion copies the generated document, patches in a missing `.` and renames classes
  (`getCompletionsForRazorDocument`);
- outside C#, completion finds no mapped token and returns nothing;
- semantic tokens are registered for `documentSelectorForCSharpDocuments` only, so
  `.cshtml` gets none;
- completion triggers are `.` and `'`.

---

## Approach: Razor's compiler, in-process, through reflection

Use Microsoft's Razor code rather than writing our own, but keep it in-process: no
helper processes, no second server, none of the remote-host machinery Roslyn's Razor
cohosting uses. Internal types are fine to reach by reflection; the tests catch breakage
when an SDK changes them.

The code is already loaded. Roslyn's analyzer loader loads the SDK's Razor source
generator (`Sdks/Microsoft.NET.Sdk.Razor/source-generators/Microsoft.CodeAnalysis.Razor.Compiler.dll`)
into our process for each Razor project, so its version always matches the project's SDK.
Checked against SDK 11.0.100 and Roslyn 5.12.0:

- The generator calls `RegisterHostOutput` with a `RazorGeneratorResult`, which has a
  `GetCodeDocument` method. That's how Roslyn's cohosting gets the `RazorCodeDocument` for
  a file without parsing it again. `GeneratorRunResult.HostOutputs` is public. The
  Workspaces API doesn't give out a project's run result, and `RazorGeneratorResult` is
  internal.
- Public: `RazorProjectEngine`, `RazorCodeDocument`, `RazorSyntaxTree`,
  `TagHelperDescriptor`, `TagHelperCollection`, `SourceMapping`.
- Internal (`InternalsVisibleTo` Microsoft's Razor tooling only): the syntax node classes
  (`MarkupStartTagSyntax`, tag helper element nodes), classified and tag helper spans, the
  HTML document, tag helper descriptor providers.

Ways to get a `RazorCodeDocument`. The spike chose the first; see "Spike results":

1. **The run result Roslyn already has.** Call the internal
   `Project.GetSourceGeneratorRunResultAsync`, take the Razor generator's `HostOutputs`,
   and call `GetCodeDocument` on the result. No extra work: it's the same run that produces
   the generated C# we use today.
2. **Our own generator driver** for the Razor generator only, kept per project and updated
   incrementally. Public API up to `HostOutputs`; runs the generator a second time.
3. **`RazorProjectEngine` directly**, configured as the generator configures it. Most
   setup to copy, and drift from the generator's own settings.

All reflection lives in one module, `Roslyn/Razor.fs`, which turns Razor's types
into small F# records the handlers use. Nothing else touches Razor types, so an SDK change
means fixing one file.

### Spike results (2026-11-30)

A scratch console app (outside the repo) referenced `CSharpLanguageServer.fsproj` for
`initializeMSBuild` and `CSharpLspHostServices`. It opened a copy of `aspnetProject` (since
merged into `razorProject`) with an added `Views/Test/MarkupTests.cshtml`: `@model`, `@inject`, `@{ }`, `@*  *@`, `<!-- -->`,
`<a asp-controller asp-action asp-route-id>`, `<input asp-for>`, `<partial>`,
`<environment>`, `@for` with markup inside, `@Model.Output`, `@section Scripts`. It ran on
SDKs 10.0.101, 10.0.301, 10.0.404 and 11.0.100 (pinned by `global.json`), with Roslyn 5.12.0.

**Way 1 works on all four SDKs, and on 9.0.305; not on SDK 8.** SDK 8.0.416's generator has
no `RazorGeneratorResult` or `RegisterHostOutput`, so SDK 8 projects keep the old
hint-name guessing and get none of the code-document features. (SDK 8 and 9 have since been
dropped; see step 11.)

- `Project.GetSourceGeneratorRunResultAsync(CancellationToken)` is internal and returns a
  `ValueTask<GeneratorDriverRunResult>`. After `GetCompilationAsync` it returns in about
  2 ms, since Roslyn has it cached. The Workspaces API has no public route to it, and
  `Microsoft.CodeAnalysis.ExternalAccess.Razor` on NuGet is a 2022 build pinned to Roslyn
  4.3, so reflection it is.
- `RazorSourceGenerator`'s `HostOutputs` has one entry, `"RazorGeneratorResult"`, of the
  internal type `Microsoft.NET.Sdk.Razor.SourceGenerators.RazorGeneratorResult`, with
  `TagHelpers`, `GetCodeDocument(physicalPath)`, `GetHintName(physicalPath)` and
  `GetFilePath(hintName)`. These have the same names on all four SDKs.
- The hint name is `Views_Test_MarkupTests_cshtml.g.cs` on 10.0.101 and
  `Views/Test/MarkupTests_cshtml.g.cs` from 10.0.301; `GetFilePath` round-trips both.
  That replaces the guessing in `solutionGetRazorDocumentForPath`.
- The code document's C# text is identical to the generated source Roslyn holds, so its
  mappings apply directly to the documents we already use.

**What the code document holds**, the same on all four SDKs:

- 23 tag helpers in scope for the view (281–288 in the project), each a
  `TagHelperDescriptor` with `Name`, `TypeName`, `AssemblyName`, `TagMatchingRules`,
  `BoundAttributes` (name, `TypeName`), `AllowedChildTags`, `TagOutputHint`.
  `Documentation` is empty for all of them, built-in and bound attributes alike: the
  generator doesn't collect XML docs. Hover gets docs from the Roslyn symbol for
  `TypeName` instead, with `DocumentationUtil`.
- The tag-helper-rewritten syntax tree has distinct node kinds for everything the plan
  needs: `RazorDirective` (`RazorMetaCode` keyword + `CSharpCodeBlock`), `RazorComment`,
  `MarkupCommentBlock`, `MarkupElement`/`MarkupStartTag`/`MarkupAttributeBlock`,
  `MarkupTagHelperElement`/`MarkupTagHelperStartTag`/`MarkupTagHelperAttribute`/
  `MarkupTagHelperAttributeValue`, `CSharpTransition`, `CSharpStatementLiteral`,
  `CSharpExpressionLiteral`. `asp-for="Output"`'s value is a `CSharpExpressionLiteral`;
  `asp-controller`'s is plain markup. Nodes have `Kind`, `Span` (`Start`, `Length`) and
  `ChildNodes()`.
- `<script>` and `<style>` bodies are plain text in the tree: Razor doesn't parse JS or CSS.
- 9 source mappings for the view, each an exact `OriginalSpan` → `GeneratedSpan`
  (`AbsoluteIndex`, `Length`): the `@model` type, `@inject` type and name, the `@{ }` body,
  `asp-for`'s `Output`, the `@for` header, `@i`, the closing `}`, and `Model.Output`. Markup
  and tag helper attributes other than `asp-for` have none.

**Accessor names that differ between SDKs** (`RazorCodeDocument` / `RazorCSharpDocument`):

| | 10.0.1xx | 10.0.3xx | 10.0.4xx | 11.0.1xx |
|---|---|---|---|---|
| Tree before tag helper rewrite | `GetPreTagHelperSyntaxTree` | same | `GetSyntaxTree` | same |
| Tree after tag helper rewrite | `GetSyntaxTree` | same | `GetTagHelperRewrittenSyntaxTree` | same |
| C# document | `GetCSharpDocument()` | same | same | `GetCSharpDocument(declarationDocument)` |
| Mappings | `SourceMappings` | `SourceMappingsSortedByOriginal` | same | same |

`GetSyntaxTree` means the opposite tree before and after 10.0.4xx, so the module must pick
by which methods exist, not by name alone. `GetTagHelperContext` and `GetHintName` are
stable. This is the breakage `Razor.fs`'s tests should catch.

**Timing** (M-series Mac, all SDKs within ~20%): first compilation of the project
1.1–1.5 s. After a one-line edit to the view, compilation plus code document 40–55 ms. On
an 80 KB view (the body repeated 200 times), each edit costs 490–620 ms, because Razor
regenerates the whole file. That's acceptable; it's the cost csharp-ls already pays today
for the generated C#.

**Not checked in the spike**, answered since: completion inside `asp-for` works through the
mapping (see "Open questions"); the `.` patch is still needed for `@Model.|` (see "Moving
existing code onto it"). `.razor` files remain open.

### Roslyn's own Razor support and HTML

Roslyn's Razor server (cohosting, as in VS Code) doesn't do HTML itself. It sends the
client an HTML projection of the file, and the client's HTML language server answers HTML
completion, hover and formatting; JS and CSS inside `<script>`/`<style>` are coloured by
the client's grammar, not by Roslyn. Its semantic tokens do cover Razor, C# and markup
tags and attributes. This is from VS Code's setup, not tested here. The compiler tree
above agrees: no JS or CSS. csharp-ls starts the same way, leaving inline JS and CSS to
the client (`web-mode` in Emacs), and colours both itself later (Design 6).

### NuGet libraries (checked 2026-11-30)

| Need | Package | Verdict |
|---|---|---|
| JS tokens in `<script>` | **Acornima** 1.9.2 (BSD-3) | Use. Pure .NET JS parser with exact token positions, the successor to Esprima from the same authors, used by Jint. No native dependencies |
| | Esprima 3.0.6 | Superseded by Acornima |
| | NUglify 1.24.0 (BSD-2) | Parses JS and CSS with positions, but its AST is shaped for minifying |
| CSS in `<style>` / `style=""` | **ExCSS** 4.3.2 (MIT) | Use its tokenizer, by reflection. 360 KB, no dependencies. See "CSS library check" |
| | AngleSharp.Css 1.6.0 (MIT) | Tokenizer as good, but 1.3 MB plus AngleSharp (1.6 MB) for the same result |
| Everything via VS Code's grammars (HTML, JS, CSS, Razor) | TextMateSharp 2.0.5 (MIT) | Rejected: depends on Onigwrap, a native regex library per platform, inside a `dotnet tool` |
| HTML parsing | AngleSharp 1.11.0, HtmlAgilityPack 1.13.1 | Not needed: the Razor tree has elements, attributes and comments with spans |
| HTML completion data (elements, attributes, values, descriptions) | none found | AngleSharp has name constants only; Visual Studio's HTML schema isn't on NuGet or redistributable. Use `@vscode/web-custom-data` (Design 1) |

### What the code document gives us

- **Syntax tree** with markup, Razor and C# nodes: what kind of text the cursor is in,
  element and attribute names, tag helper elements and their bound attributes. Replaces
  writing our own HTML tokenizer.
- **Tag helper context:** every descriptor in scope for the file, after
  `@addTagHelper`/`@removeTagHelper`/`@tagHelperPrefix` and the `_ViewImports.cshtml`
  chain, with bound attributes and required attributes. Replaces reimplementing tag
  helper discovery. Documentation is empty here; see "Spike results".
- **Source mappings** between the `.cshtml` and the generated C#: exact span-to-span maps,
  rather than `#line` directives and token scans.
- **Generated hint name** (`GetHintName`, and `GetFilePath` back), so we stop guessing it.

### Moving existing code onto it

Where it maps nicely, after the new module exists:

| Today | With the code document |
|---|---|
| ~~Hint-name guessing in `solutionGetRazorDocumentForPath`~~ | Done: `Razor.razorGeneratedDocument` asks the generator (`GetHintName`), no longer guessing (step 11) |
| ~~Token scan over `GetMappedLineSpan` in `solutionFindSymbolForRazorDocumentPath` and completion~~ | Done: `Razor.tryMapRazorOffsetToGenerated`; the token scan is gone (step 11). The `.` patch is now only needed for `@Model.|`, where Razor leaves the trailing `.` out of the mapping |
| The `.` patch and class renaming in `getCompletionsForRazorDocument` | Kept. The `.` patch is one rule for all SDKs now (see above); the class renaming stays, since the completion copy sits next to the generator's output whatever the mappings say |
| ~~`CS8019` suppression on `.cshtml` (`Diagnostic.fs`)~~ | Done, through #line rather than source mappings: pull diagnostics keep only those mapped to the `.cshtml` itself, as push diagnostics already did. Drops any other boilerplate or `_ViewImports.cshtml` diagnostic, not just CS8019 |

Each move is a separate step with the existing Razor tests as the guard. If a move doesn't
simplify the code, skip it.

---

## Design

### 1. HTML data

Razor knows HTML syntax but has no element or attribute catalogue (VS Code gets that from
its HTML server), and no NuGet package has one. Embed `@vscode/web-custom-data`'s HTML5 elements, attributes and value
sets with descriptions (MIT) as a resource, with a script to regenerate it.

### 2. Completion

`Completion.fs`'s Razor path asks the syntax tree what the cursor is in:

- **C#:** the current code;
- **after `@`** outside C#: directives and keywords;
- **after `<` / `</`:** elements, tag helper elements in scope, the open element to close;
- **attribute name:** global attributes, the element's own, bound tag helper attributes
  that apply to it;
- **attribute value:** the value set; for a `ModelExpression` property (`asp-for`), C#
  members through the existing path;
- **comments and text:** nothing.

Add `<` and `@` to the trigger characters. They're registered for `.cs` too, where `<`
fires after generic names, so check `.cs` completion doesn't get noisy. Both are in and act
in `.cshtml` only.

Tag helper completion (6b) judges the context from the text before the cursor rather than
the syntax tree, since markup being typed is often incomplete and the tree misleads there.
HTML and `@` completion will likely need the same.

#### Completion list behaviour (checked 2026-12-01)

From a VS Code 1.148 session on a real project (`--rpclog`), VS Code's suggest widget
source, and a probe against Roslyn:

- **No 1000-item cap.** An earlier session's lists had exactly 1000 items, but Roslyn's
  `CompletionService` returns 1501 items for a class with 1500 fields, and the same class
  through csharp-ls reaches the client with all 1506. The later session's lists were 806
  and 731 items. The 1000s weren't reproduced (that log is overwritten). The RPC log writer
  in `Program.fs` takes no lock, which may explain a line cut mid-JSON in it (not checked).
- **`isIncomplete` is always `true` for Roslyn lists** (`.cs` and `.cshtml`); only lists of
  tag helpers or directives alone say `false`. VS Code then re-requests on every keystroke
  while on a word (`suggestModel.ts`, `TriggerForIncompleteCompletions`): 10 of 13
  requests in the session were such re-requests, each returning the same list. Roslyn
  computes from the word start, not the typed prefix, so `true` gains nothing, and in
  `.cshtml` each re-request rebuilds the completion copy of the generated document.
  Roslyn's own LSP server says `true` only when it truncates. Fix: `false` for Roslyn
  lists; `true` for `.cshtml` lists without a C# part (the position may map to C# after
  the next keystroke). Not Razor-specific: a separate PR.
- **Sorting in VS Code** (`completionModel.ts`, `suggest.ts`): fuzzy score against the
  typed word first, which rewards matching case, so `@mo` ranks `model` and `@Mo` ranks
  `Model`; then `sortText` compared lowercased, defaulting to the label; then the label.
  Roslyn sets `sortText` to the label, and our directives have none. So after a bare `@`
  directives interleave alphabetically with C#, case-insensitively.
- **Directives** (done): offered only when the `@` starts its line (whitespace
  before it), with `sortText = "0" + label` so they lead there; mid-line, offer the
  keywords only (`if`, `foreach` are valid there, directives aren't) with `sortText =
  label`. Inside `@{ }` blocks, leave as is until it bites.

### 3. Hover and definition

Hover on an element, attribute or directive shows its description. On a tag helper, it
shows the XML docs of the descriptor's `TypeName` and property, looked up through
Roslyn, since descriptors carry none. Go-to-definition on a tag helper element or
attribute goes to its type or property (the descriptor names them), including metadata
(`csharp:/`) sources.

### 4. Semantic tokens

Register `.cshtml` too (`documentSelectorForCSharpAndRazorDocuments`), and handle it when
the client doesn't do dynamic registration (Emacs's eglot), since the static capability
then covers every file:

- **C#:** classify the generated document with Roslyn's `Classifier` as for `.cs`, and
  carry the spans back through source mappings;
- **Razor:** from the syntax tree, as the standard token types editors already colour,
  not VS Code's Razor-specific names (`razorTagHelperElement`, ...), which most clients
  don't know: transitions and directive keywords are `keyword`, Razor comments `comment`,
  a tag helper element `class` and its bound attributes `property` (the C# class and
  properties they stand for). HTML elements are `type`, their attributes `property`,
  literal attribute values and their quotes `string`, HTML comments `comment` (first left
  to the client's HTML grammar, but a client colouring by semantic tokens may not run one).

Range requests filter the same result. `<script>` and `<style>` bodies get no tokens until
Design 6, so the client's own colours show there.

Follow-ups to these token types (Roslyn's `razor*`/`markup*` names for clients that list
them, and a setting to leave HTML out for web-mode and tree-sitter users) are in
`plans/semantic-token-schema.md`.

### 5. Typing and smaller extras

- `textDocument/onTypeFormatting` on `>`: insert the closing tag after a start tag, using
  the tree to skip void elements and tags already closed. Eglot calls it on the trigger
  characters the server registers;
- `textDocument/linkedEditingRange` on an element name: rename start and end tags together;
- folding ranges for elements and `@{ }` blocks;
- document highlight on matching tags.

Quotes after `=` stay client-side.

### 6. Inline JavaScript and CSS colouring, later

Take `<script>` bodies (without `src`, or with a JS `type`) from the Razor tree, tokenize
them with Acornima, and emit semantic tokens with standard types (`keyword`, `string`,
`number`, `variable`, `function`, `comment`). Razor expressions inside a script break
the JS; tokenize only the runs between them and give up quietly on parse errors.

CSS the same way: `<style>` bodies and `style=""` attribute values, with tokens for
selectors, properties, values, numbers and units, strings and comments (standard types
where they fit: `class`, `property`, `string`, `number`, `comment`, `keyword`).

#### CSS library check (2026-11-30)

Run in a scratch `dotnet fsi` script on a sample with a compound selector, a hex colour,
dimensions, a comment, `url()`, `@media` and `!important`:

- **Tokenizers:** both libraries have one, both `internal` (ExCSS `Lexer`, AngleSharp.Css
  `CssTokenizer`), and both work by reflection: construct with a `TextSource`, call `Get()`
  until `EndOfFile`. They produced the same token stream: `Ident`, `Hash`, `Delim`,
  `Colon`, `Number`, `Dimension`, `String`, `Url`, `AtKeyword`, `Comment`, brackets,
  `Whitespace`.
- **Positions:** every token has a start (line, column and a 1-based offset); none has an
  end. Whitespace is its own token, so a token ends where the next starts.
- **Comments** come through as tokens in both.
- **Token text:** AngleSharp.Css keeps the source form (`#main`, `4px`, `@media`); ExCSS
  strips the prefix or unit (`main`, `4`, `media`). Irrelevant here: we slice the source
  by position.
- **Parse trees aren't usable for colouring.** AngleSharp.Css's public nodes have no
  positions. ExCSS's public `StylesheetText.Range` covers rules, selectors and media
  features, but declarations have none, shorthands come back expanded (`margin` as four
  properties) and comments are gone.

So colouring works from tokens plus a small state machine: outside braces, idents are
selectors (`.`/`#`/`:` before them pick class, id, pseudo-class); inside, an ident before
`:` is a property and the rest up to `;` or `}` is a value; `AtKeyword` and what follows up
to `{` is an at-rule prelude. A `style=""` value starts in the declaration state.

ExCSS, for its size and lack of dependencies. Either library sits behind the same
reflection wrapper, so switching costs little. A hand-written tokenizer following the CSS
Syntax spec is the fallback if both break.

Both off by default at first, since they override the client's own colouring there.

---

## Steps

1. ~~**Spike**~~ Done; see "Spike results". Way 1 chosen.
2. ~~`Roslyn/Razor.fs`, with tests that fail loudly when an SDK renames something~~ Done: the
   generator lookup, `GetHintName`, source mappings (`GetCSharpDocument` and the mappings
   property in their SDK 10 and 11 shapes), the tag-helper-rewritten syntax tree, the tag
   helpers bound to each element and the tag helpers in scope.
3. Semantic tokens for `.cshtml`:
   - 3a. ~~C# through the source mappings~~ Done.
   - 3b. ~~Razor and markup from the syntax tree~~ Done.
4. ~~Move existing code onto source mappings (table above), one piece at a time.~~ Done.
5. Markup completion and hover:
   - 5a. ~~Directive and keyword completion after `@` outside C# (Design 2), with `@` as a
     trigger character acting in `.cshtml` only, and hover on directives (Design 3)~~ Done:
     a fixed list of directives and keywords, offered alongside the C# completions when the
     text before the cursor is `@` and a name start (not an email address or `@@`);
     completion is registered per file kind for clients that register dynamically, so `<`
     and `@` trigger in `.cshtml` only. Hover on a directive keyword shows the description
     from Razor's own `DirectiveDescriptor`. C# completions in `.cshtml` drop what only the
     generated code uses: `__` fields, our `__Completion` class copies, and a fixed list of
     `RazorPage` plumbing (`BeginContext`, `WriteLiteral`, ...; ASP.NET marks almost none of
     them `[EditorBrowsable]`).
     Directives are offered only where the `@` starts its line, with `sortText = "0" + label`
     so they lead there; inline, only the keywords, sorting with C# by name (see "Completion
     list behaviour").
   - 5b. ~~HTML data (Design 1); HTML element, attribute and value completion, closing tag
     after `</`, and hover on them~~ Done: `scripts/update-html-data.fsx` generates
     `HtmlData.cg.fs` from `@vscode/web-custom-data` (checked in, so builds never fetch it);
     completion judges the context from the text before the cursor as 6b does, except the
     element to close after `</`, which comes from the tree. `<`/`@` stay the only markup
     triggers: `</`, attribute names and values complete on request.
6. ~~Tag helper completion, hover and definition~~ Done.
   - 6a. ~~Hover, definition, type definition, implementation, references and document
     highlight~~ Done: the symbol at a tag helper tag or bound attribute is its class or
     property; references and highlights add the tags and attributes bound to it.
   - 6b. ~~Completion of tag helper elements and attributes in scope~~ Done: after `<` (also a
     trigger character, ignored in `.cs`), and between a start tag's attributes, judged from
     the text before the cursor since markup being typed is often incomplete.
7. ~~Typing and extras from Design 5~~ Done: `>` (an on-type formatting trigger registered
   for `.cshtml` only) inserts the end tag unless the element is void, self-closing or
   already closed; linked editing ranges and document highlight pair an element's start and
   end tag names; folding covers elements, `@{ }` blocks, directives with a body and
   comments.
8. Inline JS colouring (Design 6). *(Follow-up PR.)*
9. Inline CSS colouring (Design 6), with ExCSS's tokenizer. *(Follow-up PR.)*
10. ~~Completion `isIncomplete`: `false` for Roslyn lists, `true` for `.cshtml` lists without a
    C# part (see "Completion list behaviour")~~ Done.
11. ~~Remove the SDK 8 fallbacks, now that SDK 8 and 9 are dropped: hint-name guessing
    (`guessRazorHintNames`) and the `#line` token scan in `Razor.fs`, and the "None on SDK 8"
    branches and comments around them~~ Done.

Steps 1–4 and 6 landed in
[#437](https://github.com/razzmatazz/csharp-language-server/pull/437); 5a in
[#438](https://github.com/razzmatazz/csharp-language-server/pull/438); 10 and 11 in
[#440](https://github.com/razzmatazz/csharp-language-server/pull/440), with 5b, 7 and HTML
colouring; 8 and 9 are left for follow-up PRs.

Each step: tests in the handler's own test file in `tests/CSharpLanguageServer.Tests`, against
the `razorProject` fixture on SDK 10; only behaviour that goes through SDK-specific Razor
reflection also runs on the older SDK 10 bands (`[<TestCase("10.0.100")>]`,
`[<TestCase("10.0.300")>]` with `rentFixtureWithSdk`). Plus a README
update (Razor section) and a CHANGELOG line.

---

## Open questions

- ~~Is the generator run result reachable from the `Solution` we hold?~~ Yes, through
  `Project.GetSourceGeneratorRunResultAsync`.
- ~~Do source mappings cover `asp-for` values precisely enough for C# completion inside them?~~
  Yes: completion in `asp-for="Out|"` and an empty `asp-for="|"` offers the model's members
  (`completion works in tag helper asp-for values`).
- Should `.razor` components share this? The code document covers them too; component
  discovery and tokens differ.
