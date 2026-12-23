# Semantic token schema: standard by default, Roslyn's extended types on request

**Status:** not started. Findings come from comparing an Emacs buffer (eglot semantic tokens
on top of CC Mode `csharp-mode`) for a ~6,000-line business-logic file from a private
solution, and from reading Roslyn's LSP server and the VS Code C# extension.

## Problem

`Handlers/SemanticTokens.fs` mixes standard LSP token types with a few custom ones, and none of
its clients know the custom ones:

- **Emacs (eglot)** advertises only the standard types (`eglot-semantic-token-types`) and has
  no face for anything else. In the sample file ~290 `field`/`field.static` tokens and 20
  `constant.static` tokens were left uncoloured, while CC Mode coloured some of them before.
- **VS Code (vscode-csharp-ls)** contributes no `semanticTokenTypes` or `semanticTokenScopes`
  in its `package.json`, so custom types match no theme rule, and standard types use VS Code's
  default TextMate fallbacks instead of the C# grammar's scopes. Users see a visible recolour a
  moment after the server starts.

A second, separate mismatch: Roslyn's plain `Keyword` classification covers `int`, `var`,
`string`, `null`, `true`, `false` and `nameof`. We send all of them as `keyword`, so editors that
give type keywords and literals their own colours (CC Mode, tree-sitter, the C# TextMate
grammar) lose them. In the sample: 636 type keywords, 395 `null`/`true`/`false` and 180
`nameof` changed colour this way. Roslyn does the same, so this is not a parity gap; see
"Open questions".

Sample tally, semantic token type against CC Mode's face:

| Semantic token | Count | CC Mode face | Effect |
|---|---|---|---|
| `keyword` (`if`, `public`, `class`, …) | 3446 | keyword | agrees |
| `keyword` (`var`, `bool`, `decimal`, …) | 636 | type | keyword colour replaces type colour |
| `keyword` (`null`, `true`, `false`) | 395 | constant | keyword colour replaces constant colour |
| `keyword` (`nameof`) | 180 | function name | keyword colour |
| `method` | ~1500 | mostly function name | agrees |
| `class`, `interface`, `struct`, `enum` | ~800 | type or none | agrees or adds colour |
| `property`, `parameter`, `variable`, `enumMember` at use sites | ~5300 | none | adds colour (the useful part) |
| `field`, `field.static` | ~290 | none / variable | **no colour** (unknown type) |
| `constant.static` | 20 | none | **no colour** (unknown type) |

## What Roslyn does

`src/LanguageServer/Protocol/Handler/SemanticTokens/SemanticTokensSchema.cs` has two schemas,
picked by `clientSupportsVisualStudioExtensions` (a VS-only capability), not by the client's
advertised `tokenTypes`:

- **VS schema**: Roslyn classification names as token types, with a few mapped to LSP.
- **"Pure LSP" schema** (everyone else, including VS Code): exact matches go to standard LSP
  types (`ClassName`→`class`, `LocalName`→`variable`, `LabelName`→`label`,
  `PreprocessorKeyword`→`macro`, …). Everything else goes to a custom name from
  `CustomLspSemanticTokenNames.cs`: `controlKeyword`, `field`, `constant`, `extensionMethod`,
  `delegate`, `recordClass`, `recordStruct`, `stringVerbatim`, `stringEscapeCharacter`,
  `operatorOverloaded`, `punctuation`, `excludedCode`, `xmlDocComment*`, `regex*`, `json*`, ….
  The legend lists every standard type first, then the custom ones.
- Modifiers: `static`, `ReassignedVariable`, `deprecated`.

The VS Code C# extension (dotnet/vscode-csharp `package.json`) makes those custom names usable:

- `semanticTokenTypes` declares each with a `superType` (`field`→`property`,
  `constant`→`variable`, `controlKeyword`→`keyword`, `extensionMethod`→`method`,
  `recordClass`→`class`, `recordStruct`→`struct`, `delegate`→`method`, `module`→`namespace`,
  `stringVerbatim`/`stringEscapeCharacter`→`string`), so themes fall back sensibly.
- `semanticTokenScopes` for `csharp` maps tokens to the C# grammar's TextMate scopes
  (`keyword`→`keyword.cs`, `controlKeyword`→`keyword.control.cs`,
  `field`→`entity.name.variable.field.cs`, `constant`→`variable.other.constant`,
  `typeParameter`→`entity.name.type.type-parameter`, `regex*`/`json*`/`xmlDocComment*` →
  their grammar scopes), so a theme's TextMate colours carry over to semantic tokens.

## How a client signals support

**At `initialize`:** LSP already has the hook. `ClientCapabilities.textDocument.semanticTokens`
carries `tokenTypes` and `tokenModifiers`, the types the client understands. Using it:

- eglot sends the standard list, so it gets standard types only (good).
- `vscode-languageclient` always sends a fixed standard list (`SemanticTokensFeature`
  `fillClientCapabilities`); the types an extension declares in `package.json` are **not**
  added. vscode-csharp-ls can still advertise them (step 4 of "vscode-csharp-ls changes"): a small `StaticFeature` registered on the
  `LanguageClient` can append the custom names to
  `capabilities.textDocument.semanticTokens.tokenTypes` in its own `fillClientCapabilities`.
- As a fallback for clients that can't change their capabilities, add an opt-in setting read
  from `initializationOptions` (applied before registration, see `LifeCycle.fs`), e.g.
  `csharp.semanticTokens.extendedTypes: true`.

**On config change:** the legend is fixed when semantic tokens are registered. csharp-ls
registers once, in `initialized` (`LifeCycle.fs`), and never re-registers. Switching schemas at
runtime would need `client/unregisterCapability` + `client/registerCapability` with the new
legend, then `workspace/semanticTokens/refresh`, and only works for clients with
`dynamicRegistration`; with static registration (`provider` in `initialize`'s result) it can't be
done. Recommendation: decide at `initialize` only, and document that changing the setting needs
a server restart. Revisit only if someone asks.

## Proposed change

1. **Choose each token's type per client.** Keep a Roslyn-compatible mapping (custom names as
   in `CustomLspSemanticTokenNames.cs`), each custom name with a standard fallback that matches
   vscode-csharp's `superType`. For each custom name, send it if the client listed it in
   `tokenTypes` (or the opt-in setting is on), otherwise send its fallback. Build the legend
   from the result.
   - Fallbacks for clients without extended types: `field`→`property`,
     `constant`→`variable` + `readonly` modifier, `controlKeyword`→`keyword`,
     `extensionMethod`→`method`, `delegate`→`class` (today's mapping),
     `recordClass`→`class`, `recordStruct`→`struct`, `stringVerbatim`/`stringEscapeCharacter`
     →`string`, `regex*`→`regexp`, `json*`→the closest of `string`/`number`/`keyword`/
     `property`/`operator`/`comment`.
   - Map `LabelName`→`label` and `PreprocessorKeyword`→`macro`, as Roslyn does.
   - Razor and HTML tokens in `.cshtml` work the same way; see the `.cshtml` section.
2. **Modifiers:** add `deprecated` (`ObsoleteSymbol`) and `readonly` (for the `constant`
   fallback). Add `reassignedVariable` only when the client listed it (Roslyn spells it
   `ReassignedVariable`; match Roslyn's spelling so vscode-csharp's scopes work).
3. **vscode-csharp-ls** (separate repo and PR): see "vscode-csharp-ls changes" below.
4. **Docs:** `docs/features.md`: which types are sent, how to opt in, and that the choice is
   made at startup.

## `.cshtml`: Razor and markup tokens

Razor highlighting itself landed with `plans/razor-markup-support.md` (Design 4, steps 3a/3b):
C# in a `.cshtml` goes through the same classification map as `.cs`, so everything above
applies to it unchanged. Razor and HTML constructs come from the Razor syntax tree
(`razorClassificationTypeName` in `Handlers/SemanticTokens.fs`) and are sent as standard
types only:

| Construct | csharp-ls today | Roslyn's Razor server |
|---|---|---|
| `@` transition | `keyword` | `razorTransition` |
| directive keyword (`@model`, `@inject`, …) | `keyword` | `razorDirective` (+ `razorDirectiveColon`, `razorDirectiveAttribute`) |
| `@* *@` comment | `comment` | `razorComment`, `razorCommentTransition`, `razorCommentStar` |
| tag helper element | `class` | `razorTagHelperElement` |
| tag helper bound attribute | `property` | `razorTagHelperAttribute` |
| HTML element | `type` | `markupElement` |
| HTML attribute | `property` | `markupAttribute` |
| HTML attribute value / quotes | `string` | `markupAttributeValue` / `markupAttributeQuote` |
| HTML comment | `comment` | `markupComment`, `markupCommentPunctuation` |
| `<`, `>`, `/>` | not sent | `markupTagDelimiter` |
| `=` in attributes | not sent | `markupOperator` |

Roslyn's names are in `src/Razor/.../Microsoft.CodeAnalysis.Razor.Workspaces/SemanticTokens/
SemanticTokenTypes.cs`. vscode-csharp declares them in `semanticTokenTypes` (no `superType`)
and maps them, under `semanticTokenScopes` for language `aspnetcorerazor`, to HTML and Razor
TextMate scopes (`markupElement`→`entity.name.tag.html`,
`markupAttribute`→`entity.other.attribute-name.html`,
`razorTagHelperElement`→`entity.name.class.element.taghelper`,
`razorDirective`→`keyword.control.razor.directive`, …). So in VS Code, markup tokens get the
same colours the HTML grammar would give them.

Proposal: treat these exactly like the C# custom names: a Razor name when the client lists it
in `tokenTypes` (or opts in), today's standard type otherwise. The two delimiter/operator types
are sent only to clients that list them, since no standard type fits.

**Leaving HTML out** (was a separate `TODO.md` entry, the 0.31 regression): clients that colour
HTML themselves (Emacs's web-mode, tree-sitter modes) lose their colours to our `type`/
`property`/`string` HTML tokens; in Emacs, eglot's `face` hides web-mode's `font-lock-face`.
Add a setting (e.g. `csharp.razor.htmlSemanticTokens`, default on) that drops the
`html - element`, `html - attribute` and `html - attribute value` tokens (and their
`markup*` equivalents) while keeping C#, Razor directives, comments and tag helpers, so editors
like web-mode work as before 0.31. This is the markup case of the "leave out purely lexical
tokens" open question below; use one consistent setting style for both.

VS Code users don't get any of this yet: vscode-csharp-ls doesn't send `.cshtml` to the
server (see below).

## vscode-csharp-ls changes (separate PR)

Checked against vscode-csharp-ls `master` (0.0.37) and its latest branch: it sets
`razorSupport: true` and watches `**/*.cshtml` for file events, but its `documentSelector` is
only `{ scheme: 'file', language: 'csharp' }` (plus `scheme: 'csharp'` for decompiled
documents), and it activates on `onLanguage:csharp` only. So `.cshtml` files are never synced
to the server, and none of csharp-ls's Razor support (completion, hover, definition, semantic
tokens, folding, …) reaches VS Code users. Its `package.json` also contributes no
`semanticTokenTypes` or `semanticTokenScopes`.

One PR there, after the csharp-ls side has shipped (or behind a version check):

1. **Send `.cshtml` to the server.** Add a selector for `.cshtml`. A pattern
   (`{ scheme: 'file', pattern: '**/*.cshtml' }`) works whatever language ID VS Code assigns;
   find out what that is without the Microsoft C# extension (`aspnetcorerazor` comes from it;
   otherwise maybe `razor` from VS Code's built-in grammar, or `html`), and add the matching
   `onLanguage:` activation event so opening a `.cshtml` starts the server.
2. **Declare the token types.** Copy vscode-csharp's `semanticTokenTypes` (with `superType`)
   for the C# custom names and the `razor*`/`markup*` names.
3. **Map them to TextMate scopes.** Copy vscode-csharp's `semanticTokenScopes` blocks for
   `csharp` and for the `.cshtml` language ID from step 1 (vscode-csharp's is keyed on
   `aspnetcorerazor`; re-key it if the ID differs).
4. **Advertise them.** A `StaticFeature` whose `fillClientCapabilities` appends the custom names
   to `capabilities.textDocument.semanticTokens.tokenTypes` (and `reassignedVariable` to
   `tokenModifiers`), so csharp-ls picks the extended schema.
5. **Conflicts with the Microsoft C# extension.** If both extensions are installed, both
   may claim `.cshtml` and both contribute the same token type IDs; check that VS Code
   tolerates the duplicate `semanticTokenTypes` declarations, and document which extension
   should be disabled.
6. Check by hand: open a `.cs` and a `.cshtml` file and confirm there's no recolour flash once
   the server starts, and that tag helpers, directives and HTML colour like the grammar.

## Tests

In `tests/CSharpLanguageServer.Tests/SemanticTokenTests.fs` (SDK 10 only):

- With the default test client capabilities (standard types only): the legend has no custom
  names; a field decodes as `property`, a `const` as `variable` + `readonly`, `if` as
  `keyword`.
- With `field`, `constant` and `controlKeyword` added to `tokenTypes`: the legend contains them
  and the same tokens decode to them.
- With the opt-in setting in `initializationOptions` and standard `tokenTypes`: extended names
  are sent.
- An `[Obsolete]` member's use site carries `deprecated`.
- `.cshtml` (`razorProject` fixture): with standard `tokenTypes`, a tag helper element decodes as
  `class` and an HTML element as `type`, as today; with `razorTagHelperElement`/`markupElement`
  listed, they decode to those; with `csharp.razor.htmlSemanticTokens: false`, HTML elements,
  attributes and values have no tokens while tag helpers and C# still do.

## Open questions

- **Keywords that hide syntax colours** (`int`, `null`, `true`, `nameof` as `keyword`). Roslyn
  does the same, and VS Code maps `keyword`→`keyword.cs`. For eglot and tree-sitter users an
  option to leave out purely lexical tokens (keywords, strings, numbers, comments, operators)
  would keep the editor's own finer colouring. This is the C# side of the `.cshtml`
  "leave HTML out" setting above and should share its setting style.
- Whether to keep sending `field` to clients that opt in but have no theme rule for it.
  `superType` covers this in VS Code; other clients get the fallback unless they listed it.
- Emacs: eglot users who want fields coloured differently from properties would need eglot to
  advertise `field` (customising `eglot-semantic-token-types` and adding a face). Worth a line
  in `docs/features.md` once this lands.
