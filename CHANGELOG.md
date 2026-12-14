# Changelog
All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/).

## [Unreleased]
* Upgrade MSBuild packages to 18.13.1, ICSharpCode.Decompiler to 11.3 and other dependencies
  - By @razzmatazz
* New `csharp-ls server --stdio` and `csharp-ls diagnose` commands; running `csharp-ls` without a command still works but is deprecated and logs a warning
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/457
* Faster file open, typing and find references in large solutions: opening or closing a document with unchanged text no longer forks the solution, source generators rerun when a document is saved instead of on every edit, and references and highlights cascade like Roslyn's own Find References
  - By @chinwobble in https://github.com/razzmatazz/csharp-language-server/pull/455
* A performance harness in `perf/` drives a build over stdio against a real solution and compares two builds (A/B)
  - By @chinwobble in https://github.com/razzmatazz/csharp-language-server/pull/455
* Workspace diagnostics polls are held until the solution changes, instead of VS Code re-polling every 2 seconds
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/453
* Workspace diagnostics no longer drop a whole project's report when it has a diagnostic with no location (e.g. CS5001)
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/453
* `--rpclog` lines start with a timestamp and the milliseconds since the previous line
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/453
* Workspace diagnostics no longer re-send Razor views and files shared by several projects on every poll, which slowed down other requests in VS Code
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/451
* Highlights, references, go to definition on a declaration, call and type hierarchy work inside decompiled `csharp:/` documents, and their outline no longer shows an internal path
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/450
* Go to definition into assemblies and source-generated code returns `csharp:/` documents by default for clients that support LSP 3.18 `workspace/textDocumentContent`
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/449
* Go to definition, hover and other navigation work inside decompiled and source-generated `csharp:/` documents
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/449
* Format several ranges in one request with LSP 3.18 `textDocument/rangesFormatting`, for clients that support it
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/448
* Move refactorings, such as move type to file, have the `refactor.move` code action kind
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/447
* Signature help highlights the parameter of the last argument instead of the first, and highlights none past the last parameter for clients that support it
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/446
* Edits and workspace diagnostic reports for documents with no version send `"version": null`, as the protocol requires, instead of leaving it out
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/445
* Decompiled and source-generated `csharp:/` documents can be fetched with LSP 3.18 `workspace/textDocumentContent`, for clients that support it
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/444
* Expand and shrink selection by syntax (`textDocument/selectionRange`) in C# and `.cshtml` files
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/443
* Fix go to definition on a namespace from a referenced assembly, such as `System` in `using System;`, failing with `NullReferenceException`
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/443
* Go to implementation on a partial member reaches its source-generated implementing part, such as a `[GeneratedRegex]` method's
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/442
* Completion lists values of the expected type, like enum members in an enum-typed tag helper attribute, first
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/441
* HTML in Razor (`.cshtml`) files: completion and hover for elements, attributes and values, colouring, closing tags on `>`, linked editing and highlight of matching tags, and folding
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/440
* Razor (`.cshtml`) support no longer works with .NET SDK 8, which is out of support
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/440
* Completion no longer marks C# lists incomplete, so clients filter them as you type instead of asking the server again on every keystroke
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/440
* .NET SDK 8 and 9 are out of support and no longer tested; they should keep working, but issues specific to them may not be fixed
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/439
* Completion of Razor directives and keywords after `@` in `.cshtml` files, and hover on directives
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/438
* Tag helpers in Razor (`.cshtml`) files: completion of tag helper elements and attributes, and hover, go to definition, type definition, implementation, references and document highlight on them, with .NET SDK 9 or later
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/437
* Hover returns the range of the hovered token, so clients highlight the whole name
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/437
* Semantic tokens for Razor (`.cshtml`) files: C#, directives, comments and tag helpers, with .NET SDK 9 or later
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/437
* Fix Razor (`.cshtml`) files showing diagnostics from the generated C#'s own code, such as "Unnecessary using directive"
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/437
* Fix completion in Razor Pages (`.cshtml` with `@page`) returning no items
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/436
* Fix `textDocument/implementation` on a virtual/abstract member returning the declaration itself instead of its overrides
  - Reported by @CresentMoon in https://github.com/razzmatazz/csharp-language-server/issues/434, fixed by @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/435

## [0.29.0] - 2026-11-18 / Merkinė
* Accept settings in the `initialize` request's `initializationOptions`, in the same `{ "csharp": { ... } }` shape as `workspace/didChangeConfiguration`, applied before the server capabilities are computed; `$/csharp/debugInfo` now reports the effective configuration
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/428
* Fix `textDocument/codeAction` being advertised both statically in the `initialize` response and via `client/registerCapability` when the client supports dynamic registration; `codeActionProvider` is now omitted from server capabilities in that case
  - By @razzmatazz
* Run `dotnet restore` on projects that look unrestored when loading the solution, then load it again, like Roslyn's own language server does; this also covers projects restored by a different .NET SDK, which otherwise load silently with no framework references (e.g. a `net10.0` project once SDK 11 is installed)
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/429
* Fix Razor (`.cshtml`) support when the project is evaluated by .NET SDK 11, whose Razor source generator needs Roslyn 5.12: bump Roslyn to 5.12.0, ICSharpCode.Decompiler to 11.2 and other dependencies
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/430
* Target .NET 11: csharp-ls now requires the .NET 11 SDK; projects targeting `net10.0` and older keep loading as before
  - Reported by @Krujo in https://github.com/razzmatazz/csharp-language-server/issues/427, fixed by @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/431
* Show a short, actionable error (e.g. the missing .NET SDK) when a solution fails to load, and shorten load progress messages
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/432

**Full Changelog**: https://github.com/razzmatazz/csharp-language-server/compare/0.28.0...0.29.0

## [0.28.0] - 2026-09-13 / Klebiškis
* Speed up analyzer-enabled diagnostics by sharing project-wide analyzer results across document requests for the same Roslyn solution snapshot
  - Reported and fixed by @alsi-lawr in https://github.com/razzmatazz/csharp-language-server/issues/403 and https://github.com/razzmatazz/csharp-language-server/pull/404
* Fix `.slnf` solution filters being ignored when the declared project set is read from the solution: the set was read from the filter's parent solution, so on a filtered solution the load progress reported counts like `(74/358)` with the percentage stuck at 20, and the workspace-global `TargetFramework` intersection wrongly included projects the filter excludes
  - By @pbednarcik in https://github.com/razzmatazz/csharp-language-server/pull/422
* Fix `textDocument/completion` (and other interactive requests) stalling when analyzers are enabled on a multi-project solution: `workspace/diagnostic` now analyzes one project at a time instead of fanning out across every project concurrently
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/421
* Fix every position-based request answering null on multi-targeted projects: a file of a `<TargetFrameworks>` project has one Roslyn document per target framework, which the document lookup treated as ambiguous and resolved to `None`; the lookup now picks the flavor with the best TFM (same rule as workspace-global TFM selection, mirroring how Visual Studio auto-selects a default project context), leaving genuinely linked files (one path in different project files) ambiguous as before
  - By @pbednarcik in https://github.com/razzmatazz/csharp-language-server/pull/420
* Report per-project progress while loading a solution: `$/progress` reports now carry a message like `Project (34/88)` and a monotonically increasing percentage, so clients can display load progress and estimate readiness
  - By @pbednarcik in https://github.com/razzmatazz/csharp-language-server/pull/417
* Match request uris to workspace folders case-insensitively on Windows: Windows paths are case-insensitive, and a client may send a differently cased uri (for example a lowercase drive letter) than the announced workspace root, which previously made requests silently miss the workspace and answer null
  - By @pbednarcik in https://github.com/razzmatazz/csharp-language-server/pull/418
* Fix `textDocument/references` with `includeDeclaration` crashing (`-32603 Internal error`) on a symbol from an assembly not referenced by an arbitrary "first" project in the solution; metadata locations are now resolved against the project that owns the requesting document instead
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/416

**Full Changelog**: https://github.com/razzmatazz/csharp-language-server/compare/0.27.0...0.28.0

## [0.27.0] - 2026-08-24 / Vartai
* Speed up the per-request document lookup: resolve the request uri through Roslyn's indexed `Solution.GetDocumentIdsWithFilePath` instead of scanning every document of every project (~6x faster `textDocument/definition` on a large solution)
  - By @pbednarcik in https://github.com/razzmatazz/csharp-language-server/pull/414
* Implement `callHierarchy/outgoingCalls`, previously a stub returning `null`; the handler resolves the prepared item back to its symbol, walks its declaration bodies for invocations and object creations, and resolves each through the semantic model
  - By @pbednarcik in https://github.com/razzmatazz/csharp-language-server/pull/412
* Fix `textDocument/references` and `callHierarchy/incomingCalls` leaking a dynamic assembly (and associated loader handles) on every request; `WorkspaceServicesInterceptor`'s `ProxyGenerator` is now created once (`static let`) instead of per-call
  - By @pbednarcik in https://github.com/razzmatazz/csharp-language-server/pull/410
* Re-enable Razor tests: upgrade Roslyn packages to 5.9.0 (now satisfies .NET SDK 10.0.400's Razor generator requirement) and fix Razor hover/references resolving to the wrong token under Roslyn's newer `#line` directive format
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/408
* Fix a project with a platform-specific TFM (e.g. `net10.0-windows`) forcing that TFM onto every other project in the solution, breaking package resolution and producing phantom errors; a workspace-global `TargetFramework` is now only applied when every project declares it
  - Reported and fixed by @ErnieBernie10 in https://github.com/razzmatazz/csharp-language-server/issues/405 and https://github.com/razzmatazz/csharp-language-server/pull/406
  - @arakis explored the same fix earlier in https://github.com/razzmatazz/csharp-language-server/pull/378
* Fix workspace pull diagnostics returning `unchanged` after source document edits, which could leave clients with stale results
  - Reported and fixed by @alsi-lawr in https://github.com/razzmatazz/csharp-language-server/issues/401 and https://github.com/razzmatazz/csharp-language-server/pull/402
* Fix decompiled metadata navigation stripping trailing characters from type names and failing for nested types; attach loose documents to the nearest containing project in nested-project layouts
  - By @alsi-lawr in https://github.com/razzmatazz/csharp-language-server/pull/396
* Fix `textDocument/formatting` ignoring `insertFinalNewline`/`trimFinalNewlines` options; both are now applied after full-document formatting, preserving the document's existing line-ending convention
  - By @alsi-lawr in https://github.com/razzmatazz/csharp-language-server/pull/400
* Fix a crash where a failed stdout write left the JSON-RPC transport in a broken state instead of shutting it down cleanly and failing pending calls
  - By @alsi-lawr in https://github.com/razzmatazz/csharp-language-server/pull/398
* Fix multi-root workspace document routing picking the wrong sibling-prefixed folder (e.g. `app` vs `application`); fix workspace actor terminating when the last workspace folder is removed
  - By @alsi-lawr in https://github.com/razzmatazz/csharp-language-server/pull/397
* Fix dynamic registrations (e.g. `textDocument/diagnostic` selectors) being built before the initial workspace configuration was loaded, causing settings like `razorSupport` to be ignored at startup
  - By @alsi-lawr in https://github.com/razzmatazz/csharp-language-server/pull/399
* Map hidden diagnostics to LSP hints
  - By @alsi-lawr in https://github.com/razzmatazz/csharp-language-server/pull/387
* Add semantic-token support for embedded regex and JSON strings, including strings annotated with `[StringSyntax]`
  - By @alsi-lawr in https://github.com/razzmatazz/csharp-language-server/pull/385
* Expand XML documentation comment rendering
  - By @alsi-lawr in https://github.com/razzmatazz/csharp-language-server/pull/383
* Add Nix packaging and development flow
  - By @alsi-lawr in https://github.com/razzmatazz/csharp-language-server/pull/381

**Full Changelog**: https://github.com/razzmatazz/csharp-language-server/compare/0.26.0...0.27.0

## [0.26.0] - 2026-07-15 / Dūmiškės
* Reduce superfluous `textDocument/inlayHint` noise: suppress redundant parameter-name and `var` type hints, and remove implicit lambda-parameter type hints entirely
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/375 and https://github.com/razzmatazz/csharp-language-server/pull/376
* Upgrade Roslyn (`Microsoft.CodeAnalysis.*`) packages to 5.6.0 and MSBuild (`Microsoft.Build`/`Microsoft.Build.Framework`) packages to 18.7.1
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/374
* Fix Razor support breaking on .NET SDK 10.0.300+: the Razor source generator's `HintName` format
  changed to preserve `/` directory separators instead of flattening them to `_`; `solutionGetRazorDocumentForPath`
  now matches both the old (SDK ≤ 10.0.2xx) and new (SDK ≥ 10.0.300) formats
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/374
* Fix `textDocument/implementation` and `textDocument/references` (with `includeDeclaration`) returning no locations for BCL/decompiled symbols; definition locations are now resolved via `workspaceFolderSymbolLocations`, triggering decompilation when `useMetadataUris` is enabled, just like `textDocument/definition`
  - Reported by @stigl-cc in https://github.com/razzmatazz/csharp-language-server/issues/319

**Full Changelog**: https://github.com/razzmatazz/csharp-language-server/compare/0.25.0...0.26.0

## [0.25.0] - 2026-06-11 / Punia
* Speed up solution load: read target frameworks from project XML directly, falling back to MSBuild `ProjectCollection` only when needed; run probes in parallel
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/369
* Switch `Runtime.JsonRpc` JSON serialization to `System.Text.Json`
* Add workspace phase tracking and handle server runtime reconfiguration gracefully
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/362
* Fix Razor go-to-references and source-file lookup broken by .NET SDK 10.0.300; fix analyzer tests broken by same SDK update
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/363
* Fix `textDocument/implementation` returning no results for class symbols; derived classes are now returned via `FindDerivedClassesAsync` in addition to interface implementors
  - By @dee-rv in https://github.com/razzmatazz/csharp-language-server/pull/360

**Full Changelog**: https://github.com/razzmatazz/csharp-language-server/compare/0.24.0...0.25.0

## [0.24.0] - 2026-04-16 / Ignalina
* Fix pull diagnostics with VS Code: stop `workspace/diagnostic` busy loop, clear stale diagnostics after `analyzersEnabled` toggle, re-fetch config on `workspace/didChangeConfiguration`
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/354
* Add `csharp.analyzersEnabled` configuration setting to enable Roslyn analyzers on demand; analyzers are now off by default to avoid unexpected latency
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/353
* Add Roslyn analyzer support: diagnostics now include IDE code-style rules and third-party NuGet analyzer packages alongside compiler errors
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/351
* Add go-to-definition and `csharp/metadata` support for source-generated documents (requires `metadataUris` feature)
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/350
* Fix semantic tokens so constants and fields have their own separate symbol kinds
  - By @jktjkt15 in https://github.com/razzmatazz/csharp-language-server/pull/349
* Fix compatibility with LSP clients that return errors for unsupported server→client requests (e.g. Claude Code built-in LSP client)
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/348
  - Reported by @anthropics in https://github.com/anthropics/claude-code/issues/16360
* Add support for specifying output locale via `--locale` / `csharp.locale` / `DOTNET_CLI_UI_LANGUAGE`
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/346
* Fix `completionItem/resolve` crash when client sends sentinel `-1` positions in `textEdit`
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/344
  - Reported by @lightningund in https://github.com/razzmatazz/csharp-language-server/issues/323
* More workspace/state management race fixes
  - By @razzmatazzz in https://github.com/razzmatazz/csharp-language-server/pull/343

**Full Changelog**: https://github.com/razzmatazz/csharp-language-server/compare/0.23.0...0.24.0

## [0.23.0] - 2026-04-08 / Skuodas
* Fix runaway `workspace/diagnostic` traffic and CPU usage when used with VS Code
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/341
* Fix several server-state race conditions and refactor request scheduling internals
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/340
* Enable solution load on-demand, fixing several concurrency issues in the process
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/337
* Add support for textDocument/foldingRange
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/334
* Fixes a crash in symbolGetMetadataName for some symbols in Roslyn documents
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/332
* Add custom JSON-RPC server implementation, rewrite how requests are scheduled
  - This should improve performance significantly and fix some of the file/state tracking issues that have been seen since 0.22.0
  - Support for $/logTrace has been added
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/330
* Fix initialization crash when RootPath is not a valid URI (e.g. with crush/powernap on Windows)
  - Reported by @ktos in https://github.com/razzmatazz/csharp-language-server/issues/326
* Fix the root range in DocumentSymbol is always 0,0
  - By @qrasmont in https://github.com/razzmatazz/csharp-language-server/pull/329
* Upgrade Roslyn lib to 5.3.0, MSBuild to 18.4.0
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/325
* Fix Razor support with .NET SDK 10.201
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/325

**Full Changelog**: https://github.com/razzmatazz/csharp-language-server/compare/0.22.0...0.23.0

## [0.22.0] - 2026-02-05 / Mažeikiai
* Improve performance of workspace diagnostics
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/commit/848b323ac6593d52adb9f566e76a3eaa0957095f
* Fix more of document sync issues to handle textDocument/didClose properly, for .e.g
  files that are not saved to disk.
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/311
* Check Window.WorkDoneProgress capability before calling WindowWorkDoneProgressCreate; fixes Claude Code
  - By @HowardvanRooijen in https://github.com/razzmatazz/csharp-language-server/pull/309
* Update Microsoft.Build.Locator to 1.10.12
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/296
* Add experimental support for Razor (.cshtml) files. "razor-support" feature needs to be enabled via command line
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/273
* Add suggestion to install specific dotnet sdk version
  - By @jhamm in https://github.com/razzmatazz/csharp-language-server/pull/299
  - Reported by @pandasoli in https://github.com/razzmatazz/csharp-language-server/issues/215
* Restore dynamic server capability registration
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/303

**Full Changelog**: https://github.com/razzmatazz/csharp-language-server/compare/0.21.0...0.22.0

## [0.21.0] - 2026-01-02 / Klaipėda
* Do not emit csharp:/ urls when client does not have this capability enabled.
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/298
  - This is a breaking change, please set `experimental.csharp.metadataUris` client capability to `true`.
* Fix go-to-definition in metadata, csharp/metadata endpoint
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/293 and https://github.com/razzmatazz/csharp-language-server/pull/294
  - Reported by @samwcoulter in https://github.com/razzmatazz/csharp-language-server/issues/289
* Upgrade Roslyn libs to 5.0.0
* csharp-ls will now use and require the .NET 10 runtime/SDK
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/281
* Fix how title is formatted for nested code actions
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/295

**Full Changelog**: https://github.com/razzmatazz/csharp-language-server/compare/0.20.0...0.21.0

## [0.20.0] - 2025-11-13 / Kulautuva
* Actually selected the most optimal fx for multiple projects when loading a solution:
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/286
  - Reported by @badly-drawn-wizards in https://github.com/razzmatazz/csharp-language-server/issues/280
* Actually ingest InitializeParams.rootPath and .rootUri to determine workspace root:
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/283
* Add `--diagnose` command option to run basic diagnostics interactively
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/224
* Fix `textDocument/codeAction` for extracting an interface
  - By @alsi-lawr in https://github.com/razzmatazz/csharp-language-server/pull/267
* Will use static server capability registration, unless required (i.e. for workspace/didChangeWatchedFiles).
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/263
* Fix semantic tokens for multi-line literals
  - By @onion108 in https://github.com/razzmatazz/csharp-language-server/pull/261
* Print request stats in debug mode.
  - By @razzmatazz in https://github.com/razzmatazz/csharp-language-server/pull/258

**Full Changelog**: https://github.com/razzmatazz/csharp-language-server/compare/0.19.0...0.20.0

## [0.19.0] - 2025-08-20 / Kapčiamiestis
* Select common target framework when multiple projects are found
  - By @AdeAttwood in https://github.com/razzmatazz/csharp-language-server/pull/253
* Fix how completion item details are resolved
  - https://github.com/razzmatazz/csharp-language-server/pull/251
* Apply simple heuristics to select a .sln/.slnx file when multiple are found.
  - https://github.com/razzmatazz/csharp-language-server/pull/250
* Print error mesage to stderr in case of invalid args or a server crash.
  - Fixed by @zachristmas in https://github.com/zachristmas/csharp-language-server
* Fix completion item kind for an extension method
  - Reported by @sharpchen in https://github.com/razzmatazz/csharp-language-server/issues/237
  - Fixed in https://github.com/razzmatazz/csharp-language-server/pull/238
* Documentation formatting fixes
  - Reported by @prashanthbabu07 in https://github.com/razzmatazz/csharp-language-server/issues/247
  - Fixed in https://github.com/razzmatazz/csharp-language-server/pull/248

**Full Changelog**: https://github.com/razzmatazz/csharp-language-server/compare/0.18.0...0.19.0

## [0.18.0] - 2025-06-23 / Pabradė
* Upgrade Roslyn to 4.14.0
* Use diagnostic url from Roslyn
  - By @CoolCoderSuper https://github.com/razzmatazz/csharp-language-server/pull/227
* Support loading slnx files
  - By @CoolCoderSuper https://github.com/razzmatazz/csharp-language-server/pull/226
* Fix how doc strings are rendered
  - https://github.com/razzmatazz/csharp-language-server/pull/228
* Implement (experimental) support for loading multi-tfm solutions
  - https://github.com/razzmatazz/csharp-language-server/pull/205
* Implement workspace diagnostics
  - https://github.com/razzmatazz/csharp-language-server/pull/235

**Full Changelog**: https://github.com/razzmatazz/csharp-language-server/compare/0.17.0...0.18.0

## [0.17.0] - 2025-04-30 / Krokšlys
* Upgrade Roslyn to 4.13.0
  - https://github.com/razzmatazz/csharp-language-server/pull/220
* csharp-ls will now use and require .NET 9 runtime/SDK
  - PR by @lapponiandevil in https://github.com/razzmatazz/csharp-language-server/pull/222
* Upgrade Ionide.LanguageServerProtocol to 0.7.0:
  - https://github.com/razzmatazz/csharp-language-server/pull/221
* Reduce startup notifications by using "window/logMessage"
  - By @nikolightsaber in https://github.com/razzmatazz/csharp-language-server/pull/217
* Make sure `.editorconfig` settings are respected, add `csharp.applyFormattingOptions` override (defaults to false):
  - By @DmitryHudrich in https://github.com/razzmatazz/csharp-language-server/pull/204

**Full Changelog**: https://github.com/razzmatazz/csharp-language-server/compare/0.16.0...0.17.0

## [0.16.0] - 2024-12-24 / Nemunaitis
* Upgrade Roslyn to 4.12.0
* Fix an issue where server breaks when inspecting class/properties involved in source-generated code:
  - By @granitrocky in https://github.com/razzmatazz/csharp-language-server/pull/189
* Make sure textDocument/findReferences respects Context.IncludeDeclaration
  - https://github.com/razzmatazz/csharp-language-server/pull/199
* Fix an issue where server would file on projects using code generators (like Asp.Net razor) on some of the endpoints:
  - https://github.com/razzmatazz/csharp-language-server/pull/190

**Full Changelog**: https://github.com/razzmatazz/csharp-language-server/compare/0.15.0...0.16.0

## [0.15.0] - 2024-08-15 / Šventoji
* Upgrade Roslyn to 4.10.0:
  - https://github.com/razzmatazz/csharp-language-server/pull/182
* Implement pull diagnostics for better performance;
  - https://github.com/razzmatazz/csharp-language-server/pull/174

**Full Changelog**: https://github.com/razzmatazz/csharp-language-server/compare/0.14.0...0.15.0

## [0.14.0] - 2024-06-23 / Palanga
* Speed up completion by not showing name suggestions or items from unimported namespaces
  - https://github.com/razzmatazz/csharp-language-server/pull/168
* Bump Ionide.LanguageServerProtocol to 0.6.0, fix some of the types used for dynamic registration
* Reduce noise when loading >10 project files, include currently loading project in progress bar.
  - By @BrianCArnold in https://github.com/razzmatazz/csharp-language-server/pull/162
* Register TextDocumentSync lazily
  - By Adam Tao @tcx4c70
* Support completionItem/resolve method to speed up completion;
  - By Adam Tao @tcx4c70
* Do not rename symbol in strings or comments, restore file rename
  - As reported by @Myrslaver in https://github.com/razzmatazz/csharp-language-server/issues/157
* Stop collecting symbols in method body
  - By Adam Tao @tcx4c70
* Fix TypeHierarchy registration
  - By Adam Tao @tcx4c70
* Fix wrong references number
  - By Adam Tao @tcx4c70
* Add progress reporting when loading a solution/project
  - By Adam Tao @tcx4c70
* More refactoring and fixes from rework branch:
  - By Adam Tao @tcx4c70, from https://github.com/tcx4c70/csharp-language-server/commits/rework/

**Full Changelog**: https://github.com/razzmatazz/csharp-language-server/compare/0.13.0...0.14.0

## [0.13.0] - 2024-05-08 / Baltoji Vokė
* Bump Ionide.LanguageServerProtocol dependency to v0.5.0
* Fix performance issue in completion handler introduced in 0.12.0
  - Reported by @DanielViberg in https://github.com/razzmatazz/csharp-language-server/issues/151, bisected by @DmitryHudrich
* Fix "Extract interface.." code action
  - Reported by @JorgeHerreraU in https://github.com/razzmatazz/csharp-language-server/issues/152
* Bump MSBuild, Argu and ICSharpCode.Decompiler dependency versions

**Full Changelog**: https://github.com/razzmatazz/csharp-language-server/compare/0.12.0...0.13.0

## [0.12.0] - 2024-04-22 / Valkininkai
* Update Roslyn 4.7.0->4.9.2 to support C# 12
  - PR by @arussellk: https://github.com/razzmatazz/csharp-language-server/pull/141
* Register server capabilities with the client lazily to improve startup performance
  - PR by @tcx4c70: https://github.com/razzmatazz/csharp-language-server/pull/102
* Rework logging to be based on Serilog
  - PR by @tcx4c70: https://github.com/razzmatazz/csharp-language-server/pull/134
* More refactoring by @tcx4c70
  - PR by @tcx4c70: https://github.com/razzmatazz/csharp-language-server/pull/102
* Change package management to CPM
  - PR by @tcx4c70: https://github.com/razzmatazz/csharp-language-server/pull/132

### More about Valkininkai, Lithuania
- [Valkininkai on WP](https://en.wikipedia.org/wiki/Valkininkai)
- [Google Images on Valkininkai](https://www.google.com/search?tbm=isch&q=valkininkai+lithuania)

## [0.11.0] - 2024-01-21 / Jieznas
* Update Ionide.LanguageServerProtocol dependency to v0.4.22
* refactoring by @tcx4c70
  - PR by @tcx4c70 in https://github.com/razzmatazz/csharp-language-server/pull/102
* csharp-ls will now use and require .NET 8 runtime/SDK
  - PR by @BeauCranston in https://github.com/razzmatazz/csharp-language-server/pull/122
* Add support for textDocument/typeDefinition
  - PR by @rudiejd in https://github.com/razzmatazz/csharp-language-server/pull/123

## [0.10.0] - 2023-11-04 / Seirijai
* Upgrade dependencies: Roslyn, ICSharpCode.Decompiler, Microsoft.Build;
* Fix for a crash in serverEventLoop
  - By @kstatz12 in https://github.com/razzmatazz/csharp-language-server/issues/113
* Possible fixes to https://github.com/razzmatazz/csharp-language-server/issues/62
and https://github.com/razzmatazz/csharp-language-server/issues/57
  - By Adam Tao @tcx4c70 in https://github.com/razzmatazz/csharp-language-server/pull/112
* Fix issues with code actions and other functionality that was
broken after upgrade to recent roslyn version.
  - Fixed by Adam Tao @tcx4c70 in https://github.com/razzmatazz/csharp-language-server/pull/111

## [0.9.0] - 2023-08-12 / Rūdninkai
* Make --solution cmd line param take effect even when the editor provides us
with `csharp.` settings;
  - By @vytautassurvila in https://github.com/razzmatazz/csharp-language-server/pull/105
* Upgrade dependencies: Roslyn, ICSharpCode.Decompiler, Microsoft.Build;
* Support formatting options
  - By @weirongxu in https://github.com/razzmatazz/csharp-language-server/pull/94

### More about Rūdninkai, Lithuania
- [Rūdninkai on WP](https://lt.wikipedia.org/wiki/R%C5%ABdninkai)
- [Google Images on Rūdninkai](https://www.google.com/search?tbm=isch&q=rudninkai+lithuania)

## [0.8.0] - 2023-05-06 / Varėna
* Add more symbols to documentSymbols & codeLens
  - By Adam Tao @tcx4c70 in https://github.com/razzmatazz/csharp-language-server/pull/87
* Support type and call hierarchy
  - By Adam Tao @tcx4c70 in https://github.com/razzmatazz/csharp-language-server/pull/74
* Semantic token types fix
  - By Adam Tao @tcx4c70 in https://github.com/razzmatazz/csharp-language-server/pull/84
* Fix crash if there is no newline at the end of the last line
  - By Adam Tao @tcx4c70 in https://github.com/razzmatazz/csharp-language-server/pull/83

### More about Varėna, Lithuania
- [Varėna on WP](https://en.wikipedia.org/wiki/Var%C4%97na)
- [Google Images on Varėna](https://www.google.com/search?tbm=isch&q=varena+lithuania)

## [0.7.1] - 2023-04-08 / Igliauka
* Avoid a crash when client does not signal textDocument/publishDiagnostics cap
  - Reported and fixed by @sharpSteff in https://github.com/razzmatazz/csharp-language-server/pull/77

### More about Igliauka, Lithuania
- [Google Images on Igliauka](https://www.google.com/search?tbm=isch&q=igliauka)

## [0.7.0] - 2023-03-25 / Simnas
* Update Roslyn libs to 4.6.0-1.final, Microsoft.Build* to 17.5.0
* Finish initialization early and load solution/project in background
  - Previous behaviour was causing problems in eglot (emacs) where client has a timeout set for server initialization
* Add support for server configuration via LSP:
  - `csharp.solution` - solution file to load
* Semantic token improvements
  - By Adam Tao @tcx4c70 in https://github.com/razzmatazz/csharp-language-server/pull/70
* Inlay hint support
  - By Adam Tao @tcx4c70 in https://github.com/razzmatazz/csharp-language-server/pull/71
  and https://github.com/razzmatazz/csharp-language-server/pull/73
* Remove timeout on handler for `codelens/resolve` -- that wasn't a good idea to begin with

### More about Simnas, Lithuania
- [Simnas on WP](https://en.wikipedia.org/wiki/Simnas)
- [Google Images on Simnas](https://www.google.com/search?tbm=isch&q=simnas)

## [0.6.1] - 2023-02-26 / Marcinkonys
* Fixes for Windows where file:// URIs were not parsed/built properly from native filenames before;
  - Reported by @blasco and @gorsheninmv in https://github.com/razzmatazz/csharp-language-server/issues/57
* Upgrade Roslyn to 4.5.0-2.final (from 4.4.0);
* Semantic token support
  - By Adam Tao @tcx4c70 in https://github.com/razzmatazz/csharp-language-server/pull/68
* Fix an issue where some of initial LSP requests deadlock.

### More about Marcinkonys, Lithuania
- [Google Images on Marcinkonys](https://www.google.com/search?tbm=isch&q=marcinkonys)
- [Čepkeliai Marsh](https://en.wikipedia.org/wiki/%C4%8Cepkeliai_Marsh)

## [0.6.0] - 2022-12-30 / Alytus
* Improve scheduling of background diagnostics processing;
* Support for the .NET SDK 7.0;
  - Note that there was an issue with .NET SDK 7 previews breaking SDK, you may need to do some cleanup, see:
    - https://github.com/dotnet/sdk/issues/28947
* csharp-ls will now require .NET 7 SDK
  - Thanks to @Decodetalkers in https://github.com/razzmatazz/csharp-language-server/pull/56
* Fixes for the `textDocument/prepareRename` request;
* Upgrade Microsoft.Build + Roslyn libs.

### More about Alytus, Lithuania
- [Google Images on Alytus](https://www.google.com/search?tbm=isch&q=alytus+lithuania)
- [Alytus on WP](https://en.wikipedia.org/wiki/Alytus)

## [0.5.7] - 2022-10-09 / Marijampolė
* Add support for `textDocument/prepareRename` request;
* Upgrade Microsoft.Build + Roslyn libs;
* Update `textDocument/documentSymbol` handler:
  - emit hierarchical symbol tree, where client supports it;
  - emit `DocumentSymbol[]` instead of `SymbolInformation[]`, the former of which has more info.

### More about Marijampolė, Lithuania
- [Google Images on Marijampolė](https://www.google.com/search?tbm=isch&q=marijampole+lithuania)
- [Marijampolė on WP](https://en.wikipedia.org/wiki/Marijampol%C4%97)

## [0.5.6] - 2022-09-05 / Birštonas
* Fix an issue where we would fail to generate code action list if one of code action providers would raise an exception; -- log the message to the log instead and continue with the next provider to be more resilent;
* Upgrade Microsoft.Build libs;
* Inject required roslyn WorkspaceServices so more refactorings work now:
  - pull member;
  - move static members to another class;
  - generate overrides;
  - others;
* Fix an issue where a new file was added to wrong project.

### More about Birštonas, Lithuania
- [Google Images on Birštonas](https://www.google.com/search?tbm=isch&q=birstonas+lithuania)
- [Birštonas on WP](https://en.wikipedia.org/wiki/Bir%C5%A1tonas)

## [0.5.5] - 2022-08-23 / Prienai
* Fix intermittent server crashes after upgrading to latest Ionide.LanguageServerProtocol:
  - https://github.com/razzmatazz/csharp-language-server/issues/44

### More about Prienai, Lithuania
- [Google Images on Prienai](https://www.google.com/search?tbm=isch&q=prienai+lithuania)
- [Prienai on WP](https://en.wikipedia.org/wiki/Prienai)

## [0.5.4] - 2022-08-20 / Šilavotas
* Upgrade roslyn libs to 4.4.0-1.final;
* Properly format + "localize" symbol names in `textDocument/documentSymbol` response;
  - Reported by @joefbsjr in https://github.com/razzmatazz/csharp-language-server/issues/42
* Properly format ITypeSymbol (structs/enums/classes) when displaying type info on `workspace/symbol` and other LSP requests;
  - Reported by @joefbsjr in https://github.com/razzmatazz/csharp-language-server/issues/41
* Load solution-in-sync when initializing. This will help "server initializing" notification work better for clients that depend on `initialize` request not to complete until the server/solution is properly loaded initialized.
  - Reported by @joefbsjr in https://github.com/razzmatazz/csharp-language-server/issues/40

### More about Šilavotas, Lithuania
- [Kitoks kaimas Prienų rajone](https://www.lrytas.lt/kultura/istorija/2021/08/07/news/kitoks-kaimas-prienu-rajone-kurio-neisdraske-net-sovietu-valdzia-bendruomenes-nariais-tampa-ir-kaunieciai-20347142)

## [0.5.3] - 2022-07-29 / Daugai
  https://www.google.com/search?tbm=isch&q=daugai+lithuania
* Fix (hopefully) how timeout on "textDocument/codeLens" works -- an empty result is returned now, and not as a request cancellation;
* Fix how request cancellation is signalled to down the pipes to StreamJsonRpc/Ionide.LSP -- we will unwrap AggregateException to expose TaskCanceledException:
  - see https://github.com/razzmatazz/csharp-language-server/issues/32 reported by @vytautassurvila;
* Add a fix for some editor where special urls on file path, like '#' were not handled properly:
  - PR https://github.com/razzmatazz/csharp-language-server/pull/38 by @tcx4c70

### More about Daugai, Lithuania
- [Google Images on Daugai](https://www.google.com/search?tbm=isch&q=daugai+lithuania)

## [0.5.2] - 2022-07-02 / Luksnėnai
* Update Roslyn, MSBuild and ICSharpCode.Decompiler;
* Fix how "unnecesary using directive" is exposed, hopefully:
  - fixes https://github.com/razzmatazz/csharp-language-server/issues/35 by @Decodetalkers;
* Expose actual csharp compiler diagnostics ids (e.g. CS0117) for nicer diagnostics messages.

## [0.5.1] - 2022-05-19 / Straigiškė
- Fix another long-standing bug with incremental document synchronisation;
  - very visible on nvim but affects all editors/clients;
  - reported by @Decodetalkers https://github.com/razzmatazz/csharp-language-server/issues/31;
- Improve textDocument/completion:
  - provide `CompletionItem.FilterText` and `CompletionItem.SortText`;

## [0.5.0-Lazdijai]
- Implement textDocument/signatureHelp;
  - https://github.com/razzmatazz/csharp-language-server/issues/30

## [0.4.3-Meteliai]
- change `CodeAnalysis.AddImport` kind to `quickfix`
  - this will show add missing imports in vscode's quick fix panel;
- don't run pending read/only requests until previous r/w one is processed;
  - this should fix https://github.com/razzmatazz/csharp-language-server/issues/28 reported by @vytautassurvila

## [0.4.2-Randamonys]
- Don't register capabilities when initialized, but after "initialized" has been received from the client;
  - this makes us more LSP-spec compatible;
  - noted by @vytautassurvila in https://github.com/razzmatazz/csharp-language-server/issues/26

## [0.4.1-Liškiava]
- Revert Roslyn update, broke some of the stuff with now gain;
- Fix an issue where some of the assemblies cannot be inspected with go-to-definition from metadata;
  - https://github.com/razzmatazz/csharp-language-server/issues/22
- Try harder to match method by arity when doing "go-to-definition" on metadata;
  - e.g. `Console.WriteLine()` should now open the correct definition as it is single matching
    method `WriteLine` on `Console` with arity of 0;

## [0.4.0-Druskininkai]
- Update Roslyn and ICSharpCode libs;
- Observe and update solution when unopen files are changed/added/removed;
  - this should reduce the need to restart lsp workspace often after adding/removing files or after git branch switches;
- Reload solution on .sln or .csproj change;
- Change how diagnostics are calculated (again) so we sent it for all the documents that we know are open, once a random file has been modified, in the descending order that they were touched.

## [0.3.0]
- Run diagnostics resolution outside the main state actor so we don't lock up other processing;
- Add timeout for codelens requests to avoid excessive CPU usage as that is prone to run for a long time;
- Really fix write-request serialization;
- Revert the emacs-29 fix, didn't do much.

## [0.2.1]
- Carefully observe incoming requests from StreamJsonRpc to actually serialize write-access to solution state;
  - Should fix sync issues (another attempt..)
- Attempt to fix an issue with emacs-29 by setting `bufferSize` in `Console.OpenStandardInput` call.

## [0.2.0]
- Support for document formatting, courtesy of @kstatz12;
- Fix `textDocument/didOpen` handler:
  - we will now refresh roslyn solution with file contents as reported by the editor, as our state could have been outdated since;
- Fix sync issues by serializing writes to server state;
- Implement incremental file change sync to improve performance for large files;
- Handle $/cancellationRequest's to handle cancellation requests properly.

## [0.1.9]
- Refactor server state tracking to (hopefully) fix some issues with document sync/versioning;
- Fix, hopefully in the final form, how symbols are formatted by using roslyn To*DisplayString() methods;
- Don't show symbol attributes on textDocument/documentSymbol response;

## [0.1.8]
- Implementation for code lens that shows number of references;
  - Needs client implementation of `workspace/executeCommand`: `csharp.showReferences`;
- Nicer on-hover markdown that should match the context better;
- Expose properties & events on textDocument/documentSymbol;
- Pull `add using import` code action to the top of action list, mark it prefered and with `Kind`, [csharp-language-server#9](https://github.com/razzmatazz/csharp-language-server/issues/9).

## [0.1.7]
- Bump roslyn libs to a newer version;
- Add support for `textDocument/implementation`;
- Expose more bits from xmldoc properly on tip on hover;
- Drop local LanguageServerProtocol clone from FSAC and use [Ionide.LanguageServerProtocol](https://github.com/ionide/LanguageServerProtocol) instead;
- Fix file creation via code actions (e.g. when extracting an interface or inner class to another file);
- List params and exceptions in the same order as they appear on docxml on the symbol (instead of random order) -- [csharp-language-server#6](https://github.com/razzmatazz/csharp-language-server/issues/6);
- Disable incorrectly implemented `textDocument/implementation` provider [csharp-language-server#4](https://github.com/razzmatazz/csharp-language-server/issues/4);

## [0.1.6]
- Update roslyn+msbuild libs to support for `net6.0` projects;
- Use .NET 6.0 for runtime;
- Fix `workspace/symbol` to return correct locations;
- Implement `textDocument/implementation` (alias to `textDocument/definition` actually);
- Support for `codeAction/resolve` so we have faster code action resolution/less overhead when working on large solutions.

## [0.1.5]
- Enable code actions that are nested, like "generate field/property/ro-field/ro-property";
- Update how tooltip on hover is formatted; should be much nicer;
- Fix how adding new file works -- don't write unnecesary `<Compile>` when a new file is added and trigger diagnostics update immediately.

## [0.1.4]
- Don't reference NuGet.* packages as those bind to particular(?) sdk -- things work better now, as it was not working for me with updated SDK dependencies;
- Update roslyn dependencies;
- Adding new file works (i.e. no need to restart workspace anymore);
  - There is an issue that Roslyn adds (unnecessary) `<Compile>` to the project;
- Don't highlight namespace symbols as those can cover all the symbols on the source file and that is not useful;
- Add -l/--loglevel <debug|info|warning|error> param;
- Expose C# docxml as markdown for more proper on-hover experience (still needs more love, FsAutoComplete does it beautifully);
- Don't publish diagnostics for C# documents generated from metadata.

## [0.1.3]
- Support `--help` and `--version` command line params.
- Support for `-s/--solution` param to load specific solution file.

## [0.1.2]
- No -alpha version number suffix so you don't need --version to install with `dotnet tool install`;
- Don't return from `initialize` until we actually load the solution;
- Report csharp-ls version number to the client.

## [0.1.1-alpha]
Initial version:
- Most of basic LSP features work: rename/go-to-def/find references, etc;
- Support for textDocument/documentHighlight;
- Go-to-metadata (needs integration from your LSP client;)
- Published as `dotnet tool csharp-ls`
