module CSharpLanguageServer.Tests.InitializationTests

open System
open System.IO

open NUnit.Framework

open Ionide.LanguageServerProtocol.Server
open Ionide.LanguageServerProtocol.Types

open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures
open CSharpLanguageServer.Types

let assertHoverWorks (client: ILspRequestClient) uri pos (expectedMarkupContent: string) =
    let hover0Params: HoverParams =
        { TextDocument = { Uri = uri }
          Position = pos
          WorkDoneToken = None }

    let hover0: Hover option = client.Request("textDocument/hover", hover0Params)

    match hover0 with
    | Some { Contents = U3.C1 markupContent } ->
        Assert.That(markupContent.Kind, Is.EqualTo(MarkupKind.Markdown))
        Assert.That(markupContent.Value, Is.EqualTo(expectedMarkupContent))

    | x -> failwithf "'{ Contents = U3.C1 markupContent }' was expected but '%s' received" (string x)

[<Test>]
let testServerRegistersCapabilitiesWithTheClient () =
    use client = activateFixture "genericProject"

    // Phase reaches Configured after the initialized handler completes and the
    // InitializedGate fires.  Wait for it rather than asserting immediately, since
    // GetDebugInfo can race with the initialized handler still running.
    waitUntilWorkspaceConfigured client

    let serverInfo = client.GetState().ServerInfo.Value
    Assert.That(serverInfo.Name, Is.EqualTo("csharp-ls"))

    let serverCaps = client.GetState().ServerCapabilities.Value

    Assert.That(
        serverCaps.TextDocumentSync,
        Is.EqualTo(
            { Change = Some TextDocumentSyncKind.Incremental
              OpenClose = Some true
              Save = Some(U2.C2 { IncludeText = Some true })
              WillSave = None
              WillSaveWaitUntil = None }
            |> U2<TextDocumentSyncOptions, TextDocumentSyncKind>.C1
            |> Some
        )
    )

    Assert.That(
        serverCaps.Workspace,
        Is.EqualTo(
            { WorkspaceFolders =
                Some
                    { Supported = Some true
                      ChangeNotifications = U2.C2 true |> Some }
              FileOperations = None
              TextDocumentContent = None }
            |> Some
        )
    )

    Assert.That(serverCaps.HoverProvider, Is.EqualTo(true |> U2<bool, HoverOptions>.C1 |> Some))

    Assert.That(
        serverCaps.ImplementationProvider,
        Is.EqualTo(
            true
            |> U3<bool, ImplementationOptions, ImplementationRegistrationOptions>.C1
            |> Some
        )
    )

    Assert.That(serverCaps.DocumentSymbolProvider, Is.EqualTo(true |> U2<bool, DocumentSymbolOptions>.C1 |> Some))

    Assert.That(serverCaps.DefinitionProvider, Is.EqualTo(true |> U2<bool, DefinitionOptions>.C1 |> Some))

    Assert.That(serverCaps.InlineValueProvider, Is.EqualTo(null))

    let expectedDocumentSelector =
        [| U2.C1(
               U3.C1
                   { TextDocumentFilterLanguage.Language = "csharp"
                     Scheme = Some "file"
                     Pattern = Some(U2.C1 "**/*.cs") }
           )
           U2.C1(
               U3.C1
                   { TextDocumentFilterLanguage.Language = "razor"
                     Scheme = Some "file"
                     Pattern = Some(U2.C1 "**/*.cshtml") }
           ) |]

    Assert.That(
        serverCaps.DiagnosticProvider,
        Is.EqualTo(
            { DocumentSelector = Some expectedDocumentSelector
              WorkDoneProgress = None
              Identifier = None
              InterFileDependencies = false
              WorkspaceDiagnostics = true
              Id = None }
            |> U2<DiagnosticOptions, DiagnosticRegistrationOptions>.C2
            |> Some
        )
    )

    Assert.That(serverCaps.DocumentHighlightProvider, Is.EqualTo(true |> U2<bool, DocumentHighlightOptions>.C1 |> Some))

    Assert.That(
        serverCaps.CompletionProvider,
        Is.EqualTo(
            { WorkDoneProgress = None
              TriggerCharacters = Some [| "."; "'"; "<"; "@"; "\"" |]
              AllCommitCharacters = None
              ResolveProvider = Some true
              CompletionItem = None }
            |> Some
        )
    )

    Assert.That(
        serverCaps.CodeActionProvider,
        Is.EqualTo(
            { WorkDoneProgress = None
              CodeActionKinds = None
              ResolveProvider = Some true
              Documentation = None }
            |> U2<bool, CodeActionOptions>.C2
            |> Some
        )
    )

    Assert.That(serverCaps.RenameProvider, Is.EqualTo(true |> U2<bool, RenameOptions>.C1 |> Some))

    Assert.That(serverCaps.DeclarationProvider, Is.EqualTo(null))

    Assert.That(
        serverCaps.DocumentFormattingProvider,
        Is.EqualTo(true |> U2<bool, DocumentFormattingOptions>.C1 |> Some)
    )

    Assert.That(serverCaps.ReferencesProvider, Is.EqualTo(true |> U2<bool, ReferenceOptions>.C1 |> Some))

    Assert.That(serverCaps.WorkspaceSymbolProvider, Is.EqualTo(true |> U2<bool, WorkspaceSymbolOptions>.C1 |> Some))

    Assert.That(
        serverCaps.SignatureHelpProvider,
        Is.EqualTo(
            { WorkDoneProgress = None
              TriggerCharacters = Some [| "("; ","; "<"; "{"; "[" |]
              RetriggerCharacters = None }
            |> Some
        )
    )

    Assert.That(serverCaps.MonikerProvider, Is.EqualTo(null))

    Assert.That(
        serverCaps.FoldingRangeProvider,
        Is.EqualTo(
            true
            |> U3<bool, FoldingRangeOptions, FoldingRangeRegistrationOptions>.C1
            |> Some
        )
    )

    Assert.That(
        serverCaps.SelectionRangeProvider,
        Is.EqualTo(
            true
            |> U3<bool, SelectionRangeOptions, SelectionRangeRegistrationOptions>.C1
            |> Some
        )
    )

    Assert.That(client.ServerDidRespondTo "initialize", Is.True)
    Assert.That(client.ClientDidSendNotification "initialized", Is.True)

[<Test>]
let testSlnxSolutionFileWillBeFoundAndLoaded () =
    use client = activateFixture "projectWithSlnx"

    Assert.That(client.ServerDidRespondTo "initialize", Is.True)
    Assert.That(client.ClientDidSendNotification "initialized", Is.True)

    use classFile = client.Open "Project/Class.cs"

    assertHoverWorks
        client
        classFile.Uri
        { Line = 2u; Character = 16u }
        "```csharp\nvoid Class.MethodA(string arg)\n```"

    Assert.That(client.ServerMessageLogContains(fun m -> m.Contains "1 solution(s) found"), Is.True)

[<Test>]
let testMultiTargetProjectLoads () =
    use client = activateFixture "multiTargetProject"
    use classFile = client.Open "Project/Class.cs"

    assertHoverWorks client classFile.Uri { Line = 2u; Character = 16u } "```csharp\nvoid Class.Method(string arg)\n```"

    Assert.That(client.ServerMessageLogContains(fun m -> m.Contains "loading project"), Is.True)

/// Unlike the fixture above, this solution has no TFM common to every project, so the
/// workspace-global TargetFramework property (issues #75 / #198) does not engage and the
/// multi-targeted project genuinely loads as one Roslyn project per TFM flavor.  Document
/// lookup used to read those flavors as ambiguity and answer null to every position-based
/// request on the project.  The hovered method only exists under NET8_0, so this also
/// verifies the best-TFM flavor (net8.0, not net6.0) is the one answering.
[<Test>]
let testMultiTargetProjectWithNoCommonTfmAnswersFromBestFlavor () =
    use client = rentFixture "multiTargetProjectNoCommonTfm"
    use classFile = client.Open "Project/Class.cs"

    assertHoverWorks client classFile.Uri { Line = 3u; Character = 16u } "```csharp\nvoid Class.Method(string arg)\n```"

/// Regression test for https://github.com/razzmatazz/csharp-language-server/issues/405:
/// a solution mixing a plain net10.0 project with a net10.0-windows one used to have the
/// platform-specific TFM applied as a workspace-global MSBuild property, overriding the
/// plain project's own TargetFramework.  Its project.assets.json has no net10.0-windows
/// target, so the design-time build failed with NETSDK1005, dropped every reference, and
/// the server reported phantom errors on code that compiles cleanly.
[<Test>]
let testPlatformSpecificTfmDoesNotBreakSiblingProjects () =
    // The server's restore on load is what makes this test meaningful: it produces a
    // project.assets.json for Project containing a net10.0 target and nothing else.
    use client =
        activateFixtureExt "platformSpecificTfm" defaultClientProfile emptyFixturePatch id

    use classFile = client.Open("Project/Class.cs")

    assertHoverWorks
        client
        classFile.Uri
        { Line = 5u; Character = 17u }
        "```csharp\nvoid Class.MethodA(string arg)\n```"

    let diagnosticParams: DocumentDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          TextDocument = { Uri = classFile.Uri }
          Identifier = None
          PreviousResultId = None }

    let report: DocumentDiagnosticReport option =
        client.Request("textDocument/diagnostic", diagnosticParams)

    match report with
    | Some(U2.C1 report) ->
        let errors =
            report.Items
            |> Array.filter (fun d -> d.Severity = Some DiagnosticSeverity.Error)

        let errorsStr = errors |> Array.map _.MessageText |> String.concat "; "

        Assert.That(errors.Length, Is.EqualTo(0), $"expected no errors on Project/Class.cs, got: {errorsStr}")
    | _ -> failwith "U2.C1 (full report) was expected"

/// Regression test for https://github.com/razzmatazz/csharp-language-server/issues/318 —
/// projects using NuGet Central Package Management (CPM) via `Directory.Packages.props`
/// (a `<PackageReference>` with no `Version` attribute) reportedly fail to load in the
/// Roslyn MSBuildWorkspace, with a `[Failure]` msbuildWorkspace diagnostic and zero code
/// intelligence for the affected project.
[<Test>]
let testCentralPackageManagementProjectLoadsWithoutMsbuildWorkspaceFailure () =
    // The server's restore on load produces obj/project.assets.json for both projects
    // (restored against the centrally-managed package version) before the solution is
    // loaded again. DependentProject has no direct PackageReference of its own — it only
    // pulls in Newtonsoft.Json transitively via the ProjectReference to Project,
    // mirroring the "DependentProject" symptom reported in the issue.
    use client =
        activateFixtureExt "projectWithCentralPackageManagement" defaultClientProfile emptyFixturePatch id

    use classFile = client.Open("Project/Class.cs")
    use consumerFile = client.Open("DependentProject/Consumer.cs")

    // The bug in #318 manifests as a `[Failure]` msbuildWorkspace.Diagnostics entry
    // logged (via window/logMessage) while the solution is being loaded — either for the
    // CPM-managed project itself, or for a project that depends on it.
    let hasMsbuildWorkspaceFailure =
        client.ServerMessageLogContains(fun m -> m.Contains("msbuildWorkspace.Diagnostics") && m.Contains("[Failure]"))

    Assert.That(
        hasMsbuildWorkspaceFailure,
        Is.False,
        "Expected the CPM-managed project (and its dependent project) to load without a msbuildWorkspace [Failure] diagnostic"
    )

    // Sanity-check that code intelligence actually works for the CPM-managed package
    // reference: hovering over `JsonConvert` should resolve to the Newtonsoft.Json type.
    let hoverParams: HoverParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 6u; Character = 15u } // `JsonConvert` in `JsonConvert.SerializeObject(o)`
          WorkDoneToken = None }

    let hover: Hover option = client.Request("textDocument/hover", hoverParams)

    match hover with
    | Some { Contents = U3.C1 c } -> Assert.That(c.Value, Does.Contain("JsonConvert"))
    | _ -> failwith "Expected hover to resolve JsonConvert from the CPM-managed Newtonsoft.Json reference"

    // Sanity-check code intelligence for the dependent project too: hovering over
    // `MyClass` (defined in the CPM-managed project) should resolve.
    let dependentHoverParams: HoverParams =
        { TextDocument = { Uri = consumerFile.Uri }
          Position = { Line = 4u; Character = 28u } // `MyClass` in `new MyClass()`
          WorkDoneToken = None }

    let dependentHover: Hover option =
        client.Request("textDocument/hover", dependentHoverParams)

    match dependentHover with
    | Some { Contents = U3.C1 c } -> Assert.That(c.Value, Does.Contain("MyClass"))
    | _ -> failwith "Expected hover to resolve MyClass from the ProjectReference to the CPM-managed project"

[<Test>]
let testMultiTargetWorkspace () =
    let clientWorkspaceCaps: WorkspaceClientCapabilities =
        { defaultClientCapabilities.Workspace.Value with
            WorkspaceFolders = Some true }

    let clientCaps: ClientCapabilities =
        { defaultClientCapabilities with
            Workspace = Some clientWorkspaceCaps }

    let updateInitializeParamsWithWorkspaceFolders (initParams: InitializeParams) : InitializeParams =
        let rootUri = initParams.RootUri.Value

        { initParams with
            WorkspaceFolders =
                Some(
                    Some
                        [| { Name = "folder0"
                             Uri = rootUri + "/folder0" }
                           { Name = "folder1"
                             Uri = rootUri + "/folder1" } |]
                ) }

    use client =
        activateFixtureExt
            "multiFolderWorkspace"
            { defaultClientProfile with
                ClientCapabilities = clientCaps }
            emptyFixturePatch
            updateInitializeParamsWithWorkspaceFolders

    (*
    Assert.That(
        client.ServerProgressLogContains(fun str ->
            str = "Loaded folder0"),
        Is.True
    )

    Assert.That(
        client.ServerProgressLogContains(fun str ->
            str = "Loaded folder1"),
        Is.True
    )
*)

    //
    // actually check multiple folders work by dispatching requests to several folders
    //
    let testHoverOnClass filename expectedMethodName =
        use classFile = client.Open(filename)

        //
        // check hover at method name
        //
        let hover0Params: HoverParams =
            { TextDocument = { Uri = classFile.Uri }
              Position = { Line = 2u; Character = 16u }
              WorkDoneToken = None }

        let hover0: Hover option = client.Request("textDocument/hover", hover0Params)

        match hover0 with
        | Some hover ->
            match hover.Contents with
            | U3.C1 c ->
                Assert.That(c.Kind, Is.EqualTo(MarkupKind.Markdown))

                Assert.That(
                    c.Value.ReplaceLineEndings("\n"),
                    Is.EqualTo(sprintf "```csharp\n%s\n```" expectedMethodName)
                )
            | _ -> failwith "C1 was expected"

            Assert.That(hover.Range.IsSome, Is.True)

        | _ -> failwith "Some (U3.C1 c) was expected"

    testHoverOnClass "folder0/Project/Class.cs" "void Class0.Method(string arg)"
    testHoverOnClass "folder1/Project/Class.cs" "void Class1.Method(string arg)"

[<Test>]
let testClientRegisterCapabilityIsNotSentWhenNoDynamicRegistrationsAreRequested () =
    // When the client advertises no dynamicRegistration flags, getDynamicRegistrations
    // returns an empty list and handleInitialized must skip client/registerCapability
    // entirely rather than sending an empty Registrations array.
    use client =
        activateFixtureExt
            "genericProject"
            { defaultClientProfile with
                ClientCapabilities = emptyClientCapabilities }
            emptyFixturePatch
            id

    Assert.That(
        client.ServerDidInvoke "client/registerCapability",
        Is.False,
        "server must not send client/registerCapability when all dynamicRegistration flags are absent"
    )

[<Test>]
let testDynamicRegistrationsUsePulledWorkspaceConfiguration () =
    let diagnosticCapability: DiagnosticClientCapabilities =
        { RelatedInformation = None
          TagSupport = None
          CodeDescriptionSupport = None
          DataSupport = None
          DynamicRegistration = Some true
          RelatedDocumentSupport = None
          MarkupMessageSupport = None }

    let clientCaps =
        { defaultClientCapabilities with
            TextDocument =
                Some
                    { defaultClientCapabilities.TextDocument.Value with
                        Diagnostic = Some diagnosticCapability } }

    let profile =
        { defaultClientProfile with
            ClientCapabilities = clientCaps
            ServerConfig =
                { defaultClientProfile.ServerConfig with
                    razorSupport = Some true }
            // The test harness enables Razor on the CLI by default. Override it so
            // the workspace/configuration response is the only source enabling it.
            ExtraArgs = [ "--features"; "\"\"" ] }

    use client = activateFixtureExt "genericProject" profile emptyFixturePatch id

    // Synchronize with the initialized notification before inspecting the RPC log.
    waitUntilOrTimeout
        (TimeSpan.FromSeconds 5.0)
        (fun () -> client.ServerDidInvoke "client/registerCapability")
        "server never sent client/registerCapability after initialized"

    let registrationParams =
        client.GetRpcLog()
        |> Seq.find (fun message ->
            message.Source = Server
            && (Some message.Message |> jeStringProp "method") = Some "client/registerCapability")
        |> _.Message
        |> Some
        |> indexJE "params"
        |> Option.get
        |> LSPAny.fromJsonElement
        |> deserialize<RegistrationParams>

    let diagnosticRegistration =
        registrationParams.Registrations
        |> Array.find (fun registration -> registration.Method = "textDocument/diagnostic")

    let diagnosticOptions =
        diagnosticRegistration.RegisterOptions.Value
        |> deserialize<DiagnosticRegistrationOptions>

    let expectedDocumentSelector: DocumentSelector =
        [| csharpDocumentFilter |> U2.C1; razorCsharpDocumentFilter |> U2.C1 |]

    Assert.That(diagnosticOptions.DocumentSelector.Value, Is.EqualTo(box expectedDocumentSelector))

[<Test>]
let testCompletionIsRegisteredPerFileKindWithItsTriggerCharacters () =
    // `<` and `@` are Razor triggers: a client that registers dynamically gets them for
    // .cshtml only, so it doesn't send them from .cs files.
    let completionCapability: CompletionClientCapabilities =
        { DynamicRegistration = Some true
          CompletionItem = None
          CompletionItemKind = None
          InsertTextMode = None
          ContextSupport = None
          CompletionList = None }

    let clientCaps =
        { defaultClientCapabilities with
            TextDocument =
                Some
                    { defaultClientCapabilities.TextDocument.Value with
                        Completion = Some completionCapability } }

    use client =
        activateFixtureExt
            "genericProject"
            { defaultClientProfile with
                ClientCapabilities = clientCaps }
            emptyFixturePatch
            id

    waitUntilOrTimeout
        (TimeSpan.FromSeconds 5.0)
        (fun () -> client.ServerDidInvoke "client/registerCapability")
        "server never sent client/registerCapability after initialized"

    Assert.That(client.GetState().ServerCapabilities.Value.CompletionProvider, Is.EqualTo(None))

    let registrationParams =
        client.GetRpcLog()
        |> Seq.find (fun message ->
            message.Source = Server
            && (Some message.Message |> jeStringProp "method") = Some "client/registerCapability")
        |> _.Message
        |> Some
        |> indexJE "params"
        |> Option.get
        |> LSPAny.fromJsonElement
        |> deserialize<RegistrationParams>

    let completionRegistrations =
        registrationParams.Registrations
        |> Array.filter (fun registration -> registration.Method = "textDocument/completion")
        |> Array.map (fun registration ->
            let options =
                registration.RegisterOptions.Value |> deserialize<CompletionRegistrationOptions>

            options.DocumentSelector.Value, options.TriggerCharacters.Value)

    let csharpDocumentSelector: DocumentSelector = [| csharpDocumentFilter |> U2.C1 |]

    let razorDocumentSelector: DocumentSelector =
        [| razorCsharpDocumentFilter |> U2.C1 |]

    Assert.That(
        completionRegistrations,
        Is.EquivalentTo(
            [| box csharpDocumentSelector, [| "."; "'" |]
               box razorDocumentSelector, [| "."; "'"; "<"; "@"; "\"" |] |]
        )
    )

[<Test>]
let testCodeActionIsNotAdvertisedStaticallyWhenRegisteredDynamically () =
    // A client that supports both code action literals and dynamic registration
    // (e.g. VS Code) must get the capability once, via client/registerCapability,
    // not also as a static `codeActionProvider`.
    let clientCaps =
        { defaultClientCapabilities with
            TextDocument =
                Some
                    { defaultClientCapabilities.TextDocument.Value with
                        CodeAction =
                            defaultClientCapabilities.TextDocument.Value.CodeAction
                            |> Option.map (fun ca ->
                                { ca with
                                    DynamicRegistration = Some true }) } }

    use client =
        activateFixtureExt
            "genericProject"
            { defaultClientProfile with
                ClientCapabilities = clientCaps }
            emptyFixturePatch
            id

    waitUntilOrTimeout
        (TimeSpan.FromSeconds 5.0)
        (fun () -> client.ServerDidInvoke "client/registerCapability")
        "server never sent client/registerCapability after initialized"

    Assert.That(client.GetState().ServerCapabilities.Value.CodeActionProvider, Is.EqualTo(None))

    let registrationParams =
        client.GetRpcLog()
        |> Seq.find (fun message ->
            message.Source = Server
            && (Some message.Message |> jeStringProp "method") = Some "client/registerCapability")
        |> _.Message
        |> Some
        |> indexJE "params"
        |> Option.get
        |> LSPAny.fromJsonElement
        |> deserialize<RegistrationParams>

    Assert.That(
        registrationParams.Registrations
        |> Array.exists (fun registration -> registration.Method = "textDocument/codeAction"),
        Is.True
    )

[<TestCase(false, TestName = "absent: not sent")>]
[<TestCase(true, TestName = "Some true: sent")>]
let testWorkspaceConfigurationCapabilityGate (configurationSupported: bool) =
    // When Workspace.Configuration = Some true the server must send workspace/configuration.
    // When it is absent the server must skip the call entirely.
    //
    // Synchronize via Shutdown(): handleInitialized runs asynchronously after "initialized",
    // but the sequential scheduler ensures it completes before the server responds to "shutdown",
    // so the RPC log is stable by the time we inspect it.
    let caps =
        { emptyClientCapabilities with
            Workspace =
                if configurationSupported then
                    Some
                        { defaultClientCapabilities.Workspace.Value with
                            Configuration = Some true }
                else
                    None }

    // Precondition: the caps we built actually reflect the parameter.
    let actualFlag = caps.Workspace |> Option.bind _.Configuration
    let actualSupported = actualFlag = Some true

    Assert.That(
        actualSupported,
        Is.EqualTo(configurationSupported),
        "test precondition failed: built ClientCapabilities does not match configurationSupported parameter"
    )

    use client =
        activateFixtureExt
            "genericProject"
            { defaultClientProfile with
                ClientCapabilities = caps }
            emptyFixturePatch
            id

    client.Shutdown()

    Assert.That(
        client.ServerDidInvoke "workspace/configuration",
        Is.EqualTo(configurationSupported),
        sprintf
            "workspace/configuration invocation expected=%b when Workspace.Configuration=%A"
            configurationSupported
            actualFlag
    )

[<Test>]
let testWorkspacePhaseTransitionConfiguredLoadingReadyShuttingDown () =
    // Drives the full Configured → Loading → Ready → ShuttingDown chain in one pass.
    //
    // solutionLoadDelay holds the server in Loading long enough to assert on it
    // without a race (5 s — well above any scheduling jitter, well below the 60 s
    // request timeout used everywhere else).
    //
    // To observe ShuttingDown we send "shutdown" and "exit" as separate steps with
    // a GetDebugInfo call in between, rather than using client.Shutdown() which
    // sends both back-to-back.  "shutdown" is ReadWrite, so the server drains the
    // queue, calls workspaceTeardown (Phase → ShuttingDown), then replies — the
    // phase is already ShuttingDown by the time SendShutdown returns.
    let loadDelayMs = 5000

    let profileWithDelay =
        { defaultClientProfile with
            ServerConfig =
                { defaultClientProfile.ServerConfig with
                    debug =
                        Some
                            { defaultClientProfile.ServerConfig.debug.Value with
                                solutionLoadDelay = Some loadDelayMs } } }

    use client =
        activateFixtureExt "genericProject" profileWithDelay emptyFixturePatch id

    // ── Configured ──────────────────────────────────────────────────────────────
    // Phase reaches Configured after initialized completes and the InitializedGate
    // fires (including the workspace/configuration round-trip delivering
    // solutionLoadDelay).  Opening a document then advances it to Loading; with
    // solutionLoadDelay we can catch it in Configured first.
    waitUntilWorkspaceConfigured client

    // ── Loading ──────────────────────────────────────────────────────────────────
    // Opening a document is the trigger that kicks off solution loading
    // (textDocument/didOpen → LoadWorkspaceFolder → ProcessSolutionAwaiters →
    // workspaceLoadingStarted).  With solutionLoadDelay the load task sleeps before
    // touching Roslyn, so the workspace stays in Loading while we poll.
    use _doc = client.Open "Project/Class.cs"

    waitUntilOrTimeout
        (TimeSpan.FromSeconds 5.0)
        (fun () ->
            let info = client.GetDebugInfo()
            info.workspace.phase = "Loading")
        "workspace never reached Loading phase after textDocument/didOpen"

    // ── Ready ────────────────────────────────────────────────────────────────────
    // After solutionLoadDelay expires and the solution finishes loading,
    // the workspace phase should advance to Ready.  We wait up to 60 s, like a request
    // would: well above the 5 s delay, Roslyn startup overhead and the load's restore.
    waitUntilOrTimeout
        (TimeSpan.FromSeconds 60.0)
        (fun () ->
            let info = client.GetDebugInfo()
            info.workspace.phase = "Ready")
        "workspace never reached Ready phase after solution load completed"

    let debugInfoReady = client.GetDebugInfo()
    Assert.That(debugInfoReady.workspace.phase, Is.EqualTo("Ready"), "phase after solution load")

    // ── ShuttingDown ─────────────────────────────────────────────────────────────
    client.SendShutdown()

    let debugInfoShuttingDown = client.GetDebugInfo()
    Assert.That(debugInfoShuttingDown.workspace.phase, Is.EqualTo("ShuttingDown"), "phase after shutdown")

    client.SendExit()

[<Test>]
let testInitializeSucceedsWhenRootPathIsNotAValidUri () =
    // Some LSP clients (e.g. crush/powernap) send RootPath as a path like "/E:/proj2/fracture"
    // which is not a valid URI on Windows. Since RootUri is valid, initialization should succeed
    // regardless of what RootPath contains — the RootPath fallback should only be evaluated when
    // RootUri is None.
    //
    // We use "::invalid" which is not a valid URI on any platform, to reproduce the issue
    // cross-platform.
    let setInvalidRootPath (initParams: InitializeParams) : InitializeParams =
        { initParams with
            RootPath = Some(Some "::invalid") }

    use client =
        activateFixtureExt "genericProject" defaultClientProfile emptyFixturePatch setInvalidRootPath

    Assert.That(client.ServerDidRespondTo "initialize", Is.True)
    Assert.That(client.ClientDidSendNotification "initialized", Is.True)

/// Every report-kind `$/progress` value the server sent so far, as (message, percentage).
let loadProgressReports (client: LspTestClient) =
    client.GetRpcLog()
    |> Seq.filter (fun m ->
        m.Source = Server
        && (Some m.Message |> jeStringProp "method") = Some "$/progress")
    |> Seq.map (fun m -> Some m.Message |> indexJE "params" |> indexJE "value")
    |> Seq.filter (fun v -> (v |> jeStringProp "kind") = Some "report")
    |> Seq.map (fun v ->
        (v |> jeStringProp "message" |> Option.defaultValue ""),
        (v |> indexJE "percentage" |> Option.map _.GetUInt32()))
    |> List.ofSeq

/// Restores a fixture before the server starts, so that its progress is that of a single
/// load rather than of one before and one after the server's own restore.
let private prerestore (restoreArgs: string) (solutionDir: string) =
    let exitCode, stdout, stderr = runDotnetRestore restoreArgs solutionDir

    if exitCode <> 0 then
        failwithf "Pre-restore failed (exit %d):\nstdout:\n%s\nstderr:\n%s" exitCode stdout stderr

[<Test>]
let testSolutionLoadReportsPerProjectProgress () =
    use client =
        activateFixtureExt "nestedProjects" defaultClientProfile (prerestore "") id

    use scratchDocument = client.Open("App/Tests/Scratch.cs")

    // any position request blocks until the workspace load completes,
    // so once it answers the full load progress is in the rpc log
    let hoverParams: HoverParams =
        { TextDocument = { Uri = scratchDocument.Uri }
          Position = { Line = 0u; Character = 17u }
          WorkDoneToken = None }

    let _hover: Hover option = client.Request("textDocument/hover", hoverParams)

    let reports = loadProgressReports client

    // the fixture solution has two projects, so the load reports two
    // per-project completions with rising percentages
    let projectReports = reports |> List.filter (fun (msg, _) -> msg.EndsWith "/2)")

    Assert.That(List.length projectReports, Is.EqualTo(2), sprintf "all report-kind progress seen: %A" reports)

    let percentages = projectReports |> List.choose snd

    Assert.That((percentages = List.sort percentages), Is.True, "percentages should be monotonic")
    Assert.That(percentages |> List.forall (fun p -> p <= 100u), Is.True)
    Assert.That(List.last percentages, Is.EqualTo(100u))

/// A .slnf solution filter selects a subset of its parent solution.  The declared
/// project set used to be read from the parent, so on a filtered solution the load
/// progress counted every project of the parent (reports like "(74/358)" whose
/// percentage never reached 100) and the workspace-global TFM intersection ran over
/// the excluded projects too.
[<Test>]
let testSolutionLoadProgressCountsOnlySolutionFilterProjects () =
    let profile =
        { defaultClientProfile with
            ServerConfig =
                { defaultClientProfile.ServerConfig with
                    solutionPathOverride = Some "Partial.slnf" } }

    use client =
        activateFixtureExt "solutionWithFilter" profile (prerestore "Partial.slnf") id

    use classDocument = client.Open("ProjectA/Class.cs")

    let hoverParams: HoverParams =
        { TextDocument = { Uri = classDocument.Uri }
          Position = { Line = 2u; Character = 16u }
          WorkDoneToken = None }

    let _hover: Hover option = client.Request("textDocument/hover", hoverParams)

    let reports = loadProgressReports client

    // Full.sln declares three projects; Partial.slnf keeps two of them
    let projectReports = reports |> List.filter (fun (msg, _) -> msg.EndsWith "/2)")

    Assert.That(List.length projectReports, Is.EqualTo(2), sprintf "all report-kind progress seen: %A" reports)

    Assert.That(
        reports |> List.exists (fun (msg, _) -> msg.EndsWith "/3)"),
        Is.False,
        "the filter's parent solution must not set the progress denominator"
    )

    Assert.That(List.last (projectReports |> List.choose snd), Is.EqualTo(100u))

[<Test>]
let testSolutionLoadProgressStaysWithinBoundsWithOutOfSolutionReferences () =
    // The solution lists one project, but it references another project that
    // is not a solution member; LoadMetadataForReferencedProjects makes the
    // workspace load that one too, so more projects load than the solution
    // file declares. Progress must still stay monotonic and within 100%.
    use client = activateFixture "solutionWithOutOfSlnReference"
    use programDocument = client.Open("App/Program.cs")

    let hoverParams: HoverParams =
        { TextDocument = { Uri = programDocument.Uri }
          Position = { Line = 4u; Character = 26u }
          WorkDoneToken = None }

    let _hover: Hover option = client.Request("textDocument/hover", hoverParams)

    let reports = loadProgressReports client

    let projectReports = reports |> List.filter (fun (msg, _) -> msg.Contains "/")

    Assert.That(List.length projectReports, Is.GreaterThanOrEqualTo(2), sprintf "reports seen: %A" reports)

    let percentages = projectReports |> List.choose snd
    Assert.That((percentages = List.sort percentages), Is.True, "percentages should be monotonic")

    Assert.That(
        percentages |> List.forall (fun p -> p <= 100u),
        Is.True,
        sprintf "percentages should never exceed 100, got %A" percentages
    )

let private withInitializationOptions options (p: InitializeParams) =
    { p with
        InitializationOptions = options |> serialize |> Some }

[<Test>]
let testInitializationOptionsConfigureServerWithoutWorkspaceConfiguration () =
    // The client can't answer workspace/configuration, so `initializationOptions`
    // is the only place these settings can come from.
    let profile =
        { defaultClientProfile with
            ClientCapabilities =
                { defaultClientCapabilities with
                    Workspace =
                        defaultClientCapabilities.Workspace
                        |> Option.map (fun ws -> { ws with Configuration = Some false }) } }

    let options =
        {| csharp =
            {| razorSupport = false
               applyFormattingOptions = true |} |}

    use client =
        activateFixtureExt "genericProject" profile emptyFixturePatch (withInitializationOptions options)

    waitUntilWorkspaceConfigured client

    // The test server runs with `--features razor-support`; `initializationOptions`
    // must override it before the capabilities are computed.
    match client.GetState().ServerCapabilities.Value.DiagnosticProvider with
    | Some(U2.C2 diagnosticOptions) ->
        Assert.That(diagnosticOptions.DocumentSelector, Is.EqualTo(Some documentSelectorForCSharpDocuments))
    | x -> failwithf "DiagnosticRegistrationOptions expected, got %A" x

    let config = client.GetDebugInfo().config
    Assert.That(config.razorSupport, Is.EqualTo(Some false))
    Assert.That(config.applyFormattingOptions, Is.EqualTo(Some true))

    // `experimental.csharp.metadataUris` from the client capabilities still applies:
    // `initializationOptions` didn't set useMetadataUris.
    Assert.That(config.useMetadataUris, Is.EqualTo(Some true))

    // `applyFormattingOptions` takes effect: the client's `insertFinalNewline` is honoured.
    let source = "class C\r\n{\r\n}"
    use classFile = client.OpenWithText("Project/Class.cs", source)

    let formattingParams: DocumentFormattingParams =
        { TextDocument = { Uri = classFile.Uri }
          WorkDoneToken = None
          Options =
            { TabSize = 4u
              InsertSpaces = true
              TrimTrailingWhitespace = None
              InsertFinalNewline = Some true
              TrimFinalNewlines = None } }

    let textEdits: TextEdit[] option =
        client.Request("textDocument/formatting", formattingParams)

    Assert.That(classFile.GetFileContentsWithTextEditsApplied(textEdits.Value), Is.EqualTo(source + "\r\n"))

[<Test>]
let testWorkspaceConfigurationOverridesInitializationOptions () =
    // `defaultClientProfile` answers workspace/configuration with
    // `analyzersEnabled = false`, which wins over `initializationOptions`;
    // settings only `initializationOptions` sets are kept.
    let profile =
        { defaultClientProfile with
            ServerConfig =
                { defaultClientProfile.ServerConfig with
                    analyzersEnabled = Some false } }

    let options =
        {| csharp =
            {| analyzersEnabled = true
               applyFormattingOptions = true |} |}

    use client =
        activateFixtureExt "genericProject" profile emptyFixturePatch (withInitializationOptions options)

    waitUntilWorkspaceConfigured client

    let config = client.GetDebugInfo().config
    Assert.That(config.analyzersEnabled, Is.EqualTo(Some false))
    Assert.That(config.applyFormattingOptions, Is.EqualTo(Some true))
