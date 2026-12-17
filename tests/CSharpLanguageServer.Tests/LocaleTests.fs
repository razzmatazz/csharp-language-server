module CSharpLanguageServer.Tests.LocaleTests

open NUnit.Framework
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.Server

open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures

/// Pull diagnostics for the open file and return the message of the third diagnostic,
/// which is the "type or namespace not found" error from the testDiagnosticsWork fixture.
let private getMissingNamespaceDiagnosticMessage (client: LspTestClient) (classFile: LspDocumentHandle) =
    let diagnosticParams: DocumentDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          TextDocument = { Uri = classFile.Uri }
          Identifier = None
          PreviousResultId = None }

    let report: DocumentDiagnosticReport option =
        client.Request("textDocument/diagnostic", diagnosticParams)

    match report with
    | Some(U2.C1 report) when report.Items.Length = 3 -> report.Items.[2].MessageText
    | Some(U2.C1 report) -> failwithf "Expected 3 diagnostics but got %d" report.Items.Length
    | _ -> failwith "Expected a full DocumentDiagnosticReport"

/// The "type or namespace not found" message as emitted by Roslyn in German.
/// The Roslyn `de` satellite assemblies ship inside the NuGet package and are
/// present in the build output on every platform, so this assertion is reliable
/// regardless of the OS locale (including en-US CI runners).
let private germanMissingNsPrefix = "Der Typ- oder Namespacename"

/// The English variant for comparison in the priority test.
let private englishMissingNsPrefix = "The type or namespace"

[<Test>]
let testLocaleEnvVar () =
    // Set DOTNET_CLI_UI_LANGUAGE=de in the server process environment.
    let profile =
        { defaultClientProfile with
            ExtraEnv = Map.ofList [ "DOTNET_CLI_UI_LANGUAGE", "de" ] }

    use client = activateFixtureExt "testDiagnosticsWork" profile emptyFixturePatch id
    use classFile = client.Open("Project/Class.cs")

    let msg = getMissingNamespaceDiagnosticMessage client classFile

    Assert.That(
        msg,
        Does.StartWith(germanMissingNsPrefix),
        sprintf "Expected German diagnostic (starting with '%s') but got: %s" germanMissingNsPrefix msg
    )

[<Test>]
let testLocaleCliArg () =
    // Pass --locale de as an extra CLI argument to the server.
    let profile =
        { defaultClientProfile with
            ExtraArgs = [ "--locale"; "de" ] }

    use client = activateFixtureExt "testDiagnosticsWork" profile emptyFixturePatch id
    use classFile = client.Open("Project/Class.cs")

    let msg = getMissingNamespaceDiagnosticMessage client classFile

    Assert.That(
        msg,
        Does.StartWith(germanMissingNsPrefix),
        sprintf "Expected German diagnostic (starting with '%s') but got: %s" germanMissingNsPrefix msg
    )

[<Test>]
let testLocaleCliArgTakesPriority () =
    // DOTNET_CLI_UI_LANGUAGE says German, but --locale en-US should win.
    let profile =
        { defaultClientProfile with
            ExtraEnv = Map.ofList [ "DOTNET_CLI_UI_LANGUAGE", "de" ]
            ExtraArgs = [ "--locale"; "en-US" ] }

    use client = activateFixtureExt "testDiagnosticsWork" profile emptyFixturePatch id
    use classFile = client.Open("Project/Class.cs")

    let msg = getMissingNamespaceDiagnosticMessage client classFile

    Assert.That(
        msg,
        Does.StartWith(englishMissingNsPrefix),
        sprintf "Expected English diagnostic (starting with '%s') but got: %s" englishMissingNsPrefix msg
    )

[<Test>]
let testLocaleSetting () =
    // Start the server with no locale override, then push csharp.locale=de via
    // workspace/didChangeConfiguration and verify subsequent diagnostics are German.
    use client = activateFixture "testDiagnosticsWork"
    use classFile = client.Open("Project/Class.cs")

    // Confirm English (or system default) before the change.
    let msgBefore = getMissingNamespaceDiagnosticMessage client classFile

    // Send workspace/didChangeConfiguration with locale=de.
    let configParams: DidChangeConfigurationParams =
        { Settings =
            {| csharp = {| locale = "de" |} |}
            |> Ionide.LanguageServerProtocol.Server.serialize }

    client.Notify("workspace/didChangeConfiguration", configParams)

    // Re-open the file to force fresh diagnostics after the locale change.
    classFile.Change(classFile.GetFileContents())

    let msgAfter = getMissingNamespaceDiagnosticMessage client classFile

    Assert.That(
        msgAfter,
        Does.StartWith(germanMissingNsPrefix),
        sprintf
            "Expected German diagnostic after locale change (starting with '%s') but got: %s (was: %s)"
            germanMissingNsPrefix
            msgAfter
            msgBefore
    )

[<Test>]
let ``a reused server process starts the next session as a fresh one does`` () =
    // Two identical sessions on one process, outside the pool so the second is certain to
    // run on the process the first one reset. The first leaves state behind before it ends
    // — the process-wide culture switched to German, a document edited — which the reset
    // must clear: the second session must see what the first one saw.
    let startInfo, key = makeServerProcessStartInfo defaultClientProfile
    let serverProcess = ServerProcess(key, startInfo)

    try
        let releases = ResizeArray<bool>()

        let session () =
            use client = new LspTestClient(defaultClientProfile, serverProcess, releases.Add)
            client.LoadSolution("testDiagnosticsWork", emptyFixturePatch, id)
            use classFile = client.Open("Project/Class.cs")

            let message = getMissingNamespaceDiagnosticMessage client classFile
            let debugInfo = client.GetDebugInfo()

            let configParams: DidChangeConfigurationParams =
                { Settings =
                    {| csharp = {| locale = "de" |} |}
                    |> Ionide.LanguageServerProtocol.Server.serialize }

            client.Notify("workspace/didChangeConfiguration", configParams)
            classFile.Change(classFile.GetFileContents() + "\n// edited\n")
            message, debugInfo

        let firstMessage, first = session ()
        let secondMessage, second = session ()

        Assert.That(List.ofSeq releases, Is.EqualTo(box [ true; true ]), "both sessions reset the process cleanly")

        Assert.That(secondMessage, Is.EqualTo(firstMessage), "diagnostics in the culture the process started with")
        Assert.That(secondMessage, Does.Not.StartWith(germanMissingNsPrefix))

        Assert.That(second.config, Is.EqualTo(first.config))
        Assert.That(second.workspace.phase, Is.EqualTo(first.workspace.phase))

        // request stats, the requests in flight and the transport's counters depend on timing
        // (stats are cleared by each periodic debug dump), so they aren't compared

        // folders live in each session's own fixture copy: compare all but their paths
        let foldersWithoutPaths (folders: CSharpLanguageServer.Runtime.DebugInfo.DebugWorkspaceFolderInfo list) =
            folders
            |> List.map (fun f ->
                f.name, f.solutionState, f.solutionPathOverride, f.pushDiagnosticsBacklogUpdatePending)

        Assert.That(
            foldersWithoutPaths second.workspace.folders,
            Is.EqualTo(box (foldersWithoutPaths first.workspace.folders))
        )

    finally
        serverProcess.Kill()
