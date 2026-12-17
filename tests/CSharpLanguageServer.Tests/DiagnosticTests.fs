module CSharpLanguageServer.Tests.DiagnosticTests

open System
open System.Threading

open NUnit.Framework
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.Server

open CSharpLanguageServer.Types
open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures

[<Test>]
let testHiddenDiagnosticSeverityIsHint () =
    let severity =
        CSharpLanguageServer.Roslyn.Conversions.DiagnosticSeverity.fromRoslynDiagnosticSeverity
            Microsoft.CodeAnalysis.DiagnosticSeverity.Hidden

    Assert.That(severity, Is.EqualTo(DiagnosticSeverity.Hint))

// This test documents a race: workspace/diagnostic is called while the solution is still
// loading (simulated via a 3-second SolutionLoadDelay). The server should return no items
// in that window, but ideally it should block or return a retriable error instead — so the
// assertion below is intentionally wrong (expects 1 document) to make the test fail and
// highlight the bug.
[<Test>]
let testWorkspaceDiagnosticsWhileSolutionIsLoading () =
    let profile =
        { defaultClientProfile with
            ServerConfig =
                { defaultClientProfile.ServerConfig with
                    debug =
                        Some
                            { defaultClientProfile.ServerConfig.debug.Value with
                                solutionLoadDelay = Some 3000 } } }

    use client = activateFixtureExt "testDiagnosticsWork" profile emptyFixturePatch id

    let diagnosticParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          Identifier = None
          PreviousResultIds = Array.empty }

    // Fire workspace/diagnostic while the solution is still loading.
    let report: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", diagnosticParams)

    // The server returns 0 items because the solution is not yet loaded — this assertion
    // intentionally fails to expose the race condition.
    match report with
    | Some report -> Assert.That(report.Items.Length, Is.EqualTo(1))
    | None -> Assert.Fail("Expected Some WorkspaceDiagnosticReport but got None")

[<Test>]
let testPushDiagnosticsWork () =
    use client = activateFixture "testDiagnosticsWork"

    // open Class.cs file and wait for diagnostics to be pushed
    use classFile = client.Open("Project/Class.cs")

    waitUntilOrTimeout
        (TimeSpan.FromSeconds(30.0))
        (fun () -> client.GetState().PushDiagnostics |> Map.containsKey classFile.Uri)
        "Expected push diagnostics to arrive for Project/Class.cs"

    let state = client.GetState()
    let diag0 = state.PushDiagnostics |> Map.tryFind classFile.Uri
    Assert.That(diag0.IsSome, Is.True)

    let version0, diagnosticList0 = diag0.Value
    Assert.That(version0, Is.EqualTo(None))
    Assert.That(diagnosticList0.Length, Is.EqualTo(3))

    let diagnostic0 = diagnosticList0.[0]
    Assert.That(diagnostic0.MessageText, Is.EqualTo("Identifier expected"))
    Assert.That(diagnostic0.Severity, Is.EqualTo(Some DiagnosticSeverity.Error))
    Assert.That(diagnostic0.Range.Start.Line, Is.EqualTo(0))
    Assert.That(diagnostic0.Range.Start.Character, Is.EqualTo(3))

    let diagnostic1 = diagnosticList0.[1]
    Assert.That(diagnostic1.MessageText, Is.EqualTo("; expected"))

    let diagnostic2 = diagnosticList0.[2]

    Assert.That(
        diagnostic2.MessageText,
        Is.EqualTo(
            "The type or namespace name 'XXX' could not be found (are you missing a using directive or an assembly reference?)"
        )
    )

    //
    // now change the file to contain no content (and thus no diagnostics)
    //
    classFile.Change("")

    waitUntilOrTimeout
        (TimeSpan.FromSeconds(30.0))
        (fun () ->
            client.GetState().PushDiagnostics
            |> Map.tryFind classFile.Uri
            |> Option.map (fun (_, diags) -> diags.Length = 0)
            |> Option.defaultValue false)
        "Expected push diagnostics to clear for Project/Class.cs after Change(\"\")"

    let state = client.GetState()
    let version1, diagnosticList1 = state.PushDiagnostics |> Map.find classFile.Uri

    Assert.That(version1, Is.EqualTo(None))

    Assert.That(diagnosticList1.Length, Is.EqualTo(0))

[<Test>]
let testPullDiagnosticsWork () =
    use client = activateFixture "testDiagnosticsWork"
    use classFile = client.Open("Project/Class.cs")

    let diagnosticParams: DocumentDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          TextDocument = { Uri = classFile.Uri }
          Identifier = None
          PreviousResultId = None }

    let report0: DocumentDiagnosticReport option =
        client.Request("textDocument/diagnostic", diagnosticParams)

    match report0 with
    | Some(U2.C1 report) ->
        Assert.That(report.Kind, Is.EqualTo("full"))
        Assert.That(report.ResultId.IsSome, Is.True)
        Assert.That(report.Items.Length, Is.EqualTo(3))

        let diagnostic0 = report.Items.[0]
        Assert.That(diagnostic0.Range.Start.Line, Is.EqualTo(0))
        Assert.That(diagnostic0.Range.Start.Character, Is.EqualTo(3))
        Assert.That(diagnostic0.Severity, Is.EqualTo(Some DiagnosticSeverity.Error))
        Assert.That(diagnostic0.MessageText, Is.EqualTo("Identifier expected"))

        Assert.That(
            diagnostic0.CodeDescription.Value.Href,
            Is.EqualTo("https://msdn.microsoft.com/query/roslyn.query?appId=roslyn&k=k(CS1001)")
        )

        let diagnostic1 = report.Items.[1]
        Assert.That(diagnostic1.MessageText, Is.EqualTo("; expected"))

        let diagnostic2 = report.Items.[2]

        Assert.That(
            diagnostic2.MessageText,
            Is.EqualTo(
                "The type or namespace name 'XXX' could not be found (are you missing a using directive or an assembly reference?)"
            )
        )
    | _ -> failwith "U2.C1 is expected"

    //
    // now try to do the same but with file fixed to contain no content (and thus no diagnostics)
    //
    classFile.Change("")

    let report1: DocumentDiagnosticReport option =
        client.Request("textDocument/diagnostic", diagnosticParams)

    match report1 with
    | Some(U2.C1 report) ->
        Assert.That(report.Kind, Is.EqualTo("full"))
        Assert.That(report.ResultId.IsSome, Is.True)
        Assert.That(report.Items.Length, Is.EqualTo(0))
    | _ -> failwith "U2.C1 is expected"

[<Test>]
let testPullDiagnosticsWorkForRazorFiles () =
    use client = rentFixture "razorProject"
    use cshtmlFile = client.Open("Project/Views/Test/ViewFileWithErrors.cshtml")


    let diagnosticParams: DocumentDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          TextDocument = { Uri = cshtmlFile.Uri }
          Identifier = None
          PreviousResultId = None }

    let report0: DocumentDiagnosticReport option =
        client.Request("textDocument/diagnostic", diagnosticParams)

    match report0 with
    | Some(U2.C1 report) ->
        Assert.That(report.Kind, Is.EqualTo("full"))
        Assert.That(report.ResultId, Is.EqualTo(None))
        Assert.That(report.Items.Length, Is.EqualTo(1))

        let reportItems = report.Items |> Array.sortBy _.Range

        let diagnostic0 = reportItems[0]
        Assert.That(diagnostic0.Range.Start.Line, Is.EqualTo(1))
        Assert.That(diagnostic0.Range.Start.Character, Is.EqualTo(7))
        Assert.That(diagnostic0.Severity, Is.EqualTo(Some DiagnosticSeverity.Error))

        Assert.That(
            diagnostic0.MessageText.StartsWith("'IndexViewModel' does not contain a definition for 'XXX' and no"),
            Is.True
        )

    | _ -> failwith "U2.C1 was expected"

[<Test>]
let testPullDiagnosticsForRazorFilesListOnlyTheFilesOwn () =
    use client = rentFixture "razorProject"

    let diagnosticsFor (cshtmlFile: PooledLspDocumentHandle) =
        let diagnosticParams: DocumentDiagnosticParams =
            { WorkDoneToken = None
              PartialResultToken = None
              TextDocument = { Uri = cshtmlFile.Uri }
              Identifier = None
              PreviousResultId = None }

        let report: DocumentDiagnosticReport option =
            client.Request("textDocument/diagnostic", diagnosticParams)

        match report with
        | Some(U2.C1 report) -> report.Items
        | _ -> failwithf "Some (U2.C1 report) was expected, got %A" report

    use indexCshtmlFile = client.Open("Project/Views/Home/Index.cshtml")
    use withErrorsCshtmlFile = client.Open("Project/Views/Home/WithErrors.cshtml")


    // none from the generator's own code, like CS8019 on its default usings
    Assert.That(diagnosticsFor indexCshtmlFile, Is.Empty)

    match diagnosticsFor withErrorsCshtmlFile with
    | [| diagnostic |] ->
        Assert.That(diagnostic.Code, Is.EqualTo(Some(U2<int, string>.C2 "CS1061")))
        Assert.That(diagnostic.Range.Start.Line, Is.EqualTo(1))
        Assert.That(diagnostic.Range.Start.Character, Is.EqualTo(7))
    | diagnostics -> failwithf "one CS1061 diagnostic was expected, got %A" diagnostics

[<Test>]
let testWorkspaceDiagnosticsWork () =
    use client = rentFixture "testDiagnosticsWork"

    let diagnosticParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          Identifier = None
          PreviousResultIds = Array.empty }

    let report0: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", diagnosticParams)

    match report0 with
    | Some report0 ->
        Assert.That(report0.Items.Length, Is.EqualTo(1))

        match report0.Items[0] with
        | U2.C1 fullReport ->
            Assert.That(fullReport.Kind, Is.EqualTo("full"))
            Assert.That(fullReport.ResultId.IsSome, Is.True)
            Assert.That(fullReport.Items.Length, Is.EqualTo(3))

            let diagnostic0 = fullReport.Items[0]
            Assert.That(diagnostic0.Code.IsSome, Is.EqualTo(true))
            Assert.That(diagnostic0.MessageText, Is.EqualTo("Identifier expected"))

        | _ -> failwith "'U2.C1' was expected"

    | _ -> failwith "'Some' was expected"

[<Test>]
let testWorkspaceDiagnosticsWorkWithStreaming () =
    use client = rentFixture "testDiagnosticsWork"

    let partialResultToken: ProgressToken = System.Guid.NewGuid() |> string |> U2.C2

    let diagnosticParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = Some partialResultToken
          Identifier = None
          PreviousResultIds = Array.empty }

    let report0: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", diagnosticParams)

    // The final response body contains unchanged-kind stubs (uri+resultId) for each
    // document that was streamed via $/progress, so the client can build previousResultIds.
    // The actual diagnostic content was delivered via $/progress, not here.
    match report0 with
    | Some report0 ->
        Assert.That(report0.Items.Length, Is.EqualTo(1))

        match report0.Items[0] with
        | U2.C2 stub -> Assert.That(stub.Kind, Is.EqualTo("unchanged"))
        | U2.C1 _ -> failwith "expected unchanged stub in final response body, got full report"
    | _ -> failwith "'Some' was expected"

    let progress = client.GetProgressParams partialResultToken
    Assert.That(progress.Length, Is.EqualTo(1))

    let report0 = progress[0].Value |> deserialize<WorkspaceDiagnosticReport>
    Assert.That(report0.Items.Length, Is.EqualTo(1))

    match report0.Items[0] with
    | U2.C1 fullReport ->
        Assert.That(fullReport.Kind, Is.EqualTo("full"))
        Assert.That(fullReport.ResultId.IsSome, Is.True)
        Assert.That(fullReport.Items.Length, Is.EqualTo(3))

        let diagnostic0 = fullReport.Items[0]
        Assert.That(diagnostic0.Code.IsSome, Is.EqualTo(true))
        Assert.That(diagnostic0.MessageText, Is.EqualTo("Identifier expected"))

    | _ -> failwith "'U2.C1' was expected"

[<Test>]
let testWorkspaceDiagnosticsStreamingReturnUnchangedOnSecondPoll () =
    // Regression: when the client sends previousResultIds that it collected from
    // $/progress notifications of a previous streaming poll, the server must respond
    // with WorkspaceUnchangedDocumentDiagnosticReport for all unchanged documents.
    //
    // The bug: the streaming path returned { items: [] } as the final response body,
    // so the client had no resultIds to send back and every subsequent poll triggered
    // a full re-scan (busy loop visible in csharp-ls-rpc.log).
    //
    // The fix: the final response body must echo back at least the uri+resultId of each
    // document that was streamed, so the client can populate previousResultIds.
    use client = rentFixture "testDiagnosticsWork"

    // First streaming poll — collect resultIds from $/progress notifications
    let token1: ProgressToken = System.Guid.NewGuid() |> string |> U2.C2

    let firstParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = Some token1
          Identifier = None
          PreviousResultIds = Array.empty }

    let firstResponse: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", firstParams)

    // Collect all document items from $/progress for token1
    let progressItems1 =
        client.GetProgressParams token1
        |> List.collect (fun pp ->
            // The first notification uses WorkspaceDiagnosticReport,
            // subsequent ones use WorkspaceDiagnosticReportPartialResult;
            // both have an `items` array at the top level.
            let items =
                match pp.Value.JsonElement.TryGetProperty("items") with
                | true, v -> Some v
                | false, _ -> None

            match items with
            | Some items ->
                items
                |> LSPAny.fromJsonElement
                |> deserialize<WorkspaceDocumentDiagnosticReport[]>
                |> List.ofArray
            | None -> [])

    Assert.That(progressItems1.Length > 0, Is.True, "expected $/progress items from first streaming poll")

    // The final response body must now contain the resultId stubs so the client
    // can build previousResultIds — this is the assertion that fails before the fix.
    let previousResultIds =
        match firstResponse with
        | Some report ->
            report.Items
            |> Array.choose (fun item ->
                match item with
                | U2.C1 full -> full.ResultId |> Option.map (fun rid -> { Uri = full.Uri; Value = rid })
                | U2.C2 unchanged ->
                    Some
                        { Uri = unchanged.Uri
                          Value = unchanged.ResultId })
        | None ->
            Assert.Fail("expected Some from first workspace/diagnostic")
            Array.empty

    Assert.That(
        previousResultIds.Length > 0,
        Is.True,
        "expected the final response body to contain resultId stubs for each streamed document, \
         so the client can send previousResultIds on the next poll (busy-loop fix)"
    )

    // Second streaming poll — send back the resultIds we collected
    let token2: ProgressToken = System.Guid.NewGuid() |> string |> U2.C2

    let secondParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = Some token2
          Identifier = None
          PreviousResultIds = previousResultIds }

    let _secondResponse: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", secondParams)

    // All $/progress items for the second poll must be Unchanged
    let progressItems2 =
        client.GetProgressParams token2
        |> List.collect (fun pp ->
            let items =
                match pp.Value.JsonElement.TryGetProperty("items") with
                | true, v -> Some v
                | false, _ -> None

            match items with
            | Some items ->
                items
                |> LSPAny.fromJsonElement
                |> deserialize<WorkspaceDocumentDiagnosticReport[]>
                |> List.ofArray
            | None -> [])

    Assert.That(progressItems2.Length > 0, Is.True, "expected $/progress items from second streaming poll")

    for item in progressItems2 do
        match item with
        | U2.C2 unchanged -> Assert.That(unchanged.Kind, Is.EqualTo("unchanged"))
        | U2.C1 full ->
            Assert.Fail(
                sprintf
                    "expected Unchanged on second streaming poll but got full report for %s — \
                     server is not honouring previousResultIds in the streaming path"
                    full.Uri
            )

[<Test>]
let testWorkspaceDiagnosticsReturnUnchangedOnSecondPollWhenDocumentResultIdProvided () =
    // Regression for the VS Code busy-loop: VS Code opens a file and pulls
    // textDocument/diagnostic for it.  When it next polls workspace/diagnostic it
    // substitutes the document-level resultId over the workspace-level one when building
    // previousResultIds (see getAllResultIds() in vscode-languageserver-node).
    // If textDocument/diagnostic returns ResultId = None the substituted entry has
    // resultId = undefined and is dropped, so previousResultIds is always empty.
    //
    // Fix: textDocument/diagnostic now returns the same resultId formula as the workspace
    // path (project.Version/analyzersEnabled), so the client can include it in
    // previousResultIds and receive Unchanged for that document on the next poll.
    use client = rentFixture "testDiagnosticsWork"
    use classFile = client.Open("Project/Class.cs")

    // Pull textDocument/diagnostic — simulates VS Code pulling on open
    let docParams: DocumentDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          TextDocument = { Uri = classFile.Uri }
          Identifier = None
          PreviousResultId = None }

    let docReport: DocumentDiagnosticReport option =
        client.Request("textDocument/diagnostic", docParams)

    let docResultId =
        match docReport with
        | Some(U2.C1 report) ->
            Assert.That(report.ResultId.IsSome, Is.True, "textDocument/diagnostic must return a resultId")
            report.ResultId.Value
        | _ -> failwith "U2.C1 was expected from textDocument/diagnostic"

    // Now poll workspace/diagnostic, passing the document resultId back — exactly what
    // VS Code does via getAllResultIds() when documentPullStates shadows workspacePullStates
    let workspaceParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          Identifier = None
          PreviousResultIds =
            [| { Uri = classFile.Uri
                 Value = docResultId } |] }

    let workspaceReport: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", workspaceParams)

    match workspaceReport with
    | Some report ->
        for item in report.Items do
            match item with
            | U2.C2 unchanged ->
                Assert.That(unchanged.Kind, Is.EqualTo("unchanged"), sprintf "expected Unchanged for %s" unchanged.Uri)
            | U2.C1 full ->
                Assert.Fail(
                    sprintf
                        "expected Unchanged for %s but got full report — \
                         textDocument/diagnostic resultId does not match workspace/diagnostic resultId"
                        full.Uri
                )
    | None -> Assert.Fail("expected Some WorkspaceDiagnosticReport")

[<Test>]
let testWorkspaceDiagnosticsStreamingReturnUnchangedOnSecondPollWhenDocumentResultIdProvided () =
    // Streaming variant of the test above: same VS Code scenario but with partialResultToken.
    use client = rentFixture "testDiagnosticsWork"
    use classFile = client.Open("Project/Class.cs")

    // Pull textDocument/diagnostic to get the resultId VS Code would store
    let docParams: DocumentDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          TextDocument = { Uri = classFile.Uri }
          Identifier = None
          PreviousResultId = None }

    let docReport: DocumentDiagnosticReport option =
        client.Request("textDocument/diagnostic", docParams)

    let docResultId =
        match docReport with
        | Some(U2.C1 report) ->
            Assert.That(report.ResultId.IsSome, Is.True, "textDocument/diagnostic must return a resultId")
            report.ResultId.Value
        | _ -> failwith "U2.C1 was expected from textDocument/diagnostic"

    // Streaming workspace/diagnostic poll with the document resultId in previousResultIds
    let token: ProgressToken = System.Guid.NewGuid() |> string |> U2.C2

    let workspaceParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = Some token
          Identifier = None
          PreviousResultIds =
            [| { Uri = classFile.Uri
                 Value = docResultId } |] }

    let _response: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", workspaceParams)

    let progressItems =
        client.GetProgressParams token
        |> List.collect (fun pp ->
            let items =
                match pp.Value.JsonElement.TryGetProperty("items") with
                | true, v -> Some v
                | false, _ -> None

            match items with
            | Some items ->
                items
                |> LSPAny.fromJsonElement
                |> deserialize<WorkspaceDocumentDiagnosticReport[]>
                |> List.ofArray
            | None -> [])

    Assert.That(progressItems.Length > 0, Is.True, "expected $/progress items")

    for item in progressItems do
        match item with
        | U2.C2 unchanged ->
            Assert.That(unchanged.Kind, Is.EqualTo("unchanged"), sprintf "expected Unchanged for %s" unchanged.Uri)
        | U2.C1 full ->
            Assert.Fail(
                sprintf
                    "expected Unchanged for %s but got full report — \
                     textDocument/diagnostic resultId does not match workspace/diagnostic resultId"
                    full.Uri
            )

[<Test>]
let testWorkspaceDiagnosticsReturnResultId () =
    // Fix 1: the server must populate resultId on full reports so that VS Code
    // can send previousResultIds on subsequent polls and receive Unchanged responses.
    use client = rentFixture "testDiagnosticsWork"

    let diagnosticParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          Identifier = None
          PreviousResultIds = Array.empty }

    let report: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", diagnosticParams)

    match report with
    | Some report ->
        Assert.That(report.Items.Length > 0, Is.True, "expected at least one document in workspace diagnostic report")

        for item in report.Items do
            match item with
            | U2.C1 fullReport ->
                Assert.That(
                    fullReport.ResultId.IsSome,
                    Is.True,
                    sprintf "expected resultId to be populated for uri %s" fullReport.Uri
                )
            | U2.C2 _ ->
                // Unchanged is not valid on the first poll (no previousResultIds were sent)
                Assert.Fail("expected full report on first poll, got Unchanged")
    | None -> Assert.Fail("expected Some WorkspaceDiagnosticReport")

[<Test>]
let testWorkspaceDiagnosticsReturnFullWhenCacheWarmButClientHasNoResultIds () =
    // Regression: when the diagnostics cache is warm (from a previous poll) but the
    // client sends empty previousResultIds (e.g. fresh client, or client discarded its
    // state), the server must return full reports — not unchanged.  The cache-hit path
    // must consult knownResultIds before deciding to emit unchanged.
    use client = rentFixture "testDiagnosticsWork"

    // First poll — warms the server-side diagnostics cache
    let warmupParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          Identifier = None
          PreviousResultIds = Array.empty }

    let warmupReport: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", warmupParams)

    // Sanity: first poll should succeed with full reports
    match warmupReport with
    | Some report -> Assert.That(report.Items.Length > 0, Is.True, "expected items from first poll to warm the cache")
    | None -> Assert.Fail("expected first workspace/diagnostic to succeed")

    // Second poll — deliberately empty previousResultIds, simulating a client that
    // does not hold any result IDs (even though the server cache is now warm)
    let secondParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          Identifier = None
          PreviousResultIds = Array.empty }

    let secondReport: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", secondParams)

    match secondReport with
    | Some report ->
        Assert.That(report.Items.Length > 0, Is.True, "expected items from second poll")

        for item in report.Items do
            match item with
            | U2.C1 fullReport ->
                Assert.That(fullReport.Kind, Is.EqualTo("full"))
                Assert.That(fullReport.ResultId.IsSome, Is.True, sprintf "expected resultId for %s" fullReport.Uri)
                // The client asked for everything (no previousResultIds), so the full
                // report must contain actual diagnostic items, not be empty
                Assert.That(fullReport.Items.Length > 0, Is.True, sprintf "expected diagnostics for %s" fullReport.Uri)
            | U2.C2 unchangedReport ->
                Assert.Fail(
                    sprintf
                        "expected full report for %s but got Unchanged — server should not return Unchanged when client sent empty previousResultIds"
                        unchangedReport.Uri
                )
    | None -> Assert.Fail("expected Some WorkspaceDiagnosticReport on second poll")

[<Test>]
let testWorkspaceDiagnosticsReturnUnchangedOnSecondPoll () =
    // Fix 1: a second poll that sends back the resultIds from the first poll should
    // receive WorkspaceUnchangedDocumentDiagnosticReport (U2.C2) for every document
    // that has not changed.
    use client = rentFixture "testDiagnosticsWork"

    let firstParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          Identifier = None
          PreviousResultIds = Array.empty }

    let firstReport: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", firstParams)

    let previousResultIds =
        match firstReport with
        | Some report ->
            report.Items
            |> Array.choose (fun item ->
                match item with
                | U2.C1 full -> full.ResultId |> Option.map (fun rid -> { Uri = full.Uri; Value = rid })
                | U2.C2 _ -> None)
        | None ->
            Assert.Fail("expected first workspace/diagnostic to succeed")
            Array.empty

    Assert.That(previousResultIds.Length > 0, Is.True, "expected resultIds from first poll")

    let secondParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          Identifier = None
          PreviousResultIds = previousResultIds }

    let secondReport: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", secondParams)

    match secondReport with
    | Some report ->
        for item in report.Items do
            match item with
            | U2.C2 unchangedReport -> Assert.That(unchangedReport.Kind, Is.EqualTo("unchanged"))
            | U2.C1 fullReport ->
                Assert.Fail(sprintf "expected Unchanged on second poll but got full report for %s" fullReport.Uri)
    | None -> Assert.Fail("expected Some WorkspaceDiagnosticReport on second poll")

[<Test>]
let testWorkspaceDiagnosticsStreamingPollIsHeldUntilSolutionChanges () =
    // VS Code re-polls workspace/diagnostic 2 s after each response, forever.  Like Roslyn,
    // a streaming poll should be held open until the solution changes, instead of being
    // answered at once and restarting that loop.
    let holdingProfile =
        { defaultClientProfile with
            ServerConfig =
                { defaultClientProfile.ServerConfig with
                    debug =
                        Some
                            { defaultClientProfile.ServerConfig.debug.Value with
                                holdWorkspaceDiagnosticPolls = Some true } } }

    use client =
        activateFixtureExt "testDiagnosticsWork" holdingProfile emptyFixturePatch id

    use classFile = client.Open("Project/Class.cs")

    let token1: ProgressToken = Guid.NewGuid() |> string |> U2.C2

    let firstParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = Some token1
          Identifier = None
          PreviousResultIds = Array.empty }

    let firstReport: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", firstParams)

    let previousResultIds =
        match firstReport with
        | Some report ->
            report.Items
            |> Array.choose (fun item ->
                match item with
                | U2.C1 full -> full.ResultId |> Option.map (fun rid -> { Uri = full.Uri; Value = rid })
                | U2.C2 unchanged ->
                    Some
                        { Uri = unchanged.Uri
                          Value = unchanged.ResultId })
        | None -> failwith "expected first workspace/diagnostic to succeed"

    Assert.That(previousResultIds.Length > 0, Is.True, "expected resultIds from first poll")

    let secondParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = Some(Guid.NewGuid() |> string |> U2.C2)
          Identifier = None
          PreviousResultIds = previousResultIds }

    let secondPoll =
        async {
            return
                client.Request<WorkspaceDiagnosticParams, WorkspaceDiagnosticReport option>(
                    "workspace/diagnostic",
                    secondParams
                )
        }
        |> Async.StartAsTask

    Assert.That(
        secondPoll.Wait(TimeSpan.FromSeconds 2.0),
        Is.False,
        "expected a streaming poll with nothing changed to be held open, but it was answered"
    )

    // the held poll must not hold up other requests
    let diagnosticParams: DocumentDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          TextDocument = { Uri = classFile.Uri }
          Identifier = None
          PreviousResultId = None }

    let documentDiagnostic: DocumentDiagnosticReport option =
        client.Request("textDocument/diagnostic", diagnosticParams)

    Assert.That(documentDiagnostic.IsSome, Is.True, "expected textDocument/diagnostic to answer during a held poll")

    // fix the compile error in Class.cs: the solution changed, so the held poll is answered
    classFile.Change("class Class {}")

    Assert.That(
        secondPoll.Wait(TimeSpan.FromSeconds 30.0),
        Is.True,
        "expected the held streaming poll to be answered after Class.cs changed"
    )

    // the client then polls again: the fixed Class.cs is streamed as a full report at once,
    // and that poll in turn is held until the next change
    let token3: ProgressToken = Guid.NewGuid() |> string |> U2.C2

    let thirdParams: WorkspaceDiagnosticParams =
        { secondParams with
            PartialResultToken = Some token3 }

    // still held when the test ends, so it fails with "Transport shut down" then: keep it
    // in a task, where that failure goes unobserved instead of crashing the test host
    let _thirdPoll =
        async {
            return
                client.Request<WorkspaceDiagnosticParams, WorkspaceDiagnosticReport option>(
                    "workspace/diagnostic",
                    thirdParams
                )
        }
        |> Async.StartAsTask

    let streamedClassReport () =
        client.GetProgressParams token3
        |> List.collect (fun pp ->
            match pp.Value.JsonElement.TryGetProperty("items") with
            | true, items ->
                items
                |> LSPAny.fromJsonElement
                |> deserialize<WorkspaceDocumentDiagnosticReport[]>
                |> List.ofArray
            | false, _ -> [])
        |> List.tryPick (fun item ->
            match item with
            | U2.C1 full -> if full.Uri = classFile.Uri then Some full else None
            | U2.C2 _ -> None)

    waitUntilOrTimeout
        (TimeSpan.FromSeconds 30.0)
        (fun () -> (streamedClassReport ()).IsSome)
        "expected a full report for Class.cs streamed after it changed"

    let classReport = streamedClassReport ()

    let errorItems =
        classReport.Value.Items
        |> Array.filter (fun d -> d.Severity = Some DiagnosticSeverity.Error)

    Assert.That(errorItems.Length, Is.EqualTo(0), "expected no errors in Class.cs after the fix")

[<Test>]
let testHeldWorkspaceDiagnosticsPollIsAnsweredWhenCancelled () =
    let holdingProfile =
        { defaultClientProfile with
            ServerConfig =
                { defaultClientProfile.ServerConfig with
                    debug =
                        Some
                            { defaultClientProfile.ServerConfig.debug.Value with
                                holdWorkspaceDiagnosticPolls = Some true } } }

    use client =
        activateFixtureExt "testDiagnosticsWork" holdingProfile emptyFixturePatch id

    let firstParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          Identifier = None
          PreviousResultIds = Array.empty }

    let firstReport: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", firstParams)

    let previousResultIds =
        match firstReport with
        | Some report ->
            report.Items
            |> Array.choose (fun item ->
                match item with
                | U2.C1 full -> full.ResultId |> Option.map (fun rid -> { Uri = full.Uri; Value = rid })
                | U2.C2 _ -> None)
        | None -> failwith "expected first workspace/diagnostic to succeed"

    let secondParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          Identifier = None
          PreviousResultIds = previousResultIds }

    let secondPoll =
        async {
            return
                client.Request<WorkspaceDiagnosticParams, WorkspaceDiagnosticReport option>(
                    "workspace/diagnostic",
                    secondParams
                )
        }
        |> Async.StartAsTask

    // the test client logs its own requests: find the id of the second poll to cancel it
    let isWorkspaceDiagnosticCall (m: RpcMessageLogEntry) =
        m.Source = Client
        && (Some m.Message |> jeStringProp "method") = Some "workspace/diagnostic"

    waitUntilOrTimeout
        (TimeSpan.FromSeconds 5.0)
        (fun () -> (client.GetRpcLog() |> Seq.filter isWorkspaceDiagnosticCall |> Seq.length) = 2)
        "the second workspace/diagnostic request was never sent"

    let secondPollId =
        (client.GetRpcLog() |> Seq.filter isWorkspaceDiagnosticCall |> Seq.last).Message.GetProperty("id").GetInt32()

    client.Notify("$/cancelRequest", ({ Id = U2.C1 secondPollId }: CancelParams))

    // answered either with a result or a "request cancelled" error, but answered
    let finished =
        Threading.Tasks.Task.WhenAny(secondPoll, Threading.Tasks.Task.Delay(TimeSpan.FromSeconds 5.0)).Result

    Assert.That(Object.ReferenceEquals(finished, secondPoll), Is.True, "expected a cancelled poll to be answered")

[<Test>]
let testWorkspaceDiagnosticsSkipCleanProjectsUntilTheirVersionChanges () =
    // A clean project sends no reports, so the client holds no resultIds for it.  The server
    // remembers that it found the project clean and skips it until its version changes,
    // which includes the projects it references.  Skipping is also what tells a later poll
    // of a clean solution from the first one, so it is held instead of answered at once.
    let holdingProfile =
        { defaultClientProfile with
            ServerConfig =
                { defaultClientProfile.ServerConfig with
                    debug =
                        Some
                            { defaultClientProfile.ServerConfig.debug.Value with
                                holdWorkspaceDiagnosticPolls = Some true } } }

    use client =
        activateFixtureExt "multiProjectReferencesMetadata" holdingProfile emptyFixturePatch id

    use classAFile = client.Open("ProjectA/ClassA.cs")

    let firstParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = Some(Guid.NewGuid() |> string |> U2.C2)
          Identifier = None
          PreviousResultIds = Array.empty }

    let firstReport: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", firstParams)

    Assert.That(firstReport.IsSome, Is.True, "expected first workspace/diagnostic to succeed")
    Assert.That(firstReport.Value.Items, Is.Empty, "expected no reports for a clean solution")

    let secondParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = Some(Guid.NewGuid() |> string |> U2.C2)
          Identifier = None
          PreviousResultIds = Array.empty }

    let secondPoll =
        async {
            return
                client.Request<WorkspaceDiagnosticParams, WorkspaceDiagnosticReport option>(
                    "workspace/diagnostic",
                    secondParams
                )
        }
        |> Async.StartAsTask

    Assert.That(
        secondPoll.Wait(TimeSpan.FromSeconds 2.0),
        Is.False,
        "expected a poll of a solution already found clean to be held open, but it was answered"
    )

    // remove the member ClassB uses: ClassB.cs is unchanged, but ProjectB no longer compiles
    classAFile.Change("public class ClassA { }")

    Assert.That(
        secondPoll.Wait(TimeSpan.FromSeconds 30.0),
        Is.True,
        "expected the held poll to be answered after ClassA.cs changed"
    )

    // the client then polls again: ProjectB's version changed with ProjectA's, so it is
    // diagnosed again and its new error streamed; that poll is then held until the next
    // change, still open when the test ends, so keep it in a task, where its "Transport shut
    // down" failure goes unobserved instead of crashing the test host
    let token3: ProgressToken = Guid.NewGuid() |> string |> U2.C2

    let thirdParams: WorkspaceDiagnosticParams =
        { secondParams with
            PartialResultToken = Some token3 }

    let _thirdPoll =
        async {
            return
                client.Request<WorkspaceDiagnosticParams, WorkspaceDiagnosticReport option>(
                    "workspace/diagnostic",
                    thirdParams
                )
        }
        |> Async.StartAsTask

    let classBUri = classAFile.Uri.Replace("ProjectA/ClassA.cs", "ProjectB/ClassB.cs")

    let streamedClassBReport () =
        client.GetProgressParams token3
        |> List.collect (fun pp ->
            match pp.Value.JsonElement.TryGetProperty("items") with
            | true, items ->
                items
                |> LSPAny.fromJsonElement
                |> deserialize<WorkspaceDocumentDiagnosticReport[]>
                |> List.ofArray
            | false, _ -> [])
        |> List.tryPick (fun item ->
            match item with
            | U2.C1 full -> if full.Uri = classBUri then Some full else None
            | U2.C2 _ -> None)

    waitUntilOrTimeout
        (TimeSpan.FromSeconds 30.0)
        (fun () -> (streamedClassBReport ()).IsSome)
        "expected ProjectB to be diagnosed again after the project it references changed"

    let errorItems =
        (streamedClassBReport ()).Value.Items
        |> Array.filter (fun d -> d.Severity = Some DiagnosticSeverity.Error)

    Assert.That(errorItems.Length > 0, Is.True, "expected the missing ClassA.Value to be reported in ClassB.cs")

/// Default (push-diagnostics) client capabilities, with analyzers turned on.
let private pushAnalyzersProfile =
    { defaultClientProfile with
        ServerConfig =
            { defaultClientProfile.ServerConfig with
                analyzersEnabled = Some true } }

[<Test>]
let testWorkspaceDiagnosticsEmitEmptyFullReportForDocumentThatBecomesClean () =
    // Regression: when a document goes from having diagnostics to having none (e.g. after
    // toggling analyzersEnabled off removes analyzer diagnostics), the server must emit an
    // explicit empty full report for that URI so VS Code clears the stale diagnostic count.
    //
    // Before the fix, documents with zero diagnostics after a re-scan were silently omitted
    // from the response.  VS Code never received a "full { items: [] }" for them, so the
    // old diagnostics stayed visible in the Problems panel indefinitely.
    //
    // The scenario is simulated by doing a first poll that produces resultIds with a "/true"
    // suffix, then sending a second poll whose previousResultIds have "/false" — forcing a
    // full re-scan.  Any URI that produces zero diagnostics must appear as an empty full
    // report, not be absent.
    use client =
        rentFixtureWithProfile "projectWithEditorConfigAnalyzers" "pushAnalyzers" pushAnalyzersProfile

    // Open a file to trigger solution loading before polling
    use _classFile = client.Open("Project/Class.cs")

    // First poll — captures resultIds (all have "/true" suffix from analyzers=true)
    let firstParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          Identifier = None
          PreviousResultIds = Array.empty }

    let firstReport: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", firstParams)

    let firstResultIds =
        match firstReport with
        | Some report ->
            report.Items
            |> Array.choose (fun item ->
                match item with
                | U2.C1 full -> full.ResultId |> Option.map (fun rid -> { Uri = full.Uri; Value = rid })
                | U2.C2 _ -> None)
        | None -> failwith "expected first workspace/diagnostic to succeed"

    Assert.That(firstResultIds.Length > 0, Is.True, "expected resultIds from first poll (analyzers=true)")

    // Simulate toggling analyzers off: replace "/true" with "/false" in each resultId.
    // The server recomputes resultId as "V/true" (analyzers are still on in the test
    // client), so every URI mismatches → full re-scan.  Documents that have zero
    // diagnostics after re-scan must appear as empty full reports, not be silently omitted.
    let previousResultIds =
        firstResultIds
        |> Array.map (fun r ->
            { r with
                Value = r.Value.Replace("/true", "/false") })

    let secondParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          Identifier = None
          PreviousResultIds = previousResultIds }

    let secondReport: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", secondParams)

    match secondReport with
    | Some report ->
        for prevId in previousResultIds do
            let item =
                report.Items
                |> Array.tryFind (fun item ->
                    match item with
                    | U2.C1 full -> full.Uri = prevId.Uri
                    | U2.C2 unchanged -> unchanged.Uri = prevId.Uri)

            Assert.That(
                item.IsSome,
                Is.True,
                sprintf
                    "URI %s was in previousResultIds but is absent from the second poll — \
                     server must emit an explicit empty full report for documents with zero \
                     diagnostics so VS Code can clear stale counts"
                    prevId.Uri
            )

            match item.Value with
            | U2.C2 _ ->
                Assert.Fail(
                    sprintf "URI %s returned Unchanged but resultId changed — expected a full report" prevId.Uri
                )
            | U2.C1 _ -> ()
    | None -> Assert.Fail("expected Some WorkspaceDiagnosticReport on second poll")

[<Test>]
let testWorkspaceDiagnosticsSecondPollIsUnchangedInMultiProjectSolution () =
    // Regression for the cross-project resultId poisoning bug.
    //
    // Scenario (two projects in one solution):
    //   ProjectA owns ClassA.cs and has a compiler error.
    //   ProjectB owns ClassB.cs and is clean.
    //
    // Bug (before fix): on poll 1 the server emits
    //   - ClassA.cs → full { resultId = A, items = [error] }   (ProjectA)
    //   - ClassB.cs → full { resultId = B, items = [] }        (ProjectB)
    //
    // On poll 2 the client sends previousResultIds = [ClassA.cs→A, ClassB.cs→B].
    // While processing ProjectB, clientKnownUrisForProject iterated ALL of
    // knownResultIds (not just ProjectB's files), found ClassA.cs had no diagnostics
    // in ProjectB, and emitted:
    //   - ClassA.cs → full { resultId = B, items = [] }   ← wrong project's resultId!
    //
    // The client now holds ClassA.cs→B.  On poll 3, ProjectA sees B ≠ A (stale) and
    // re-emits the real error → cycling indefinitely (0 → N → 0 in VS Code).
    //
    // Fix: clientKnownUrisForProject is now restricted to URIs that belong to the
    // project being processed, so ProjectB never touches ClassA.cs.
    use client = rentFixture "multiProjectDiagnosticCycle"

    // Open ClassA.cs to trigger solution loading.
    use _classFile = client.Open("ProjectA/ClassA.cs")

    // Non-streaming poll 1: wait until the solution is loaded and the errors are reported:
    // ProjectA's (ClassA.cs, Shared.cs) and ProjectB's own (BrokenB.cs).
    let mutable previousResultIds: PreviousResultId array = Array.empty

    waitUntilOrTimeout
        (TimeSpan.FromSeconds 30.0)
        (fun () ->
            let p: WorkspaceDiagnosticParams =
                { WorkDoneToken = None
                  PartialResultToken = None
                  Identifier = None
                  PreviousResultIds = Array.empty }

            let response: WorkspaceDiagnosticReport option =
                client.Request("workspace/diagnostic", p)

            let stubs =
                match response with
                | Some report ->
                    report.Items
                    |> Array.choose (fun item ->
                        match item with
                        | U2.C1 full -> full.ResultId |> Option.map (fun rid -> { Uri = full.Uri; Value = rid })
                        | U2.C2 _ -> None)
                | None -> Array.empty

            if stubs.Length >= 1 then
                previousResultIds <- stubs
                true
            else
                false)
        "timed out waiting for at least ClassA.cs to appear in workspace/diagnostic"

    Assert.That(previousResultIds.Length >= 1, Is.True, "expected at least one resultId stub from warmup poll")

    // Non-streaming poll 2: send back the resultIds from poll 1.
    //
    // Before the fix, ProjectB's pass saw ClassA.cs in previousResultIds, found it had no
    // diagnostics in ProjectB, and emitted a full { items=[] } for it with ProjectB's
    // resultId — overwriting the correct ProjectA resultId.  The server should instead
    // return Unchanged for ClassA.cs (same resultId → nothing changed).
    let secondParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          Identifier = None
          PreviousResultIds = previousResultIds }

    let secondReport: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", secondParams)

    match secondReport with
    | Some report ->
        for item in report.Items do
            match item with
            | U2.C2 unchanged -> Assert.That(unchanged.Kind, Is.EqualTo("unchanged"))
            | U2.C1 full ->
                Assert.Fail(
                    sprintf
                        "expected Unchanged on second poll for %s but got a full report — \
                         ProjectB's pass must not emit a full report for a URI it doesn't own \
                         (cross-project resultId poisoning, the 0→N→0 cycling bug)"
                        full.Uri
                )
    | None -> Assert.Fail("expected Some from second workspace/diagnostic")

[<Test>]
let testWorkspaceDiagnosticsStreamingEmitEmptyFullReportForDocumentThatBecomesClean () =
    // Streaming variant of the test above: mismatched resultIds (simulating analyzer toggle)
    // must cause a full re-scan; every URI from previousResultIds must appear in $/progress.
    use client =
        rentFixtureWithProfile "projectWithEditorConfigAnalyzers" "pushAnalyzers" pushAnalyzersProfile

    // Open a file to trigger solution loading before polling
    use _classFile = client.Open("Project/Class.cs")

    // First streaming poll — capture resultId stubs from the final response body
    let token1: ProgressToken = System.Guid.NewGuid() |> string |> U2.C2

    let firstParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = Some token1
          Identifier = None
          PreviousResultIds = Array.empty }

    let firstResponse: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", firstParams)

    let firstResultIds =
        match firstResponse with
        | Some report ->
            report.Items
            |> Array.choose (fun item ->
                match item with
                | U2.C1 full -> full.ResultId |> Option.map (fun rid -> { Uri = full.Uri; Value = rid })
                | U2.C2 unchanged ->
                    Some
                        { Uri = unchanged.Uri
                          Value = unchanged.ResultId })
        | None -> failwith "expected first workspace/diagnostic to succeed"

    Assert.That(firstResultIds.Length > 0, Is.True, "expected resultId stubs from first poll")

    // Simulate toggling analyzers off by mutating the "/true" suffix to "/false"
    let previousResultIds =
        firstResultIds
        |> Array.map (fun r ->
            { r with
                Value = r.Value.Replace("/true", "/false") })

    let token2: ProgressToken = System.Guid.NewGuid() |> string |> U2.C2

    let secondParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = Some token2
          Identifier = None
          PreviousResultIds = previousResultIds }

    let _secondResponse: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", secondParams)

    let progressItems =
        client.GetProgressParams token2
        |> List.collect (fun pp ->
            let items =
                match pp.Value.JsonElement.TryGetProperty("items") with
                | true, v -> Some v
                | false, _ -> None

            match items with
            | Some items ->
                items
                |> LSPAny.fromJsonElement
                |> deserialize<WorkspaceDocumentDiagnosticReport[]>
                |> List.ofArray
            | None -> [])

    Assert.That(progressItems.Length > 0, Is.True, "expected $/progress items from second streaming poll")

    for prevId in previousResultIds do
        let item =
            progressItems
            |> List.tryFind (fun item ->
                match item with
                | U2.C1 full -> full.Uri = prevId.Uri
                | U2.C2 unchanged -> unchanged.Uri = prevId.Uri)

        Assert.That(
            item.IsSome,
            Is.True,
            sprintf
                "URI %s was in previousResultIds but absent from $/progress — \
                 server must emit an explicit empty full report for documents with no \
                 diagnostics after a re-scan (uri: %s)"
                prevId.Uri
                prevId.Uri
        )

        match item.Value with
        | U2.C2 _ ->
            Assert.Fail(sprintf "URI %s returned Unchanged but resultId changed — expected a full report" prevId.Uri)
        | U2.C1 _ -> ()

[<Test>]
let testWorkspaceDiagnosticsReturnUnchangedOnSecondPollForRazorFiles () =
    // A .cshtml's diagnostics are reported against its own URI, but .cshtml files are
    // AdditionalDocuments, not Documents, of the project.  The server then never counted
    // the client's resultIds for them, and re-sent them in full on every poll.
    use client = rentFixture "razorProject"

    let firstParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          Identifier = None
          PreviousResultIds = Array.empty }

    let firstReport: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", firstParams)

    let previousResultIds =
        match firstReport with
        | Some report ->
            report.Items
            |> Array.choose (fun item ->
                match item with
                | U2.C1 full -> full.ResultId |> Option.map (fun rid -> { Uri = full.Uri; Value = rid })
                | U2.C2 _ -> None)
        | None -> failwith "expected Some from first workspace/diagnostic"

    Assert.That(
        previousResultIds
        |> Array.exists _.Uri.EndsWith("/Views/Home/WithErrors.cshtml"),
        Is.True,
        "expected WithErrors.cshtml among the first poll's reports"
    )

    let secondParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          Identifier = None
          PreviousResultIds = previousResultIds }

    let secondReport: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", secondParams)

    match secondReport with
    | Some report ->
        let fullReportUris =
            report.Items
            |> Array.choose (fun item ->
                match item with
                | U2.C1 full -> Some full.Uri
                | U2.C2 _ -> None)

        Assert.That(fullReportUris, Is.Empty)

        let unchangedReportUris =
            report.Items
            |> Array.choose (fun item ->
                match item with
                | U2.C2 unchanged -> Some unchanged.Uri
                | U2.C1 _ -> None)

        Assert.That(unchangedReportUris, Is.EquivalentTo(previousResultIds |> Array.map _.Uri))
    | None -> Assert.Fail("expected Some from second workspace/diagnostic")

[<Test>]
let testWorkspaceDiagnosticsReturnUnchangedOnSecondPollForFileInTwoProjects () =
    // Shared/Shared.cs is compiled into both ProjectA and ProjectB.  Each project used to
    // report it with its own resultId; the client keeps one resultId per URI, so on every
    // poll the other project saw a resultId that wasn't its own and re-sent the file in full.
    use client = rentFixture "multiProjectDiagnosticCycle"

    let firstParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          Identifier = None
          PreviousResultIds = Array.empty }

    let firstReport: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", firstParams)

    // Like VS Code, keep the last resultId received for each URI.
    let previousResultIds =
        match firstReport with
        | Some report ->
            report.Items
            |> Array.choose (fun item ->
                match item with
                | U2.C1 full -> full.ResultId |> Option.map (fun rid -> full.Uri, rid)
                | U2.C2 _ -> None)
            |> Map.ofArray
            |> Map.toArray
            |> Array.map (fun (uri, rid) -> { Uri = uri; Value = rid })
        | None -> failwith "expected Some from first workspace/diagnostic"

    Assert.That(
        previousResultIds |> Array.exists _.Uri.EndsWith("/Shared/Shared.cs"),
        Is.True,
        "expected Shared.cs among the first poll's reports"
    )

    let secondParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          Identifier = None
          PreviousResultIds = previousResultIds }

    let secondReport: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", secondParams)

    match secondReport with
    | Some report ->
        let fullReportUris =
            report.Items
            |> Array.choose (fun item ->
                match item with
                | U2.C1 full -> Some full.Uri
                | U2.C2 _ -> None)

        Assert.That(fullReportUris, Is.Empty)
    | None -> Assert.Fail("expected Some from second workspace/diagnostic")

[<Test>]
let testWorkspaceDiagnosticsReportProjectsOfOpenDocumentsFirst () =
    // ProjectA comes first in Solution.sln, but with a ProjectB document open ProjectB is
    // checked, and its reports streamed, first: its diagnostics are the ones the user is
    // looking at.
    use client = rentFixture "multiProjectDiagnosticCycle"

    use _brokenBFile = client.Open("ProjectB/BrokenB.cs")

    let token: ProgressToken = Guid.NewGuid() |> string |> U2.C2

    let pollParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = Some token
          Identifier = None
          PreviousResultIds = Array.empty }

    let _report: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", pollParams)

    let streamedFullReportUris =
        client.GetProgressParams token
        |> List.collect (fun pp ->
            match pp.Value.JsonElement.TryGetProperty("items") with
            | true, items ->
                items
                |> LSPAny.fromJsonElement
                |> deserialize<WorkspaceDocumentDiagnosticReport[]>
                |> List.ofArray
            | false, _ -> [])
        |> List.choose (fun item ->
            match item with
            | U2.C1 full -> Some full.Uri
            | U2.C2 _ -> None)

    let firstIndexOf (suffix: string) =
        streamedFullReportUris |> List.tryFindIndex _.EndsWith(suffix)

    let brokenBIndex = firstIndexOf "/ProjectB/BrokenB.cs"
    let classAIndex = firstIndexOf "/ProjectA/ClassA.cs"

    Assert.That(brokenBIndex.IsSome, Is.True, "expected a full report for ProjectB/BrokenB.cs")
    Assert.That(classAIndex.IsSome, Is.True, "expected a full report for ProjectA/ClassA.cs")

    Assert.That(
        brokenBIndex.Value < classAIndex.Value,
        Is.True,
        sprintf "expected ProjectB, with the open document, reported first; got %A" streamedFullReportUris
    )
