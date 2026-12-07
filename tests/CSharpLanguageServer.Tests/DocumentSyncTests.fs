module CSharpLanguageServer.Tests.DocumentSyncTests

open System
open System.Threading

open NUnit.Framework
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.Server

open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures

[<Test>]
let testDidCloseNotificationWillRevertFileToStateOnDisk () =
    use client = activateFixture "genericProject"

    let mutable diagnosticParams: option<DocumentDiagnosticParams> = None

    do
        use classFile = client.Open("Project/Class.cs")

        diagnosticParams <-
            { WorkDoneToken = None
              PartialResultToken = None
              TextDocument = { Uri = classFile.Uri }
              Identifier = None
              PreviousResultId = None }
            |> Some

    // update the file (and NOT save it to disk) -- then send the "textDocument/didClose"
    // notification (classFile.Dispose() will do that for us)
    let mutable baselineCount = 0

    do
        use classFile = client.Open("Project/Class.cs")

        let report0: DocumentDiagnosticReport option =
            client.Request("textDocument/diagnostic", diagnosticParams)

        match report0 with
        | Some(U2.C1 report) ->
            Assert.That(report.Kind, Is.EqualTo("full"))
            // Capture baseline — may be non-zero if SDK analyzers emit warnings on this file.
            // We assert no compiler errors (no Error-severity items), not zero total items.
            let errorItems =
                report.Items
                |> Array.filter (fun d ->
                    d.Severity = Some Ionide.LanguageServerProtocol.Types.DiagnosticSeverity.Error)

            Assert.That(errorItems.Length, Is.EqualTo(0), "Expected no compiler errors on baseline")
            baselineCount <- report.Items.Length
        | _ -> failwith "U2.C1 is expected"

        // now change file to contain "xxx" to trigger diagnostics
        classFile.Change("xxx")


        let report1: DocumentDiagnosticReport option =
            client.Request("textDocument/diagnostic", diagnosticParams)

        match report1 with
        | Some(U2.C1 report) ->
            let errorItems =
                report.Items
                |> Array.filter (fun d ->
                    d.Severity = Some Ionide.LanguageServerProtocol.Types.DiagnosticSeverity.Error)

            Assert.That(errorItems.Length, Is.EqualTo(3), "Expected 3 compiler errors after change to 'xxx'")
        | _ -> failwith "U2.C1 is expected"


    // test the file has been reverted on the in-memory solution by pulling
    // the diagnostics for the file and validating it matches baseline
    do
        let report2: DocumentDiagnosticReport option =
            client.Request("textDocument/diagnostic", diagnosticParams)

        match report2 with
        | Some(U2.C1 report) ->
            Assert.That(
                report.Items.Length,
                Is.EqualTo(baselineCount),
                "Expected diagnostics to revert to baseline after didClose"
            )
        | _ -> failwith "U2.C1 is expected"

    // ok, now open the file again and do save the file to disk this time
    do
        use classFile = client.Open("Project/Class.cs")

        let report3: DocumentDiagnosticReport option =
            client.Request("textDocument/diagnostic", diagnosticParams)

        match report3 with
        | Some(U2.C1 report) ->
            Assert.That(report.Items.Length, Is.EqualTo(baselineCount), "Expected baseline diagnostics on re-open")
        | _ -> failwith "U2.C1 is expected"

        // now change file to contain "xxx" to trigger diagnostics
        classFile.Change("xxx")


        let report4: DocumentDiagnosticReport option =
            client.Request("textDocument/diagnostic", diagnosticParams)

        match report4 with
        | Some(U2.C1 report) ->
            let errorItems =
                report.Items
                |> Array.filter (fun d ->
                    d.Severity = Some Ionide.LanguageServerProtocol.Types.DiagnosticSeverity.Error)

            Assert.That(errorItems.Length, Is.EqualTo(3), "Expected 3 compiler errors after second change to 'xxx'")
        | _ -> failwith "U2.C1 is expected"

        classFile.Save()


        let report5: DocumentDiagnosticReport option =
            client.Request("textDocument/diagnostic", diagnosticParams)

        match report5 with
        | Some(U2.C1 report) ->
            let errorItems =
                report.Items
                |> Array.filter (fun d ->
                    d.Severity = Some Ionide.LanguageServerProtocol.Types.DiagnosticSeverity.Error)

            Assert.That(errorItems.Length, Is.EqualTo(3), "Expected 3 compiler errors after save of broken file")
        | _ -> failwith "U2.C1 is expected"


    do
        let report6: DocumentDiagnosticReport option =
            client.Request("textDocument/diagnostic", diagnosticParams)

        match report6 with
        | Some(U2.C1 report) ->
            let errorItems =
                report.Items
                |> Array.filter (fun d ->
                    d.Severity = Some Ionide.LanguageServerProtocol.Types.DiagnosticSeverity.Error)

            Assert.That(errorItems.Length, Is.EqualTo(3), "Expected 3 compiler errors after save (post-close state)")
        | _ -> failwith "U2.C1 is expected"

[<Test>]
let testDidCloseNotificationWillRevertCshtmlFileToStateOnDisk () =
    use client = activateFixture "razorProject"

    let mutable diagnosticParams: option<DocumentDiagnosticParams> = None

    do
        use cshtmlFile = client.Open("Project/Views/Test/Index.cshtml")

        diagnosticParams <-
            { WorkDoneToken = None
              PartialResultToken = None
              TextDocument = { Uri = cshtmlFile.Uri }
              Identifier = None
              PreviousResultId = None }
            |> Some

    // update the file (and NOT save it to disk) -- then send the "textDocument/didClose"
    // notification (cshtmlFile.Dispose() will do that for us)
    do
        use cshtmlFile = client.Open("Project/Views/Test/Index.cshtml")

        let report0: DocumentDiagnosticReport option =
            client.Request("textDocument/diagnostic", diagnosticParams)

        match report0 with
        | Some(U2.C1 report) ->
            Assert.That(report.Kind, Is.EqualTo("full"))
            Assert.That(report.Items.Length, Is.EqualTo(0))
        | _ -> failwith "U2.C1 is expected"

        // now change file to contain invalid razor code to trigger diagnostics
        cshtmlFile.Change("@model Project.Models.Test.IndexViewModel\n@Model.InvalidProperty")


        let report1: DocumentDiagnosticReport option =
            client.Request("textDocument/diagnostic", diagnosticParams)

        match report1 with
        | Some(U2.C1 report) ->
            Assert.That(report.Items.Length, Is.GreaterThanOrEqualTo(1), "Expected at least 1 diagnostic error")
        | _ -> failwith "U2.C1 is expected"


    // test the file has been reverted on the in-memory solution by pulling
    // the diagnostics for the file and validating there are no errors
    do
        let report2: DocumentDiagnosticReport option =
            client.Request("textDocument/diagnostic", diagnosticParams)

        match report2 with
        | Some(U2.C1 report) -> Assert.That(report.Items.Length, Is.EqualTo(0))
        | _ -> failwith "U2.C1 is expected"

    // ok, now open the file again and do save the file to disk this time
    do
        use cshtmlFile = client.Open("Project/Views/Test/Index.cshtml")

        let report3: DocumentDiagnosticReport option =
            client.Request("textDocument/diagnostic", diagnosticParams)

        match report3 with
        | Some(U2.C1 report) -> Assert.That(report.Items.Length, Is.EqualTo(0))
        | _ -> failwith "U2.C1 is expected"

        // now change file to contain invalid razor code to trigger diagnostics
        cshtmlFile.Change("@model Project.Models.Test.IndexViewModel\n@Model.InvalidProperty")


        let report4: DocumentDiagnosticReport option =
            client.Request("textDocument/diagnostic", diagnosticParams)

        match report4 with
        | Some(U2.C1 report) ->
            Assert.That(report.Items.Length, Is.GreaterThanOrEqualTo(1), "Expected at least 1 diagnostic error")
        | _ -> failwith "U2.C1 is expected"

        cshtmlFile.Save()


        let report5: DocumentDiagnosticReport option =
            client.Request("textDocument/diagnostic", diagnosticParams)

        match report5 with
        | Some(U2.C1 report) ->
            Assert.That(
                report.Items.Length,
                Is.GreaterThanOrEqualTo(1),
                "Expected at least 1 diagnostic error after save"
            )
        | _ -> failwith "U2.C1 is expected"


    do
        let report6: DocumentDiagnosticReport option =
            client.Request("textDocument/diagnostic", diagnosticParams)

        match report6 with
        | Some(U2.C1 report) ->
            Assert.That(
                report.Items.Length,
                Is.GreaterThanOrEqualTo(1),
                "Expected at least 1 diagnostic error after file close"
            )
        | _ -> failwith "U2.C1 is expected"

[<Test>]
let testOpeningAndClosingNonExistingCsFileRemovesItFromSolution () =
    use client = rentFixture "genericProject"

    let diagnosticsWaitTimeout = TimeSpan.FromSeconds(int64 10)

    let brokenClassFileUri =
        "Project/BrokenClass.cs" |> fileUriForProjectDir client.SolutionDir

    let diagItems = brokenClassFileUri |> getWorkspaceDiagnosticsForUri client
    Assert.That(diagItems.Length, Is.EqualTo(0))

    // Open a non-existing .cs file with invalid C# code and then check
    // diagnostics to verify it was actually added to solution
    do
        use newFile =
            client.OpenWithText("Project/BrokenClass.cs", "namespace Project { public class BrokenClass { xxx } }")

        waitUntilOrTimeout
            diagnosticsWaitTimeout
            (fun () -> brokenClassFileUri |> getWorkspaceDiagnosticsForUri client |> _.Length = 1)
            "Expected 1 diagnostic item for BrokenClass.cs"

    // After closing the file, the document should be removed from the
    // solution since it doesn't exist on disk
    do
        waitUntilOrTimeout
            diagnosticsWaitTimeout
            (fun () -> brokenClassFileUri |> getWorkspaceDiagnosticsForUri client |> _.Length = 0)
            "Expected no diagnostic items for BrokenClass.cs"

[<Test>]
let testOpeningAndClosingNonExistingCshtmlFileRemovesItFromSolution () =
    use client = rentFixture "razorProject"

    let diagnosticsWaitTimeout = TimeSpan.FromSeconds(int64 10)

    let brokenCshtmlFileUri =
        "Project/Views/Test/BrokenView.cshtml"
        |> fileUriForProjectDir client.SolutionDir

    let diagItems = brokenCshtmlFileUri |> getWorkspaceDiagnosticsForUri client
    Assert.That(diagItems.Length, Is.EqualTo(0))

    // Open a non-existing .cshtml file with invalid Razor code and then check
    // diagnostics to verify it was actually added to solution
    do
        use newFile =
            client.OpenWithText(
                "Project/Views/Test/BrokenView.cshtml",
                "@model Project.Models.Test.IndexViewModel\n@Model.InvalidProperty"
            )

        waitUntilOrTimeout
            diagnosticsWaitTimeout
            (fun () -> brokenCshtmlFileUri |> getWorkspaceDiagnosticsForUri client |> _.Length >= 1)
            "Expected at least 1 diagnostic item for BrokenView.cshtml"

    // After closing the file, the document should be removed from the
    // solution since it doesn't exist on disk
    do
        waitUntilOrTimeout
            diagnosticsWaitTimeout
            (fun () -> brokenCshtmlFileUri |> getWorkspaceDiagnosticsForUri client |> _.Length = 0)
            "Expected no diagnostic items for BrokenView.cshtml"

[<Test>]
let testDidOpenOfUnknownCSharpUriDoesNotAddItToTheSolution () =
    // A fresh server has decompiled nothing yet, as after a restart with a decompiled
    // `csharp:/` document still open in the editor.
    use client = activateFixture "genericProject"

    let csharpUriForSystemString =
        client.SolutionDir
        |> Uri
        |> string
        |> _.Substring("file:///".Length)
        |> sprintf "csharp:/%s/Project/Project.csproj/decompiled/System.String.cs"

    // `System.String` by name: the `string` keyword always binds to the core library type.
    use classFile =
        client.OpenWithText("Project/Class.cs", "class Class { System.String s; }")

    // Requests wait for the solution to load: `didOpen` must arrive after that.
    let documentSymbolParams: DocumentSymbolParams =
        { TextDocument = { Uri = classFile.Uri }
          WorkDoneToken = None
          PartialResultToken = None }

    let _: U2<SymbolInformation[], DocumentSymbol[]> option =
        client.Request("textDocument/documentSymbol", documentSymbolParams)

    let didOpenParams: DidOpenTextDocumentParams =
        { TextDocument =
            { Uri = csharpUriForSystemString
              LanguageId = "csharp"
              Version = 1
              Text = "namespace System\n{\n    public sealed class String\n    {\n    }\n}\n" } }

    client.Notify("textDocument/didOpen", didOpenParams)

    // `String` in `System.String`
    let definitionParams: DefinitionParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 0u; Character = 23u }
          WorkDoneToken = None
          PartialResultToken = None }

    let declaration: Declaration option =
        client.Request("textDocument/definition", definitionParams)

    match declaration with
    | Some(U2.C2 locations) ->
        Assert.That(locations, Has.Length.EqualTo(1))
        Assert.That(locations[0].Uri, Is.EqualTo(csharpUriForSystemString))
    | _ -> failwithf "Location[] was expected, got %A" declaration

[<Test>]
let testDidOpenOfUnknownDecompiledCSharpUriDecompilesItAgain () =
    // A fresh server has decompiled nothing yet, as after a restart with a decompiled
    // `csharp:/` document still open in the editor.
    use client = activateFixture "genericProject"

    let csharpUriForSystemString =
        client.SolutionDir
        |> Uri
        |> string
        |> _.Substring("file:///".Length)
        |> sprintf "csharp:/%s/Project/Project.csproj/decompiled/System.String.cs"

    // Requests wait for the solution to load: `didOpen` must arrive after that.
    use classFile = client.Open("Project/Class.cs")

    let documentSymbolParams: DocumentSymbolParams =
        { TextDocument = { Uri = classFile.Uri }
          WorkDoneToken = None
          PartialResultToken = None }

    let _: U2<SymbolInformation[], DocumentSymbol[]> option =
        client.Request("textDocument/documentSymbol", documentSymbolParams)

    let didOpenParams: DidOpenTextDocumentParams =
        { TextDocument =
            { Uri = csharpUriForSystemString
              LanguageId = "csharp"
              Version = 1
              Text = "" } }

    client.Notify("textDocument/didOpen", didOpenParams)

    // `IEnumerable` in `public sealed class String : IEnumerable<char>, ...`
    let definitionParams: DefinitionParams =
        { TextDocument = { Uri = csharpUriForSystemString }
          Position = { Line = 12u; Character = 32u }
          WorkDoneToken = None
          PartialResultToken = None }

    let declaration: Declaration option =
        client.Request("textDocument/definition", definitionParams)

    match declaration with
    | Some(U2.C2 locations) ->
        Assert.That(locations, Has.Length.EqualTo(1))
        Assert.That(locations[0].Uri, Does.StartWith "csharp:/")
        Assert.That(locations[0].Uri, Does.Contain "/decompiled/System.Collections.Generic.IEnumerable")
    | _ -> failwithf "Location[] was expected, got %A" declaration
