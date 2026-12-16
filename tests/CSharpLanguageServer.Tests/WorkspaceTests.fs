module CSharpLanguageServer.Tests.WorkspaceTests

open System
open System.IO
open System.Text
open System.Threading

open NUnit.Framework
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.Server

open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures

/// Send a workspace/didChangeWatchedFiles notification for a single URI + change type.
let private notifyFileChanged (client: LspTestClient) (uri: string) (changeType: FileChangeType) =
    let p: DidChangeWatchedFilesParams =
        { Changes = [| { Uri = uri; Type = changeType } |] }

    client.Notify("workspace/didChangeWatchedFiles", p)

// ---------------------------------------------------------------------------
// .cs tests (genericProject fixture)
// ---------------------------------------------------------------------------

[<Test>]
let testDidChangeWatchedFilesChangedCsFileReloadsDocument () =
    use client = activateFixture "genericProject"

    let csFilePath = Path.Combine(client.SolutionDir, "Project", "Class.cs")
    let csFileUri = "Project/Class.cs" |> fileUriForProjectDir client.SolutionDir

    let diagnosticParams: DocumentDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          TextDocument = { Uri = csFileUri }
          Identifier = None
          PreviousResultId = None }

    // Baseline: no compiler errors (analyzer warnings may be present)
    let report0: DocumentDiagnosticReport option =
        client.Request("textDocument/diagnostic", diagnosticParams)

    match report0 with
    | Some(U2.C1 report) ->
        let errorItems =
            report.Items
            |> Array.filter (fun d -> d.Severity = Some Ionide.LanguageServerProtocol.Types.DiagnosticSeverity.Error)

        Assert.That(
            errorItems.Length,
            Is.EqualTo(0),
            System.Func<string>(fun () -> "Expected no compiler errors on baseline")
        )
    | _ -> failwith "U2.C1 is expected"

    // Overwrite the file on disk with broken C# and notify the server
    File.WriteAllText(csFilePath, "xxx", Encoding.UTF8)
    notifyFileChanged client csFileUri FileChangeType.Changed

    let timeout = TimeSpan.FromSeconds(10L)

    waitUntilOrTimeout
        timeout
        (fun () ->
            let r: DocumentDiagnosticReport option =
                client.Request("textDocument/diagnostic", diagnosticParams)

            match r with
            | Some(U2.C1 report) -> report.Items.Length > 0
            | _ -> false)
        "Expected diagnostics to appear after .cs file was overwritten and Changed notification sent"

[<Test>]
let testDidChangeWatchedFilesDeletedCsFileRemovesDocument () =
    use client = activateFixture "genericProject"

    let csFilePath = Path.Combine(client.SolutionDir, "Project", "Class.cs")
    let csFileUri = "Project/Class.cs" |> fileUriForProjectDir client.SolutionDir

    let timeout = TimeSpan.FromSeconds(30L)

    // Inject errors into the file so the server emits diagnostics for it.
    // This is important for the post-delete assertion: if the document were
    // still registered after deletion we would see those diagnostics, so
    // "no diagnostics" unambiguously means the document was removed.
    File.WriteAllText(csFilePath, "xxx", Encoding.UTF8)
    notifyFileChanged client csFileUri FileChangeType.Changed

    // Wait until the server has actually processed the error so the
    // subsequent delete starts from a known state (diagnostics present).
    waitUntilOrTimeout
        timeout
        (fun () ->
            let items = csFileUri |> getWorkspaceDiagnosticsForUri client
            items.Length > 0)
        "Expected diagnostics to appear after .cs file was overwritten with errors"

    // Delete the file from disk and send Deleted notification.
    File.Delete(csFilePath)
    notifyFileChanged client csFileUri FileChangeType.Deleted

    // After deletion the document should be removed from the solution entirely,
    // so workspace/diagnostic should return no items for this URI.
    waitUntilOrTimeout
        timeout
        (fun () ->
            let items = csFileUri |> getWorkspaceDiagnosticsForUri client
            items.IsEmpty)
        "Expected no workspace diagnostics for deleted .cs file"

[<Test>]
let testDidChangeWatchedFilesCreatedCsFileAddsDocument () =
    use client = activateFixture "genericProject"

    let newFilePath = Path.Combine(client.SolutionDir, "Project", "BrokenNewClass.cs")

    let newFileUri =
        "Project/BrokenNewClass.cs" |> fileUriForProjectDir client.SolutionDir

    let timeout = TimeSpan.FromSeconds(10L)

    // Verify the new file is not yet in the solution
    let itemsBefore = newFileUri |> getWorkspaceDiagnosticsForUri client
    Assert.That(itemsBefore.Length, Is.EqualTo(0))

    // Write a broken C# file to disk and send Created notification.
    // Using a file with errors means the server will emit a diagnostic entry,
    // giving us a reliable observable to poll.
    File.WriteAllText(newFilePath, "namespace Project { public class BrokenNewClass { xxx } }", Encoding.UTF8)

    notifyFileChanged client newFileUri FileChangeType.Created

    // The file should now be part of the solution and its compile error reported
    waitUntilOrTimeout
        timeout
        (fun () ->
            let items = newFileUri |> getWorkspaceDiagnosticsForUri client
            items.Length > 0)
        "Expected diagnostics for newly Created .cs file to appear in workspace/diagnostic"

// ---------------------------------------------------------------------------
// .cshtml tests (razorProject fixture)
// ---------------------------------------------------------------------------

[<Test>]
let testDidChangeWatchedFilesChangedCshtmlFileReloadsDocument () =
    use client = activateFixture "razorProject"

    let cshtmlPath =
        Path.Combine(client.SolutionDir, "Project", "Views", "Test", "Index.cshtml")

    let cshtmlUri =
        "Project/Views/Test/Index.cshtml" |> fileUriForProjectDir client.SolutionDir

    let diagnosticParams: DocumentDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          TextDocument = { Uri = cshtmlUri }
          Identifier = None
          PreviousResultId = None }

    // Baseline: no errors
    let report0: DocumentDiagnosticReport option =
        client.Request("textDocument/diagnostic", diagnosticParams)

    match report0 with
    | Some(U2.C1 report) -> Assert.That(report.Items.Length, Is.EqualTo(0))
    | _ -> failwith "U2.C1 is expected"

    // Overwrite the .cshtml file with invalid Razor referencing a missing property
    File.WriteAllText(cshtmlPath, "@model Project.Models.Test.IndexViewModel\n@Model.InvalidProperty", Encoding.UTF8)

    notifyFileChanged client cshtmlUri FileChangeType.Changed

    let timeout = TimeSpan.FromSeconds(10L)

    waitUntilOrTimeout
        timeout
        (fun () ->
            let r: DocumentDiagnosticReport option =
                client.Request("textDocument/diagnostic", diagnosticParams)

            match r with
            | Some(U2.C1 report) -> report.Items.Length > 0
            | _ -> false)
        "Expected diagnostics to appear after .cshtml file was overwritten and Changed notification sent"

[<Test>]
let testDidChangeWatchedFilesDeletedCshtmlFileRemovesDocument () =
    use client = activateFixture "razorProject"

    let cshtmlPath =
        Path.Combine(client.SolutionDir, "Project", "Views", "Test", "Index.cshtml")

    let cshtmlUri =
        "Project/Views/Test/Index.cshtml" |> fileUriForProjectDir client.SolutionDir

    let timeout = TimeSpan.FromSeconds(30L)

    // Inject errors into the file so the server emits diagnostics for it.
    // This is important for the post-delete assertion: if the document were
    // still registered after deletion we would see those diagnostics, so
    // "no diagnostics" unambiguously means the document was removed.
    File.WriteAllText(cshtmlPath, "@model Project.Models.Test.IndexViewModel\n@Model.InvalidProperty", Encoding.UTF8)

    notifyFileChanged client cshtmlUri FileChangeType.Changed

    // Wait until the server has actually processed the error so the
    // subsequent delete starts from a known state (diagnostics present).
    waitUntilOrTimeout
        timeout
        (fun () ->
            let items = cshtmlUri |> getWorkspaceDiagnosticsForUri client
            items.Length > 0)
        "Expected diagnostics to appear after .cshtml file was overwritten with errors"

    // Delete the file from disk and notify the server.
    File.Delete(cshtmlPath)
    notifyFileChanged client cshtmlUri FileChangeType.Deleted

    // After deletion the document should be removed from the solution entirely,
    // so workspace/diagnostic should return no items for this URI.
    waitUntilOrTimeout
        timeout
        (fun () ->
            let items = cshtmlUri |> getWorkspaceDiagnosticsForUri client
            items.IsEmpty)
        "Expected no workspace diagnostics for deleted .cshtml file"

// ---------------------------------------------------------------------------
// Open documents: the client owns their content (LSP 3.17, textDocument/didOpen),
// so watched-file events must not replace it with the text on disk (issue #462).
// ---------------------------------------------------------------------------

[<Test>]
let testDidChangeWatchedFilesChangedDoesNotReloadOpenCsDocument () =
    use client = activateFixture "genericProject"

    let csFilePath = Path.Combine(client.SolutionDir, "Project", "Class.cs")
    use doc = client.Open("Project/Class.cs")

    // An external tool inserts a line on disk; the watcher event reaches the server
    // before the editor's incremental didChange carrying the same edit.
    let insertedLine = "        var x = 1;\n"
    let lines = File.ReadAllLines(csFilePath)

    let diskText =
        String.Join("\n", Array.insertAt 7 (insertedLine.TrimEnd('\n')) lines) + "\n"

    File.WriteAllText(csFilePath, diskText, Encoding.UTF8)

    let changedParams: DidChangeWatchedFilesParams =
        { Changes =
            [| { Uri = doc.Uri
                 Type = FileChangeType.Changed } |] }

    client.Notify("workspace/didChangeWatchedFiles", changedParams)

    let didChangeParams: DidChangeTextDocumentParams =
        { TextDocument = { Uri = doc.Uri; Version = 2 }
          ContentChanges =
            [| U2.C1
                   { Range =
                       { Start = { Line = 7u; Character = 0u }
                         End = { Line = 7u; Character = 0u } }
                     RangeLength = None
                     Text = insertedLine } |] }

    client.Notify("textDocument/didChange", didChangeParams)

    let diagnosticParams: DocumentDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          TextDocument = { Uri = doc.Uri }
          Identifier = None
          PreviousResultId = None }

    let report: DocumentDiagnosticReport option =
        client.Request("textDocument/diagnostic", diagnosticParams)

    match report with
    | Some(U2.C1 report) ->
        let errors =
            report.Items
            |> Array.filter (fun d -> d.Severity = Some DiagnosticSeverity.Error)
            |> Array.map (fun d -> sprintf "%A: %A" d.Code d.Message)

        Assert.That(errors, Is.Empty)
    | _ -> failwith "U2.C1 is expected"

[<Test>]
let testDidChangeWatchedFilesChangedDoesNotReloadOpenCshtmlDocument () =
    use client = activateFixture "razorProject"

    let cshtmlPath =
        Path.Combine(client.SolutionDir, "Project", "Views", "Test", "Index.cshtml")

    use doc = client.Open("Project/Views/Test/Index.cshtml")

    let insertedLine = "@{ var x = 1; }\n"
    File.WriteAllText(cshtmlPath, File.ReadAllText(cshtmlPath) + "\n" + insertedLine, Encoding.UTF8)

    let changedParams: DidChangeWatchedFilesParams =
        { Changes =
            [| { Uri = doc.Uri
                 Type = FileChangeType.Changed } |] }

    client.Notify("workspace/didChangeWatchedFiles", changedParams)

    // The fixture file has two lines with no trailing newline; append after line 1.
    let lastLine = doc.GetFileContents().Split('\n') |> Array.last

    let didChangeParams: DidChangeTextDocumentParams =
        { TextDocument = { Uri = doc.Uri; Version = 2 }
          ContentChanges =
            [| U2.C1
                   { Range =
                       { Start =
                           { Line = 1u
                             Character = uint32 lastLine.Length }
                         End =
                           { Line = 1u
                             Character = uint32 lastLine.Length } }
                     RangeLength = None
                     Text = "\n" + insertedLine } |] }

    client.Notify("textDocument/didChange", didChangeParams)

    let diagnosticParams: DocumentDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          TextDocument = { Uri = doc.Uri }
          Identifier = None
          PreviousResultId = None }

    let report: DocumentDiagnosticReport option =
        client.Request("textDocument/diagnostic", diagnosticParams)

    match report with
    | Some(U2.C1 report) ->
        let errors =
            report.Items
            |> Array.filter (fun d -> d.Severity = Some DiagnosticSeverity.Error)
            |> Array.map (fun d -> sprintf "%A: %A" d.Code d.Message)

        Assert.That(errors, Is.Empty)
    | _ -> failwith "U2.C1 is expected"

[<Test>]
let testDidChangeWatchedFilesDeletedKeepsOpenCsDocument () =
    use client = activateFixture "genericProject"

    let csFilePath = Path.Combine(client.SolutionDir, "Project", "Class.cs")
    use doc = client.Open("Project/Class.cs")

    // The file goes away on disk but the editor still has the buffer open and keeps editing it.
    File.Delete(csFilePath)

    let deletedParams: DidChangeWatchedFilesParams =
        { Changes =
            [| { Uri = doc.Uri
                 Type = FileChangeType.Deleted } |] }

    client.Notify("workspace/didChangeWatchedFiles", deletedParams)

    doc.Change(doc.GetFileContents().Replace("string str = \"\";", "string str = 1;"))

    let diagnosticParams: DocumentDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          TextDocument = { Uri = doc.Uri }
          Identifier = None
          PreviousResultId = None }

    let report: DocumentDiagnosticReport option =
        client.Request("textDocument/diagnostic", diagnosticParams)

    match report with
    | Some(U2.C1 report) ->
        let codes = report.Items |> Array.choose _.Code |> Array.map string
        Assert.That(codes, Has.Some.Contains("CS0029"))
    | _ -> failwith "U2.C1 is expected"

[<Test>]
let testDidChangeWatchedFilesDeletedRemovesOpenCsDocumentOnClose () =
    use client = activateFixture "genericProject"

    let csFilePath = Path.Combine(client.SolutionDir, "Project", "Class.cs")
    let doc = client.Open("Project/Class.cs")

    // Put an error in the buffer so the document has diagnostics while it is in the
    // solution; "no diagnostics" later then means it was removed.
    doc.Change(doc.GetFileContents().Replace("string str = \"\";", "string str = 1;"))

    File.Delete(csFilePath)

    let deletedParams: DidChangeWatchedFilesParams =
        { Changes =
            [| { Uri = doc.Uri
                 Type = FileChangeType.Deleted } |] }

    client.Notify("workspace/didChangeWatchedFiles", deletedParams)

    // Still open: the client owns the content, so the document stays in the solution.
    let itemsWhileOpen = doc.Uri |> getWorkspaceDiagnosticsForUri client
    Assert.That(itemsWhileOpen, Is.Not.Empty)

    // Closed: disk is the master again and the file is gone, so the document goes too.
    (doc :> IDisposable).Dispose()

    waitUntilOrTimeout
        (TimeSpan.FromSeconds(10L))
        (fun () -> doc.Uri |> getWorkspaceDiagnosticsForUri client |> List.isEmpty)
        "Expected no workspace diagnostics for the deleted .cs file after didClose"

[<Test>]
let testDidChangeWatchedFilesDeletedRemovesOpenCshtmlDocumentOnClose () =
    use client = activateFixture "razorProject"

    let cshtmlPath =
        Path.Combine(client.SolutionDir, "Project", "Views", "Test", "Index.cshtml")

    let doc = client.Open("Project/Views/Test/Index.cshtml")

    doc.Change("@model Project.Models.Test.IndexViewModel\n@Model.InvalidProperty")

    File.Delete(cshtmlPath)

    let deletedParams: DidChangeWatchedFilesParams =
        { Changes =
            [| { Uri = doc.Uri
                 Type = FileChangeType.Deleted } |] }

    client.Notify("workspace/didChangeWatchedFiles", deletedParams)

    let itemsWhileOpen = doc.Uri |> getWorkspaceDiagnosticsForUri client
    Assert.That(itemsWhileOpen, Is.Not.Empty)

    (doc :> IDisposable).Dispose()

    waitUntilOrTimeout
        (TimeSpan.FromSeconds(10L))
        (fun () -> doc.Uri |> getWorkspaceDiagnosticsForUri client |> List.isEmpty)
        "Expected no workspace diagnostics for the deleted .cshtml file after didClose"
