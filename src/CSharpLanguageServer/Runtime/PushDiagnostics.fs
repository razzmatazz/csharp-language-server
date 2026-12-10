module CSharpLanguageServer.Runtime.PushDiagnostics

open System
open System.Threading
open Ionide.LanguageServerProtocol
open Ionide.LanguageServerProtocol.Types
open Microsoft.Extensions.Logging

open CSharpLanguageServer.Logging
open CSharpLanguageServer.Roslyn.Analyzers
open CSharpLanguageServer.Roslyn.Conversions
open CSharpLanguageServer.Roslyn.Solution
open CSharpLanguageServer.Lsp.Workspace
open CSharpLanguageServer.Lsp.WorkspaceFolder
open CSharpLanguageServer.Types
open CSharpLanguageServer.Util

let private logger = Logging.getLoggerByName "Runtime.PushDiagnostics"

type PushDiagnosticsState =
    {
        DocumentBacklog: string list
        /// The document being resolved, the version it is resolved for, and its job's cancellation.
        CurrentDocTask: (string * int option * CancellationTokenSource) option
    }

    static member Empty =
        { DocumentBacklog = []
          CurrentDocTask = None }

/// Rebuilds the backlog from all open documents, sorted by most-recently-touched first, and
/// cancels the in-flight job if its document has changed or closed since the job started.
let pushDiagnosticsBacklogUpdate (workspace: LspWorkspace) (state: PushDiagnosticsState) : PushDiagnosticsState =
    let newBacklog =
        workspace.Folders
        |> Seq.collect _.OpenDocs
        |> Seq.sortByDescending _.Value.Touched
        |> Seq.map _.Key
        |> List.ofSeq

    match state.CurrentDocTask with
    | Some(docUri, version, cts) ->
        let currentVersion =
            workspace
            |> workspaceFolder docUri
            |> Option.bind (workspaceFolderDocumentVersion docUri)

        // the document is back in the new backlog and is resolved again for its new version
        if currentVersion <> version then
            cts.Cancel()
    | None -> ()

    { state with
        DocumentBacklog = newBacklog }

/// Compiler (+ analyzer, if enabled) diagnostics for a .cs document.
let private documentDiagnostics
    (config: CSharpConfiguration)
    (wf: LspWorkspaceFolder)
    (doc: Microsoft.CodeAnalysis.Document)
    : Async<Diagnostic array> =
    async {
        let! ct = Async.CancellationToken
        let! semanticModelMaybe = doc.GetSemanticModelAsync(ct) |> Async.AwaitTask

        match semanticModelMaybe |> Option.ofObj with
        | None -> return failwith "could not GetSemanticModelAsync"
        | Some semanticModel ->
            let analyzersEnabled = config.analyzersEnabled |> Option.defaultValue false

            let! allDiags =
                if analyzersEnabled then
                    getDocumentDiagnosticsWithAnalyzers wf.AnalyzerDiagnostics doc.Project semanticModel
                else
                    async { return semanticModel.GetDiagnostics(cancellationToken = ct) |> List.ofSeq }

            return
                allDiags
                |> Seq.map (Diagnostic.fromRoslynDiagnostic (fun path -> workspaceFolderPathToUri path wf))
                |> Seq.map fst
                |> Array.ofSeq
    }

/// Compiler diagnostics for a .cshtml, via the Razor generator's output; `None` if the
/// solution isn't loaded or has no such file.
let private razorDocumentDiagnostics (wf: LspWorkspaceFolder) (docUri: string) : Async<Diagnostic array option> = async {
    match workspaceFolderLoadedSolution wf, workspaceFolderUriToPath docUri wf with
    | Some solution, Some cshtmlPath ->
        match! solutionGetRazorDocumentForPath solution cshtmlPath with
        | None -> return None
        | Some(_, compilation, cshtmlTree) ->
            match compilation.GetSemanticModel cshtmlTree |> Option.ofObj with
            | None -> return failwith "could not GetSemanticModel"
            | Some semanticModel ->
                let! ct = Async.CancellationToken

                return
                    semanticModel.GetDiagnostics(cancellationToken = ct)
                    |> Seq.map (Diagnostic.fromRoslynDiagnostic (fun path -> workspaceFolderPathToUri path wf))
                    |> Seq.filter (fun (_, uri) -> uri = docUri)
                    |> Seq.map fst
                    |> Array.ofSeq
                    |> Some
    | _ -> return None
}

/// Pops the next document from the backlog and starts a background resolution task (if not already busy).
/// Push is disabled when the client supports pull diagnostics.
/// - `postResolution`: callback to post the resolved diagnostics result back into the event loop;
///   the task always posts exactly one, even when cancelled, as that is what clears `CurrentDocTask`
let processPendingPushDiagnostics
    (workspace: LspWorkspace)
    (clientCapabilities: ClientCapabilities)
    (config: CSharpConfiguration)
    (postResolution: Result<(string * int option * Diagnostic array), Exception> -> unit)
    (state: PushDiagnosticsState)
    : Async<PushDiagnosticsState> =

    let diagnosticPullSupported =
        clientCapabilities.TextDocument
        |> Option.map _.Diagnostic
        |> Option.map _.IsSome
        |> Option.defaultValue false

    async {
        match diagnosticPullSupported, state.CurrentDocTask, state.DocumentBacklog with
        | false, None, docUri :: newBacklog ->
            match workspace |> workspaceFolder docUri with
            | None ->
                return
                    { state with
                        DocumentBacklog = newBacklog }
            | Some wf ->
                // read from the same snapshot the diagnostics are computed on, so the
                // client can tell when they are for an older text
                let version = workspaceFolderDocumentVersion docUri wf

                let resolveDiagnostics =
                    match workspaceFolderDocument AnyDocument docUri wf with
                    | Some doc -> documentDiagnostics config wf doc |> Async.map Some
                    | None -> razorDocumentDiagnostics wf docUri

                let resolveAndPost = async {
                    try
                        match! resolveDiagnostics with
                        | Some diagnostics -> Ok(docUri, version, diagnostics) |> postResolution
                        | None ->
                            Error(Exception(sprintf "could not find document for \"%s\"" docUri))
                            |> postResolution
                    with ex ->
                        Error ex |> postResolution
                }

                let postCancellation (ex: OperationCanceledException) =
                    Error(ex :> Exception) |> postResolution

                let cts = new CancellationTokenSource()
                Async.Start(Async.TryCancelled(resolveAndPost, postCancellation), cts.Token)

                return
                    { state with
                        DocumentBacklog = newBacklog
                        CurrentDocTask = Some(docUri, version, cts) }

        | _ ->
            // pull diagnostics are used instead, busy with another document, or the backlog is empty
            return state
    }

/// Clears the in-flight task, publishes diagnostics to the client.
let handleDocumentDiagnosticsResolution
    (lspClient: ILspClient option)
    (result: Result<(string * int option * Diagnostic array), Exception>)
    (state: PushDiagnosticsState)
    : Async<PushDiagnosticsState> =
    async {
        // only one job runs at a time, so this resolution is the current job's
        state.CurrentDocTask |> Option.iter (fun (_, _, cts) -> cts.Dispose())

        let newState = { state with CurrentDocTask = None }

        match result with
        | Error exn ->
            logger.LogDebug("handleResolution: {exn}", exn)
            return newState

        | Ok(docUri, version, diagnostics) ->
            match lspClient with
            | None -> return newState

            | Some lspClient ->
                let resolvedDocumentDiagnostics =
                    { Uri = docUri
                      Version = version
                      Diagnostics = diagnostics }

                do! lspClient.TextDocumentPublishDiagnostics(resolvedDocumentDiagnostics)
                return newState
    }
