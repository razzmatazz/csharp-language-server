module CSharpLanguageServer.Runtime.DiagnosticsLoop

open System
open System.Threading
open Ionide.LanguageServerProtocol
open Ionide.LanguageServerProtocol.Types
open Microsoft.Extensions.Logging

open CSharpLanguageServer.Logging
open CSharpLanguageServer.Roslyn.Diagnostics
open CSharpLanguageServer.Lsp.Workspace
open CSharpLanguageServer.Lsp.WorkspaceFolder
open CSharpLanguageServer.Runtime.DebugInfo
open CSharpLanguageServer.Types

let private logger = Logging.getLoggerByName "Runtime.DiagnosticsLoop"

/// What the loop depends on in the server state; the server loop sends it whenever any part changes.
type DiagnosticsLoopInputs =
    { Workspace: LspWorkspace
      Config: CSharpConfiguration
      ClientCapabilities: ClientCapabilities
      LspClient: ILspClient option }

type DiagnosticsLoopMessage =
    | InputsChanged of DiagnosticsLoopInputs
    | JobDone of Result<(string * int option * Diagnostic array), Exception>
    | QueryDebugInfo of AsyncReplyChannel<DebugPushDiagnosticsInfo>

type private DiagnosticsLoopState =
    {
        Inputs: DiagnosticsLoopInputs
        /// Open documents waiting to be pushed, most recently touched first.
        Backlog: string list
        /// The document being resolved, the version it is resolved for, and its job's cancellation.
        CurrentJob: (string * int option * CancellationTokenSource) option
    }

let private openDocs (workspace: LspWorkspace) =
    workspace.Folders
    |> Seq.collect _.OpenDocs
    |> Seq.map (fun kv -> kv.Key, kv.Value)
    |> Map.ofSeq

/// Push is on only while there is a client, and it doesn't pull diagnostics itself.
let private pushEnabled (inputs: DiagnosticsLoopInputs) =
    let diagnosticPullSupported =
        inputs.ClientCapabilities.TextDocument
        |> Option.bind _.Diagnostic
        |> Option.isSome

    inputs.LspClient.IsSome && not diagnosticPullSupported

/// Open documents to push again: all of them when config or capabilities changed, otherwise
/// those in folders whose solution or open documents changed (an edit, a file changed on disk,
/// a generator rerun, a reload).
let private documentsToRequeue (old: DiagnosticsLoopInputs) (inputs: DiagnosticsLoopInputs) =
    let folderChanged (wf: LspWorkspaceFolder) =
        match old.Workspace.Folders |> List.tryFind (fun o -> o.Uri = wf.Uri) with
        | None -> true
        | Some oldWf ->
            not (obj.ReferenceEquals(oldWf.Solution, wf.Solution))
            || oldWf.OpenDocs <> wf.OpenDocs

    let foldersToRequeue =
        if old.Config <> inputs.Config || pushEnabled old <> pushEnabled inputs then
            inputs.Workspace.Folders
        else
            inputs.Workspace.Folders |> List.filter folderChanged

    foldersToRequeue |> List.collect (_.OpenDocs >> Map.keys >> List.ofSeq)

let private startJob (post: DiagnosticsLoopMessage -> unit) (inputs: DiagnosticsLoopInputs) (docUri: string) =
    match inputs.Workspace |> workspaceFolder docUri with
    | None -> None
    | Some wf ->
        // read from the same snapshot the diagnostics are computed on, so the client can tell
        // when they are for an older text
        let version = workspaceFolderDocumentVersion docUri wf

        let resolve = async {
            try
                match! workspaceFolderDocumentSemanticModel docUri wf with
                | Some semanticModel ->
                    let project = workspaceFolderDocument AnyDocument docUri wf |> Option.map _.Project

                    let! diagnostics =
                        diagnosticsForDocument
                            inputs.Config
                            wf.AnalyzerDiagnostics
                            (fun path -> workspaceFolderPathToUri path wf)
                            project
                            semanticModel
                            docUri

                    post (JobDone(Ok(docUri, version, diagnostics)))
                | None -> post (JobDone(Error(Exception(sprintf "could not find document for \"%s\"" docUri))))
            with ex ->
                post (JobDone(Error ex))
        }

        // a job always reports back exactly once, even when cancelled: that is what frees the
        // loop for the next document
        let reportCancellation (ex: OperationCanceledException) = post (JobDone(Error(ex :> Exception)))

        let cts = new CancellationTokenSource()
        Async.Start(Async.TryCancelled(resolve, reportCancellation), cts.Token)
        Some(docUri, version, cts)

/// Starts the next backlog document's job, if push is on and no job is running.
let private startNextJob post (state: DiagnosticsLoopState) : DiagnosticsLoopState =
    match pushEnabled state.Inputs, state.CurrentJob, state.Backlog with
    | true, None, docUri :: backlog ->
        { state with
            Backlog = backlog
            CurrentJob = startJob post state.Inputs docUri }
    | _ -> state

let private inputsChanged (inputs: DiagnosticsLoopInputs) (state: DiagnosticsLoopState) : DiagnosticsLoopState =
    let openDocs = openDocs inputs.Workspace

    match state.CurrentJob with
    | Some(docUri, version, cts) ->
        let currentVersion = openDocs |> Map.tryFind docUri |> Option.map _.Version

        // its document changed or closed: if still open, it is requeued below for its new version
        if currentVersion <> version || not (pushEnabled inputs) then
            cts.Cancel()
    | None -> ()

    let backlog =
        documentsToRequeue state.Inputs inputs @ state.Backlog
        |> List.distinct
        |> List.choose (fun uri -> openDocs |> Map.tryFind uri |> Option.map (fun info -> uri, info.Touched))
        |> List.sortByDescending snd
        |> List.map fst

    { state with
        Inputs = inputs
        Backlog = backlog }

let private jobDone
    (result: Result<(string * int option * Diagnostic array), Exception>)
    (state: DiagnosticsLoopState)
    : Async<DiagnosticsLoopState> =
    async {
        state.CurrentJob |> Option.iter (fun (_, _, cts) -> cts.Dispose())

        match result, state.Inputs.LspClient with
        | Ok(docUri, version, diagnostics), Some lspClient ->
            // skip a document closed while its job ran
            if openDocs state.Inputs.Workspace |> Map.containsKey docUri then
                do!
                    lspClient.TextDocumentPublishDiagnostics(
                        { Uri = docUri
                          Version = version
                          Diagnostics = diagnostics }
                    )
        | Ok _, None -> ()
        | Error exn, _ -> logger.LogDebug("push diagnostics job failed: {exn}", exn)

        return { state with CurrentJob = None }
    }

/// Keeps open documents' diagnostics published to a client that doesn't pull them, one document
/// at a time, most recently touched first.
let diagnosticsLoop (initialInputs: DiagnosticsLoopInputs) (inbox: MailboxProcessor<DiagnosticsLoopMessage>) =
    let rec loop (state: DiagnosticsLoopState) = async {
        let! msg = inbox.Receive()

        let! newState =
            match msg with
            | InputsChanged inputs -> async.Return(inputsChanged inputs state)
            | JobDone result -> jobDone result state
            | QueryDebugInfo rc ->
                rc.Reply
                    { backlogLength = state.Backlog.Length
                      currentDocument = state.CurrentJob |> Option.map (fun (uri, _, _) -> uri) }

                async.Return state

        return! loop (newState |> startNextJob inbox.Post)
    }

    loop
        { Inputs = initialInputs
          Backlog = []
          CurrentJob = None }
