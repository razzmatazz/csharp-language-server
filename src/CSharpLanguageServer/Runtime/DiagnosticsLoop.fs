module CSharpLanguageServer.Runtime.DiagnosticsLoop

open System
open System.Threading
open System.Threading.Tasks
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

/// A document's diagnostics, and its project's resultId they were computed for (`None` for a
/// `.cshtml`, which has no project of its own).
type DocumentDiagnostics =
    { ResultId: string option
      Items: Diagnostic array }

/// A `workspace/diagnostic` sweep: the resultIds the client holds, the folders the request saw,
/// and where each report goes as soon as it is made.
type WorkspaceSweepRequest =
    { KnownResultIds: Map<string, string>
      Folders: LspWorkspaceFolder list
      Stream: WorkspaceDocumentDiagnosticReport -> Async<unit> }

type DiagnosticsLoopMessage =
    | InputsChanged of DiagnosticsLoopInputs
    | DocumentPull of LspWorkspaceFolder * string * CancellationToken * TaskCompletionSource<DocumentDiagnostics option>
    | WorkspaceSweep of
        WorkspaceSweepRequest *
        CancellationToken *
        TaskCompletionSource<WorkspaceDocumentDiagnosticReport array>
    | AwaitWorkspaceChange of LspWorkspaceSnapshot * CancellationToken * TaskCompletionSource<unit>
    | HeldPollCancelled of int64
    | SweepYield of TaskCompletionSource<unit>
    | PushJobDone of string * int option * Result<DocumentDiagnostics option, Exception>
    | DocumentPullDone of int64 * Result<DocumentDiagnostics option, Exception>
    | SweepDone of int64
    | QueryDebugInfo of AsyncReplyChannel<DebugDiagnosticsLoopInfo>

type private SweepJob =
    {
        Id: int64
        Snapshot: LspWorkspaceSnapshot
        Cts: CancellationTokenSource
        /// Reports made so far: the reply, also when the sweep is dropped or cancelled half-way.
        Reports: ResizeArray<WorkspaceDocumentDiagnosticReport>
        Reply: TaskCompletionSource<WorkspaceDocumentDiagnosticReport array>
    }

type private DiagnosticsLoopState =
    {
        Inputs: DiagnosticsLoopInputs
        /// Open documents waiting to be pushed, most recently touched first.
        Backlog: string list
        /// The document being pushed, the version it is resolved for, and its job's cancellation.
        PushJob: (string * int option * CancellationTokenSource) option
        /// Running `textDocument/diagnostic` jobs; with the push job, the interactive lane.
        DocumentPulls: Map<int64, CancellationTokenSource * TaskCompletionSource<DocumentDiagnostics option>>
        /// The running `workspace/diagnostic` sweep, the background lane, and those waiting for it.
        Sweep: SweepJob option
        QueuedSweeps:
            (WorkspaceSweepRequest * CancellationToken * TaskCompletionSource<WorkspaceDocumentDiagnosticReport array>) list
        /// The sweep, waiting to start its next project until the interactive lane is idle.
        SweepYieldWaiter: TaskCompletionSource<unit> option
        /// Held `workspace/diagnostic` polls, answered once their snapshot is no longer current.
        HeldPolls: Map<int64, LspWorkspaceSnapshot * TaskCompletionSource<unit> * CancellationTokenRegistration>
        NextId: int64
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

/// A held poll or a sweep is for the workspace it saw; after a change, or once there is no
/// client, it is answered.
let private snapshotIsCurrent (inputs: DiagnosticsLoopInputs) (snapshot: LspWorkspaceSnapshot) =
    inputs.LspClient.IsSome
    && workspaceSnapshotIsCurrent (workspaceSnapshotOf inputs.Workspace.Folders) snapshot

let private interactiveLaneIdle (state: DiagnosticsLoopState) =
    state.PushJob.IsNone && state.DocumentPulls.IsEmpty

/// Starts `job`, and posts `jobDone` with its result once it is over, exactly once, whether it
/// finished, threw, or was cancelled, even before it started.
let private runJob
    (post: DiagnosticsLoopMessage -> unit)
    (ct: CancellationToken)
    (jobDone: Result<'T, Exception> -> DiagnosticsLoopMessage)
    (job: Async<'T>)
    =
    Async
        .StartAsTask(job, cancellationToken = ct)
        .ContinueWith(fun (t: Task<'T>) ->
            let result =
                if t.IsCompletedSuccessfully then Ok t.Result
                elif t.IsFaulted then Error(t.Exception.GetBaseException())
                else Error(OperationCanceledException() :> Exception)

            post (jobDone result))
    |> ignore

/// A document's diagnostics on `wf`; `None` if it isn't found there.
let private documentDiagnostics
    (config: CSharpConfiguration)
    (wf: LspWorkspaceFolder)
    (uri: string)
    : Async<DocumentDiagnostics option> =
    async {
        match! workspaceFolderDocumentSemanticModel uri wf with
        | None -> return None
        | Some semanticModel ->
            let project = workspaceFolderDocument AnyDocument uri wf |> Option.map _.Project

            let! items =
                diagnosticsForDocument
                    config
                    wf.AnalyzerDiagnostics
                    (fun path -> workspaceFolderPathToUri path wf)
                    project
                    semanticModel
                    uri

            let! resultId =
                match project with
                | Some project -> diagnosticsProjectResultId config project |> Async.map Some
                | None -> async.Return None

            return Some { ResultId = resultId; Items = items }
    }

/// URIs of the project's files that diagnostics can be reported against: its source
/// documents and its additional documents (`.cshtml` views, via `#line`).
let private projectFileUris pathToUri (project: Microsoft.CodeAnalysis.Project) : string seq =
    Seq.append (project.Documents |> Seq.map _.FilePath) (project.AdditionalDocuments |> Seq.map _.FilePath)
    |> Seq.choose Option.ofObj
    |> Seq.map pathToUri

/// One project's reports for a sweep: `unchanged` when the client holds its current resultId
/// for every file, otherwise a full report per file.
let private projectReports
    (config: CSharpConfiguration)
    (knownResultIds: Map<string, string>)
    (wf: LspWorkspaceFolder)
    (uriOwners: Map<string, Microsoft.CodeAnalysis.ProjectId>)
    (project: Microsoft.CodeAnalysis.Project)
    : Async<WorkspaceDocumentDiagnosticReport list> =
    async {
        let! resultId = project |> diagnosticsProjectResultId config

        let pathToUri path = workspaceFolderPathToUri path wf

        // A file compiled into several projects is reported by one of them only;
        // otherwise each would send it with its own resultId, the client would keep
        // just the last one, and the others would re-send it on every poll.
        let isOwnedByProject uri =
            uriOwners |> Map.tryFind uri |> Option.forall ((=) project.Id)

        let projectDocumentUris =
            project |> projectFileUris pathToUri |> Seq.filter isOwnedByProject |> Set.ofSeq

        let clientKnownResultsForProject =
            knownResultIds
            |> Map.toSeq
            |> Seq.filter (fun (uri, _) -> projectDocumentUris.Contains uri)
            |> Array.ofSeq

        let clientHasCurrentProjectVersion =
            clientKnownResultsForProject.Length > 0
            && clientKnownResultsForProject
               |> Array.forall (fun (_, knownId) -> knownId = resultId)

        if clientHasCurrentProjectVersion then
            return
                [ for uri, _ in clientKnownResultsForProject ->
                      U2.C2
                          { Kind = "unchanged"
                            ResultId = resultId
                            Uri = uri
                            Version = None } ]
        else
            let! diagnosticsByUri = diagnosticsForProjectByUri config wf.AnalyzerDiagnostics pathToUri project

            match diagnosticsByUri with
            | None -> return []
            | Some diagnosticsByUri ->
                let diagnosticsByUri =
                    diagnosticsByUri |> Map.filter (fun uri _ -> isOwnedByProject uri)

                // Full reports for every URI that has diagnostics.
                let fullReports =
                    [ for KeyValue(uri, items) in diagnosticsByUri ->
                          U2.C1
                              { Kind = "full"
                                ResultId = Some resultId
                                Uri = uri
                                Items = items
                                Version = None } ]

                // Also an explicit empty full report for any URI the client previously knew
                // about (via previousResultIds) that now has zero diagnostics.  Without this,
                // VS Code never clears stale diagnostics for documents that become clean after
                // a config change (e.g. toggling analyzersEnabled off removes analyzer
                // diagnostics from project2 but the server previously emitted nothing for it,
                // leaving the old count).
                //
                // Restricted to URIs that actually belong to this project.  Without this
                // restriction every project emits empty full reports for URIs owned by other
                // projects (because those URIs have no diagnostics in this project), which
                // overwrites their resultId with the wrong project's resultId.  On the next
                // poll the client sends those mismatched resultIds, so the owning project sees
                // them as stale and re-emits real diagnostics — producing the 0 → N → 0 cycle.
                let emptyReports =
                    [ for uri, _ in clientKnownResultsForProject do
                          if not (diagnosticsByUri.ContainsKey uri) then
                              U2.C1
                                  { Kind = "full"
                                    ResultId = Some resultId
                                    Uri = uri
                                    Items = [||]
                                    Version = None } ]

                return fullReports @ emptyReports
    }

/// The sweep: one project at a time (previously: unbounded per-project `Async.Start` fan-out
/// feeding a shared `Channel`). Both compilation construction and the analyzer pass are
/// CPU-bound; running them concurrently across every project starves interactive requests
/// (completion, hover, …) sharing the same ThreadPool. See
/// plans/interactive-request-latency-vs-analyzers.md (Option C). For the same reason it waits
/// before each project while the interactive lane is busy.
let private workspaceSweep
    (config: CSharpConfiguration)
    (post: DiagnosticsLoopMessage -> unit)
    (request: WorkspaceSweepRequest)
    (reports: ResizeArray<WorkspaceDocumentDiagnosticReport>)
    : Async<unit> =
    async {
        let yieldToInteractiveLane () = async {
            let tcs =
                TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)

            post (SweepYield tcs)
            let! ct = Async.CancellationToken
            do! tcs.Task.WaitAsync(ct) |> Async.AwaitTask
        }

        for wf in request.Folders do
            let solutionProjects =
                wf
                |> workspaceFolderLoadedSolution
                |> Option.map (_.Projects >> List.ofSeq)
                |> Option.defaultValue []

            // The first project in the solution to contain a file owns it.
            let uriOwners =
                solutionProjects
                |> List.rev
                |> Seq.collect (fun project ->
                    project
                    |> projectFileUris (fun path -> workspaceFolderPathToUri path wf)
                    |> Seq.map (fun uri -> uri, project.Id))
                |> Map.ofSeq

            for project in solutionProjects do
                do! yieldToInteractiveLane ()

                // A single project's failure should not abort the rest of the sweep.
                let! projectReports = async {
                    try
                        return! projectReports config request.KnownResultIds wf uriOwners project
                    with ex ->
                        logger.LogDebug("workspace diagnostics failed for {project}: {exn}", project.Name, ex)
                        return []
                }

                for report in projectReports do
                    reports.Add report
                    do! request.Stream report
    }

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

let private startPushJob post (state: DiagnosticsLoopState) (docUri: string) =
    match state.Inputs.Workspace |> workspaceFolder docUri with
    | None -> None
    | Some wf ->
        // read from the same snapshot the diagnostics are computed on, so the client can tell
        // when they are for an older text
        let version = workspaceFolderDocumentVersion docUri wf

        let cts = new CancellationTokenSource()

        documentDiagnostics state.Inputs.Config wf docUri
        |> runJob post cts.Token (fun result -> PushJobDone(docUri, version, result))

        Some(docUri, version, cts)

/// Starts what can start: the next backlog document's push job, if push is on and none is
/// running; the next queued sweep, if none is running; and lets the sweep go on to its next
/// project once the interactive lane is idle.
let private startNextJobs post (state: DiagnosticsLoopState) : DiagnosticsLoopState =
    let state =
        match pushEnabled state.Inputs, state.PushJob, state.Backlog with
        | true, None, docUri :: backlog ->
            { state with
                Backlog = backlog
                PushJob = startPushJob post state docUri }
        | _ -> state

    let state =
        match state.Sweep, state.QueuedSweeps with
        | None, (request, ct, reply) :: queuedSweeps ->
            let id = state.NextId
            let cts = CancellationTokenSource.CreateLinkedTokenSource(ct: CancellationToken)
            let snapshot = workspaceSnapshotOf request.Folders
            let reports = ResizeArray()

            // already superseded: answered at once with nothing, and the client polls again
            if not (snapshotIsCurrent state.Inputs snapshot) then
                cts.Cancel()

            workspaceSweep state.Inputs.Config post request reports
            |> runJob post cts.Token (fun _ -> SweepDone id)

            { state with
                Sweep =
                    Some
                        { Id = id
                          Snapshot = snapshot
                          Cts = cts
                          Reports = reports
                          Reply = reply }
                QueuedSweeps = queuedSweeps
                NextId = id + 1L }
        | _ -> state

    match state.SweepYieldWaiter with
    | Some tcs ->
        if interactiveLaneIdle state then
            tcs.TrySetResult() |> ignore
            { state with SweepYieldWaiter = None }
        else
            state
    | None -> state

let private inputsChanged (inputs: DiagnosticsLoopInputs) (state: DiagnosticsLoopState) : DiagnosticsLoopState =
    let openDocs = openDocs inputs.Workspace

    match state.PushJob with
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

    // work on a superseded solution is dropped: the sweep answers with what it has so far
    state.Sweep
    |> Option.iter (fun sweep ->
        if not (snapshotIsCurrent inputs sweep.Snapshot) then
            sweep.Cts.Cancel())

    let heldPolls, changedPolls =
        state.HeldPolls
        |> Map.partition (fun _ (snapshot, _, _) -> snapshotIsCurrent inputs snapshot)

    for _, (_, tcs, registration) in changedPolls |> Map.toSeq do
        registration.Dispose()
        tcs.TrySetResult() |> ignore

    { state with
        Inputs = inputs
        Backlog = backlog
        HeldPolls = heldPolls }

let private pushJobDone
    (docUri: string)
    (version: int option)
    (result: Result<DocumentDiagnostics option, Exception>)
    (state: DiagnosticsLoopState)
    : Async<DiagnosticsLoopState> =
    async {
        state.PushJob |> Option.iter (fun (_, _, cts) -> cts.Dispose())

        match result, state.Inputs.LspClient with
        | Ok(Some diagnostics), Some lspClient ->
            // skip a document closed while its job ran
            if openDocs state.Inputs.Workspace |> Map.containsKey docUri then
                do!
                    lspClient.TextDocumentPublishDiagnostics(
                        { Uri = docUri
                          Version = version
                          Diagnostics = diagnostics.Items }
                    )
        | Ok _, _ -> ()
        | Error exn, _ -> logger.LogDebug("push diagnostics job failed: {exn}", exn)

        return { state with PushJob = None }
    }

let private documentPullDone id (result: Result<DocumentDiagnostics option, Exception>) state =
    match state.DocumentPulls |> Map.tryFind id with
    | None -> state
    | Some(cts, reply) ->
        cts.Dispose()

        match result with
        | Ok diagnostics -> reply.TrySetResult diagnostics |> ignore
        | Error(:? OperationCanceledException) -> reply.TrySetCanceled() |> ignore
        | Error exn -> reply.TrySetException exn |> ignore

        { state with
            DocumentPulls = state.DocumentPulls |> Map.remove id }

let private processMessage post (msg: DiagnosticsLoopMessage) (state: DiagnosticsLoopState) =
    match msg with
    | InputsChanged inputs -> async.Return(inputsChanged inputs state)

    | DocumentPull(wf, docUri, ct, reply) ->
        let id = state.NextId
        let cts = CancellationTokenSource.CreateLinkedTokenSource(ct: CancellationToken)

        // computed on the request's own folder, so it sees every change scheduled before it
        documentDiagnostics state.Inputs.Config wf docUri
        |> runJob post cts.Token (fun result -> DocumentPullDone(id, result))

        async.Return
            { state with
                DocumentPulls = state.DocumentPulls |> Map.add id (cts, reply)
                NextId = id + 1L }

    | WorkspaceSweep(request, ct, reply) ->
        async.Return
            { state with
                QueuedSweeps = state.QueuedSweeps @ [ request, ct, reply ] }

    | AwaitWorkspaceChange(snapshot, ct, reply) ->
        // the change may have come while the poll was being swept
        if not (snapshotIsCurrent state.Inputs snapshot) then
            reply.TrySetResult() |> ignore
            async.Return state
        else
            let id = state.NextId
            let registration = ct.Register(fun () -> post (HeldPollCancelled id))

            async.Return
                { state with
                    HeldPolls = state.HeldPolls |> Map.add id (snapshot, reply, registration)
                    NextId = id + 1L }

    | HeldPollCancelled id ->
        match state.HeldPolls |> Map.tryFind id with
        | None -> async.Return state
        | Some(_, reply, registration) ->
            registration.Dispose()
            reply.TrySetCanceled() |> ignore

            async.Return
                { state with
                    HeldPolls = state.HeldPolls |> Map.remove id }

    | SweepYield tcs ->
        // released by startNextJobs once the interactive lane is idle, which may be right away
        state.SweepYieldWaiter
        |> Option.iter (fun waiter -> waiter.TrySetCanceled() |> ignore)

        async.Return
            { state with
                SweepYieldWaiter = Some tcs }

    | PushJobDone(docUri, version, result) -> pushJobDone docUri version result state

    | DocumentPullDone(id, result) -> async.Return(documentPullDone id result state)

    | SweepDone id ->
        match state.Sweep with
        | Some sweep ->
            if sweep.Id = id then
                sweep.Cts.Dispose()
                sweep.Reply.TrySetResult(sweep.Reports.ToArray()) |> ignore
                async.Return { state with Sweep = None }
            else
                async.Return state
        | None -> async.Return state

    | QueryDebugInfo rc ->
        rc.Reply
            { backlogLength = state.Backlog.Length
              pushDocument = state.PushJob |> Option.map (fun (uri, _, _) -> uri)
              documentPulls = state.DocumentPulls.Count
              sweepRunning = state.Sweep.IsSome
              queuedSweeps = state.QueuedSweeps.Length
              heldPolls = state.HeldPolls.Count }

        async.Return state

/// Computes all diagnostics, in two lanes: interactive (document pulls, and pushes to a client
/// that doesn't pull, most recently touched document first) and background (workspace sweeps,
/// one project at a time, waiting while the interactive lane is busy). Also holds workspace
/// polls until the workspace changes.
let diagnosticsLoop (initialInputs: DiagnosticsLoopInputs) (inbox: MailboxProcessor<DiagnosticsLoopMessage>) =
    let rec loop (state: DiagnosticsLoopState) = async {
        let! msg = inbox.Receive()

        let! newState = processMessage inbox.Post msg state

        return! loop (newState |> startNextJobs inbox.Post)
    }

    loop
        { Inputs = initialInputs
          Backlog = []
          PushJob = None
          DocumentPulls = Map.empty
          Sweep = None
          QueuedSweeps = []
          SweepYieldWaiter = None
          HeldPolls = Map.empty
          NextId = 0L }

/// Posts a message carrying the caller's cancellation and a reply, and waits for the reply.
/// Not PostAndAsyncReply: its wait can't be cancelled, and a held poll must be.
let private callDiagnosticsLoop
    (loop: MailboxProcessor<DiagnosticsLoopMessage>)
    (makeMessage: CancellationToken -> TaskCompletionSource<'T> -> DiagnosticsLoopMessage)
    : Async<'T> =
    async {
        let! ct = Async.CancellationToken

        let reply =
            TaskCompletionSource<'T>(TaskCreationOptions.RunContinuationsAsynchronously)

        loop.Post(makeMessage ct reply)
        return! reply.Task.WaitAsync(ct) |> Async.AwaitTask
    }

/// A document's diagnostics on the request's folder `wf`, with its project's resultId.
let diagnosticsLoopDocumentPull loop (wf: LspWorkspaceFolder) (uri: string) =
    callDiagnosticsLoop loop (fun ct reply -> DocumentPull(wf, uri, ct, reply))
    |> Async.map (Option.map (fun d -> d.ResultId, d.Items))

/// All reports of a workspace sweep, each also sent to `stream` as it is made. A sweep whose
/// workspace changes before it is done stops and returns what it has.
let diagnosticsLoopWorkspaceSweep loop knownResultIds folders stream =
    let request =
        { KnownResultIds = knownResultIds
          Folders = folders
          Stream = stream }

    callDiagnosticsLoop loop (fun ct reply -> WorkspaceSweep(request, ct, reply))

/// Waits until the workspace no longer matches `snapshot`; cancellation ends the wait.
let diagnosticsLoopAwaitWorkspaceChange loop (snapshot: LspWorkspaceSnapshot) =
    callDiagnosticsLoop loop (fun ct reply -> AwaitWorkspaceChange(snapshot, ct, reply))
