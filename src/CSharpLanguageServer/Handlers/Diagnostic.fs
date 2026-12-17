namespace CSharpLanguageServer.Handlers

open System

open FSharp.Control
open Ionide.LanguageServerProtocol.Server
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.JsonRpc

open CSharpLanguageServer.Roslyn.Analyzers
open CSharpLanguageServer.Roslyn.Conversions
open CSharpLanguageServer.Runtime.RequestScheduling
open CSharpLanguageServer.Types
open CSharpLanguageServer.Util
open CSharpLanguageServer.Lsp.Workspace
open CSharpLanguageServer.Lsp.WorkspaceFolder

[<RequireQualifiedAccess>]
module Diagnostic =
    let private dynamicRegistration (cc: ClientCapabilities) =
        cc.TextDocument
        |> Option.bind _.Diagnostic
        |> Option.bind _.DynamicRegistration
        |> Option.defaultValue false

    let private registrationOptions documentSelector : DiagnosticRegistrationOptions =
        { DocumentSelector = documentSelector |> Some
          WorkDoneProgress = None
          Identifier = None
          InterFileDependencies = false
          WorkspaceDiagnostics = true
          Id = None }

    let provider
        (config: CSharpConfiguration)
        (cc: ClientCapabilities)
        : U2<DiagnosticOptions, DiagnosticRegistrationOptions> option =
        match dynamicRegistration cc with
        | true -> None
        | false ->
            let documentSelector = documentSelectorForCSharpAndRazorDocuments config

            registrationOptions documentSelector |> U2.C2 |> Some

    let registration (config: CSharpConfiguration) (cc: ClientCapabilities) : Registration option =
        match dynamicRegistration cc with
        | false -> None
        | true ->
            let documentSelector = documentSelectorForCSharpAndRazorDocuments config

            let registration =
                { Id = Guid.NewGuid() |> string
                  Method = "textDocument/diagnostic"
                  RegisterOptions = registrationOptions documentSelector |> serialize |> Some }

            Some registration

    let private projectResultId (analyzersEnabled: bool) (project: Microsoft.CodeAnalysis.Project) = async {
        let! ct = Async.CancellationToken
        let! version = project.GetDependentVersionAsync(ct) |> Async.AwaitTask
        return sprintf "%s/%b" (string version) analyzersEnabled
    }

    let private diagnosticIsToBeListed (uri: string) (_: Diagnostic, diagnosticUri: string) =
        if uri.EndsWith(".cshtml", StringComparison.OrdinalIgnoreCase) then
            // A .cshtml's diagnostics come from its generated C#: only those #line maps back
            // to the file are the user's.  The rest are in the generator's own code (e.g.
            // CS8019 on its default usings) or in another file, like _ViewImports.cshtml.
            diagnosticUri = uri
        else
            true

    let handle
        (context: RequestContext)
        (p: DocumentDiagnosticParams)
        : Async<LspResult<DocumentDiagnosticReport> * LspWorkspaceUpdate> =
        async {
            let emptyReport: RelatedFullDocumentDiagnosticReport =
                { Kind = "full"
                  ResultId = None
                  Items = [||]
                  RelatedDocuments = None }

            let! wf, _ = context.LoadWorkspaceFolder(p.TextDocument.Uri)

            match wf with
            | None -> return emptyReport |> U2.C1 |> LspResult.success, LspWorkspaceUpdate.Empty
            | Some wf ->
                let! semModel = workspaceFolderDocumentSemanticModel p.TextDocument.Uri wf

                match semModel with
                | Some semanticModel ->
                    let! ct = Async.CancellationToken

                    let wfPathToUri path = workspaceFolderPathToUri path wf

                    let project =
                        workspaceFolderDocument AnyDocument p.TextDocument.Uri wf
                        |> Option.map _.Project

                    let analyzersEnabled = context.Config.analyzersEnabled |> Option.defaultValue false

                    let! allDiags =
                        match project, analyzersEnabled with
                        | Some project, true ->
                            getDocumentDiagnosticsWithAnalyzers wf.AnalyzerDiagnostics project semanticModel
                        | _ -> async {
                            let diags = semanticModel.GetDiagnostics(cancellationToken = ct)
                            return diags |> List.ofSeq
                          }

                    let diagnostics =
                        allDiags
                        |> Seq.map (Diagnostic.fromRoslynDiagnostic wfPathToUri)
                        |> Seq.filter (diagnosticIsToBeListed p.TextDocument.Uri)
                        |> Seq.map fst
                        |> Array.ofSeq

                    // Populate resultId so that VS Code's diagnostic client can include it in
                    // previousResultIds on the next workspace/diagnostic poll.  Without this,
                    // VS Code substitutes the document-level pull state (which has resultId=None)
                    // over the workspace pull state for any open file, causing previousResultIds
                    // to be empty on every poll and triggering a perpetual full re-scan.
                    let! resultId =
                        match project with
                        | Some project -> projectResultId analyzersEnabled project |> Async.map Some
                        | None -> async.Return None

                    return
                        { emptyReport with
                            Items = diagnostics
                            ResultId = resultId }
                        |> U2.C1
                        |> LspResult.success,
                        LspWorkspaceUpdate.Empty

                | None -> return emptyReport |> U2.C1 |> LspResult.success, LspWorkspaceUpdate.Empty
        }

    /// URIs of the project's files that diagnostics can be reported against: its source
    /// documents and its additional documents (`.cshtml` views, via `#line`).
    let private projectFileUris pathToUri (project: Microsoft.CodeAnalysis.Project) : string seq =
        Seq.append (project.Documents |> Seq.map _.FilePath) (project.AdditionalDocuments |> Seq.map _.FilePath)
        |> Seq.choose Option.ofObj
        |> Seq.map pathToUri

    /// What a `workspace/diagnostic` sweep learned about a project, for `CleanProjects`.
    [<Struct>]
    type private ProjectSweepOutcome =
        | SkippedAsClean
        | FoundClean of cleanAt: string
        | FoundDiagnostics

    [<Struct>]
    type private ProjectSwept =
        { FolderUri: string
          FolderGeneration: Guid
          ProjectId: Microsoft.CodeAnalysis.ProjectId
          Outcome: ProjectSweepOutcome }

    [<Struct>]
    type private SweepItem =
        | Report of report: WorkspaceDocumentDiagnosticReport
        | Swept of swept: ProjectSwept

    let private getWorkspaceDiagnosticReports
        (config: CSharpConfiguration)
        (knownResultIds: Map<string, string>)
        (workspaceFolders: LspWorkspaceFolder list)
        : AsyncSeq<SweepItem> =
        asyncSeq {
            let generateProjectDiagnosticReports' wf uriOwners (project: Microsoft.CodeAnalysis.Project) = asyncSeq {
                let analyzersEnabled = config.analyzersEnabled |> Option.defaultValue false
                // Include analyzersEnabled in the resultId so that toggling the setting
                // invalidates any cached "unchanged" result the client holds.
                let! resultId = project |> projectResultId analyzersEnabled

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

                // A project the client knows nothing about, found clean at this version
                // before: still clean, nothing to send.
                let stillClean =
                    clientKnownResultsForProject.Length = 0
                    && wf.CleanProjects |> Map.tryFind project.Id.Id = Some resultId

                match clientHasCurrentProjectVersion, stillClean with
                | _, true ->
                    yield
                        Swept
                            { FolderUri = wf.Uri
                              FolderGeneration = wf.Generation
                              ProjectId = project.Id
                              Outcome = SkippedAsClean }
                | true, false ->
                    for uri, _ in clientKnownResultsForProject do
                        let documentReport: WorkspaceDocumentDiagnosticReport =
                            U2.C2
                                { Kind = "unchanged"
                                  ResultId = resultId
                                  Uri = uri
                                  Version = None }

                        yield Report documentReport
                | false, false ->
                    let! ct = Async.CancellationToken
                    let! compilation = project.GetCompilationAsync(ct) |> Async.AwaitTask

                    match compilation |> Option.ofObj with
                    | None -> ()
                    | Some compilation ->
                        // Collect file paths of source-generated documents (IIncrementalGenerator
                        // output) so we can suppress their diagnostics. Users have no control over
                        // generated code, so surfacing those diagnostics would only cause noise.
                        let! generatedDocs = project.GetSourceGeneratedDocumentsAsync(ct).AsTask() |> Async.AwaitTask

                        let sourceGeneratedFilePaths =
                            generatedDocs
                            |> Seq.choose (fun (d: Microsoft.CodeAnalysis.SourceGeneratedDocument) ->
                                d.FilePath |> Option.ofObj)
                            |> Set.ofSeq

                        // MSBuild also injects auto-generated files (AssemblyInfo.cs,
                        // AssemblyAttributes.cs, …) that live under the project's obj/
                        // directory as ordinary Documents.  Users cannot edit those either.
                        let sep = string System.IO.Path.DirectorySeparatorChar
                        let isUnderObjDir (path: string) = path.Contains(sep + "obj" + sep)

                        let! allDiags =
                            if analyzersEnabled then
                                getCompilationDiagnosticsWithAnalyzers wf.AnalyzerDiagnostics project compilation
                            else
                                // On a copy with concurrent build off, so the pass runs on this
                                // thread alone: concurrent build spreads it over the ThreadPool.
                                // A copy, not the project's options: changing those made Razor's
                                // generated code report false errors.  (The copy too, at times:
                                // see plans/interactive-latency-vs-background-diagnostics.md.)
                                let nonConcurrent =
                                    compilation.WithOptions(compilation.Options.WithConcurrentBuild false)

                                async { return nonConcurrent.GetDiagnostics(ct) |> List.ofSeq }

                        let diagnosticsByDocument =
                            allDiags
                            |> Seq.filter (fun d ->
                                let path = d.Location.GetMappedLineSpan().Path

                                // a diagnostic with no location (e.g. CS5001, no Main) has no
                                // path and belongs to no document
                                not (String.IsNullOrEmpty path)
                                && not (sourceGeneratedFilePaths.Contains(path))
                                && not (isUnderObjDir path))
                            |> Seq.map (Diagnostic.fromRoslynDiagnostic pathToUri)
                            |> Seq.filter (snd >> isOwnedByProject)
                            |> Seq.groupBy snd
                            |> Map.ofSeq

                        yield
                            Swept
                                { FolderUri = wf.Uri
                                  FolderGeneration = wf.Generation
                                  ProjectId = project.Id
                                  Outcome =
                                    match diagnosticsByDocument.IsEmpty with
                                    | true -> FoundClean resultId
                                    | false -> FoundDiagnostics }

                        // Emit full reports for every URI that has diagnostics.
                        for KeyValue(uri, uriItems) in diagnosticsByDocument do
                            let items = uriItems |> Seq.map fst |> Array.ofSeq

                            let documentReport: WorkspaceDocumentDiagnosticReport =
                                U2.C1
                                    { Kind = "full"
                                      ResultId = Some resultId
                                      Uri = uri
                                      Items = items
                                      Version = None }

                            yield Report documentReport

                        // Also emit an explicit empty full report for any URI the client
                        // previously knew about (via previousResultIds) that now has zero
                        // diagnostics.  Without this, VS Code never clears stale diagnostics
                        // for documents that become clean after a config change (e.g. toggling
                        // analyzersEnabled off removes analyzer diagnostics from project2 but
                        // the server previously emitted nothing for it, leaving the old count).
                        //
                        // Restrict to URIs that actually belong to this project.  Without this
                        // restriction every project emits empty full reports for URIs owned by
                        // other projects (because those URIs have no diagnostics in this
                        // project), which overwrites their resultId with the wrong project's
                        // resultId.  On the next poll the client sends those mismatched
                        // resultIds, so the owning project sees them as stale and re-emits
                        // real diagnostics — producing the 0 → N → 0 cycle.
                        let clientKnownUrisForProject =
                            clientKnownResultsForProject
                            |> Seq.map fst
                            |> Seq.filter (fun uri -> not (diagnosticsByDocument.ContainsKey uri))

                        for uri in clientKnownUrisForProject do
                            let documentReport: WorkspaceDocumentDiagnosticReport =
                                U2.C1
                                    { Kind = "full"
                                      ResultId = Some resultId
                                      Uri = uri
                                      Items = [||]
                                      Version = None }

                            yield Report documentReport
            }

            // Process one project at a time (previously: unbounded per-project
            // `Async.Start` fan-out feeding a shared `Channel`). Both compilation
            // construction and the analyzer pass are CPU-bound; running them
            // concurrently across every project starves interactive requests
            // (completion, hover, …) sharing the same ThreadPool. See
            // plans/interactive-request-latency-vs-analyzers.md (Option C).
            for wf in workspaceFolders do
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

                // Projects with open documents first, the most recently touched first, as
                // Roslyn does: theirs are the diagnostics the user is looking at.  The rest
                // keep their solution order (the sort is stable).
                let lastTouchedOpenDocument (project: Microsoft.CodeAnalysis.Project) =
                    project
                    |> projectFileUris (fun path -> workspaceFolderPathToUri path wf)
                    |> Seq.choose (fun uri -> wf.OpenDocs |> Map.tryFind uri |> Option.map _.Touched)
                    |> Seq.fold max DateTime.MinValue

                let sweepOrder = solutionProjects |> List.sortByDescending lastTouchedOpenDocument

                for project in sweepOrder do
                    // A single project's failure should not abort the rest of the sweep.
                    let projectReports = asyncSeq {
                        try
                            yield! generateProjectDiagnosticReports' wf uriOwners project
                        with _ ->
                            ()
                    }

                    yield! projectReports
        }

    /// Wait until any workspace folder's solution differs from the one in `workspaceFolders`
    /// (an edit, a file change, a reload) or the folder list itself changes.  Like Roslyn, a
    /// poll is held open this way so the client does not re-poll every 2 s while nothing
    /// changes; cancellation ends the wait.
    let private waitForWorkspaceChange (context: RequestContext) (workspaceFolders: LspWorkspaceFolder list) =
        let solutionsOf (folders: LspWorkspaceFolder list) =
            folders |> List.map (fun wf -> wf.Uri, workspaceFolderLoadedSolution wf)

        let isSameSolution (uri, solution) (otherUri, otherSolution) =
            uri = otherUri
            && match solution, otherSolution with
               | Some s, Some o -> obj.ReferenceEquals(s, o)
               | None, None -> true
               | _ -> false

        let solutionsAtStart = solutionsOf workspaceFolders

        let rec loop () = async {
            do! Async.Sleep 500
            let! currentFolders = context.GetWorkspaceFolderList()
            let currentSolutions = solutionsOf currentFolders

            let unchanged =
                currentSolutions.Length = solutionsAtStart.Length
                && List.forall2 isSameSolution solutionsAtStart currentSolutions

            if unchanged then
                return! loop ()
        }

        loop ()

    let handleWorkspaceDiagnostic
        (context: RequestContext)
        (p: WorkspaceDiagnosticParams)
        : Async<LspResult<WorkspaceDiagnosticReport> * LspWorkspaceUpdate> =
        async {
            let knownResultIds =
                p.PreviousResultIds |> Seq.map (fun r -> r.Uri, r.Value) |> Map.ofSeq

            let holdPolls =
                context.Config.debug
                |> Option.bind _.holdWorkspaceDiagnosticPolls
                |> Option.defaultValue true

            // A first poll is answered at once.  A later one is told apart by the resultIds
            // the client sends back, or, for a solution found clean (which sends no reports,
            // so the client has no resultIds), by the clean projects the sweep skipped.
            let isFirstPoll (swept: ProjectSwept list) =
                knownResultIds.IsEmpty
                && swept
                   |> List.forall (fun s ->
                       match s.Outcome with
                       | SkippedAsClean -> false
                       | FoundClean _
                       | FoundDiagnostics -> true)

            // Record what the sweep found in each folder's CleanProjects, unless the folder
            // was reloaded meanwhile (its projects are gone then).
            let cleanProjectsUpdate (swept: ProjectSwept list) =
                swept
                |> List.groupBy _.FolderUri
                |> List.fold
                    (fun (wsUpdate: LspWorkspaceUpdate) (wfUri, folderSwept) ->
                        let applySwept (wf: LspWorkspaceFolder) =
                            let cleanProjects =
                                folderSwept
                                |> List.fold
                                    (fun cleanProjects s ->
                                        match s.FolderGeneration = wf.Generation, s.Outcome with
                                        | false, _
                                        | true, SkippedAsClean -> cleanProjects
                                        | true, FoundClean cleanAt -> cleanProjects |> Map.add s.ProjectId.Id cleanAt
                                        | true, FoundDiagnostics -> cleanProjects |> Map.remove s.ProjectId.Id)
                                    wf.CleanProjects

                            { wf with
                                CleanProjects = cleanProjects }

                        wsUpdate.WithFolderUpdates(wfUri, [ applySwept ]))
                    LspWorkspaceUpdate.Empty

            match p.PartialResultToken with
            | None ->
                let! workspaceFolders = context.GetWorkspaceFolderList()

                let! sweepItems =
                    getWorkspaceDiagnosticReports context.Config knownResultIds workspaceFolders
                    |> AsyncSeq.toListAsync

                let diagnosticReports =
                    sweepItems
                    |> List.choose (fun item ->
                        match item with
                        | Report report -> Some report
                        | Swept _ -> None)
                    |> Array.ofList

                let swept =
                    sweepItems
                    |> List.choose (fun item ->
                        match item with
                        | Report _ -> None
                        | Swept s -> Some s)

                // Without streaming the client only sees results in the response, so hold
                // the poll only when there is nothing new to tell it.
                let allUnchanged =
                    diagnosticReports
                    |> Array.forall (fun r ->
                        match r with
                        | U2.C1 _ -> false
                        | U2.C2 _ -> true)

                if holdPolls && not (isFirstPoll swept) && allUnchanged then
                    do! waitForWorkspaceChange context workspaceFolders

                let fullReport: WorkspaceDiagnosticReport = { Items = diagnosticReports }
                return fullReport |> LspResult.success, cleanProjectsUpdate swept

            | Some partialResultToken ->
                let mutable sentReports: WorkspaceDocumentDiagnosticReport list = []

                let sendWorkspaceDiagnosticReport (documentReport, index) = async {
                    sentReports <- documentReport :: sentReports

                    let progressParams =
                        if index = 0 then
                            let report: WorkspaceDiagnosticReport = { Items = [| documentReport |] }

                            { Token = partialResultToken
                              Value = serialize report }
                        else
                            let reportPartialResult: WorkspaceDiagnosticReportPartialResult =
                                { Items = [| documentReport |] }

                            { Token = partialResultToken
                              Value = serialize reportPartialResult }

                    do! context.LspClient.Progress(progressParams)
                }

                let! workspaceFolders = context.GetWorkspaceFolderList()

                let! _, sweptReversed =
                    getWorkspaceDiagnosticReports context.Config knownResultIds workspaceFolders
                    |> AsyncSeq.foldAsync
                        (fun (index, swept) item -> async {
                            match item with
                            | Report report ->
                                do! sendWorkspaceDiagnosticReport (report, index)
                                return index + 1, swept
                            | Swept s -> return index, s :: swept
                        })
                        (0, [])

                let swept = sweptReversed |> List.rev

                // The client already has the results via $/progress: hold the poll until
                // something changes.
                if holdPolls && not (isFirstPoll swept) then
                    do! waitForWorkspaceChange context workspaceFolders

                // Echo back an unchanged-kind stub for every document we streamed via
                // $/progress. This gives the client the uri+resultId pairs it needs to
                // populate previousResultIds on the next poll, breaking the busy loop
                // where previousResultIds was always empty.
                let stubItems =
                    sentReports
                    |> List.rev
                    |> Array.ofList
                    |> Array.map (fun r ->
                        match r with
                        | U2.C1 full ->
                            U2.C2
                                { Kind = "unchanged"
                                  ResultId = full.ResultId |> Option.defaultValue ""
                                  Uri = full.Uri
                                  Version = None }
                        | U2.C2 unchanged -> U2.C2 unchanged)

                let finalReport: WorkspaceDiagnosticReport = { Items = stubItems }
                return finalReport |> LspResult.success, cleanProjectsUpdate swept
        }
