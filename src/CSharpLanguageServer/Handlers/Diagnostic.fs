namespace CSharpLanguageServer.Handlers

open System

open Ionide.LanguageServerProtocol.Server
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.JsonRpc

open CSharpLanguageServer.Runtime.RequestScheduling
open CSharpLanguageServer.Types
open CSharpLanguageServer.Util
open CSharpLanguageServer.Lsp.Workspace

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
                match! context.PullDocumentDiagnostics(wf, p.TextDocument.Uri) with
                | None -> return emptyReport |> U2.C1 |> LspResult.success, LspWorkspaceUpdate.Empty
                | Some(resultId, diagnostics) ->
                    // Populate resultId so that VS Code's diagnostic client can include it in
                    // previousResultIds on the next workspace/diagnostic poll.  Without this,
                    // VS Code substitutes the document-level pull state (which has resultId=None)
                    // over the workspace pull state for any open file, causing previousResultIds
                    // to be empty on every poll and triggering a perpetual full re-scan.
                    return
                        { emptyReport with
                            Items = diagnostics
                            ResultId = resultId }
                        |> U2.C1
                        |> LspResult.success,
                        LspWorkspaceUpdate.Empty
        }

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

            match p.PartialResultToken with
            | None ->
                let! workspaceFolders = context.GetWorkspaceFolderList()

                let! diagnosticReports =
                    context.SweepWorkspaceDiagnostics(knownResultIds, workspaceFolders, (fun _ -> async.Return()))

                // Without streaming the client only sees results in the response, so hold
                // the poll only when there is nothing new to tell it.
                let allUnchanged =
                    diagnosticReports
                    |> Array.forall (fun r ->
                        match r with
                        | U2.C1 _ -> false
                        | U2.C2 _ -> true)

                if holdPolls && not knownResultIds.IsEmpty && allUnchanged then
                    do! context.AwaitWorkspaceChange workspaceFolders

                let fullReport: WorkspaceDiagnosticReport = { Items = diagnosticReports }
                return fullReport |> LspResult.success, LspWorkspaceUpdate.Empty

            | Some partialResultToken ->
                let sentReports = ResizeArray<WorkspaceDocumentDiagnosticReport>()

                let sendWorkspaceDiagnosticReport documentReport = async {
                    let progressParams =
                        if sentReports.Count = 0 then
                            let report: WorkspaceDiagnosticReport = { Items = [| documentReport |] }

                            { Token = partialResultToken
                              Value = serialize report }
                        else
                            let reportPartialResult: WorkspaceDiagnosticReportPartialResult =
                                { Items = [| documentReport |] }

                            { Token = partialResultToken
                              Value = serialize reportPartialResult }

                    sentReports.Add documentReport
                    do! context.LspClient.Progress(progressParams)
                }

                let! workspaceFolders = context.GetWorkspaceFolderList()

                let! _ =
                    context.SweepWorkspaceDiagnostics(knownResultIds, workspaceFolders, sendWorkspaceDiagnosticReport)

                // The client already has the results via $/progress: hold the poll until
                // something changes.  A first poll (no resultIds yet) is answered at once.
                if holdPolls && not knownResultIds.IsEmpty then
                    do! context.AwaitWorkspaceChange workspaceFolders

                // Echo back an unchanged-kind stub for every document we streamed via
                // $/progress. This gives the client the uri+resultId pairs it needs to
                // populate previousResultIds on the next poll, breaking the busy loop
                // where previousResultIds was always empty.
                let stubItems =
                    sentReports.ToArray()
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
                return finalReport |> LspResult.success, LspWorkspaceUpdate.Empty
        }
