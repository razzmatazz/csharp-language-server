namespace CSharpLanguageServer.Handlers

open Ionide.LanguageServerProtocol.JsonRpc

open CSharpLanguageServer.Runtime.RequestScheduling
open CSharpLanguageServer.Types
open CSharpLanguageServer.Lsp.Workspace
open CSharpLanguageServer.Lsp.WorkspaceFolder

/// Custom `csharp/metadata` request, kept for clients without LSP 3.18
/// `workspace/textDocumentContent` support, which serves the same documents.
[<RequireQualifiedAccess>]
module CSharpMetadata =
    let handle
        (context: RequestContext)
        (p: CSharpMetadataParams)
        : Async<LspResult<CSharpMetadataResponse option> * LspWorkspaceUpdate> =
        async {
            let! wf, _ = p.TextDocument.Uri |> context.LoadWorkspaceFolder

            match wf with
            | None -> return LspResult.success None, LspWorkspaceUpdate.Empty
            | Some wf ->
                let! metadata, wfUpdates = workspaceFolderCSharpDocumentContent p.TextDocument.Uri wf
                return LspResult.success metadata, LspWorkspaceUpdate.Empty.WithFolderUpdates(wf.Uri, wfUpdates)
        }
