namespace CSharpLanguageServer.Handlers

open Ionide.LanguageServerProtocol.JsonRpc

open CSharpLanguageServer.Runtime.RequestScheduling
open CSharpLanguageServer.Types
open CSharpLanguageServer.Lsp.Workspace

/// Custom `csharp/metadata` request, kept for clients without LSP 3.18
/// `workspace/textDocumentContent` support, which serves the same documents.
[<RequireQualifiedAccess>]
module CSharpMetadata =
    let handle
        (context: RequestContext)
        (p: CSharpMetadataParams)
        : Async<LspResult<CSharpMetadataResponse option> * LspWorkspaceUpdate> =
        async {
            let! metadata, wsUpdate = TextDocumentContent.documentContent context p.TextDocument.Uri
            return metadata |> LspResult.success, wsUpdate
        }
