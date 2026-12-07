namespace CSharpLanguageServer.Handlers

open System

open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.JsonRpc
open Ionide.LanguageServerProtocol.Server

open CSharpLanguageServer.Runtime.RequestScheduling
open CSharpLanguageServer.Types
open CSharpLanguageServer.Lsp.Workspace
open CSharpLanguageServer.Lsp.WorkspaceFolder

/// LSP 3.18 `workspace/textDocumentContent`: serves decompiled and source-generated
/// `csharp:/` documents, like the custom `csharp/metadata` request.
[<RequireQualifiedAccess>]
module TextDocumentContent =
    let private schemes = [| "csharp" |]

    let private clientSupport (cc: ClientCapabilities) =
        cc.Workspace |> Option.bind _.TextDocumentContent

    let private dynamicRegistration (cc: ClientCapabilities) =
        clientSupport cc
        |> Option.bind _.DynamicRegistration
        |> Option.defaultValue false

    let provider
        (cc: ClientCapabilities)
        : U2<TextDocumentContentOptions, TextDocumentContentRegistrationOptions> option =
        match clientSupport cc, dynamicRegistration cc with
        | Some _, false -> { TextDocumentContentOptions.Schemes = schemes } |> U2.C1 |> Some
        | _, _ -> None

    let registration (_config: CSharpConfiguration) (cc: ClientCapabilities) : Registration option =
        match dynamicRegistration cc with
        | false -> None
        | true ->
            let registerOptions: TextDocumentContentRegistrationOptions =
                { Schemes = schemes; Id = None }

            Some
                { Id = Guid.NewGuid() |> string
                  Method = "workspace/textDocumentContent"
                  RegisterOptions = registerOptions |> serialize |> Some }

    let handle
        (context: RequestContext)
        (p: TextDocumentContentParams)
        : Async<LspResult<TextDocumentContentResult> * LspWorkspaceUpdate> =
        async {
            let! wf, _ = p.Uri |> context.LoadWorkspaceFolder

            match wf with
            | None -> return LspResult.invalidParams $"no content for {p.Uri}", LspWorkspaceUpdate.Empty
            | Some wf ->
                let! metadata, wfUpdates = workspaceFolderCSharpDocumentContent p.Uri wf

                let result =
                    match metadata with
                    | Some metadata -> LspResult.success { TextDocumentContentResult.Text = metadata.Source }
                    | None -> LspResult.invalidParams $"no content for {p.Uri}"

                return result, LspWorkspaceUpdate.Empty.WithFolderUpdates(wf.Uri, wfUpdates)
        }
