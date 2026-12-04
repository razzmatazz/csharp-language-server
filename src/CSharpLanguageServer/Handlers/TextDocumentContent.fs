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
/// `csharp:/` documents. The custom `csharp/metadata` request is a wrapper around this.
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

    /// Source text and origin of the `csharp:/` document at `uri`, or None if there is none.
    let documentContent
        (context: RequestContext)
        (uri: DocumentUri)
        : Async<CSharpMetadataInformation option * LspWorkspaceUpdate> =
        async {
            let! ct = Async.CancellationToken

            let! wf, sln = uri |> context.LoadWorkspaceFolder

            match wf, sln with
            | Some wf, Some solution ->

                match workspaceFolderParseCSharpDocumentUri (string uri) wf with
                | UnrecognizedDocumentUri -> return None, LspWorkspaceUpdate.Empty

                // --- Path A: source-generated document ---
                | GeneratedDocumentUri(projectFilePath, hintName) ->
                    let project =
                        solution.Projects |> Seq.tryFind (fun p -> p.FilePath = projectFilePath)

                    match project with
                    | Some project ->
                        let! generatedDocs = project.GetSourceGeneratedDocumentsAsync(ct).AsTask() |> Async.AwaitTask
                        let doc = generatedDocs |> Seq.tryFind (fun d -> d.HintName = hintName)

                        match doc with
                        | Some doc ->
                            let! sourceText = doc.GetTextAsync(ct) |> Async.AwaitTask

                            let metadata: CSharpMetadataInformation =
                                { ProjectName = project.Name
                                  AssemblyName = project.AssemblyName
                                  SymbolName = hintName
                                  Source = sourceText.ToString() }

                            return Some metadata, LspWorkspaceUpdate.Empty

                        | None -> return None, LspWorkspaceUpdate.Empty
                    | None -> return None, LspWorkspaceUpdate.Empty

                // --- Path B: decompiled metadata symbol ---
                | DecompiledDocumentUri(projectFilePath, symbolMetadataName) ->
                    let project =
                        solution.Projects |> Seq.tryFind (fun p -> p.FilePath = projectFilePath)

                    match project with
                    | Some project ->
                        let! compilation = project.GetCompilationAsync(ct) |> Async.AwaitTask
                        let symbol = compilation.GetTypeByMetadataName(symbolMetadataName) |> Option.ofObj

                        match symbol with
                        | Some symbol ->
                            let! symbolMetadata, wfUpdates =
                                workspaceFolderDecompiledDocumentFromMetadata project symbol wf

                            let wsUpdate = LspWorkspaceUpdate.Empty.WithFolderUpdates(wf.Uri, wfUpdates)
                            return Some symbolMetadata.Metadata, wsUpdate

                        | None -> return None, LspWorkspaceUpdate.Empty
                    | None -> return None, LspWorkspaceUpdate.Empty

            | _, _ -> return None, LspWorkspaceUpdate.Empty
        }

    let handle
        (context: RequestContext)
        (p: TextDocumentContentParams)
        : Async<LspResult<TextDocumentContentResult> * LspWorkspaceUpdate> =
        async {
            let! metadata, wsUpdate = documentContent context p.Uri

            let result =
                match metadata with
                | Some metadata -> LspResult.success { TextDocumentContentResult.Text = metadata.Source }
                | None -> LspResult.invalidParams $"no content for {p.Uri}"

            return result, wsUpdate
        }
