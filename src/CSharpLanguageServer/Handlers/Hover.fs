namespace CSharpLanguageServer.Handlers

open System

open Ionide.LanguageServerProtocol.Server
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.JsonRpc

open CSharpLanguageServer
open CSharpLanguageServer.Types
open CSharpLanguageServer.Runtime.RequestScheduling
open CSharpLanguageServer.Lsp.Workspace
open CSharpLanguageServer.Lsp.WorkspaceFolder
open CSharpLanguageServer.Util
open CSharpLanguageServer.Roslyn
open CSharpLanguageServer.Roslyn.Conversions

[<RequireQualifiedAccess>]
module Hover =
    let private dynamicRegistration (cc: ClientCapabilities) =
        cc.TextDocument
        |> Option.bind _.Hover
        |> Option.bind _.DynamicRegistration
        |> Option.defaultValue false

    let provider (cc: ClientCapabilities) : U2<bool, HoverOptions> option =
        match dynamicRegistration cc with
        | true -> Some(U2.C1 false)
        | false -> Some(U2.C1 true)

    let registration (config: CSharpConfiguration) (cc: ClientCapabilities) : Registration option =
        match dynamicRegistration cc with
        | false -> None
        | true ->
            let registerOptions: HoverRegistrationOptions =
                { DocumentSelector = documentSelectorForCSharpAndRazorDocuments config |> Some
                  WorkDoneProgress = None }

            Some
                { Id = Guid.NewGuid() |> string
                  Method = "textDocument/hover"
                  RegisterOptions = registerOptions |> serialize |> Some }

    let makeHoverForSymbol (project: Microsoft.CodeAnalysis.Project) symbol (range: Range option) = async {
        let! ct = Async.CancellationToken
        let! compilation = project.GetCompilationAsync(ct) |> Async.AwaitTask

        let content =
            DocumentationUtil.markdownDocForSymbolWithSignature
                (compilation |> nonNull "project.GetCompilationAsync()")
                symbol

        return
            { Contents =
                { Kind = MarkupKind.Markdown
                  Value = content }
                |> U3.C1
              Range = range }
            |> Some
    }

    /// Hover on a directive's keyword in a `.cshtml`: `model` in `@model T`.
    let private tryGetRazorDirectiveHover (wf: LspWorkspaceFolder) (p: HoverParams) : Async<Hover option> = async {
        let cshtmlDocument =
            workspaceFolderUriToPath p.TextDocument.Uri wf
            |> Option.bind (fun path ->
                workspaceFolderAdditionalTextDocumentForPath path wf
                |> Option.map (fun d -> path, d))

        match cshtmlDocument with
        | None -> return None
        | Some(cshtmlPath, cshtmlDocument) ->
            let! ct = Async.CancellationToken
            let! text = cshtmlDocument.GetTextAsync(ct) |> Async.AwaitTask
            let offset = Position.toRoslynPosition text.Lines p.Position

            match! Razor.tryGetRazorDirectiveAt cshtmlDocument.Project cshtmlPath offset with
            | None -> return None
            | Some(span, directive) ->
                let content =
                    [ yield sprintf "```razor\n@%s\n```" directive.Name
                      yield! directive.Description |> Option.toList ]
                    |> String.concat "\n\n"

                return
                    Some
                        { Contents =
                            { Kind = MarkupKind.Markdown
                              Value = content }
                            |> U3.C1
                          Range = Some(Range.fromTextSpan text.Lines span) }
    }

    let handle (context: RequestContext) (p: HoverParams) : Async<LspResult<Hover option> * LspWorkspaceUpdate> = async {
        let! wf, _ = context.LoadWorkspaceFolder(p.TextDocument.Uri)

        match wf with
        | None -> return LspResult.success None, LspWorkspaceUpdate.Empty
        | Some wf ->
            let! symInfo = workspaceFolderDocumentSymbolWithRange AnyDocument p.TextDocument.Uri p.Position wf

            match symInfo with
            | Some(sym, project, _, range) ->
                // without a range, the client guesses the hovered word: Razor's word rules split
                // `asp-for` and other tag helper names at `-`
                let! hover = makeHoverForSymbol project sym range
                return hover |> LspResult.success, LspWorkspaceUpdate.Empty
            | None ->
                let! directive = tryGetRazorDirectiveHover wf p
                return directive |> LspResult.success, LspWorkspaceUpdate.Empty
    }
