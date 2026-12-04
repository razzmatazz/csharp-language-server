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
open CSharpLanguageServer.Roslyn.Razor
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
                { MarkupContent.Kind = MarkupKind.Markdown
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

            match! razorDirectiveAt cshtmlDocument.Project cshtmlPath offset with
            | None -> return None
            | Some(span, directive) ->
                let content =
                    [ yield sprintf "```razor\n@%s\n```" directive.Name
                      yield! directive.Description |> Option.toList ]
                    |> String.concat "\n\n"

                return
                    Some
                        { Contents =
                            { MarkupContent.Kind = MarkupKind.Markdown
                              Value = content }
                            |> U3.C1
                          Range = Some(Range.fromTextSpan text.Lines span) }
    }

    /// Hover on an HTML element or attribute name in `.cshtml` markup: its description.
    let private tryGetHtmlHover (wf: LspWorkspaceFolder) (p: HoverParams) : Async<Hover option> = async {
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

            let! markupName = razorMarkupNameAt cshtmlDocument.Project cshtmlPath offset

            let described =
                markupName
                |> Option.bind (fun (span, name) ->
                    match name with
                    | RazorElementName elementName ->
                        HtmlData.Lookup.tryFindElement elementName
                        |> Option.map (fun e -> span, sprintf "<%s>" e.Name, e.Description, e.Reference)
                    | RazorAttributeName elementName ->
                        HtmlData.Lookup.tryFindAttribute elementName (text.ToString span)
                        |> Option.map (fun a -> span, a.Name, a.Description, a.Reference))

            return
                described
                |> Option.map (fun (span, title, description, reference) ->
                    let content =
                        [ yield sprintf "```html\n%s\n```" title
                          yield! description |> Option.toList
                          yield! reference |> Option.map (sprintf "[MDN Reference](%s)") |> Option.toList ]
                        |> String.concat "\n\n"

                    { Contents =
                        { MarkupContent.Kind = MarkupKind.Markdown
                          Value = content }
                        |> U3.C1
                      Range = Some(Range.fromTextSpan text.Lines span) })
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
                match! tryGetRazorDirectiveHover wf p with
                | Some directive -> return Some directive |> LspResult.success, LspWorkspaceUpdate.Empty
                | None ->
                    let! markup = tryGetHtmlHover wf p
                    return markup |> LspResult.success, LspWorkspaceUpdate.Empty
    }
