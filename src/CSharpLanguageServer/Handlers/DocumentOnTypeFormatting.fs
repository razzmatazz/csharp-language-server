namespace CSharpLanguageServer.Handlers

open System

open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.CSharp
open Microsoft.CodeAnalysis.Text
open Microsoft.CodeAnalysis.Formatting
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.JsonRpc
open Ionide.LanguageServerProtocol.Server

open CSharpLanguageServer
open CSharpLanguageServer.Runtime.RequestScheduling
open CSharpLanguageServer.Roslyn
open CSharpLanguageServer.Roslyn.Razor
open CSharpLanguageServer.Roslyn.Conversions
open CSharpLanguageServer.Roslyn.Document
open CSharpLanguageServer.Lsp.Workspace
open CSharpLanguageServer.Lsp.WorkspaceFolder
open CSharpLanguageServer.Types

[<RequireQualifiedAccess>]
module DocumentOnTypeFormatting =
    let private dynamicRegistration (cc: ClientCapabilities) =
        cc.TextDocument
        |> Option.bind _.OnTypeFormatting
        |> Option.bind _.DynamicRegistration
        |> Option.defaultValue false

    let provider (cc: ClientCapabilities) : DocumentOnTypeFormattingOptions option =
        match dynamicRegistration cc with
        | true -> None
        | false ->
            // one list for every file: `handle` ignores `>` in .cs files
            Some
                { FirstTriggerCharacter = ";"
                  MoreTriggerCharacter = Some([| "}"; ")"; ">" |]) }

    /// One registration per file kind: `;`, `}` and `)` format C# in .cs files, `>` closes
    /// the element just started in .cshtml markup.
    let registrations (config: CSharpConfiguration) (cc: ClientCapabilities) : Registration list =
        let registration (documentSelector: DocumentSelector) (first: string) (more: string array) =
            let registerOptions: DocumentOnTypeFormattingRegistrationOptions =
                { FirstTriggerCharacter = first
                  MoreTriggerCharacter = Some more
                  DocumentSelector = Some documentSelector }

            { Id = Guid.NewGuid() |> string
              Method = "textDocument/onTypeFormatting"
              RegisterOptions = registerOptions |> serialize |> Some }

        match dynamicRegistration cc with
        | false -> []
        | true ->
            [ registration documentSelectorForCSharpDocuments ";" [| "}"; ")" |]
              if config.razorSupport |> Option.defaultValue false then
                  registration [| razorCsharpDocumentFilter |> U2.C1 |] ">" [||] ]

    /// After `>` ends a start tag in `.cshtml` markup, the end tag to insert: none for void
    /// and self-closing elements, or one that already has an end tag.
    let private getClosingTagEdit (wf: LspWorkspaceFolder) (p: DocumentOnTypeFormattingParams) = async {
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

            let! elements = razorMarkupElements cshtmlDocument.Project cshtmlPath

            return
                elements
                |> Option.defaultValue []
                |> List.filter (fun e ->
                    e.StartTagSpan.End = offset
                    && e.IsStartTagClosed
                    && not e.IsSelfClosing
                    && e.EndTagNameSpan.IsNone
                    && not (HtmlData.Lookup.isVoidElement e.Name))
                |> List.tryLast
                |> Option.map (fun e ->
                    [| { Range = { Start = p.Position; End = p.Position }
                         NewText = sprintf "</%s>" e.Name } |])
    }

    let rec getSyntaxNode (token: SyntaxToken) : SyntaxNode option =
        if token.IsKind(SyntaxKind.EndOfFileToken) then
            getSyntaxNode (token.GetPreviousToken())
        else
            match token.Kind() with
            | SyntaxKind.SemicolonToken -> token.Parent |> Some
            | SyntaxKind.CloseBraceToken ->
                match token.Parent |> Option.ofObj with
                | Some parent ->
                    match parent.Kind() with
                    | SyntaxKind.Block -> parent.Parent |> Some
                    | _ -> parent |> Some
                | None -> None
            | SyntaxKind.CloseParenToken ->
                if
                    token.GetPreviousToken().IsKind(SyntaxKind.SemicolonToken)
                    && token.Parent.IsKind(SyntaxKind.ForStatement)
                then
                    token.Parent |> Some
                else
                    None
            | _ -> None

    let handle
        (context: RequestContext)
        (p: DocumentOnTypeFormattingParams)
        : Async<LspResult<TextEdit[] option> * LspWorkspaceUpdate> =
        async {
            let lspFormattingOptions = p.Options |> context.Config.GetEffectiveFormattingOptions

            let! wf, _ = context.LoadWorkspaceFolder(p.TextDocument.Uri)

            let docForUri =
                wf |> Option.bind (workspaceFolderDocument UserDocument p.TextDocument.Uri)

            match docForUri, wf with
            | None, Some wf when p.Ch = ">" ->
                let! closingTagEdit = getClosingTagEdit wf p
                return closingTagEdit |> LspResult.success, LspWorkspaceUpdate.Empty
            | None, _ -> return None |> LspResult.success, LspWorkspaceUpdate.Empty
            | Some doc, _ ->
                let! options = getDocumentFormattingOptionSet doc lspFormattingOptions
                let! ct = Async.CancellationToken
                let! sourceText = doc.GetTextAsync(ct) |> Async.AwaitTask
                let pos = Position.toRoslynPosition sourceText.Lines p.Position

                match p.Ch with
                | ";"
                | "}"
                | ")" ->
                    let! root = doc.GetSyntaxRootAsync(ct) |> Async.AwaitTask
                    let tokenAtPos = root.FindToken pos

                    match getSyntaxNode tokenAtPos with
                    | None -> return None |> LspResult.success, LspWorkspaceUpdate.Empty
                    | Some node ->
                        let! newDoc =
                            Formatter.FormatAsync(
                                doc,
                                TextSpan.FromBounds(node.FullSpan.Start, node.FullSpan.End),
                                options,
                                cancellationToken = ct
                            )
                            |> Async.AwaitTask

                        let! textEdits = getDocumentDiffAsLspTextEdits newDoc doc
                        return textEdits |> Some |> LspResult.success, LspWorkspaceUpdate.Empty
                | _ -> return None |> LspResult.success, LspWorkspaceUpdate.Empty
        }
