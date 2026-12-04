namespace CSharpLanguageServer.Handlers

open System

open Microsoft.CodeAnalysis.Formatting
open Microsoft.CodeAnalysis.Text
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.JsonRpc
open Ionide.LanguageServerProtocol.Server

open CSharpLanguageServer.Runtime.RequestScheduling
open CSharpLanguageServer.Roslyn.Conversions
open CSharpLanguageServer.Roslyn.Document
open CSharpLanguageServer.Lsp.Workspace
open CSharpLanguageServer.Lsp.WorkspaceFolder
open CSharpLanguageServer.Types

[<RequireQualifiedAccess>]
module DocumentRangeFormatting =
    let private dynamicRegistration (cc: ClientCapabilities) =
        cc.TextDocument
        |> Option.bind _.RangeFormatting
        |> Option.bind _.DynamicRegistration
        |> Option.defaultValue false

    let private rangesSupport (cc: ClientCapabilities) =
        cc.TextDocument
        |> Option.bind _.RangeFormatting
        |> Option.bind _.RangesSupport
        |> Option.defaultValue false

    let provider (cc: ClientCapabilities) : U2<bool, DocumentRangeFormattingOptions> option =
        match dynamicRegistration cc, rangesSupport cc with
        | true, _ -> None
        | false, true ->
            { WorkDoneProgress = None
              RangesSupport = Some true }
            |> U2.C2
            |> Some
        | false, false -> Some(U2.C1 true)

    let registration (_config: CSharpConfiguration) (cc: ClientCapabilities) : Registration option =
        match dynamicRegistration cc with
        | false -> None
        | true ->
            let registerOptions: DocumentRangeFormattingRegistrationOptions =
                { DocumentSelector = documentSelectorForCSharpDocuments |> Some
                  WorkDoneProgress = None
                  RangesSupport = if rangesSupport cc then Some true else None }

            Some
                { Id = Guid.NewGuid() |> string
                  Method = "textDocument/rangeFormatting"
                  RegisterOptions = registerOptions |> serialize |> Some }

    let private formatRanges
        (context: RequestContext)
        (uri: DocumentUri)
        (ranges: Range[])
        (formattingOptions: FormattingOptions)
        : Async<LspResult<TextEdit[] option> * LspWorkspaceUpdate> =
        async {
            let lspFormattingOptions =
                formattingOptions |> context.Config.GetEffectiveFormattingOptions

            let! wf, _ = context.LoadWorkspaceFolder(uri)

            let docForUri = wf |> Option.bind (workspaceFolderDocument UserDocument uri)

            match docForUri with
            | None -> return None |> LspResult.success, LspWorkspaceUpdate.Empty
            | Some doc ->
                let! ct = Async.CancellationToken

                let! options = getDocumentFormattingOptionSet doc lspFormattingOptions
                let! sourceText = doc.GetTextAsync(ct) |> Async.AwaitTask
                let! syntaxTree = doc.GetSyntaxRootAsync(ct) |> Async.AwaitTask

                let spans =
                    ranges
                    |> Array.map (fun range ->
                        let startPos = Position.toRoslynPosition sourceText.Lines range.Start
                        let endPos = Position.toRoslynPosition sourceText.Lines range.End
                        let tokenStart = syntaxTree.FindToken(startPos).FullSpan.Start
                        TextSpan.FromBounds(tokenStart, endPos))

                let! newDoc =
                    Formatter.FormatAsync(doc, spans, options, cancellationToken = ct)
                    |> Async.AwaitTask

                let! textEdits = getDocumentDiffAsLspTextEdits newDoc doc
                return textEdits |> Some |> LspResult.success, LspWorkspaceUpdate.Empty
        }

    let handle
        (context: RequestContext)
        (p: DocumentRangeFormattingParams)
        : Async<LspResult<TextEdit[] option> * LspWorkspaceUpdate> =
        formatRanges context p.TextDocument.Uri [| p.Range |] p.Options

    let handleRanges
        (context: RequestContext)
        (p: DocumentRangesFormattingParams)
        : Async<LspResult<TextEdit[] option> * LspWorkspaceUpdate> =
        formatRanges context p.TextDocument.Uri p.Ranges p.Options
