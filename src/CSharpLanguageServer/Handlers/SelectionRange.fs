namespace CSharpLanguageServer.Handlers

open System

open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.Text
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.JsonRpc
open Ionide.LanguageServerProtocol.Server

open CSharpLanguageServer.Runtime.RequestScheduling
open CSharpLanguageServer.Roslyn.Conversions
open CSharpLanguageServer.Lsp.Workspace
open CSharpLanguageServer.Lsp.WorkspaceFolder
open CSharpLanguageServer.Types

/// Expanding and shrinking the selection by syntax.
[<RequireQualifiedAccess>]
module SelectionRange =
    let private dynamicRegistration (cc: ClientCapabilities) =
        cc.TextDocument
        |> Option.bind _.SelectionRange
        |> Option.bind _.DynamicRegistration
        |> Option.defaultValue false

    let provider (cc: ClientCapabilities) : U3<bool, SelectionRangeOptions, SelectionRangeRegistrationOptions> option =
        match dynamicRegistration cc with
        | true -> None
        | false -> Some(U3.C1 true)

    let registration (config: CSharpConfiguration) (cc: ClientCapabilities) : Registration option =
        match dynamicRegistration cc with
        | false -> None
        | true ->
            let registerOptions: SelectionRangeRegistrationOptions =
                { DocumentSelector = documentSelectorForCSharpAndRazorDocuments config |> Some
                  WorkDoneProgress = None
                  Id = None }

            Some
                { Id = Guid.NewGuid() |> string
                  Method = "textDocument/selectionRange"
                  RegisterOptions = registerOptions |> serialize |> Some }

    /// Builds the selection range chain from innermost-first spans, dropping any span that
    /// doesn't strictly contain the one before it.
    let private toSelectionRange (lines: TextLineCollection) (spans: TextSpan seq) : SelectionRange option =
        let nested =
            (([]: TextSpan list), spans)
            ||> Seq.fold (fun acc span ->
                match acc with
                | inner :: _ when not (span.Contains inner) || span = inner -> acc
                | _ -> span :: acc)

        // `nested` is outermost-first, so each span wraps the chain built so far as its parent
        (None, nested)
        ||> List.fold (fun parent span ->
            Some
                { Range = Range.fromTextSpan lines span
                  Parent = parent })

    /// Innermost-first spans enclosing `position`: a comment it is in, then the token and
    /// its ancestor nodes.
    let private syntaxSpansAt (root: SyntaxNode) (position: int) : TextSpan seq =
        let token = root.FindToken(position)
        let trivia = root.FindTrivia(position)

        let triviaSpan =
            if trivia.Span.Contains position && not (token.Span.Contains position) then
                [ trivia.Span ]
            else
                []

        seq {
            yield! triviaSpan
            yield token.Span
            yield! token.Parent.AncestorsAndSelf() |> Seq.map _.Span
            yield root.FullSpan
        }

    let handle
        (context: RequestContext)
        (p: SelectionRangeParams)
        : Async<LspResult<SelectionRange array option> * LspWorkspaceUpdate> =
        async {
            let! wf, _ = context.LoadWorkspaceFolder(p.TextDocument.Uri)

            match wf |> Option.bind (workspaceFolderDocument AnyDocument p.TextDocument.Uri) with
            | None -> return None |> LspResult.success, LspWorkspaceUpdate.Empty
            | Some doc ->
                let! ct = Async.CancellationToken
                let! text = doc.GetTextAsync(ct) |> Async.AwaitTask
                let! root = doc.GetSyntaxRootAsync(ct) |> Async.AwaitTask

                let ranges =
                    p.Positions
                    |> Array.map (fun pos ->
                        let offset = Position.toRoslynPosition text.Lines pos

                        syntaxSpansAt root offset
                        |> toSelectionRange text.Lines
                        |> Option.defaultValue
                            { Range = { Start = pos; End = pos }
                              Parent = None })

                return ranges |> Some |> LspResult.success, LspWorkspaceUpdate.Empty
        }
