namespace CSharpLanguageServer.Handlers

open System

open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.CSharp
open Microsoft.CodeAnalysis.CSharp.Syntax
open Microsoft.CodeAnalysis.Text
open Microsoft.CodeAnalysis.FindSymbols
open Ionide.LanguageServerProtocol.Server
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.JsonRpc

open CSharpLanguageServer.Runtime.RequestScheduling
open CSharpLanguageServer.Roslyn.Conversions
open CSharpLanguageServer.Lsp.Workspace
open CSharpLanguageServer.Lsp.WorkspaceFolder
open CSharpLanguageServer.Types

/// Collects the declarations that get a lens, from syntax alone: a semantic model needs the
/// project's compilation, which for the first file opened in a project means waiting seconds
/// for it.  `codeLens/resolve` finds each lens's symbol from its position.
type private DocumentSymbolCollectorForCodeLens() =
    inherit CSharpSyntaxWalker(SyntaxWalkerDepth.Token)

    let mutable collectedSymbols = []

    let collect (_node: SyntaxNode) (nameSpan: TextSpan) =
        collectedSymbols <- nameSpan :: collectedSymbols

    member __.GetSymbols() =
        collectedSymbols |> List.rev |> Array.ofList

    override __.VisitEnumDeclaration(node) =
        collect node node.Identifier.Span
        base.VisitEnumDeclaration(node)

    override __.VisitEnumMemberDeclaration(node) = collect node node.Identifier.Span

    override __.VisitClassDeclaration(node) =
        collect node node.Identifier.Span
        base.VisitClassDeclaration(node)

    override __.VisitRecordDeclaration(node) =
        collect node node.Identifier.Span
        base.VisitRecordDeclaration(node)

    override __.VisitStructDeclaration(node) =
        collect node node.Identifier.Span
        base.VisitStructDeclaration(node)

    override __.VisitInterfaceDeclaration(node) =
        collect node node.Identifier.Span
        base.VisitInterfaceDeclaration(node)

    override __.VisitDelegateDeclaration(node) = collect node node.Identifier.Span

    override __.VisitConstructorDeclaration(node) = collect node node.Identifier.Span

    override __.VisitDestructorDeclaration(node) = collect node node.Identifier.Span

    override __.VisitOperatorDeclaration(node) = collect node node.OperatorToken.Span

    override __.VisitIndexerDeclaration(node) = collect node node.ThisKeyword.Span

    override __.VisitConversionOperatorDeclaration(node) = collect node node.Type.Span

    override __.VisitMethodDeclaration(node) = collect node node.Identifier.Span

    override __.VisitPropertyDeclaration(node) = collect node node.Identifier.Span

    override __.VisitVariableDeclarator(node) =
        let grandparent =
            node.Parent
            |> Option.ofObj
            |> Option.bind (fun node -> node.Parent |> Option.ofObj)
        // Only show field variables and ignore local variables
        if grandparent.IsSome && grandparent.Value :? FieldDeclarationSyntax then
            collect node node.Identifier.Span

    override __.VisitEventDeclaration(node) = collect node node.Identifier.Span

[<RequireQualifiedAccess>]
module CodeLens =
    type CodeLensData =
        { DocumentUri: string
          Position: Position }

        static member Default =
            { DocumentUri = ""
              Position = { Line = 0u; Character = 0u } }

    let private dynamicRegistration (cc: ClientCapabilities) =
        cc.TextDocument
        |> Option.bind _.CodeLens
        |> Option.bind _.DynamicRegistration
        |> Option.defaultValue false

    let provider (cc: ClientCapabilities) : CodeLensOptions option =
        match dynamicRegistration cc with
        | true -> None
        | false ->
            Some
                { ResolveProvider = Some true
                  WorkDoneProgress = None }

    let registration (config: CSharpConfiguration) (cc: ClientCapabilities) : Registration option =
        match dynamicRegistration cc with
        | false -> None
        | true ->
            let registerOptions: CodeLensRegistrationOptions =
                { ResolveProvider = Some true
                  WorkDoneProgress = None
                  DocumentSelector = documentSelectorForCSharpAndRazorDocuments config |> Some }

            Some
                { Id = Guid.NewGuid() |> string
                  Method = "textDocument/codeLens"
                  RegisterOptions = registerOptions |> serialize |> Some }

    let handle
        (context: RequestContext)
        (p: CodeLensParams)
        : Async<LspResult<CodeLens[] option> * LspWorkspaceUpdate> =
        async {
            let! wf, _ = context.LoadWorkspaceFolder(p.TextDocument.Uri)

            let docForUri =
                wf |> Option.bind (workspaceFolderDocument AnyDocument p.TextDocument.Uri)

            match docForUri with
            | None -> return None |> LspResult.success, LspWorkspaceUpdate.Empty
            | Some doc ->
                let! ct = Async.CancellationToken
                let! syntaxTree = doc.GetSyntaxTreeAsync(ct) |> Async.AwaitTask
                let! docText = doc.GetTextAsync(ct) |> Async.AwaitTask

                let collector = DocumentSymbolCollectorForCodeLens()
                let! root = syntaxTree.GetRootAsync(ct) |> Async.AwaitTask
                collector.Visit(root)

                let makeCodeLens (nameSpan: TextSpan) : CodeLens =
                    let start = nameSpan.Start |> docText.Lines.GetLinePosition

                    let lensData: CodeLensData =
                        { DocumentUri = p.TextDocument.Uri
                          Position = start |> Position.fromLinePosition }

                    { Range = nameSpan |> Range.fromTextSpan docText.Lines
                      Command = None
                      Data = lensData |> serialize |> Some }

                let codeLens = collector.GetSymbols() |> Seq.map makeCodeLens

                return codeLens |> Array.ofSeq |> Some |> LspResult.success, LspWorkspaceUpdate.Empty
        }

    let resolve (context: RequestContext) (p: CodeLens) : Async<LspResult<CodeLens> * LspWorkspaceUpdate> = async {
        let! ct = Async.CancellationToken

        let lensData: CodeLensData =
            p.Data
            |> Option.map deserialize<CodeLensData>
            |> Option.bind Option.ofObj
            |> Option.defaultValue CodeLensData.Default

        let! wf, solution = lensData.DocumentUri |> context.LoadWorkspaceFolder

        match wf, solution with
        | Some wf, Some solution ->
            let! symInfo = workspaceFolderDocumentSymbol AnyDocument lensData.DocumentUri lensData.Position wf

            match symInfo with
            | None -> return p |> LspResult.success, LspWorkspaceUpdate.Empty
            | Some(symbol, _, _) ->
                let! refs =
                    SymbolFinder.FindReferencesAsync(symbol, solution, cancellationToken = ct)
                    |> Async.AwaitTask

                // FIXME: refNum is wrong. There are lots of false positive even if we distinct locations by
                // (l.SourceTree.FilePath, l.SourceSpan)
                let refNum =
                    refs
                    |> Seq.collect _.Locations
                    |> Seq.map _.Location
                    |> Seq.distinctBy (fun l -> (l.GetMappedLineSpan().Path, l.SourceSpan))
                    |> Seq.length

                let title = sprintf "%d Reference(s)" refNum

                let arg: ReferenceParams =
                    { TextDocument = { Uri = lensData.DocumentUri }
                      Position = lensData.Position
                      WorkDoneToken = None
                      PartialResultToken = None
                      Context = { IncludeDeclaration = true } }

                let command =
                    { Title = title
                      Command = "textDocument/references"
                      Arguments = Some [| arg |> serialize |]
                      Tooltip = None }

                return { p with Command = Some command } |> LspResult.success, LspWorkspaceUpdate.Empty

        | _, _ -> return p |> LspResult.success, LspWorkspaceUpdate.Empty
    }
