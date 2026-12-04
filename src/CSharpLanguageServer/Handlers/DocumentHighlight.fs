namespace CSharpLanguageServer.Handlers

open System
open System.Collections.Immutable

open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.FindSymbols
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.JsonRpc
open Ionide.LanguageServerProtocol.Server

open CSharpLanguageServer.Runtime.RequestScheduling
open CSharpLanguageServer.Roslyn
open CSharpLanguageServer.Roslyn.Razor
open CSharpLanguageServer.Roslyn.Conversions
open CSharpLanguageServer.Roslyn.Solution
open CSharpLanguageServer.Lsp.Workspace
open CSharpLanguageServer.Lsp.WorkspaceFolder
open CSharpLanguageServer.Types

[<RequireQualifiedAccess>]
module DocumentHighlight =
    let private dynamicRegistration (cc: ClientCapabilities) =
        cc.TextDocument
        |> Option.bind _.DocumentHighlight
        |> Option.bind _.DynamicRegistration
        |> Option.defaultValue false

    let provider (cc: ClientCapabilities) : U2<bool, DocumentHighlightOptions> option =
        match dynamicRegistration cc with
        | true -> None
        | false -> Some(U2.C1 true)

    let registration (config: CSharpConfiguration) (cc: ClientCapabilities) : Registration option =
        match dynamicRegistration cc with
        | false -> None
        | true ->
            let registerOptions: DocumentHighlightRegistrationOptions =
                { DocumentSelector = documentSelectorForCSharpAndRazorDocuments config |> Some
                  WorkDoneProgress = None }

            Some
                { Id = Guid.NewGuid() |> string
                  Method = "textDocument/documentHighlight"
                  RegisterOptions = registerOptions |> serialize |> Some }

    let private shouldHighlight (symbol: ISymbol) =
        match symbol with
        | :? INamespaceSymbol -> false
        | _ -> true

    // We only need to find references in the file (not the whole workspace), so we don't use
    // context.FindSymbol & context.FindReferences here.
    let private getHighlights symbol (project: Project) (docMaybe: Document option) wfPathToUri (filePath: string) = async {
        let! ct = Async.CancellationToken

        let docSet: ImmutableHashSet<Document> option =
            docMaybe |> Option.map (fun doc -> ImmutableHashSet.Create(doc))

        let! refs =
            SymbolFinder.FindReferencesAsync(symbol, project.Solution, docSet |> Option.toObj, cancellationToken = ct)
            |> Async.AwaitTask

        let! def =
            SymbolFinder.FindSourceDefinitionAsync(symbol, project.Solution, cancellationToken = ct)
            |> Async.AwaitTask

        let locations =
            refs
            |> Seq.collect (fun r -> r.Locations)
            |> Seq.map (fun rl -> rl.Location)
            |> Seq.filter (fun l -> l.IsInSource && l.GetMappedLineSpan().Path = filePath)
            |> Seq.append (def |> Option.ofObj |> Option.toList |> Seq.collect (fun sym -> sym.Locations))

        // in a .cshtml, a tag helper's usages are its tags and attributes there
        let! razorUsages = solutionFindRazorTagHelperUsages project.Solution ((=) filePath) symbol

        let razorHighlights =
            razorUsages
            |> Seq.map (fun (_, span) ->
                { Range = Range.fromLinePositionSpan span
                  Kind = Some DocumentHighlightKind.Read })

        return
            locations
            |> Seq.choose (Location.fromRoslynLocation wfPathToUri)
            |> Seq.map (fun l ->
                { Range = l.Range
                  Kind = Some DocumentHighlightKind.Read })
            |> Seq.append razorHighlights
    }

    /// In `.cshtml` markup, an element's start and end tag names highlight each other.
    let private getMatchingTagHighlights (wf: LspWorkspaceFolder) (p: DocumentHighlightParams) = async {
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

            let! tagNames = razorMatchingTagNamesAt cshtmlDocument.Project cshtmlPath offset

            return
                tagNames
                |> Option.map (fun (startTag, endTag) ->
                    [| startTag; endTag |]
                    |> Array.map (fun span ->
                        { Range = Range.fromTextSpan text.Lines span
                          Kind = Some DocumentHighlightKind.Text }))
    }

    let handle
        (context: RequestContext)
        (p: DocumentHighlightParams)
        : Async<LspResult<DocumentHighlight[] option> * LspWorkspaceUpdate> =
        async {
            let! wf, _ = context.LoadWorkspaceFolder(p.TextDocument.Uri)

            match wf with
            | None -> return None |> LspResult.success, LspWorkspaceUpdate.Empty
            | Some wf ->
                let! symInfo = workspaceFolderDocumentSymbol AnyDocument p.TextDocument.Uri p.Position wf

                match symInfo with
                | None ->
                    let! tagHighlights = getMatchingTagHighlights wf p
                    return tagHighlights |> LspResult.success, LspWorkspaceUpdate.Empty

                | Some(symbol, project, docMaybe) ->
                    if shouldHighlight symbol then
                        let wfPathToUri path = workspaceFolderPathToUri path wf

                        let! highlights =
                            getHighlights
                                symbol
                                project
                                docMaybe
                                wfPathToUri
                                (workspaceFolderUriToPath p.TextDocument.Uri wf |> _.Value)

                        return highlights |> Seq.toArray |> Some |> LspResult.success, LspWorkspaceUpdate.Empty
                    else
                        return None |> LspResult.success, LspWorkspaceUpdate.Empty
        }
