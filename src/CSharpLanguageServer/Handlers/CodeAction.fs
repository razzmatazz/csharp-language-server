namespace CSharpLanguageServer.Handlers

open System
open System.Collections.Generic
open System.Collections.Immutable
open System.IO
open System.Reflection
open System.Threading

open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.CodeActions
open Microsoft.CodeAnalysis.CodeRefactorings
open Microsoft.CodeAnalysis.CodeFixes
open Microsoft.CodeAnalysis.Text
open Ionide.LanguageServerProtocol.Server
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.JsonRpc
open Microsoft.Extensions.Logging

open CSharpLanguageServer.Logging
open CSharpLanguageServer.Roslyn.Conversions
open CSharpLanguageServer.Runtime.RequestScheduling
open CSharpLanguageServer.Util
open CSharpLanguageServer.Lsp.Workspace
open CSharpLanguageServer.Lsp.WorkspaceFolder
open CSharpLanguageServer.Types

type CSharpCodeActionResolutionData =
    { TextDocumentUri: string
      Range: Range }

[<RequireQualifiedAccess>]
module CodeAction =
    let private logger = Logging.getLoggerByName "CodeAction"

    let private instantiateRoslynProviders<'ProviderType> (isValidProvider: Type -> bool) =
        let assemblies =
            [ "Microsoft.CodeAnalysis.Features"
              "Microsoft.CodeAnalysis.CSharp.Features"
              "Microsoft.CodeAnalysis.Workspaces" ]
            |> Seq.map Assembly.Load
            |> Array.ofSeq

        let validType (t: Type) =
            (not (t.GetTypeInfo().IsInterface))
            && (not (t.GetTypeInfo().IsAbstract))
            && (not (t.GetTypeInfo().ContainsGenericParameters))

        let types =
            assemblies
            |> Seq.collect (fun a -> a.GetTypes())
            |> Seq.filter validType
            |> Seq.toArray

        let isProviderType (t: Type) = t.IsAssignableTo(typeof<'ProviderType>)

        let hasParameterlessConstructor (t: Type) =
            t.GetConstructor(Array.empty) |> isNull |> not

        types
        |> Seq.filter isProviderType
        |> Seq.filter hasParameterlessConstructor
        |> Seq.filter isValidProvider
        |> Seq.map Activator.CreateInstance
        |> Seq.filter (fun i -> i <> null)
        |> Seq.map (fun i -> i :?> 'ProviderType)
        |> Seq.toArray

    let private refactoringProviderInstances =
        instantiateRoslynProviders<CodeRefactoringProvider> (fun t ->
            ((string t)
             <> "Microsoft.CodeAnalysis.ChangeSignature.ChangeSignatureCodeRefactoringProvider"))

    let private codeFixProviderInstances =
        instantiateRoslynProviders<CodeFixProvider> (fun _ -> true)

    // TODO: refactor it. I think a long function in functional language is hard to read :)
    let private getRoslynCodeActions
        (doc: Document)
        (textSpan: TextSpan)
        (ct: CancellationToken)
        : Async<list<string * CodeActions.CodeAction>> =
        async {
            let roslynCodeActions = List<CodeActions.CodeAction>()
            let addCodeAction = Action<CodeActions.CodeAction>(roslynCodeActions.Add)
            let codeActionContext = CodeRefactoringContext(doc, textSpan, addCodeAction, ct)

            for refactoringProvider in refactoringProviderInstances do
                try
                    do!
                        refactoringProvider.ComputeRefactoringsAsync(codeActionContext)
                        |> Async.AwaitTask
                with ex ->
                    logger.LogError(ex, "cannot compute refactorings for {provider}", refactoringProvider)

            // register code fixes
            let! semanticModel = doc.GetSemanticModelAsync(ct) |> Async.AwaitTask

            let isDiagnosticsOnTextSpan (diag: Microsoft.CodeAnalysis.Diagnostic) =
                diag.Location.SourceSpan.IntersectsWith(textSpan)

            let relatedDiagnostics =
                semanticModel.GetDiagnostics(cancellationToken = ct)
                |> Seq.filter isDiagnosticsOnTextSpan
                |> List.ofSeq

            let diagnosticsBySpan =
                relatedDiagnostics |> Seq.groupBy (fun d -> d.Location.SourceSpan)

            for diagnosticSpan, diagnosticsWithSameSpan in diagnosticsBySpan do
                let addCodeFix =
                    Action<CodeActions.CodeAction, ImmutableArray<Microsoft.CodeAnalysis.Diagnostic>>(fun ca _ ->
                        roslynCodeActions.Add(ca))

                for codeFixProvider in codeFixProviderInstances do
                    let refactoringProviderOK (diag: Microsoft.CodeAnalysis.Diagnostic) =
                        let translatedDiagId diagId =
                            match diagId with
                            | "CS8019" -> "RemoveUnnecessaryImportsFixable"
                            | _ -> ""

                        codeFixProvider.FixableDiagnosticIds.Contains(diag.Id)
                        || codeFixProvider.FixableDiagnosticIds.Contains(translatedDiagId diag.Id)

                    let fixableDiagnostics = diagnosticsWithSameSpan |> Seq.filter refactoringProviderOK

                    if not (Seq.isEmpty fixableDiagnostics) then
                        let codeFixContext =
                            CodeFixContext(doc, diagnosticSpan, fixableDiagnostics.ToImmutableArray(), addCodeFix, ct)

                        try
                            do! codeFixProvider.RegisterCodeFixesAsync(codeFixContext) |> Async.AwaitTask
                        with ex ->
                            logger.LogError(ex, "error in RegisterCodeFixesAsync()")

            let unwrapRoslynCodeAction (ca: Microsoft.CodeAnalysis.CodeActions.CodeAction) =
                let nestedCAs = ca.NestedActions

                match nestedCAs.Length with
                | 0 -> [ ca.Title, ca ]
                | _ ->
                    nestedCAs
                    |> Seq.map (fun nestedCA -> sprintf "%s - %s" ca.Title nestedCA.Title, nestedCA)
                    |> List.ofSeq

            return roslynCodeActions |> Seq.collect unwrapRoslynCodeAction |> List.ofSeq
        }

    let asyncMaybeOnException op = async {
        try
            let! value = op ()
            return Some value
        with ex ->
            logger.LogWarning(ex, "Error in asyncMaybeOnException")
            return None
    }

    let lspCodeActionDetailsFromRoslynCA ca =
        let typeName = ca.GetType() |> string

        let isMove =
            [ "CodeAnalysis.CodeRefactorings.MoveType"
              "CodeAnalysis.MoveToNamespace"
              "CodeAnalysis.MoveStaticMembers" ]
            |> List.exists typeName.Contains

        if typeName.Contains("CodeAnalysis.AddImport") then
            Some CodeActionKind.QuickFix, Some true
        elif isMove then
            Some CodeActionKind.RefactorMove, None
        else
            None, None

    let roslynCodeActionToUnresolvedLspCodeAction
        caTitle
        (ca: Microsoft.CodeAnalysis.CodeActions.CodeAction)
        : CodeAction =
        let caKind, caIsPreferred = lspCodeActionDetailsFromRoslynCA ca

        { Title = caTitle
          Kind = caKind
          Diagnostics = None
          Edit = None
          Command = None
          Data = None
          IsPreferred = caIsPreferred
          Disabled = None
          Tags = None }

    let lspDocChangesFromSolutionDiff
        (ct: CancellationToken)
        (wf: LspWorkspaceFolder)
        (updatedSolution: Solution)
        (tryGetDocVersionByUri: string -> int option)
        (originatingDoc: Document)
        : Async<TextDocumentEdit list> =
        async {
            let originalSolution =
                match wf.Solution with
                | Loaded(_, solution) -> solution
                | _ -> failwith "lspDocChangesFromSolutionDiff: workspace folder is not in Loaded state"

            // make a list of changes
            let solutionProjectChanges =
                updatedSolution.GetChanges(originalSolution).GetProjectChanges()

            let docTextEdits = List<TextDocumentEdit>()

            let addedDocs =
                solutionProjectChanges |> Seq.collect (fun pc -> pc.GetAddedDocuments())

            for docId in addedDocs do
                let newDoc =
                    updatedSolution.GetDocument(docId)
                    |> nonNull "updatedSolution.GetDocument(docId)"

                let! newDocText = newDoc.GetTextAsync(ct) |> Async.AwaitTask

                let edit: TextEdit =
                    { Range =
                        { Start = { Line = 0u; Character = 0u }
                          End = { Line = 0u; Character = 0u } }
                      NewText = newDocText.ToString() }

                let newDocFilePathMaybe =
                    if
                        String.IsNullOrWhiteSpace(newDoc.FilePath)
                        || (not <| Path.IsPathRooted(newDoc.FilePath))
                    then
                        if String.IsNullOrWhiteSpace(originatingDoc.FilePath) then
                            None
                        else
                            let directory = Path.GetDirectoryName(originatingDoc.FilePath)
                            Path.Combine(directory, newDoc.Name) |> Some
                    else
                        Some newDoc.FilePath

                match newDocFilePathMaybe with
                | Some newDocFilePath ->
                    let newDocUri = workspaceFolderPathToUri newDocFilePath wf

                    let textEditDocument =
                        { Uri = newDocUri
                          Version = newDocUri |> tryGetDocVersionByUri }

                    docTextEdits.Add(
                        { TextDocument = textEditDocument
                          Edits = [| U3.C1 edit |] }
                    )
                | None -> ()

            let changedDocs =
                solutionProjectChanges |> Seq.collect (fun pc -> pc.GetChangedDocuments())

            for docId in changedDocs do
                let originalDoc = originalSolution.GetDocument(docId) |> Option.ofObj
                let updatedDoc = updatedSolution.GetDocument(docId) |> Option.ofObj

                match originalDoc, updatedDoc with
                | Some originalDoc, Some updatedDoc ->
                    let! originalDocText = originalDoc.GetTextAsync(ct) |> Async.AwaitTask
                    let! docChanges = updatedDoc.GetTextChangesAsync(originalDoc, ct) |> Async.AwaitTask

                    let diffEdits: U3<TextEdit, AnnotatedTextEdit, SnippetTextEdit> array =
                        docChanges
                        |> Seq.sortBy (fun c -> c.Span.Start)
                        |> Seq.map (TextEdit.fromTextChange originalDocText.Lines)
                        |> Seq.map U3.C1
                        |> Array.ofSeq

                    let originalDocUri = workspaceFolderPathToUri originalDoc.FilePath wf

                    let textEditDocument =
                        { Uri = originalDocUri
                          Version = originalDocUri |> tryGetDocVersionByUri }

                    docTextEdits.Add(
                        { TextDocument = textEditDocument
                          Edits = diffEdits }
                    )
                | _, _ -> ()

            return docTextEdits |> List.ofSeq
        }

    let roslynCodeActionToResolvedLspCodeAction
        (wf: LspWorkspaceFolder)
        tryGetDocVersionByUri
        (originatingDoc: Document)
        (ct: CancellationToken)
        (caTitle: string)
        (ca: CodeActions.CodeAction)
        : Async<CodeAction option> =
        async {
            let! maybeOps = asyncMaybeOnException (fun () -> ca.GetOperationsAsync(ct) |> Async.AwaitTask)

            match maybeOps with
            | None -> return None
            | Some ops ->
                let op = ops |> Seq.map (fun o -> o :?> ApplyChangesOperation) |> Seq.head

                let! docTextEdit =
                    lspDocChangesFromSolutionDiff ct wf op.ChangedSolution tryGetDocVersionByUri originatingDoc

                let edit: WorkspaceEdit =
                    { Changes = None
                      DocumentChanges = docTextEdit |> Seq.map U4.C1 |> Array.ofSeq |> Some
                      ChangeAnnotations = None }

                let caKind, caIsPreferred = lspCodeActionDetailsFromRoslynCA ca

                return
                    Some
                        { Title = caTitle
                          Kind = caKind
                          Diagnostics = None
                          Edit = Some edit
                          Command = None
                          Data = None
                          IsPreferred = caIsPreferred
                          Disabled = None
                          Tags = None }
        }

    let private dynamicRegistration (cc: ClientCapabilities) =
        cc.TextDocument
        |> Option.bind _.CodeAction
        |> Option.bind _.DynamicRegistration
        |> Option.defaultValue false

    let provider (cc: ClientCapabilities) : U2<bool, CodeActionOptions> option =
        let literalSupport =
            cc.TextDocument
            |> Option.bind _.CodeAction
            |> Option.bind _.CodeActionLiteralSupport

        match dynamicRegistration cc, literalSupport with
        | true, _ -> None
        | false, Some _ ->
            { CodeActionKinds = None
              ResolveProvider = Some true
              WorkDoneProgress = None
              Documentation = None }
            |> U2.C2
            |> Some
        | false, None -> true |> U2.C1 |> Some

    let registration (config: CSharpConfiguration) (cc: ClientCapabilities) : Registration option =
        match dynamicRegistration cc with
        | false -> None
        | true ->
            let registerOptions: CodeActionRegistrationOptions =
                { CodeActionKinds = None
                  ResolveProvider = Some true
                  WorkDoneProgress = None
                  Documentation = None
                  DocumentSelector = documentSelectorForCSharpAndRazorDocuments config |> Some }

            Some
                { Id = Guid.NewGuid() |> string
                  Method = "textDocument/codeAction"
                  RegisterOptions = registerOptions |> serialize |> Some }

    let handle
        (context: RequestContext)
        (p: CodeActionParams)
        : Async<LspResult<TextDocumentCodeActionResult option> * LspWorkspaceUpdate> =
        async {
            let! wf, _ = context.LoadWorkspaceFolder(p.TextDocument.Uri)

            let docForUri =
                wf |> Option.bind (workspaceFolderDocument AnyDocument p.TextDocument.Uri)

            match wf, docForUri with
            | Some wf, Some doc ->
                let! ct = Async.CancellationToken
                let! docText = doc.GetTextAsync(ct) |> Async.AwaitTask
                let textSpan = Range.toTextSpan docText.Lines p.Range

                let! roslynCodeActions = getRoslynCodeActions doc textSpan ct

                let clientSupportsCodeActionEditResolveWithEditAndData =
                    context.ClientCapabilities.TextDocument
                    |> Option.bind _.CodeAction
                    |> Option.bind _.ResolveSupport
                    |> Option.map (_.Properties >> Array.contains "edit")
                    |> Option.defaultValue false

                let! lspCodeActions =
                    match clientSupportsCodeActionEditResolveWithEditAndData with
                    | true -> async {
                        let toUnresolvedLspCodeAction (ca: string * Microsoft.CodeAnalysis.CodeActions.CodeAction) =
                            let caTitle, ca = ca
                            let lspCa = roslynCodeActionToUnresolvedLspCodeAction caTitle ca

                            let resolutionData: CSharpCodeActionResolutionData =
                                { TextDocumentUri = p.TextDocument.Uri
                                  Range = p.Range }

                            { lspCa with
                                Data = resolutionData |> serialize |> Some }

                        return roslynCodeActions |> Seq.map toUnresolvedLspCodeAction |> Array.ofSeq
                      }

                    | false -> async {
                        let tryGetDocVersionByUri uri =
                            let unescapedUri = wf |> workspaceFolderUriUnescape uri
                            wf |> workspaceFolderDocumentVersion unescapedUri

                        let results = List<CodeAction option>()

                        for caTitle, ca in roslynCodeActions do
                            let! maybeLspCa =
                                roslynCodeActionToResolvedLspCodeAction wf tryGetDocVersionByUri doc ct caTitle ca

                            results.Add(maybeLspCa)

                        return results |> Seq.choose id |> Array.ofSeq
                      }

                return
                    lspCodeActions
                    |> Seq.map U2<Command, CodeAction>.C2
                    |> Array.ofSeq
                    |> Some
                    |> LspResult.success,
                    LspWorkspaceUpdate.Empty

            | _, _ -> return None |> LspResult.success, LspWorkspaceUpdate.Empty
        }

    let resolve (context: RequestContext) (p: CodeAction) : Async<LspResult<CodeAction> * LspWorkspaceUpdate> = async {
        let resolutionData =
            p.Data |> Option.map deserialize<CSharpCodeActionResolutionData>

        let! wf, _ = context.LoadWorkspaceFolder(resolutionData.Value.TextDocumentUri)

        let docForUri =
            wf
            |> Option.bind (workspaceFolderDocument AnyDocument resolutionData.Value.TextDocumentUri)

        match wf, docForUri with
        | Some wf, Some doc ->
            let! ct = Async.CancellationToken
            let! docText = doc.GetTextAsync(ct) |> Async.AwaitTask
            let textSpan = Range.toTextSpan docText.Lines resolutionData.Value.Range

            let! roslynCodeActions = getRoslynCodeActions doc textSpan ct

            let selectedCodeAction =
                roslynCodeActions |> Seq.tryFind (fun (caTitle, _) -> caTitle = p.Title)

            let tryGetDocVersionByUri uri =
                let unescapedUri = wf |> workspaceFolderUriUnescape uri
                wf |> workspaceFolderDocumentVersion unescapedUri

            let toResolvedLspCodeAction =
                roslynCodeActionToResolvedLspCodeAction wf tryGetDocVersionByUri doc ct

            let! lspCodeAction =
                match selectedCodeAction with
                | Some(caTitle, ca) -> async {
                    let! resolvedCA = toResolvedLspCodeAction caTitle ca

                    if resolvedCA.IsNone then
                        logger.LogError("handleCodeActionResolve: could not resolve {action} - null", ca)

                    return resolvedCA.Value
                  }
                | None -> raise (Exception("no CodeAction resolved"))

            return lspCodeAction |> LspResult.success, LspWorkspaceUpdate.Empty

        | _, _ -> return raise (Exception(sprintf "no document for uri %s" resolutionData.Value.TextDocumentUri))
    }
