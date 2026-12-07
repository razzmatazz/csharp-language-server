namespace CSharpLanguageServer.Handlers

open System
open System.IO

open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.Text
open Microsoft.CodeAnalysis.CSharp
open Microsoft.CodeAnalysis.CSharp.Syntax
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.JsonRpc
open Ionide.LanguageServerProtocol.Server

open CSharpLanguageServer.Runtime.RequestScheduling
open CSharpLanguageServer.Roslyn.Conversions
open CSharpLanguageServer.Util
open CSharpLanguageServer.Lsp.Workspace
open CSharpLanguageServer.Lsp.WorkspaceFolder
open CSharpLanguageServer.Types

[<RequireQualifiedAccess>]
module DocumentSymbol =
    let private formatSymbol
        (sym: ISymbol)
        showAttributes
        (semanticModelMaybe: SemanticModel option)
        (posMaybe: int option)
        =
        match showAttributes, semanticModelMaybe, posMaybe with
        | true, Some semanticModel, Some pos -> sym.ToMinimalDisplayString(semanticModel, pos)
        | true, _, _ -> sym.ToDisplayString()
        | false, _, _ -> sym.Name

    let private getSymbolNameAndKind (semanticModel: SemanticModel option) (pos: int option) (symbol: ISymbol) =
        let showAttributes = true

        match symbol with
        | :? ILocalSymbol as ls -> (formatSymbol ls showAttributes semanticModel pos, SymbolKind.Variable)

        | :? IFieldSymbol as fs -> (formatSymbol fs showAttributes semanticModel pos, SymbolKind.Field)

        | :? IPropertySymbol as ps -> (formatSymbol ps showAttributes semanticModel pos, SymbolKind.Property)

        | :? IMethodSymbol as ms ->
            (formatSymbol ms showAttributes semanticModel pos,
             match ms.MethodKind with
             | MethodKind.Constructor -> SymbolKind.Constructor
             | MethodKind.StaticConstructor -> SymbolKind.Constructor
             | MethodKind.BuiltinOperator -> SymbolKind.Operator
             | MethodKind.UserDefinedOperator -> SymbolKind.Operator
             | MethodKind.Conversion -> SymbolKind.Operator
             | _ -> SymbolKind.Method)

        | :? ITypeSymbol as ts ->
            (formatSymbol ts showAttributes semanticModel pos,
             match ts.TypeKind with
             | TypeKind.Class -> SymbolKind.Class
             | TypeKind.Enum -> SymbolKind.Enum
             | TypeKind.Struct -> SymbolKind.Struct
             | TypeKind.Interface -> SymbolKind.Interface
             | TypeKind.Delegate -> SymbolKind.Class
             | TypeKind.Array -> SymbolKind.Array
             | TypeKind.TypeParameter -> SymbolKind.TypeParameter
             | _ -> SymbolKind.Class)

        | :? IEventSymbol as es -> (formatSymbol es showAttributes semanticModel pos, SymbolKind.Event)

        | :? INamespaceSymbol as ns ->

            (formatSymbol ns showAttributes semanticModel pos, SymbolKind.Namespace)

        | _ -> (symbol.ToString(), SymbolKind.File)

    let rec private flattenDocumentSymbol (node: DocumentSymbol) =
        let nodeWithNoChildren = { node with Children = None }

        let flattenedChildren =
            match node.Children with
            | None -> []
            | Some xs -> xs |> Seq.map flattenDocumentSymbol |> Seq.concat |> List.ofSeq

        nodeWithNoChildren :: flattenedChildren

    type private DocumentSymbolCollector(docText: SourceText, semanticModel: SemanticModel) =
        inherit CSharpSyntaxWalker(SyntaxWalkerDepth.Token)

        let mutable symbolStack = []

        let push (node: SyntaxNode) (nameSpan: TextSpan) =
            let symbol =
                semanticModel.GetDeclaredSymbol(node)
                |> nonNull "semanticModel.GetDeclaredSymbol(node)"

            let (fullSymbolName, symbolKind) =
                getSymbolNameAndKind (Some semanticModel) (Some nameSpan.Start) symbol

            let lspRange = Range.fromTextSpan docText.Lines node.FullSpan

            let selectionLspRange = Range.fromTextSpan docText.Lines nameSpan

            let symbolDetail =
                match symbolKind with
                | SymbolKind.Class -> None
                | SymbolKind.Struct -> None
                | _ -> Some fullSymbolName

            let displayStyle =
                SymbolDisplayFormat(
                    typeQualificationStyle = SymbolDisplayTypeQualificationStyle.NameOnly,
                    genericsOptions = SymbolDisplayGenericsOptions.IncludeTypeParameters,
                    memberOptions =
                        (SymbolDisplayMemberOptions.IncludeParameters
                         ||| SymbolDisplayMemberOptions.IncludeExplicitInterface),
                    parameterOptions =
                        (SymbolDisplayParameterOptions.IncludeParamsRefOut
                         ||| SymbolDisplayParameterOptions.IncludeExtensionThis
                         ||| SymbolDisplayParameterOptions.IncludeType
                         ||| SymbolDisplayParameterOptions.IncludeName
                         ||| SymbolDisplayParameterOptions.IncludeDefaultValue),
                    miscellaneousOptions = SymbolDisplayMiscellaneousOptions.UseSpecialTypes
                )

            let docSymbol =
                { Name = SymbolName.fromSymbol displayStyle symbol
                  Detail = symbolDetail
                  Kind = symbolKind
                  Range = lspRange
                  SelectionRange = selectionLspRange
                  Children = None
                  Tags = None
                  Deprecated = None }

            symbolStack <- docSymbol :: symbolStack

        let pop (_node: SyntaxNode) =
            let symbolStack' =
                match symbolStack with
                | [] -> failwith "symbolStack is empty"
                | [ _ ] -> []
                | top :: restPastTop ->
                    match restPastTop with
                    | [] -> failwith "restPastTop is empty"
                    | parent :: restPastParent ->
                        let parentWithTopAsChild =
                            let newChildren =
                                parent.Children
                                |> Option.defaultValue Array.empty
                                |> List.ofSeq
                                |> fun xs -> xs @ [ top ]
                                |> Array.ofSeq

                            { parent with
                                Children = Some newChildren }

                        let poppedSymbolStack = parentWithTopAsChild :: restPastParent

                        poppedSymbolStack

            symbolStack <- symbolStack'

        member __.Init(moduleName: string, docText: SourceText) =
            let fileRange =
                let lastLine = docText.Lines.Count - 1
                let lastLineSpan = docText.Lines.[lastLine]

                { Start = { Line = 0u; Character = 0u }
                  End =
                    { Line = uint32 lastLine
                      Character = uint32 (lastLineSpan.End - lastLineSpan.Start) } }

            let root: DocumentSymbol =
                { Name = moduleName
                  Detail = None
                  Kind = SymbolKind.File
                  Range = fileRange
                  SelectionRange = fileRange
                  Children = None
                  Tags = None
                  Deprecated = None }

            symbolStack <- [ root ]

        member __.GetDocumentSymbols(clientSupportsDocSymbolHierarchy: bool) =
            let root =
                match symbolStack with
                | [ root ] -> root
                | _ -> Exception("symbolStack is not a single node") |> raise

            if clientSupportsDocSymbolHierarchy then
                [| root |]
            else
                root |> flattenDocumentSymbol |> Array.ofSeq

        override __.VisitNamespaceDeclaration(node) =
            push node node.Name.Span
            base.VisitNamespaceDeclaration(node)
            pop node

        override __.VisitFileScopedNamespaceDeclaration(node) =
            push node node.Name.Span
            base.VisitFileScopedNamespaceDeclaration(node)
            pop node

        override __.VisitEnumDeclaration(node) =
            push node node.Identifier.Span
            base.VisitEnumDeclaration(node)
            pop node

        override __.VisitEnumMemberDeclaration(node) =
            push node node.Identifier.Span
            base.VisitEnumMemberDeclaration(node)
            pop node

        override __.VisitClassDeclaration(node) =
            push node node.Identifier.Span
            base.VisitClassDeclaration(node)
            pop node

        override __.VisitRecordDeclaration(node) =
            push node node.Identifier.Span
            base.VisitRecordDeclaration(node)
            pop node

        override __.VisitStructDeclaration(node) =
            push node node.Identifier.Span
            base.VisitStructDeclaration(node)
            pop node

        override __.VisitInterfaceDeclaration(node) =
            push node node.Identifier.Span
            base.VisitInterfaceDeclaration(node)
            pop node

        override __.VisitDelegateDeclaration(node) =
            push node node.Identifier.Span
            base.VisitDelegateDeclaration(node)
            pop node

        override __.VisitConstructorDeclaration(node) =
            push node node.Identifier.Span
            base.VisitConstructorDeclaration(node)
            pop node

        override __.VisitDestructorDeclaration(node) =
            push node node.Identifier.Span
            base.VisitDestructorDeclaration(node)
            pop node

        override __.VisitOperatorDeclaration(node) =
            push node node.OperatorToken.Span
            base.VisitOperatorDeclaration(node)
            pop node

        override __.VisitIndexerDeclaration(node) =
            push node node.ThisKeyword.Span
            base.VisitIndexerDeclaration(node)
            pop node

        override __.VisitConversionOperatorDeclaration(node) =
            push node node.Type.Span
            base.VisitConversionOperatorDeclaration(node)
            pop node

        override __.VisitMethodDeclaration(node) =
            push node node.Identifier.Span
            base.VisitMethodDeclaration(node)
            pop node

        override __.VisitPropertyDeclaration(node) =
            push node node.Identifier.Span
            base.VisitPropertyDeclaration(node)
            pop node

        override __.VisitVariableDeclarator(node) =
            let grandparent =
                node.Parent
                |> Option.ofObj
                |> Option.bind (fun node -> node.Parent |> Option.ofObj)
            // Only show field variables and ignore local variables
            if grandparent.IsSome && grandparent.Value :? FieldDeclarationSyntax then
                push node node.Identifier.Span
                base.VisitVariableDeclarator(node)
                pop node
            else
                base.VisitVariableDeclarator(node)

        override __.VisitEventDeclaration(node) =
            push node node.Identifier.Span
            base.VisitEventDeclaration(node)
            pop node

    let private dynamicRegistration (cc: ClientCapabilities) =
        cc.TextDocument
        |> Option.bind _.DocumentSymbol
        |> Option.bind _.DynamicRegistration
        |> Option.defaultValue false

    let provider (cc: ClientCapabilities) : U2<bool, DocumentSymbolOptions> option =
        match dynamicRegistration cc with
        | true -> None
        | false -> true |> U2.C1 |> Some

    let registration (config: CSharpConfiguration) (cc: ClientCapabilities) : Registration option =
        match dynamicRegistration cc with
        | false -> None
        | true ->
            let registerOptions: DocumentSymbolRegistrationOptions =
                { Label = None
                  WorkDoneProgress = None
                  DocumentSelector = documentSelectorForNavigableDocuments config |> Some }

            Some
                { Id = Guid.NewGuid() |> string
                  Method = "textDocument/documentSymbol"
                  RegisterOptions = registerOptions |> serialize |> Some }

    let handle
        (context: RequestContext)
        (p: DocumentSymbolParams)
        : Async<LspResult<U2<SymbolInformation[], DocumentSymbol[]> option> * LspWorkspaceUpdate> =
        async {
            let canEmitDocSymbolHierarchy =
                context.ClientCapabilities.TextDocument
                |> Option.bind _.DocumentSymbol
                |> Option.bind _.HierarchicalDocumentSymbolSupport
                |> Option.defaultValue false

            let! wf, _ = context.LoadWorkspaceFolder(p.TextDocument.Uri)

            let docForUri =
                wf |> Option.bind (workspaceFolderDocument AnyDocument p.TextDocument.Uri)

            match docForUri with
            | None -> return None |> LspResult.success, LspWorkspaceUpdate.Empty
            | Some doc ->
                let! ct = Async.CancellationToken
                let! semanticModel = doc.GetSemanticModelAsync(ct) |> Async.AwaitTask
                let! docText = doc.GetTextAsync(ct) |> Async.AwaitTask
                let! syntaxTree = doc.GetSyntaxTreeAsync(ct) |> Async.AwaitTask

                let collector = DocumentSymbolCollector(docText, semanticModel)
                // a document decompiled from metadata is named `$metadata$/assemblies/<assembly>/symbols/<type>.cs`
                collector.Init(Path.GetFileName doc.Name, docText)

                let! root = syntaxTree.GetRootAsync(ct) |> Async.AwaitTask
                collector.Visit(root)

                return
                    collector.GetDocumentSymbols(canEmitDocSymbolHierarchy)
                    |> U2.C2
                    |> Some
                    |> LspResult.success,
                    LspWorkspaceUpdate.Empty
        }
