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
    /// The outline is built from syntax alone: a semantic model needs the project's
    /// compilation, which for the first file opened in a project means waiting seconds for it
    /// and the projects it references to compile.  Names and details follow what Roslyn's
    /// symbol display gave before; types are shown as written.
    let private text (node: SyntaxNode) =
        String.Join(" ", node.ToString().Split([| ' '; '\t'; '\r'; '\n' |], StringSplitOptions.RemoveEmptyEntries))

    let private typeParameters (typeParameterList: TypeParameterListSyntax | null) =
        match typeParameterList |> Option.ofObj with
        | Some list -> text list
        | None -> ""

    /// A type as written but without namespace qualifiers, as a symbol's name shows it:
    /// `System.Xml.XmlReader` is `XmlReader`, `List<System.String>` is `List<String>`.
    let rec private unqualified (t: TypeSyntax) : string =
        match t with
        | :? QualifiedNameSyntax as q -> unqualified q.Right
        | :? AliasQualifiedNameSyntax as a -> unqualified a.Name
        | :? GenericNameSyntax as g ->
            g.Identifier.Text
            + "<"
            + String.Join(", ", g.TypeArgumentList.Arguments |> Seq.map unqualified)
            + ">"
        | :? ArrayTypeSyntax as a -> unqualified a.ElementType + String.Concat(a.RankSpecifiers |> Seq.map text)
        | :? NullableTypeSyntax as n -> unqualified n.ElementType + "?"
        | :? PointerTypeSyntax as p -> unqualified p.ElementType + "*"
        | other -> text other

    let private parameter (typeText: TypeSyntax -> string) (p: ParameterSyntax) =
        let modifiers = p.Modifiers |> Seq.map _.Text |> List.ofSeq

        let typ =
            match p.Type |> Option.ofObj with
            | Some t -> [ typeText t ]
            | None -> []

        let defaultValue =
            match p.Default |> Option.ofObj with
            | Some d -> [ "="; text d.Value ]
            | None -> []

        String.Join(" ", modifiers @ typ @ [ p.Identifier.Text ] @ defaultValue)

    /// Parameters with their types unqualified, as in names (`detail = false`), or as written.
    let private parameters (detail: bool) (open': string) (close: string) (ps: SeparatedSyntaxList<ParameterSyntax>) =
        let typeText =
            match detail with
            | true -> fun (t: TypeSyntax) -> text t
            | false -> unqualified

        open' + String.Join(", ", ps |> Seq.map (parameter typeText)) + close

    let private explicitInterface (specifier: ExplicitInterfaceSpecifierSyntax | null) =
        match specifier |> Option.ofObj with
        | Some s -> text s.Name + "."
        | None -> ""

    /// The name of the type the node is declared in, e.g. `Inner<T>`: as a symbol's minimal
    /// display shows it from inside that type.
    let private containingTypeName (node: SyntaxNode) =
        node.Ancestors()
        |> Seq.tryPick (fun a ->
            match a with
            | :? TypeDeclarationSyntax as t -> Some(t.Identifier.Text + typeParameters t.TypeParameterList)
            | :? BaseTypeDeclarationSyntax as t -> Some t.Identifier.Text
            | _ -> None)
        |> Option.defaultValue ""

    let private qualified (node: SyntaxNode) (name: string) =
        match containingTypeName node with
        | "" -> name
        | container -> container + "." + name

    let private namespaceName (name: NameSyntax) =
        match name with
        | :? QualifiedNameSyntax as q -> q.Right.Identifier.Text
        | :? IdentifierNameSyntax as i -> i.Identifier.Text
        | other -> text other

    let private namespaceFullName (node: SyntaxNode) (name: NameSyntax) =
        node.AncestorsAndSelf()
        |> Seq.choose (fun a ->
            match a with
            | :? BaseNamespaceDeclarationSyntax as n -> Some(text n.Name)
            | _ -> None)
        |> Seq.rev
        |> fun names -> String.Join(".", names)

    /// Name, kind and detail of a declaration, as the outline shows them.
    let private describe (node: SyntaxNode) : (string * SymbolKind * string option) option =
        match node with
        | :? BaseNamespaceDeclarationSyntax as n ->
            Some(namespaceName n.Name, SymbolKind.Namespace, Some(namespaceFullName n n.Name))
        | :? EnumDeclarationSyntax as e -> Some(e.Identifier.Text, SymbolKind.Enum, Some(qualified e e.Identifier.Text))
        | :? InterfaceDeclarationSyntax as i ->
            let name = i.Identifier.Text + typeParameters i.TypeParameterList
            Some(name, SymbolKind.Interface, Some(qualified i name))
        | :? StructDeclarationSyntax as st ->
            Some(st.Identifier.Text + typeParameters st.TypeParameterList, SymbolKind.Struct, None)
        | :? RecordDeclarationSyntax as r ->
            let kind =
                match r.ClassOrStructKeyword.Text with
                | "struct" -> SymbolKind.Struct
                | _ -> SymbolKind.Class

            Some(r.Identifier.Text + typeParameters r.TypeParameterList, kind, None)
        | :? ClassDeclarationSyntax as c ->
            Some(c.Identifier.Text + typeParameters c.TypeParameterList, SymbolKind.Class, None)
        | :? DelegateDeclarationSyntax as d ->
            Some(d.Identifier.Text + typeParameters d.TypeParameterList, SymbolKind.Class, None)
        | :? EnumMemberDeclarationSyntax as m ->
            Some(m.Identifier.Text, SymbolKind.Field, Some(qualified m m.Identifier.Text))
        | :? MethodDeclarationSyntax as m ->
            let signature detail =
                explicitInterface m.ExplicitInterfaceSpecifier
                + m.Identifier.Text
                + typeParameters m.TypeParameterList
                + parameters detail "(" ")" m.ParameterList.Parameters

            Some(signature false, SymbolKind.Method, Some(text m.ReturnType + " " + qualified m (signature true)))
        | :? ConstructorDeclarationSyntax as c ->
            let signature detail =
                c.Identifier.Text + parameters detail "(" ")" c.ParameterList.Parameters

            Some(signature false, SymbolKind.Constructor, Some(qualified c (signature true)))
        | :? DestructorDeclarationSyntax as d ->
            let name = "~" + d.Identifier.Text + "()"
            Some(name, SymbolKind.Method, Some(qualified d name))
        | :? OperatorDeclarationSyntax as o ->
            let signature detail =
                "operator "
                + o.OperatorToken.Text
                + parameters detail "(" ")" o.ParameterList.Parameters

            Some(signature false, SymbolKind.Operator, Some(text o.ReturnType + " " + qualified o (signature true)))
        | :? ConversionOperatorDeclarationSyntax as c ->
            let signature detail =
                c.ImplicitOrExplicitKeyword.Text
                + " operator "
                + text c.Type
                + parameters detail "(" ")" c.ParameterList.Parameters

            Some(signature false, SymbolKind.Operator, Some(qualified c (signature true)))
        | :? IndexerDeclarationSyntax as i ->
            let signature detail =
                explicitInterface i.ExplicitInterfaceSpecifier
                + "this"
                + parameters detail "[" "]" i.ParameterList.Parameters

            Some(signature false, SymbolKind.Property, Some(text i.Type + " " + qualified i (signature true)))
        | :? PropertyDeclarationSyntax as p ->
            let name = explicitInterface p.ExplicitInterfaceSpecifier + p.Identifier.Text

            Some(name, SymbolKind.Property, Some(text p.Type + " " + qualified p name))
        | :? EventDeclarationSyntax as e ->
            let name = explicitInterface e.ExplicitInterfaceSpecifier + e.Identifier.Text
            Some(name, SymbolKind.Event, Some(text e.Type + " " + qualified e name))
        | :? VariableDeclaratorSyntax as v ->
            let typ =
                match v.Parent with
                | :? VariableDeclarationSyntax as d -> text d.Type + " "
                | _ -> ""

            Some(v.Identifier.Text, SymbolKind.Field, Some(typ + qualified v v.Identifier.Text))
        | _ -> None

    let rec private flattenDocumentSymbol (node: DocumentSymbol) =
        let nodeWithNoChildren = { node with Children = None }

        let flattenedChildren =
            match node.Children with
            | None -> []
            | Some xs -> xs |> Seq.map flattenDocumentSymbol |> Seq.concat |> List.ofSeq

        nodeWithNoChildren :: flattenedChildren

    type private DocumentSymbolCollector(docText: SourceText) =
        inherit CSharpSyntaxWalker(SyntaxWalkerDepth.Token)

        let mutable symbolStack = []

        let push (node: SyntaxNode) (nameSpan: TextSpan) =
            let name, symbolKind, symbolDetail =
                describe node
                |> Option.defaultValue (node.Kind().ToString(), SymbolKind.File, None)

            let docSymbol =
                { Name = name
                  Detail = symbolDetail
                  Kind = symbolKind
                  Range = Range.fromTextSpan docText.Lines node.FullSpan
                  SelectionRange = Range.fromTextSpan docText.Lines nameSpan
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
                let! docText = doc.GetTextAsync(ct) |> Async.AwaitTask
                let! syntaxTree = doc.GetSyntaxTreeAsync(ct) |> Async.AwaitTask

                let collector = DocumentSymbolCollector(docText)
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
