/// Access to the Razor compiler loaded in-process by Roslyn's analyzer loader (the SDK's
/// Razor source generator).  Its types are internal, so everything here goes through
/// reflection; nothing outside this module touches Razor types.
module CSharpLanguageServer.Roslyn.Razor

// GeneratorRunResult.HostOutputs is [Experimental] in Roslyn
#nowarn "57"

open System
open System.IO
open System.Reflection
open System.Threading
open System.Threading.Tasks

open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.Text

let private instanceFlags =
    BindingFlags.Instance ||| BindingFlags.Public ||| BindingFlags.NonPublic

let private getSourceGeneratorRunResultAsyncMethod =
    typeof<Project>.GetMethod("GetSourceGeneratorRunResultAsync", instanceFlags, [| typeof<CancellationToken> |])
    |> Option.ofObj
    |> Option.defaultWith (fun () -> failwith "Project.GetSourceGeneratorRunResultAsync was not found")

/// The Razor generator's `RazorGeneratorResult` host output for the project, if the project
/// runs the Razor source generator.
let private tryGetRazorGeneratorResult (project: Project) : Async<obj option> = async {
    let! ct = Async.CancellationToken

    let runResultTask =
        getSourceGeneratorRunResultAsyncMethod.Invoke(project, [| box ct |])
        |> unbox<ValueTask<GeneratorDriverRunResult>>

    let! runResult = runResultTask.AsTask() |> Async.AwaitTask

    return
        runResult
        |> Option.ofObj
        |> Option.bind (fun runResult ->
            runResult.Results
            |> Seq.tryPick (fun generatorResult ->
                match generatorResult.HostOutputs.TryGetValue "RazorGeneratorResult" with
                | true, razorResult -> Option.ofObj razorResult
                | _ -> None))
}

/// The hint name the Razor generator used for `cshtmlPath`, as the generator reports it.
let private tryGetRazorHintName (project: Project) (cshtmlPath: string) : Async<string option> = async {
    match! tryGetRazorGeneratorResult project with
    | None -> return None
    | Some razorResult ->
        let getHintNameMethod =
            razorResult.GetType().GetMethod("GetHintName", instanceFlags, [| typeof<string> |])
            |> Option.ofObj
            |> Option.defaultWith (fun () -> failwith "RazorGeneratorResult.GetHintName was not found")

        return
            getHintNameMethod.Invoke(razorResult, [| box cshtmlPath |])
            |> Option.ofObj
            |> Option.map string
}

/// A span of the `.cshtml` that the Razor generator copied verbatim into the generated C#.
type RazorSourceMapping =
    { OriginalSpan: TextSpan
      GeneratedSpan: TextSpan }

/// A parameterless `RazorCodeDocument` accessor, called `name`: an instance method on SDK 10
/// and later, an extension method in `RazorCodeDocumentExtensions` on SDK 9 (and for some
/// accessors on 11, whose instance methods take a flag).  `None` if neither exists.
let private tryFindCodeDocumentAccessor (name: string) (codeDocument: obj) : (unit -> obj) option =
    let codeDocumentType = codeDocument.GetType()

    match codeDocumentType.GetMethod(name, instanceFlags, Type.EmptyTypes) |> Option.ofObj with
    | Some instanceMethod -> Some(fun () -> instanceMethod.Invoke(codeDocument, [||]))
    | None ->
        codeDocumentType.Assembly.GetType(codeDocumentType.Namespace + ".RazorCodeDocumentExtensions")
        |> Option.ofObj
        |> Option.bind (fun extensionsType ->
            extensionsType.GetMethod(
                name,
                BindingFlags.Static ||| BindingFlags.Public ||| BindingFlags.NonPublic,
                [| codeDocumentType |]
            )
            |> Option.ofObj)
        |> Option.map (fun extensionMethod -> fun () -> extensionMethod.Invoke(null, [| codeDocument |]))

let private propertyCache =
    System.Collections.Concurrent.ConcurrentDictionary<struct (Type * string), PropertyInfo option>()

/// The property `name` on `t` or its nearest base type declaring it: Razor's syntax nodes
/// redeclare some properties in subclasses, which makes a plain GetProperty ambiguous.
let private tryFindProperty (t: Type) (name: string) : PropertyInfo option =
    propertyCache.GetOrAdd(
        struct (t, name),
        fun _ ->
            Seq.unfold (fun (t: Type | null) -> t |> Option.ofObj |> Option.map (fun t -> t, t.BaseType)) t
            |> Seq.tryPick (fun t -> t.GetProperty(name, instanceFlags ||| BindingFlags.DeclaredOnly) |> Option.ofObj)
    )

let private getPropertyValue (name: string) (o: obj) : obj =
    tryFindProperty (o.GetType()) name
    |> Option.defaultWith (fun () -> failwithf "%s.%s was not found" (o.GetType().Name) name)
    |> _.GetValue(o)

let private tryGetChild (name: string) (node: obj) : obj option =
    tryFindProperty (node.GetType()) name
    |> Option.bind (fun p -> p.GetValue node |> Option.ofObj)

let private toTextSpan (sourceSpan: obj) =
    TextSpan(
        sourceSpan |> getPropertyValue "AbsoluteIndex" |> unbox<int>,
        sourceSpan |> getPropertyValue "Length" |> unbox<int>
    )

/// The `RazorCodeDocument` for `cshtmlPath`, or `None` where the generator has none to give
/// (a file outside the project).
let private tryGetRazorCodeDocument (project: Project) (cshtmlPath: string) : Async<obj option> = async {
    match! tryGetRazorGeneratorResult project with
    | None -> return None
    | Some razorResult ->
        let getCodeDocumentMethod =
            razorResult.GetType().GetMethod("GetCodeDocument", instanceFlags, [| typeof<string> |])
            |> Option.ofObj
            |> Option.defaultWith (fun () -> failwith "RazorGeneratorResult.GetCodeDocument was not found")

        return getCodeDocumentMethod.Invoke(razorResult, [| box cshtmlPath |]) |> Option.ofObj
}

/// Source mappings between `cshtmlPath` and its generated C#, or `None` where the generator
/// has no code document to give (a file outside the project).
let private tryGetRazorSourceMappings (project: Project) (cshtmlPath: string) : Async<RazorSourceMapping list option> = async {
    match! tryGetRazorCodeDocument project cshtmlPath with
    | None -> return None
    | Some codeDocument ->
        let csharpDocument =
            codeDocument
            |> tryFindCodeDocumentAccessor "GetCSharpDocument"
            |> Option.defaultWith (fun () -> failwith "RazorCodeDocument.GetCSharpDocument was not found")
            |> (fun getCSharpDocument -> getCSharpDocument ())

        // SourceMappings until SDK 10.0.1xx, SourceMappingsSortedByOriginal from 10.0.3xx
        let mappingsProperty =
            [ "SourceMappingsSortedByOriginal"; "SourceMappings" ]
            |> List.tryPick (tryFindProperty (csharpDocument.GetType()))
            |> Option.defaultWith (fun () -> failwith "RazorCSharpDocument.SourceMappings was not found")

        let mappings =
            mappingsProperty.GetValue(csharpDocument) :?> System.Collections.IEnumerable
            |> Seq.cast<obj>
            |> Seq.map (fun mapping ->
                { OriginalSpan = mapping |> getPropertyValue "OriginalSpan" |> toTextSpan
                  GeneratedSpan = mapping |> getPropertyValue "GeneratedSpan" |> toTextSpan })
            |> List.ofSeq

        return Some mappings
}

/// What a span of a `.cshtml`'s Razor or HTML syntax is, for colouring; C# is coloured
/// through the generated document.
type RazorSyntaxClassification =
    | RazorTransition
    | RazorDirective
    | RazorComment
    | RazorTagHelperElement
    | RazorTagHelperAttribute
    | HtmlElement
    | HtmlAttribute
    /// The literal text of an attribute value, and its quotes
    | HtmlAttributeValue
    | HtmlComment

let private nodeSpan (node: obj) : TextSpan =
    match getPropertyValue "Span" node with
    | :? TextSpan as span -> span
    | span -> TextSpan(span |> getPropertyValue "Start" |> unbox<int>, span |> getPropertyValue "Length" |> unbox<int>)

let private childNodes (node: obj) : obj seq =
    let childNodesMethod =
        node.GetType().GetMethod("ChildNodes", instanceFlags, Type.EmptyTypes)
        |> Option.ofObj
        |> Option.defaultWith (fun () -> failwithf "%s.ChildNodes was not found" (node.GetType().Name))

    childNodesMethod.Invoke(node, [||]) :?> System.Collections.IEnumerable
    |> Seq.cast<obj>

/// The root of the code document's tag-helper-rewritten syntax tree.
let private getRazorSyntaxRoot (codeDocument: obj) : obj =
    // GetSyntaxTree is the tree after the tag helper rewrite until SDK 10.0.3xx and the one
    // before it from 10.0.4xx, which added GetTagHelperRewrittenSyntaxTree
    [ "GetTagHelperRewrittenSyntaxTree"; "GetSyntaxTree" ]
    |> List.tryPick (fun name -> tryFindCodeDocumentAccessor name codeDocument)
    |> Option.defaultWith (fun () -> failwith "RazorCodeDocument.GetSyntaxTree was not found")
    |> (fun getSyntaxTree -> getSyntaxTree ())
    |> getPropertyValue "Root"

/// Classifies the Razor syntax of `cshtmlPath` (transitions, directive keywords, Razor
/// comments, tag helper elements and bound attributes; not plain HTML), from the
/// generator's tag-helper-rewritten syntax tree; `None` where the generator has no code
/// document.
let tryGetRazorSyntaxClassifications
    (project: Project)
    (cshtmlPath: string)
    : Async<(TextSpan * RazorSyntaxClassification) list option> =
    async {
        match! tryGetRazorCodeDocument project cshtmlPath with
        | None -> return None
        | Some codeDocument ->
            let classified (classification: RazorSyntaxClassification) (spanOwner: obj) =
                let span = nodeSpan spanOwner
                if span.IsEmpty then [] else [ span, classification ]

            // Unbound attributes of a tag helper element are plain HTML attributes.
            let isBoundTagHelperAttribute (attribute: obj) =
                match
                    attribute
                    |> getPropertyValue "TagHelperAttributeInfo"
                    |> getPropertyValue "Bound"
                with
                | :? bool as bound -> bound
                | _ -> false

            // A tag helper element bound only through attributes (matched by a `*` rule) is
            // still a plain element.
            let isTagHelperElementTag (tag: obj) =
                tag
                |> getPropertyValue "Parent"
                |> getPropertyValue "TagHelperInfo"
                |> getPropertyValue "BindingResult"
                |> getPropertyValue "IsAttributeMatch"
                |> unbox<bool>
                |> not

            let rec classify (node: obj) : (TextSpan * RazorSyntaxClassification) list =
                let ofChildren () =
                    childNodes node |> Seq.collect classify |> List.ofSeq

                match node.GetType().Name with
                | "CSharpTransitionSyntax" -> classified RazorTransition node
                | "RazorCommentBlockSyntax" -> classified RazorComment node

                | "RazorDirectiveSyntax" ->
                    let body = getPropertyValue "Body" node

                    let keyword =
                        match tryFindProperty (body.GetType()) "Keyword" with
                        | Some keyword -> classified RazorDirective (keyword.GetValue body)
                        | None -> []

                    keyword @ ofChildren ()

                | "MarkupTagHelperStartTagSyntax"
                | "MarkupTagHelperEndTagSyntax" when isTagHelperElementTag node ->
                    classified RazorTagHelperElement (getPropertyValue "Name" node) @ ofChildren ()

                | "MarkupTagHelperAttributeSyntax"
                | "MarkupMinimizedTagHelperAttributeSyntax" when isBoundTagHelperAttribute node ->
                    classified RazorTagHelperAttribute (getPropertyValue "Name" node)
                    @ ofChildren ()

                | "MarkupStartTagSyntax"
                | "MarkupEndTagSyntax"
                | "MarkupTagHelperStartTagSyntax"
                | "MarkupTagHelperEndTagSyntax" ->
                    (tryGetChild "Name" node
                     |> Option.map (classified HtmlElement)
                     |> Option.defaultValue [])
                    @ ofChildren ()

                | "MarkupAttributeBlockSyntax"
                | "MarkupMinimizedAttributeBlockSyntax"
                | "MarkupTagHelperAttributeSyntax"
                | "MarkupMinimizedTagHelperAttributeSyntax" ->
                    let part name classification =
                        tryGetChild name node
                        |> Option.map (classified classification)
                        |> Option.defaultValue []

                    part "Name" HtmlAttribute
                    @ part "ValuePrefix" HtmlAttributeValue
                    @ ofChildren ()
                    @ part "ValueSuffix" HtmlAttributeValue

                | "MarkupLiteralAttributeValueSyntax" -> classified HtmlAttributeValue node
                | "MarkupCommentBlockSyntax" -> classified HtmlComment node

                | _ -> ofChildren ()

            return codeDocument |> getRazorSyntaxRoot |> classify |> Some
    }

/// The C# class a tag helper element stands for, or the property a bound tag helper
/// attribute sets (`TypeName` and `PropertyName` as metadata names).
type RazorTagHelperSymbol =
    { TypeName: string
      PropertyName: string option }

let private enumerate (o: obj) : obj seq =
    match o with
    | :? System.Collections.IEnumerable as items -> items |> Seq.cast<obj>
    | _ -> failwithf "%s is not enumerable" (o.GetType().Name)

/// Tag helper descriptors bound to a `MarkupTagHelperElementSyntax`: `Descriptors` until SDK
/// 10.0.1xx, `TagHelpers` from 10.0.3xx.
let private boundTagHelpers (element: obj) : obj seq =
    let bindingResult =
        element |> getPropertyValue "TagHelperInfo" |> getPropertyValue "BindingResult"

    [ "TagHelpers"; "Descriptors" ]
    |> List.tryPick (tryFindProperty (bindingResult.GetType()))
    |> Option.defaultWith (fun () -> failwith "TagHelperBinding.TagHelpers was not found")
    |> (fun tagHelpers -> tagHelpers.GetValue bindingResult |> enumerate)

/// A descriptor's or bound attribute's metadata value for `key`: where SDK 9 keeps what later
/// SDKs have properties for (type and property names).
let private tryGetMetadata (key: string) (descriptor: obj) : string option =
    descriptor
    |> getPropertyValue "Metadata"
    |> enumerate
    |> Seq.tryPick (fun pair ->
        match getPropertyValue "Key" pair with
        | :? string as k when k = key -> getPropertyValue "Value" pair |> Option.ofObj |> Option.map string
        | _ -> None)

let private stringProperty (name: string) (o: obj) : string option =
    tryFindProperty (o.GetType()) name
    |> Option.bind (fun p -> p.GetValue o |> Option.ofObj)
    |> Option.map string

/// The C# class of a tag helper descriptor: `TypeName` from SDK 10, the descriptor's name
/// (which is the type name for ITagHelper classes) on SDK 9.
let private tagHelperTypeName (descriptor: obj) : string =
    stringProperty "TypeName" descriptor
    |> Option.orElseWith (fun () -> tryGetMetadata "Common.TypeName" descriptor)
    |> Option.orElseWith (fun () -> stringProperty "Name" descriptor)
    |> Option.defaultWith (fun () -> failwith "TagHelperDescriptor.TypeName was not found")

/// The tag helper descriptor binding an element by its name, rather than only through `*`
/// rules matching on attributes.
let private isElementTagHelper (descriptor: obj) =
    descriptor
    |> getPropertyValue "TagMatchingRules"
    |> enumerate
    |> Seq.exists (fun rule -> stringProperty "TagName" rule <> Some "*")

let rec private enclosingTagHelperElement (node: obj) =
    match getPropertyValue "Parent" node |> Option.ofObj with
    | Some parent when parent.GetType().Name = "MarkupTagHelperElementSyntax" -> Some parent
    | Some parent -> enclosingTagHelperElement parent
    | None -> None

/// The tag helper classes a tag helper element's start or end tag stands for: those binding
/// the element by its name.
let private tagHelperTagSymbols (tag: obj) : RazorTagHelperSymbol list =
    enclosingTagHelperElement tag
    |> Option.map (fun element ->
        boundTagHelpers element
        |> Seq.filter isElementTagHelper
        |> Seq.map (fun descriptor ->
            { TypeName = tagHelperTypeName descriptor
              PropertyName = None })
        |> List.ofSeq)
    |> Option.defaultValue []

/// The tag helper properties a tag helper attribute is bound to.
let private tagHelperAttributeSymbols (attribute: obj) : RazorTagHelperSymbol list =
    // the node's own ToString is a debug description on SDK 9, not its text
    let attributeName =
        attribute
        |> getPropertyValue "TagHelperAttributeInfo"
        |> stringProperty "Name"
        |> Option.defaultValue ""

    let boundAttributeMatches (boundAttribute: obj) =
        stringProperty "Name" boundAttribute = Some attributeName
        || (stringProperty "IndexerNamePrefix" boundAttribute
            |> Option.exists (fun prefix -> prefix <> "" && attributeName.StartsWith prefix))

    enclosingTagHelperElement attribute
    |> Option.map (fun element ->
        boundTagHelpers element
        |> Seq.collect (fun descriptor ->
            descriptor
            |> getPropertyValue "BoundAttributes"
            |> enumerate
            |> Seq.filter boundAttributeMatches
            |> Seq.map (fun boundAttribute ->
                { TypeName = tagHelperTypeName descriptor
                  PropertyName =
                    stringProperty "PropertyName" boundAttribute
                    |> Option.orElseWith (fun () -> tryGetMetadata "Common.PropertyName" boundAttribute) }))
        |> List.ofSeq)
    |> Option.defaultValue []

/// The tag helper symbols a node stands for, with the span of its name: tag helper element
/// tags and bound tag helper attributes; empty for other nodes.
let private tagHelperNodeSymbols (node: obj) : (TextSpan * RazorTagHelperSymbol list) option =
    let named symbols =
        let span = getPropertyValue "Name" node |> nodeSpan
        if span.IsEmpty then None else Some(span, symbols)

    match node.GetType().Name with
    | "MarkupTagHelperStartTagSyntax"
    | "MarkupTagHelperEndTagSyntax" -> named (tagHelperTagSymbols node)
    | "MarkupTagHelperAttributeSyntax"
    | "MarkupMinimizedTagHelperAttributeSyntax" -> named (tagHelperAttributeSymbols node)
    | _ -> None

/// The C# symbol behind the tag helper element name or bound tag helper attribute name at
/// `offset` in `cshtmlPath`, with the name's span; `None` elsewhere.
let tryGetRazorTagHelperSymbolAt
    (project: Project)
    (cshtmlPath: string)
    (offset: int)
    : Async<(TextSpan * RazorTagHelperSymbol) option> =
    async {
        match! tryGetRazorCodeDocument project cshtmlPath with
        | None -> return None
        | Some codeDocument ->
            let covers (span: TextSpan) =
                span.Start <= offset && offset <= span.End

            let rec find (node: obj) : (TextSpan * RazorTagHelperSymbol) option =
                match tagHelperNodeSymbols node with
                | Some(nameSpan, symbols) when covers nameSpan ->
                    symbols |> List.tryHead |> Option.map (fun symbol -> nameSpan, symbol)
                | _ -> childNodes node |> Seq.filter (nodeSpan >> covers) |> Seq.tryPick find

            return codeDocument |> getRazorSyntaxRoot |> find
    }

/// A Razor directive as written in a `.cshtml`: `model` in `@model T`.
type RazorDirective =
    {
        Name: string
        /// The description Razor's own directive descriptor gives, where it has one
        Description: string option
    }

/// The directive whose keyword is at `offset` in `cshtmlPath`, with the keyword's span;
/// `None` elsewhere.
let tryGetRazorDirectiveAt
    (project: Project)
    (cshtmlPath: string)
    (offset: int)
    : Async<(TextSpan * RazorDirective) option> =
    async {
        match! tryGetRazorCodeDocument project cshtmlPath with
        | None -> return None
        | Some codeDocument ->
            let covers (span: TextSpan) =
                span.Start <= offset && offset <= span.End

            let directiveKeyword (directive: obj) =
                let body = getPropertyValue "Body" directive

                tryFindProperty (body.GetType()) "Keyword"
                |> Option.bind (fun keyword -> keyword.GetValue body |> Option.ofObj)

            let rec find (node: obj) : (TextSpan * RazorDirective) option =
                let keyword =
                    match node.GetType().Name with
                    | "RazorDirectiveSyntax" -> directiveKeyword node
                    | _ -> None

                match keyword with
                | Some keyword when covers (nodeSpan keyword) ->
                    let descriptor =
                        tryFindProperty (node.GetType()) "DirectiveDescriptor"
                        |> Option.bind (fun p -> p.GetValue node |> Option.ofObj)

                    Some(
                        nodeSpan keyword,
                        { Name =
                            descriptor
                            |> Option.bind (stringProperty "Directive")
                            |> Option.defaultWith (fun () -> string keyword)
                          Description = descriptor |> Option.bind (stringProperty "Description") }
                    )
                | _ -> childNodes node |> Seq.filter (nodeSpan >> covers) |> Seq.tryPick find

            return codeDocument |> getRazorSyntaxRoot |> find
    }

/// The spans in `cshtmlPath` naming `tagHelper`: the tags of elements bound to the class, or
/// the attributes bound to the property.
let findRazorTagHelperUsages
    (project: Project)
    (cshtmlPath: string)
    (tagHelper: RazorTagHelperSymbol)
    : Async<TextSpan list> =
    async {
        match! tryGetRazorCodeDocument project cshtmlPath with
        | None -> return []
        | Some codeDocument ->
            let rec find (node: obj) : TextSpan seq =
                match tagHelperNodeSymbols node with
                | Some(nameSpan, symbols) when List.contains tagHelper symbols ->
                    Seq.append [ nameSpan ] (childNodes node |> Seq.collect find)
                | _ -> childNodes node |> Seq.collect find

            return codeDocument |> getRazorSyntaxRoot |> find |> List.ofSeq
    }

/// An HTML or tag helper element in `.cshtml` markup.
type RazorMarkupElement =
    {
        Name: string
        /// From the start tag's `<` to the end tag's `>`, or the start tag's without an end tag
        Span: TextSpan
        StartTagSpan: TextSpan
        StartTagNameSpan: TextSpan
        EndTagNameSpan: TextSpan option
        /// Written `<name ... />`
        IsSelfClosing: bool
        /// The start tag's `>` is there; an element still being typed may lack it
        IsStartTagClosed: bool
    }

/// A token that is there in the text: not null, and not an empty one the parser put in for
/// a missing token.
let private isPresentToken (token: obj option) =
    token
    |> Option.bind (stringProperty "Content")
    |> Option.exists (fun content -> content <> "")

let private isMarkupElement (node: obj) =
    match node.GetType().Name with
    | "MarkupElementSyntax"
    | "MarkupTagHelperElementSyntax" -> true
    | _ -> false

let private toMarkupElement (element: obj) : RazorMarkupElement option =
    let tagName (tag: obj) =
        tryGetChild "Name" tag
        |> Option.filter (Some >> isPresentToken)
        |> Option.map (fun name -> nodeSpan name, stringProperty "Content" name |> Option.defaultValue "")

    match tryGetChild "StartTag" element with
    | None -> None
    | Some startTag ->
        tagName startTag
        |> Option.map (fun (startTagNameSpan, name) ->
            let endTagName = tryGetChild "EndTag" element |> Option.bind tagName

            { Name = name
              Span = nodeSpan element
              StartTagSpan = nodeSpan startTag
              StartTagNameSpan = startTagNameSpan
              EndTagNameSpan = endTagName |> Option.map fst
              IsSelfClosing = tryGetChild "ForwardSlash" startTag |> isPresentToken
              IsStartTagClosed = tryGetChild "CloseAngle" startTag |> isPresentToken })

/// The HTML and tag helper elements in `cshtmlPath`, outermost first; `None` where the
/// generator has no code document.
let tryGetRazorMarkupElements (project: Project) (cshtmlPath: string) : Async<RazorMarkupElement list option> = async {
    match! tryGetRazorCodeDocument project cshtmlPath with
    | None -> return None
    | Some codeDocument ->
        let rec find (node: obj) : RazorMarkupElement seq =
            let own =
                if isMarkupElement node then
                    toMarkupElement node |> Option.toList
                else
                    []

            Seq.append own (childNodes node |> Seq.collect find)

        return codeDocument |> getRazorSyntaxRoot |> find |> List.ofSeq |> Some
}

/// The start and end tag names of the element whose start or end tag name is at `offset` in
/// `cshtmlPath`; `None` elsewhere, and for elements without an end tag.
let tryGetRazorMatchingTagNamesAt
    (project: Project)
    (cshtmlPath: string)
    (offset: int)
    : Async<(TextSpan * TextSpan) option> =
    async {
        let covers (span: TextSpan) =
            span.Start <= offset && offset <= span.End

        let! elements = tryGetRazorMarkupElements project cshtmlPath

        return
            elements
            |> Option.defaultValue []
            |> List.choose (fun e -> e.EndTagNameSpan |> Option.map (fun endTag -> e.StartTagNameSpan, endTag))
            |> List.filter (fun (startTag, endTag) -> covers startTag || covers endTag)
            |> List.tryLast
    }

/// A name in `.cshtml` markup.
type RazorMarkupName =
    | RazorElementName of elementName: string
    /// An attribute's name, in a start tag of `elementName`
    | RazorAttributeName of elementName: string

let private isStartTag (node: obj) =
    match node.GetType().Name with
    | "MarkupStartTagSyntax"
    | "MarkupTagHelperStartTagSyntax" -> true
    | _ -> false

let rec private enclosingStartTag (node: obj) =
    match getPropertyValue "Parent" node |> Option.ofObj with
    | Some parent when isStartTag parent -> Some parent
    | Some parent -> enclosingStartTag parent
    | None -> None

/// The element or attribute name at `offset` in `cshtmlPath`'s markup, with its span; `None`
/// elsewhere.  Attribute names are left to the caller to read from the text.
let tryGetRazorMarkupNameAt
    (project: Project)
    (cshtmlPath: string)
    (offset: int)
    : Async<(TextSpan * RazorMarkupName) option> =
    async {
        match! tryGetRazorCodeDocument project cshtmlPath with
        | None -> return None
        | Some codeDocument ->
            let covers (span: TextSpan) =
                not span.IsEmpty && span.Start <= offset && offset <= span.End

            let tagName (tag: obj) =
                tryGetChild "Name" tag
                |> Option.bind (stringProperty "Content")
                |> Option.defaultValue ""

            let nameAt (node: obj) =
                match node.GetType().Name with
                | "MarkupStartTagSyntax"
                | "MarkupEndTagSyntax"
                | "MarkupTagHelperStartTagSyntax"
                | "MarkupTagHelperEndTagSyntax" ->
                    tryGetChild "Name" node
                    |> Option.map nodeSpan
                    |> Option.filter covers
                    |> Option.map (fun span -> span, RazorElementName(tagName node))
                | "MarkupAttributeBlockSyntax"
                | "MarkupMinimizedAttributeBlockSyntax"
                | "MarkupTagHelperAttributeSyntax"
                | "MarkupMinimizedTagHelperAttributeSyntax" ->
                    tryGetChild "Name" node
                    |> Option.map nodeSpan
                    |> Option.filter covers
                    |> Option.bind (fun span ->
                        enclosingStartTag node
                        |> Option.map (fun tag -> span, RazorAttributeName(tagName tag)))
                | _ -> None

            let rec find (node: obj) =
                match nameAt node with
                | Some found -> Some found
                | None ->
                    childNodes node
                    |> Seq.filter (fun child ->
                        let span = nodeSpan child
                        span.Start <= offset && offset <= span.End)
                    |> Seq.tryPick find

            return codeDocument |> getRazorSyntaxRoot |> find
    }

/// What a foldable span of a `.cshtml` is.
type RazorFoldingKind =
    | RazorFoldingElement
    | RazorFoldingCodeBlock
    | RazorFoldingComment

/// The spans of `cshtmlPath` worth folding: elements, `@{ }` blocks, directives with a body
/// (`@section`, `@functions`) and comments.  `None` where the generator has no code document.
let tryGetRazorFoldingSpans (project: Project) (cshtmlPath: string) : Async<(TextSpan * RazorFoldingKind) list option> = async {
    match! tryGetRazorCodeDocument project cshtmlPath with
    | None -> return None
    | Some codeDocument ->
        let rec find (node: obj) : (TextSpan * RazorFoldingKind) seq =
            let own =
                match node.GetType().Name with
                | "MarkupElementSyntax"
                | "MarkupTagHelperElementSyntax" -> [ nodeSpan node, RazorFoldingElement ]
                | "CSharpStatementSyntax"
                | "RazorDirectiveSyntax" -> [ nodeSpan node, RazorFoldingCodeBlock ]
                | "RazorCommentBlockSyntax"
                | "MarkupCommentBlockSyntax" -> [ nodeSpan node, RazorFoldingComment ]
                | _ -> []

            Seq.append own (childNodes node |> Seq.collect find)

        return codeDocument |> getRazorSyntaxRoot |> find |> List.ofSeq |> Some
}

/// A tag helper attribute that can be written on an element: a bound attribute's name, or
/// the prefix of an indexer like `asp-route-` (`IsPrefix`).
type RazorTagHelperAttributeInScope =
    { Name: string
      IsPrefix: bool
      PropertyName: string option }

/// A tag helper in scope of a `.cshtml`: its class, the element names its rules match (`*`
/// for any element), and the attributes it binds.
type RazorTagHelperInScope =
    { TypeName: string
      TagNames: string list
      Attributes: RazorTagHelperAttributeInScope list }

/// The tag helpers in scope of `cshtmlPath` (after `@addTagHelper`, `@removeTagHelper` and the
/// `_ViewImports.cshtml` chain), with the `@tagHelperPrefix` its tags need; `None` where the
/// generator has no code document.
let tryGetRazorTagHelpersInScope
    (project: Project)
    (cshtmlPath: string)
    : Async<(string * RazorTagHelperInScope list) option> =
    async {
        match! tryGetRazorCodeDocument project cshtmlPath with
        | None -> return None
        | Some codeDocument ->
            match tryFindCodeDocumentAccessor "GetTagHelperContext" codeDocument with
            | None -> return failwith "RazorCodeDocument.GetTagHelperContext was not found"
            | Some getTagHelperContext ->
                match getTagHelperContext () |> Option.ofObj with
                | None -> return Some("", [])
                | Some tagHelperContext ->
                    let prefix = stringProperty "Prefix" tagHelperContext |> Option.defaultValue ""

                    let attributesOf (boundAttribute: obj) =
                        let propertyName =
                            stringProperty "PropertyName" boundAttribute
                            |> Option.orElseWith (fun () -> tryGetMetadata "Common.PropertyName" boundAttribute)

                        [ stringProperty "Name" boundAttribute
                          |> Option.map (fun name ->
                              { Name = name
                                IsPrefix = false
                                PropertyName = propertyName })
                          stringProperty "IndexerNamePrefix" boundAttribute
                          |> Option.filter ((<>) "")
                          |> Option.map (fun indexerPrefix ->
                              { Name = indexerPrefix
                                IsPrefix = true
                                PropertyName = propertyName }) ]
                        |> List.choose id

                    // ImmutableArray until SDK 10.0.1xx, TagHelperCollection from 10.0.3xx
                    let tagHelpers =
                        tagHelperContext
                        |> getPropertyValue "TagHelpers"
                        |> enumerate
                        |> Seq.map (fun descriptor ->
                            { TypeName = tagHelperTypeName descriptor
                              TagNames =
                                descriptor
                                |> getPropertyValue "TagMatchingRules"
                                |> enumerate
                                |> Seq.choose (stringProperty "TagName")
                                |> Seq.distinct
                                |> List.ofSeq
                              Attributes =
                                descriptor
                                |> getPropertyValue "BoundAttributes"
                                |> enumerate
                                |> Seq.collect attributesOf
                                |> List.ofSeq })
                        |> List.ofSeq

                    return Some(prefix, tagHelpers)
    }

let private symbolMetadataNameFormat =
    SymbolDisplayFormat.FullyQualifiedFormat.WithGlobalNamespaceStyle(SymbolDisplayGlobalNamespaceStyle.Omitted)

/// `symbol` as a tag helper: an `ITagHelper` class, or a property of one.
let tryRazorTagHelperSymbolOf (symbol: ISymbol) : RazorTagHelperSymbol option =
    let isTagHelperClass (typeSymbol: INamedTypeSymbol) =
        typeSymbol.AllInterfaces
        |> Seq.exists (fun i ->
            i.Name = "ITagHelper"
            && i.ContainingNamespace.ToDisplayString() = "Microsoft.AspNetCore.Razor.TagHelpers")

    match symbol with
    | :? INamedTypeSymbol as typeSymbol when isTagHelperClass typeSymbol ->
        Some
            { TypeName = typeSymbol.ToDisplayString symbolMetadataNameFormat
              PropertyName = None }
    | :? IPropertySymbol as propertySymbol when isTagHelperClass propertySymbol.ContainingType ->
        Some
            { TypeName = propertySymbol.ContainingType.ToDisplayString symbolMetadataNameFormat
              PropertyName = Some propertySymbol.Name }
    | _ -> None

/// Of the spans that cover `offset`, the one to map through: a span's end counts as
/// covered, so a cursor just after `@Model.Out` maps, but a span the offset is inside
/// wins over one it ends, and then the narrowest.
let private tryPickCoveringSpan (spanOf: 'a -> TextSpan) (offset: int) (candidates: 'a seq) : 'a option =
    candidates
    |> Seq.filter (fun c -> (spanOf c).Start <= offset && offset <= (spanOf c).End)
    |> Seq.sortBy (fun c -> (if (spanOf c).Contains offset then 0 else 1), (spanOf c).Length)
    |> Seq.tryHead

/// A function mapping an offset in `cshtmlPath` to the generated C#, through the code
/// document's source mappings; it maps nothing where the generator has no code document.
let getRazorOffsetMapper (project: Project) (cshtmlPath: string) : Async<int -> int option> = async {
    match! tryGetRazorSourceMappings project cshtmlPath with
    | Some mappings ->
        return
            fun cshtmlOffset ->
                mappings
                |> tryPickCoveringSpan _.OriginalSpan cshtmlOffset
                |> Option.map (fun m -> m.GeneratedSpan.Start + (cshtmlOffset - m.OriginalSpan.Start))

    | None -> return fun _ -> None
}

/// A function mapping a span of the generated C# back to `cshtmlPath`, for spans that lie
/// within a source mapping; `None` where the generator has no code document.
let tryGetRazorGeneratedSpanMapper
    (project: Project)
    (cshtmlPath: string)
    : Async<(TextSpan -> TextSpan option) option> =
    async {
        match! tryGetRazorSourceMappings project cshtmlPath with
        | None -> return None
        | Some mappings ->
            return
                Some(fun generatedSpan ->
                    mappings
                    |> List.tryFind (fun m -> m.GeneratedSpan.Contains generatedSpan)
                    |> Option.map (fun m ->
                        TextSpan(
                            m.OriginalSpan.Start + (generatedSpan.Start - m.GeneratedSpan.Start),
                            generatedSpan.Length
                        )))
    }

/// The source-generated document the Razor generator produced for `cshtmlPath`, found by
/// the hint name the generator reports for it.
let tryGetRazorGeneratedDocument (project: Project) (cshtmlPath: string) : Async<SourceGeneratedDocument option> = async {
    let! ct = Async.CancellationToken

    let! hintName = tryGetRazorHintName project cshtmlPath

    let! generatedDocs = project.GetSourceGeneratedDocumentsAsync(ct).AsTask() |> Async.AwaitTask

    return
        hintName
        |> Option.bind (fun hintName -> generatedDocs |> Seq.tryFind (fun d -> d.HintName = hintName))
}

/// The spans of the Razor syntax nodes in `cshtmlPath` that `offset` is in (markup elements,
/// tags, attributes, Razor comments and blocks), innermost first; `None` where the generator
/// has no code document.
let tryGetRazorSyntaxSpansAt (project: Project) (cshtmlPath: string) (offset: int) : Async<TextSpan list option> = async {
    match! tryGetRazorCodeDocument project cshtmlPath with
    | None -> return None
    | Some codeDocument ->
        let rec descend (node: obj) : TextSpan list =
            // an attribute's span starts with the whitespace before its name
            let span =
                match node.GetType().Name with
                | "MarkupAttributeBlockSyntax"
                | "MarkupMinimizedAttributeBlockSyntax"
                | "MarkupTagHelperAttributeSyntax"
                | "MarkupMinimizedTagHelperAttributeSyntax" ->
                    match tryGetChild "Name" node with
                    | Some name -> TextSpan.FromBounds((nodeSpan name).Start, (nodeSpan node).End)
                    | None -> nodeSpan node
                | _ -> nodeSpan node

            let inner =
                childNodes node
                |> Seq.tryFind (fun child -> (nodeSpan child).Contains offset)
                |> Option.map descend
                |> Option.defaultValue []

            inner @ [ span ]

        return codeDocument |> getRazorSyntaxRoot |> descend |> Some
}
