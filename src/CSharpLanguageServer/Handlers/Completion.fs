namespace CSharpLanguageServer.Handlers

open System
open System.Reflection
open System.Text.Json
open System.Text.Json.Nodes

open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.CSharp.Syntax
open Microsoft.CodeAnalysis.Text
open Microsoft.Extensions.Caching.Memory
open Ionide.LanguageServerProtocol.Server
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.JsonRpc
open Microsoft.Extensions.Logging

open CSharpLanguageServer
open CSharpLanguageServer.Runtime.RequestScheduling
open CSharpLanguageServer.Util
open CSharpLanguageServer.Roslyn.Conversions
open CSharpLanguageServer.Roslyn
open CSharpLanguageServer.Roslyn.Razor
open CSharpLanguageServer.Roslyn.Solution
open CSharpLanguageServer.Logging
open CSharpLanguageServer.Lsp.Workspace
open CSharpLanguageServer.Lsp.WorkspaceFolder
open CSharpLanguageServer.Roslyn.Conversions
open CSharpLanguageServer.Types
open CSharpLanguageServer.Util

[<RequireQualifiedAccess>]
module Completion =
    let private logger = Logging.getLoggerByName "Completion"

    let private completionItemMemoryCache = new MemoryCache(new MemoryCacheOptions())

    let private completionItemMemoryCacheSet (cacheItemId: string) roslynDoc roslynCompletionItem =
        completionItemMemoryCache.Set<Microsoft.CodeAnalysis.Document * Microsoft.CodeAnalysis.Completion.CompletionItem>(
            key = cacheItemId,
            value = (roslynDoc, roslynCompletionItem),
            absoluteExpiration = DateTimeOffset.Now.AddMinutes(5)
        )
        |> ignore

    let private completionItemMemoryCacheGet
        (cacheItemId: string)
        : option<Microsoft.CodeAnalysis.Document * Microsoft.CodeAnalysis.Completion.CompletionItem> =
        let mutable value = Unchecked.defaultof<obj>

        if completionItemMemoryCache.TryGetValue(cacheItemId, &value) then
            Some(value :?> Microsoft.CodeAnalysis.Document * Microsoft.CodeAnalysis.Completion.CompletionItem)
        else
            None

    // the tag Roslyn puts on the values it offers of the type the position expects
    let private roslynTargetTypeMatchTag: string =
        typeof<Microsoft.CodeAnalysis.Tags.WellKnownTags>
        |> _.GetField("TargetTypeMatch", BindingFlags.Static ||| BindingFlags.NonPublic)
        |> nonNull "Microsoft.CodeAnalysis.Tags.WellKnownTags.TargetTypeMatch"
        |> _.GetValue(null)
        |> string

    let emptyRoslynOptionSet: Microsoft.CodeAnalysis.Options.OptionSet =
        let osEmptyOptionSetField =
            typeof<Microsoft.CodeAnalysis.Options.OptionSet>
            |> _.GetField("Empty", BindingFlags.Static ||| BindingFlags.NonPublic)
            |> nonNull "Microsoft.CodeAnalysis.Options.OptionSet.Empty"

        osEmptyOptionSetField.GetValue(null)
        |> nonNull "Microsoft.CodeAnalysis.Options.OptionSet.Empty"
        :?> Microsoft.CodeAnalysis.Options.OptionSet

    /// the type reflects on internal class Microsoft.CodeAnalysis.Completion.CompletionOptions
    /// see https://github.com/dotnet/roslyn/blob/main/src/Features/Core/Portable/Completion/CompletionOptions.cs
    type RoslynCompletionOptions =
        { Object: obj
          CompletionOptionsType: Type }

        member rco.WithBool(optionName: string, optionValue: bool) =
            let cloneCompletionOptionsMI =
                rco.CompletionOptionsType.GetMethod("<Clone>$")
                |> nonNull "rco.CompletionOptionsType.GetMethod('<Clone>$')"

            let updatedCompletionOptions = cloneCompletionOptionsMI.Invoke(rco.Object, null)

            let newCo =
                rco.CompletionOptionsType.GetProperty(optionName)
                |> nonNull (sprintf "rco.CompletionOptionsType.GetProperty('%s')" optionName)

            newCo.SetValue(updatedCompletionOptions, optionValue)

            { rco with
                Object = updatedCompletionOptions }

        static member Default() =
            let featuresAssembly = Assembly.Load("Microsoft.CodeAnalysis.Features")

            let coType =
                featuresAssembly.GetType("Microsoft.CodeAnalysis.Completion.CompletionOptions")
                |> nonNull "GetType('Microsoft.CodeAnalysis.Completion.CompletionOptions')"

            let defaultCo: obj =
                coType.GetField("Default")
                |> nonNull "Microsoft.CodeAnalysis.Completion.CompletionOptions.Default"
                |> _.GetValue(null)

            { Object = defaultCo
              CompletionOptionsType = coType }

    type RoslynCompletionServiceWrapper(service: Microsoft.CodeAnalysis.Completion.CompletionService) =
        member __.GetCompletionsAsync
            (doc, position, completionOptions, completionTrigger, ct)
            : Async<Microsoft.CodeAnalysis.Completion.CompletionList> =
            let completionServiceType = service.GetType()

            let getCompletionsAsync7MI =
                completionServiceType.GetMethods(BindingFlags.Instance ||| BindingFlags.NonPublic)
                |> Seq.filter (fun mi -> mi.Name = "GetCompletionsAsync" && mi.GetParameters().Length = 7)
                |> Seq.head

            let parameters: obj array =
                [| doc
                   position
                   completionOptions.Object
                   emptyRoslynOptionSet
                   completionTrigger
                   (null: obj)
                   ct |]

            let result =
                getCompletionsAsync7MI.Invoke(service, parameters)
                |> nonNull "result of getCompletionsAsync7MI"

            (result :?> System.Threading.Tasks.Task<Microsoft.CodeAnalysis.Completion.CompletionList>)
            |> Async.AwaitTask

        member __.ShouldTriggerCompletion(sourceText, position, completionTrigger) =
            service.ShouldTriggerCompletion(sourceText, position, completionTrigger)

        member __.GetDescriptionAsync(doc, item, ct) =
            service.GetDescriptionAsync(doc, item, ct)

    let private dynamicRegistration (cc: ClientCapabilities) =
        cc.TextDocument
        |> Option.bind _.Completion
        |> Option.bind _.DynamicRegistration
        |> Option.defaultValue false

    let private csharpTriggerCharacters = [| "."; "'" |]

    // `<` and `@` start tag helper elements and directives in .cshtml markup, `"` an
    // attribute value: a model expression like `asp-for`'s, or an HTML attribute's value
    let private razorTriggerCharacters = [| "."; "'"; "<"; "@"; "\"" |]

    let provider (cc: ClientCapabilities) : CompletionOptions option =
        match dynamicRegistration cc with
        | true -> None
        | false ->
            // one list for every file: `handle` ignores the Razor-only triggers in .cs files
            Some
                { ResolveProvider = Some true
                  TriggerCharacters = Some razorTriggerCharacters
                  AllCommitCharacters = None
                  WorkDoneProgress = None
                  CompletionItem = None }

    /// One registration per file kind, so clients send `<` and `@` triggers from .cshtml only.
    let registrations (config: CSharpConfiguration) (cc: ClientCapabilities) : Registration list =
        let registration (documentSelector: DocumentSelector) (triggerCharacters: string array) =
            let registerOptions: CompletionRegistrationOptions =
                { DocumentSelector = Some documentSelector
                  ResolveProvider = Some true
                  TriggerCharacters = Some triggerCharacters
                  AllCommitCharacters = None
                  CompletionItem = None
                  WorkDoneProgress = None }

            { Id = Guid.NewGuid() |> string
              Method = "textDocument/completion"
              RegisterOptions = registerOptions |> serialize |> Some }

        match dynamicRegistration cc with
        | false -> []
        | true ->
            [ registration documentSelectorForCSharpDocuments csharpTriggerCharacters
              if config.razorSupport |> Option.defaultValue false then
                  registration [| razorCsharpDocumentFilter |> U2.C1 |] razorTriggerCharacters ]

    let private roslynTagToLspCompletion tag =
        match tag with
        | "Class" -> CompletionItemKind.Class
        | "Delegate" -> CompletionItemKind.Function
        | "Enum" -> CompletionItemKind.Enum
        | "EnumMember" -> CompletionItemKind.EnumMember
        | "Interface" -> CompletionItemKind.Interface
        | "Structure" -> CompletionItemKind.Struct
        | "Local" -> CompletionItemKind.Variable
        | "Parameter" -> CompletionItemKind.Variable
        | "RangeVariable" -> CompletionItemKind.Variable
        | "Constant" -> CompletionItemKind.Constant
        | "Event" -> CompletionItemKind.Event
        | "Field" -> CompletionItemKind.Field
        | "Method" -> CompletionItemKind.Method
        | "Property" -> CompletionItemKind.Property
        | "Label" -> CompletionItemKind.Unit
        | "Keyword" -> CompletionItemKind.Keyword
        | "Namespace" -> CompletionItemKind.Module
        | "ExtensionMethod" -> CompletionItemKind.Method
        | "Assembly" -> CompletionItemKind.Module
        | "TypeParameter" -> CompletionItemKind.TypeParameter
        | _ -> CompletionItemKind.Property

    let optionOfString (value: string) =
        match String.IsNullOrWhiteSpace value with
        | true -> None
        | false -> Some value

    let parseAndFormatDocumentation
        (completionDescription: Microsoft.CodeAnalysis.Completion.CompletionDescription)
        : (string option * string option) =
        let codeBlockStartIndex =
            completionDescription.TaggedParts
            |> Seq.tryFindIndex (fun t -> t.Tag = "CodeBlockStart")

        let codeBlockEndIndex =
            completionDescription.TaggedParts
            |> Seq.tryFindIndex (fun t -> t.Tag = "CodeBlockEnd")

        match codeBlockStartIndex, codeBlockEndIndex with
        | Some 0, Some codeBlockEndIndex ->
            let synopsis =
                completionDescription.TaggedParts
                |> Seq.take codeBlockEndIndex
                |> Seq.map _.Text
                |> String.concat ""
                |> Some

            let documentationText =
                completionDescription.TaggedParts
                |> Seq.skip (codeBlockEndIndex + 1)
                |> Seq.skipWhile (fun t -> t.Tag = "LineBreak")
                |> Seq.map _.Text
                |> String.concat ""
                |> optionOfString

            synopsis, documentationText
        | _, _ -> None, None

    let codeActionContextToCompletionTrigger (context: CompletionContext option) =
        context
        |> Option.bind (fun ctx ->
            match ctx.TriggerKind with
            | CompletionTriggerKind.Invoked
            | CompletionTriggerKind.TriggerForIncompleteCompletions ->
                Some Microsoft.CodeAnalysis.Completion.CompletionTrigger.Invoke
            | CompletionTriggerKind.TriggerCharacter ->
                ctx.TriggerCharacter
                |> Option.map Seq.head
                |> Option.map Microsoft.CodeAnalysis.Completion.CompletionTrigger.CreateInsertionTrigger
            | _ -> None)
        |> Option.defaultValue Microsoft.CodeAnalysis.Completion.CompletionTrigger.Invoke

    let getCompletionsForRazorDocument
        (p: CompletionParams)
        (context: RequestContext)
        : Async<option<Microsoft.CodeAnalysis.Completion.CompletionList * Document>> =

        async {
            let! wf, solution = p.TextDocument.Uri |> context.LoadWorkspaceFolder

            match wf, solution with
            | None, _
            | _, None -> return None
            | Some wf, Some solution ->

                let cshtmlPath = wf |> workspaceFolderUriToPath p.TextDocument.Uri |> _.Value

                match! solutionGetRazorDocumentForPath solution cshtmlPath with
                | None -> return None
                | Some(project, compilation, cshtmlTree) ->
                    let! ct = Async.CancellationToken
                    let! sourceText = cshtmlTree.GetTextAsync() |> Async.AwaitTask

                    let razorTextDocument =
                        solution
                        |> _.Projects
                        |> Seq.collect (fun p -> p.AdditionalDocuments)
                        |> Seq.filter (fun d -> Uri(d.FilePath, UriKind.Absolute) = Uri p.TextDocument.Uri)
                        |> Seq.head

                    let! razorSourceText = razorTextDocument.GetTextAsync() |> Async.AwaitTask

                    let cshtmlPosition = Position.toRoslynPosition razorSourceText.Lines p.Position

                    let root = cshtmlTree.GetRoot()

                    let! mapOffset = razorOffsetMapper project cshtmlPath

                    // The position in the generated C#, and the changes to make there first.
                    let positionAndDotChange =
                        match mapOffset cshtmlPosition with
                        | Some position -> Some(position, [])
                        | None when cshtmlPosition > 0 && razorSourceText[cshtmlPosition - 1] = '.' ->
                            // `@Model.|`: Razor leaves the trailing `.` out of the expression,
                            // so put it back after the expression's end.
                            mapOffset (cshtmlPosition - 1)
                            |> Option.map (fun position ->
                                (position + 1, [ new TextChange(new TextSpan(position, 0), ".") ]))
                        | None -> None

                    match positionAndDotChange with
                    | None -> return None
                    | Some(position, dotChange) ->

                        // The copy joins the project next to the generator's own output, so
                        // rename its classes: two classes of the same name make members the
                        // generated class declares itself, like a Razor Page's `Model`, ambiguous.
                        // And give it a path of its own, as a Razor Page's `.cshtml.cs` is taken.
                        let classRenames =
                            root.DescendantNodes()
                            |> Seq.choose (function
                                | :? ClassDeclarationSyntax as c when not (c.Parent :? TypeDeclarationSyntax) ->
                                    Some(new TextChange(new TextSpan(c.Identifier.Span.End, 0), "__Completion"))
                                | _ -> None)
                            |> List.ofSeq

                        let newSourceText =
                            sourceText.WithChanges(dotChange @ classRenames |> List.sortBy _.Span.Start)

                        let position =
                            classRenames
                            |> List.filter (fun c -> c.Span.Start < position)
                            |> List.sumBy _.NewText.Length
                            |> (+) position

                        let doc, _ =
                            wf
                            |> workspaceFolderDocumentAdd (cshtmlPath + ".completion.g.cs") (newSourceText.ToString())

                        match doc with
                        | None -> return None
                        | Some doc ->
                            let completionService =
                                Microsoft.CodeAnalysis.Completion.CompletionService.GetService(doc)
                                |> RoslynCompletionServiceWrapper

                            let completionOptions =
                                RoslynCompletionOptions.Default()
                                |> _.WithBool("ShowItemsFromUnimportedNamespaces", false)
                                |> _.WithBool("ShowNameSuggestions", false)

                            // Roslyn ignores a `"` it didn't see typed into C#: here it opens
                            // an attribute value that maps to C#, like `asp-for="|"`
                            let completionTrigger =
                                match p.Context |> Option.bind _.TriggerCharacter with
                                | Some "\"" -> Microsoft.CodeAnalysis.Completion.CompletionTrigger.Invoke
                                | _ -> p.Context |> codeActionContextToCompletionTrigger

                            let! roslynCompletions =
                                completionService.GetCompletionsAsync(
                                    doc,
                                    position,
                                    completionOptions,
                                    completionTrigger,
                                    ct
                                )
                                |> Async.map Option.ofObj

                            return roslynCompletions |> Option.map (fun rcl -> rcl, doc)
        }

    /// Where in markup the cursor is, judged from the text before it: markup being typed is
    /// often incomplete, so the syntax tree can't be relied on.
    type private MarkupCompletionContext =
        /// After `<`
        | ElementName
        /// After `</`
        | EndTagName
        /// In a start tag, between attributes; the tag's name
        | AttributeName of tagName: string
        /// In a quoted attribute value in a start tag
        | AttributeValue of tagName: string * attributeName: string

    let private markupCompletionContext (text: SourceText) (offset: int) : MarkupCompletionContext option =
        let isNameChar c =
            Char.IsLetterOrDigit c || c = '-' || c = ':' || c = '_' || c = '.'

        let mutable nameStart = offset

        while nameStart > 0 && isNameChar text[nameStart - 1] do
            nameStart <- nameStart - 1

        let charBefore i =
            if i > 0 then Some text[i - 1] else None

        // The start tag the cursor is in, up to `nameStart`: the last `<` before it isn't
        // closed by a `>`.
        let startTagBefore () =
            let window = text.ToString(TextSpan.FromBounds(max 0 (nameStart - 4096), nameStart))
            let tagStart = window.LastIndexOf '<'

            if tagStart < 0 || window.LastIndexOf '>' > tagStart then
                None
            else
                let tag = window.Substring(tagStart + 1)
                let tagName = tag |> Seq.takeWhile isNameChar |> Seq.toArray |> String

                if tagName = "" || tagName.StartsWith "/" then
                    None
                else
                    Some(tagName, tag)

        let count (quote: char) (s: string) =
            s |> Seq.filter ((=) quote) |> Seq.length

        match charBefore nameStart with
        | Some '<' -> Some ElementName
        | Some '/' when charBefore (nameStart - 1) = Some '<' -> Some EndTagName
        | Some c when Char.IsWhiteSpace c ->
            // between attributes: the quotes since the tag's start are balanced
            match startTagBefore () with
            | Some(tagName, tag) when count '"' tag % 2 = 0 && count '\'' tag % 2 = 0 -> Some(AttributeName tagName)
            | _ -> None
        | Some('"' | '\'' as quote) ->
            // `name="|`: this quote opens the value of the attribute named before the `=`
            match startTagBefore () with
            | Some(tagName, tag) when count quote tag % 2 = 1 ->
                let beforeValue = tag.Substring(0, tag.Length - 1).TrimEnd()

                if beforeValue.EndsWith "=" then
                    let beforeEquals = beforeValue.Substring(0, beforeValue.Length - 1).TrimEnd()

                    let attributeName =
                        beforeEquals
                        |> Seq.rev
                        |> Seq.takeWhile isNameChar
                        |> Seq.rev
                        |> Seq.toArray
                        |> String

                    if attributeName = "" || attributeName.Length = beforeEquals.Length then
                        None
                    else
                        Some(AttributeValue(tagName, attributeName))
                else
                    None
            | _ -> None
        | _ -> None

    /// An HTML description as markdown, with its MDN link.
    let private htmlDocumentation (description: string option) (reference: string option) =
        match description, reference with
        | None, None -> None
        | _ ->
            [ yield! description |> Option.toList
              yield! reference |> Option.map (sprintf "[MDN Reference](%s)") |> Option.toList ]
            |> String.concat "\n\n"
            |> fun value ->
                { MarkupContent.Kind = MarkupKind.Markdown
                  Value = value }
                |> U2.C2
                |> Some

    let private tryGetCshtmlDocument (p: CompletionParams) (context: RequestContext) = async {
        let! wf, _ = p.TextDocument.Uri |> context.LoadWorkspaceFolder

        return
            wf
            |> Option.bind (fun wf ->
                workspaceFolderUriToPath p.TextDocument.Uri wf
                |> Option.bind (fun path ->
                    workspaceFolderAdditionalTextDocumentForPath path wf
                    |> Option.map (fun d -> path, d)))
    }

    let private razorDirectives =
        [ "addTagHelper"
          "attribute"
          "functions"
          "implements"
          "inherits"
          "inject"
          "model"
          "namespace"
          "page"
          "removeTagHelper"
          "section"
          "tagHelperPrefix"
          "using" ]

    let private razorKeywords =
        [ "do"; "for"; "foreach"; "if"; "lock"; "switch"; "try"; "while" ]

    /// `RazorPage` members only generated code calls; the ones views use (`Html`, `Write`,
    /// `RenderBody`, ...) stay.
    let private razorPagePlumbing =
        set
            [ "AddHtmlAttributeValue"
              "BeginAddHtmlAttributeValues"
              "BeginContext"
              "BeginWriteAttribute"
              "BeginWriteTagHelperAttribute"
              "CreateTagHelper"
              "DefineSection"
              "EndAddHtmlAttributeValues"
              "EndContext"
              "EndTagHelperWritingScope"
              "EndWriteAttribute"
              "EndWriteTagHelperAttribute"
              "EnsureRenderedBodyOrSections"
              "ExecuteAsync"
              "InvalidTagHelperIndexerAssignment"
              "PopWriter"
              "PreviousSectionWriters"
              "PushWriter"
              "SectionWriters"
              "StartTagHelperWritingScope"
              "WriteAttributeValue"
              "WriteLiteral" ]

    /// C# completions in a `.cshtml` that come from the generated code rather than anything a
    /// view would write: its `__` fields, the classes `getCompletionsForRazorDocument` renames
    /// in its copy, and `RazorPage`'s plumbing.
    let private isRazorGeneratedCodeNoise (label: string) =
        label.StartsWith "__"
        || label.EndsWith "__Completion"
        || razorPagePlumbing.Contains label

    /// Where a Razor transition before the cursor is, for which directives and keywords apply.
    type private RazorTransitionPlace =
        /// Only whitespace before the `@` on its line: where directives go
        | LineStart
        /// After markup or text on the same line: inline keywords only
        | Inline

    /// Where the Razor transition the cursor follows is, with what may be the start of a
    /// directive or keyword after it (`@|`, `@mo|`), judged from the text before it; `None`
    /// for an email address (`someone@|`), an escaped `@@`, or no transition.
    let private razorTransitionPlace (text: SourceText) (offset: int) : RazorTransitionPlace option =
        let mutable nameStart = offset

        while nameStart > 0 && Char.IsLetter text[nameStart - 1] do
            nameStart <- nameStart - 1

        let transition = nameStart - 1

        let isWordChar c =
            Char.IsLetterOrDigit c || c = '_' || c = '.' || c = '@'

        if
            transition >= 0
            && text[transition] = '@'
            && (transition = 0 || not (isWordChar text[transition - 1]))
        then
            let line = text.Lines.GetLineFromPosition transition
            let beforeTransition = text.ToString(TextSpan.FromBounds(line.Start, transition))

            Some(
                if String.IsNullOrWhiteSpace beforeTransition then
                    LineStart
                else
                    Inline
            )
        else
            None

    /// Razor directives and keywords after `@` in a `.cshtml`, to go alongside the C#
    /// completions an implicit expression gets there: at the start of a line, directives and
    /// keywords, sorting before C# (Roslyn's sort text is the label, and no C# name starts
    /// with a digit); inline, the keywords only, sorting with C# by name.
    let getDirectiveCompletionsForRazorDocument
        (p: CompletionParams)
        (context: RequestContext)
        : Async<CompletionItem array> =
        async {
            match! tryGetCshtmlDocument p context with
            | None -> return [||]
            | Some(_, cshtmlDocument) ->
                let! ct = Async.CancellationToken
                let! text = cshtmlDocument.GetTextAsync(ct) |> Async.AwaitTask
                let offset = Position.toRoslynPosition text.Lines p.Position

                let item detail sortText name =
                    { CompletionItem.Create name with
                        Kind = Some CompletionItemKind.Keyword
                        Detail = Some detail
                        SortText = Some(sortText name) }

                return
                    match razorTransitionPlace text offset with
                    | None -> [||]
                    | Some LineStart ->
                        [ yield! razorDirectives |> List.map (item "Razor directive" ((+) "0"))
                          yield! razorKeywords |> List.map (item "Razor keyword" ((+) "0")) ]
                        |> Array.ofList
                    | Some Inline -> razorKeywords |> List.map (item "Razor keyword" id) |> Array.ofList
        }

    /// Completions in a `.cshtml`'s markup: HTML and tag helper elements after `<`, the
    /// element to close after `</`, the HTML and tag helper attributes of the element being
    /// written, and HTML attribute values.
    let getMarkupCompletionsForRazorDocument
        (p: CompletionParams)
        (context: RequestContext)
        : Async<CompletionItem array option> =
        async {
            match! tryGetCshtmlDocument p context with
            | None -> return None
            | Some(cshtmlPath, cshtmlDocument) ->
                let! ct = Async.CancellationToken
                let! text = cshtmlDocument.GetTextAsync(ct) |> Async.AwaitTask
                let offset = Position.toRoslynPosition text.Lines p.Position

                match markupCompletionContext text offset with
                | None -> return None
                | Some markupContext ->
                    let! tagHelpersInScope = razorTagHelpersInScope cshtmlDocument.Project cshtmlPath

                    let prefix, tagHelpers = tagHelpersInScope |> Option.defaultValue ("", [])

                    let! items =
                        match markupContext with
                        | ElementName ->
                            let tagHelperNames =
                                tagHelpers
                                |> List.collect (fun t ->
                                    t.TagNames |> List.filter ((<>) "*") |> List.map (fun name -> prefix + name, t))
                                |> List.groupBy fst
                                |> List.map (fun (name, tagHelpers) ->
                                    name, tagHelpers |> List.map (snd >> _.TypeName) |> String.concat ", ")
                                |> Map.ofList

                            let htmlElements =
                                HtmlData.Generated.elements
                                |> Array.map (fun e ->
                                    { CompletionItem.Create e.Name with
                                        Kind = Some CompletionItemKind.Property
                                        Detail = tagHelperNames.TryFind e.Name
                                        Documentation = htmlDocumentation e.Description e.Reference })

                            let tagHelperElements =
                                tagHelperNames
                                |> Map.toArray
                                |> Array.filter (fun (name, _) -> HtmlData.Lookup.tryFindElement name |> Option.isNone)
                                |> Array.map (fun (name, typeNames) ->
                                    { CompletionItem.Create name with
                                        Kind = Some CompletionItemKind.Class
                                        Detail = Some typeNames })

                            Array.append tagHelperElements htmlElements |> async.Return

                        | EndTagName -> async {
                            let! elements = razorMarkupElements cshtmlDocument.Project cshtmlPath

                            let covers (span: TextSpan) =
                                span.Start <= offset && offset <= span.End

                            // the innermost element started before the cursor that the
                            // end tag being typed could close
                            let elementToClose =
                                elements
                                |> Option.defaultValue []
                                |> List.filter (fun e ->
                                    e.StartTagSpan.End <= offset
                                    && e.IsStartTagClosed
                                    && not e.IsSelfClosing
                                    && not (HtmlData.Lookup.isVoidElement e.Name)
                                    && (e.EndTagNameSpan |> Option.forall covers))
                                |> List.tryLast

                            let closeAngle =
                                if offset < text.Length && text[offset] = '>' then
                                    ""
                                else
                                    ">"

                            return
                                elementToClose
                                |> Option.map (fun e ->
                                    { CompletionItem.Create e.Name with
                                        Kind = Some CompletionItemKind.Property
                                        InsertText = Some(e.Name + closeAngle) })
                                |> Option.toArray
                          }

                        | AttributeName tagName ->
                            let appliesTo (t: RazorTagHelperInScope) =
                                t.TagNames |> List.exists (fun name -> name = "*" || prefix + name = tagName)

                            let tagHelperAttributes =
                                tagHelpers
                                |> List.filter appliesTo
                                |> List.collect (fun t -> t.Attributes |> List.map (fun a -> a, t))
                                |> List.distinctBy (fun (a, _) -> a.Name)
                                |> List.map (fun (a, t) ->
                                    { CompletionItem.Create a.Name with
                                        Kind = Some CompletionItemKind.Property
                                        Detail =
                                            a.PropertyName
                                            |> Option.map (fun property -> t.TypeName + "." + property)
                                            |> Option.orElse (Some t.TypeName) })
                                |> Array.ofList

                            let htmlAttributes =
                                HtmlData.Lookup.attributesOf tagName
                                |> Array.map (fun a ->
                                    { CompletionItem.Create a.Name with
                                        Kind = Some CompletionItemKind.Value
                                        Documentation = htmlDocumentation a.Description a.Reference })

                            Array.append tagHelperAttributes htmlAttributes
                            |> Array.distinctBy _.Label
                            |> async.Return

                        | AttributeValue(tagName, attributeName) ->
                            HtmlData.Lookup.tryFindAttribute tagName attributeName
                            |> Option.map HtmlData.Lookup.valuesOf
                            |> Option.defaultValue [||]
                            |> Array.map (fun v ->
                                { CompletionItem.Create v.Name with
                                    Kind = Some CompletionItemKind.EnumMember
                                    Documentation = htmlDocumentation v.Description None })
                            |> async.Return

                    return items |> Some
        }

    let getCompletionsForCSharpDocument
        (p: CompletionParams)
        (context: RequestContext)
        : Async<option<Microsoft.CodeAnalysis.Completion.CompletionList * Document>> =
        async {
            let! wf, _ = context.LoadWorkspaceFolder(p.TextDocument.Uri)

            let docForUri =
                wf |> Option.bind (workspaceFolderDocument AnyDocument p.TextDocument.Uri)

            match docForUri with
            | None -> return None
            | Some doc ->
                let! ct = Async.CancellationToken
                let! sourceText = doc.GetTextAsync(ct) |> Async.AwaitTask

                let position = Position.toRoslynPosition sourceText.Lines p.Position

                let completionService =
                    Microsoft.CodeAnalysis.Completion.CompletionService.GetService(doc)
                    |> RoslynCompletionServiceWrapper

                let completionOptions =
                    RoslynCompletionOptions.Default()
                    |> _.WithBool("ShowItemsFromUnimportedNamespaces", false)
                    |> _.WithBool("ShowNameSuggestions", false)

                let completionTrigger = p.Context |> codeActionContextToCompletionTrigger

                let shouldTriggerCompletion =
                    p.Context
                    |> Option.exists (fun x -> x.TriggerKind = CompletionTriggerKind.TriggerForIncompleteCompletions)
                    || completionService.ShouldTriggerCompletion(sourceText, position, completionTrigger)

                let! roslynCompletions =
                    if shouldTriggerCompletion then
                        completionService.GetCompletionsAsync(doc, position, completionOptions, completionTrigger, ct)
                        |> Async.map Option.ofObj
                    else
                        async.Return None

                return roslynCompletions |> Option.map (fun rcl -> rcl, doc)
        }

    let handle
        (context: RequestContext)
        (p: CompletionParams)
        : Async<LspResult<U2<CompletionItem array, CompletionList> option> * LspWorkspaceUpdate> =
        async {
            let isRazorDocument = p.TextDocument.Uri.EndsWith ".cshtml"

            let triggerCharacter = p.Context |> Option.bind _.TriggerCharacter

            let! csharpCompletions =
                match isRazorDocument, triggerCharacter with
                // `<`, `@` and `"` are Razor triggers, which reach .cs files only through the
                // static capability's single trigger list
                | false, Some("<" | "@" | "\"") -> async.Return None
                // `<` triggers completion of tag helper elements in .cshtml markup
                | true, Some "<" -> async.Return None
                | true, _ -> getCompletionsForRazorDocument p context
                | false, _ -> getCompletionsForCSharpDocument p context

            let! directiveItems =
                match isRazorDocument with
                | true -> getDirectiveCompletionsForRazorDocument p context
                | false -> async.Return [||]

            match csharpCompletions with
            | None when isRazorDocument ->
                let! markupItems = getMarkupCompletionsForRazorDocument p context

                let items =
                    match markupItems, directiveItems with
                    | None, [||] -> None
                    | _ -> markupItems |> Option.defaultValue [||] |> Array.append directiveItems |> Some

                // the position may map to C# after the next keystroke, so the client
                // should ask again rather than filter this list
                return
                    items
                    |> Option.map (fun items ->
                        { IsIncomplete = true
                          Items = items
                          ItemDefaults = None
                          ApplyKind = None }
                        |> U2.C2)
                    |> LspResult.success,
                    LspWorkspaceUpdate.Empty

            | None -> return None |> LspResult.success, LspWorkspaceUpdate.Empty
            | Some(roslynCompletions, doc) ->
                let toLspCompletionItemsWithCacheInfo (completions: Microsoft.CodeAnalysis.Completion.CompletionList) =
                    let isPreselected (item: Microsoft.CodeAnalysis.Completion.CompletionItem) =
                        item.Rules.MatchPriority = Microsoft.CodeAnalysis.Completion.MatchPriority.Preselect

                    // Roslyn preselects the type the position expects, like an enum's, and tags
                    // the values it offers of that type (`Status.Draft`, `TimeSpan.Zero`): rank
                    // them above the rest of the scope, which the client would sort first
                    let isRankedFirst (item: Microsoft.CodeAnalysis.Completion.CompletionItem) =
                        isPreselected item || item.Tags.Contains roslynTargetTypeMatchTag

                    completions.ItemsList
                    |> Seq.filter (fun item -> not (isRazorDocument && isRazorGeneratedCodeNoise item.DisplayText))
                    |> Seq.map (fun item -> (item, Guid.NewGuid() |> string))
                    |> Seq.map (fun (item, cacheItemId) ->
                        let sortText =
                            match isRankedFirst item with
                            | true -> "0" + item.SortText
                            | false -> item.SortText

                        let lspCompletionItem =
                            { Ionide.LanguageServerProtocol.Types.CompletionItem.Create item.DisplayText with
                                Kind = item.Tags |> Seq.tryHead |> Option.map roslynTagToLspCompletion
                                Preselect = if isPreselected item then Some true else None
                                SortText = sortText |> optionOfString
                                FilterText = item.FilterText |> optionOfString
                                InsertText = item.DisplayText |> optionOfString
                                Data = cacheItemId |> serialize |> Some }

                        (lspCompletionItem, cacheItemId, doc, item))
                    |> Array.ofSeq

                let lspCompletionItemsWithCacheInfo =
                    roslynCompletions |> toLspCompletionItemsWithCacheInfo

                // cache roslyn completion items
                for _, cacheItemId, roslynDoc, roslynItem in lspCompletionItemsWithCacheInfo do
                    completionItemMemoryCacheSet cacheItemId roslynDoc roslynItem

                let items =
                    lspCompletionItemsWithCacheInfo
                    |> Array.map (fun (item, _, _, _) -> item)
                    |> Array.append directiveItems

                // Roslyn completes from the start of the word, not the typed prefix, so the
                // list doesn't change as the user types: let the client filter it
                return
                    { IsIncomplete = false
                      Items = items
                      ItemDefaults = None
                      ApplyKind = None }
                    |> U2.C2
                    |> Some
                    |> LspResult.success,
                    LspWorkspaceUpdate.Empty
        }

    let resolve
        (_context: RequestContext)
        (item: CompletionItem)
        : Async<LspResult<CompletionItem> * LspWorkspaceUpdate> =
        async {
            let roslynDocAndItemMaybe =
                item.Data
                |> Option.bind deserialize<string option>
                |> Option.bind completionItemMemoryCacheGet

            match roslynDocAndItemMaybe with
            | Some(doc, roslynCompletionItem) ->
                let completionService =
                    doc
                    |> Microsoft.CodeAnalysis.Completion.CompletionService.GetService
                    |> nonNull "Microsoft.CodeAnalysis.Completion.CompletionService.GetService(doc)"

                let! ct = Async.CancellationToken

                let! description =
                    completionService.GetDescriptionAsync(doc, roslynCompletionItem, ct)
                    |> Async.AwaitTask
                    |> Async.map Option.ofObj

                let synopsis, documentation =
                    description
                    |> Option.map parseAndFormatDocumentation
                    |> Option.defaultValue (None, None)

                let updatedItemDocumentation =
                    documentation
                    |> Option.map (fun d ->
                        { MarkupContent.Kind = MarkupKind.PlainText
                          Value = d }
                        |> U2.C2)

                return
                    { item with
                        Detail = synopsis
                        Documentation = updatedItemDocumentation }
                    |> LspResult.success,
                    LspWorkspaceUpdate.Empty

            | None -> return item |> LspResult.success, LspWorkspaceUpdate.Empty
        }

    /// Clamp negative line/character values in a position JsonObject to 0.
    /// The LSP spec says negative position values default to 0, but Position
    /// is typed as uint32 so they overflow during deserialization.
    let clampPositionFields (pos: JsonObject) =
        for name in [ "line"; "character" ] do
            let mutable value = 0L

            match pos[name] with
            | null -> ()
            | node when
                node.GetValueKind() = JsonValueKind.Number
                && node.AsValue().TryGetValue<int64>(&value)
                && value < 0L
                ->
                pos[name] <- JsonValue.Create(0)
            | _ -> ()

    /// Pre-deserialization sanitizer for completionItem/resolve params.
    /// Walks textEdit.range and clamps any sentinel -1 positions to 0 in place.
    let sanitizeCompletionItem (je: JsonElement) : JsonElement =
        match je.ValueKind with
        | JsonValueKind.Object ->
            let node = je.GetRawText() |> JsonNode.Parse |> nonNull "JsonNode.Parse"

            match node with
            | :? JsonObject as obj ->
                obj
                |> tryGetJsonObject "textEdit"
                |> Option.bind (tryGetJsonObject "range")
                |> Option.iter (fun range ->
                    for corner in [ "start"; "end" ] do
                        range |> tryGetJsonObject corner |> Option.iter clampPositionFields)
            | _ -> ()

            use doc = JsonDocument.Parse(node.ToJsonString())
            doc.RootElement.Clone()

        | _ -> je
