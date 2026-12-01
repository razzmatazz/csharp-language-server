namespace CSharpLanguageServer.Handlers

open System
open System.Collections.Generic

open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.JsonRpc
open Ionide.LanguageServerProtocol.Server
open Microsoft.CodeAnalysis.Classification
open Microsoft.CodeAnalysis.Text

open CSharpLanguageServer.Runtime.RequestScheduling
open CSharpLanguageServer.Util
open CSharpLanguageServer.Roslyn
open CSharpLanguageServer.Roslyn.Conversions
open CSharpLanguageServer.Lsp.Workspace
open CSharpLanguageServer.Lsp.WorkspaceFolder
open CSharpLanguageServer.Types

[<RequireQualifiedAccess>]
module SemanticTokens =
    let private classificationTypeMap =
        Map
            [ (ClassificationTypeNames.ClassName, "class")
              (ClassificationTypeNames.Comment, "comment")
              (ClassificationTypeNames.ConstantName, "constant")
              (ClassificationTypeNames.ControlKeyword, "keyword")
              (ClassificationTypeNames.DelegateName, "class")
              (ClassificationTypeNames.EnumMemberName, "enumMember")
              (ClassificationTypeNames.EnumName, "enum")
              (ClassificationTypeNames.EventName, "event")
              (ClassificationTypeNames.ExtensionMethodName, "method")
              (ClassificationTypeNames.FieldName, "field")
              (ClassificationTypeNames.Identifier, "variable")
              (ClassificationTypeNames.InterfaceName, "interface")
              (ClassificationTypeNames.LabelName, "variable")
              (ClassificationTypeNames.LocalName, "variable")
              (ClassificationTypeNames.Keyword, "keyword")
              (ClassificationTypeNames.MethodName, "method")
              (ClassificationTypeNames.NamespaceName, "namespace")
              (ClassificationTypeNames.NumericLiteral, "number")
              (ClassificationTypeNames.Operator, "operator")
              (ClassificationTypeNames.OperatorOverloaded, "operator")
              (ClassificationTypeNames.ParameterName, "parameter")
              (ClassificationTypeNames.PropertyName, "property")
              (ClassificationTypeNames.RecordClassName, "class")
              (ClassificationTypeNames.RecordStructName, "struct")
              (ClassificationTypeNames.RegexAlternation, "regexAlternation")
              (ClassificationTypeNames.RegexAnchor, "regexAnchor")
              (ClassificationTypeNames.RegexCharacterClass, "regexCharacterClass")
              (ClassificationTypeNames.RegexComment, "regexComment")
              (ClassificationTypeNames.RegexGrouping, "regexGrouping")
              (ClassificationTypeNames.RegexOtherEscape, "regexOtherEscape")
              (ClassificationTypeNames.RegexQuantifier, "regexQuantifier")
              (ClassificationTypeNames.RegexSelfEscapedCharacter, "regexSelfEscapedCharacter")
              (ClassificationTypeNames.RegexText, "regexText")
              (ClassificationTypeNames.StringEscapeCharacter, "stringEscapeCharacter")
              (ClassificationTypeNames.StringLiteral, "string")
              (ClassificationTypeNames.StructName, "struct")
              (ClassificationTypeNames.TypeParameterName, "typeParameter")
              (ClassificationTypeNames.VerbatimStringLiteral, "string")

              // Roslyn's JSON classification constants are internal. Their string values are
              // nevertheless the public classification contract returned by Classifier.
              ("json - array", "jsonArray")
              ("json - comment", "jsonComment")
              ("json - constructor name", "jsonConstructorName")
              ("json - keyword", "jsonKeyword")
              ("json - number", "jsonNumber")
              ("json - object", "jsonObject")
              ("json - operator", "jsonOperator")
              ("json - property name", "jsonPropertyName")
              ("json - punctuation", "jsonPunctuation")
              ("json - string", "jsonString")
              ("json - text", "jsonText")

              // Razor and HTML syntax in .cshtml files (see razorClassificationTypeName), as
              // the standard token types editors already colour: a tag helper element is a C#
              // class, its bound attributes the class's properties; an HTML element is a type,
              // its attributes properties.
              ("razor - transition", "keyword")
              ("razor - directive", "keyword")
              ("razor - comment", "comment")
              ("razor - tag helper element", "class")
              ("razor - tag helper attribute", "property")
              ("html - element", "type")
              ("html - attribute", "property")
              ("html - attribute value", "string")
              ("html - comment", "comment") ]

    let private razorClassificationTypeName (classification: Razor.RazorSyntaxClassification) =
        match classification with
        | Razor.RazorTransition -> "razor - transition"
        | Razor.RazorDirective -> "razor - directive"
        | Razor.RazorComment -> "razor - comment"
        | Razor.RazorTagHelperElement -> "razor - tag helper element"
        | Razor.RazorTagHelperAttribute -> "razor - tag helper attribute"
        | Razor.HtmlElement -> "html - element"
        | Razor.HtmlAttribute -> "html - attribute"
        | Razor.HtmlAttributeValue -> "html - attribute value"
        | Razor.HtmlComment -> "html - comment"

    /// `span` cut at line breaks: clients don't assume tokens span lines.
    let private splitSpanByLine (lines: TextLineCollection) (span: TextSpan) : TextSpan list =
        let startLine = lines.GetLineFromPosition(span.Start).LineNumber
        let endLine = lines.GetLineFromPosition(span.End).LineNumber

        [ for lineNumber in startLine..endLine do
              let line = lines[lineNumber]
              let start = max span.Start line.Start
              let end' = min span.End line.End

              if end' > start then
                  TextSpan.FromBounds(start, end') ]

    let private classificationModifierMap =
        Map [ (ClassificationTypeNames.StaticSymbol, "static") ]

    let private semanticTokenTypeMap =
        classificationTypeMap
        |> Map.values
        |> Seq.distinct
        |> (fun x -> Seq.zip x (Seq.initInfinite uint32))
        |> Map.ofSeq

    let private semanticTokenModifierMap =
        classificationModifierMap
        |> Map.values
        |> Seq.distinct
        |> (fun x -> Seq.zip x (Seq.initInfinite uint32))
        |> Map.ofSeq

    let private semanticTokenTypes =
        semanticTokenTypeMap
        |> Seq.sortBy (fun kvp -> kvp.Value)
        |> Seq.map (fun kvp -> kvp.Key)

    let private semanticTokenModifiers =
        semanticTokenModifierMap
        |> Seq.sortBy (fun kvp -> kvp.Value)
        |> Seq.map (fun kvp -> kvp.Key)

    let private getSemanticTokenIdFromClassification (classification: string) =
        classificationTypeMap
        |> Map.tryFind classification
        |> Option.bind (fun x -> Map.tryFind x semanticTokenTypeMap)

    let private getSemanticTokenModifierFlagFromClassification (classification: string) =
        classificationModifierMap
        |> Map.tryFind classification
        |> Option.bind (fun x -> Map.tryFind x semanticTokenModifierMap)
        |> Option.defaultValue 0u
        |> int32
        |> (<<<) 1u

    let private toSemanticToken (lines: TextLineCollection) (textSpan: TextSpan, spans: IEnumerable<ClassifiedSpan>) =
        let (typeId, modifiers) =
            spans
            |> Seq.fold
                (fun (t, m) s ->
                    if ClassificationTypeNames.AdditiveTypeNames.Contains(s.ClassificationType) then
                        (t, m ||| (getSemanticTokenModifierFlagFromClassification s.ClassificationType))
                    else
                        (getSemanticTokenIdFromClassification s.ClassificationType, m))
                (None, 0u)

        let pos = lines.GetLinePositionSpan(textSpan)
        (uint32 pos.Start.Line, uint32 pos.Start.Character, uint32 textSpan.Length, typeId, modifiers)

    let private computePosition
        (((pLine, pChar, _, _, _), (cLine, cChar, cLen, cToken, cModifiers)):
            ((uint32 * uint32 * uint32 * uint32 * uint32) * (uint32 * uint32 * uint32 * uint32 * uint32)))
        =
        let deltaLine = cLine - pLine
        let deltaChar = if deltaLine = 0u then cChar - pChar else cChar
        (deltaLine, deltaChar, cLen, cToken, cModifiers)

    /// Classified spans of a .cshtml's C#: the generated document's, carried back through the
    /// Razor source mappings.  None where the generator has no mappings to give.
    let private getRazorClassifiedSpans
        (wf: LspWorkspaceFolder)
        (uri: string)
        (range: Range option)
        : Async<(SourceText * ClassifiedSpan list) option> =
        async {
            let cshtmlDocument =
                workspaceFolderUriToPath uri wf
                |> Option.bind (fun cshtmlPath ->
                    workspaceFolderAdditionalTextDocumentForPath cshtmlPath wf
                    |> Option.map (fun d -> cshtmlPath, d))

            match cshtmlDocument with
            | None -> return None
            | Some(cshtmlPath, cshtmlDocument) ->
                let! ct = Async.CancellationToken
                let! generatedDocument = Razor.tryGetRazorGeneratedDocument cshtmlDocument.Project cshtmlPath
                let! mapSpan = Razor.tryGetRazorGeneratedSpanMapper cshtmlDocument.Project cshtmlPath
                let! razorSpans = Razor.tryGetRazorSyntaxClassifications cshtmlDocument.Project cshtmlPath

                match generatedDocument, mapSpan, razorSpans with
                | Some generatedDocument, Some mapSpan, Some razorSpans ->
                    let! cshtmlText = cshtmlDocument.GetTextAsync(ct) |> Async.AwaitTask
                    let! generatedText = generatedDocument.GetTextAsync(ct) |> Async.AwaitTask

                    let! generatedSpans =
                        Classifier.GetClassifiedSpansAsync(generatedDocument, TextSpan(0, generatedText.Length), ct)
                        |> Async.AwaitTask

                    let csharpSpans =
                        generatedSpans
                        |> Seq.choose (fun s ->
                            mapSpan s.TextSpan
                            |> Option.map (fun span -> ClassifiedSpan(s.ClassificationType, span)))

                    let razorSyntaxSpans =
                        razorSpans
                        |> Seq.collect (fun (span, classification) ->
                            splitSpanByLine cshtmlText.Lines span
                            |> Seq.map (fun span -> ClassifiedSpan(razorClassificationTypeName classification, span)))

                    let rangeSpan = range |> Option.map (Range.toTextSpan cshtmlText.Lines)

                    let spans =
                        Seq.append csharpSpans razorSyntaxSpans
                        |> Seq.filter (fun s -> rangeSpan |> Option.forall (fun r -> r.OverlapsWith s.TextSpan))
                        |> Seq.sortBy _.TextSpan.Start
                        |> List.ofSeq

                    return Some(cshtmlText, spans)

                | _ -> return None
        }

    let private getClassifiedSpans
        (wf: LspWorkspaceFolder)
        (uri: string)
        (range: Range option)
        : Async<(SourceText * ClassifiedSpan list) option> =
        async {
            match workspaceFolderDocument AnyDocument uri wf with
            | Some doc ->
                let! ct = Async.CancellationToken
                let! sourceText = doc.GetTextAsync(ct) |> Async.AwaitTask

                let textSpan =
                    range
                    |> Option.map (Range.toTextSpan sourceText.Lines)
                    |> Option.defaultValue (TextSpan(0, sourceText.Length))

                let! spans = Classifier.GetClassifiedSpansAsync(doc, textSpan, ct) |> Async.AwaitTask
                return Some(sourceText, List.ofSeq spans)

            | None when uri.EndsWith(".cshtml", StringComparison.OrdinalIgnoreCase) ->
                return! getRazorClassifiedSpans wf uri range

            | None -> return None
        }

    let private getSemanticTokensRange
        (context: RequestContext)
        (uri: string)
        (range: Range option)
        : AsyncLspResult<SemanticTokens option> =
        async {
            let! wf, _ = context.LoadWorkspaceFolder(uri)

            let! classifiedSpans =
                match wf with
                | Some wf -> getClassifiedSpans wf uri range
                | None -> async.Return None

            match classifiedSpans with
            | None -> return None |> LspResult.success
            | Some(sourceText, spans) ->
                let tokens =
                    spans
                    |> Seq.groupBy (fun span -> span.TextSpan)
                    |> Seq.map (toSemanticToken sourceText.Lines)
                    |> Seq.filter (fun (_, _, _, oi, _) -> Option.isSome oi)
                    |> Seq.map (fun (line, startChar, len, tokenId, modifiers) ->
                        (line, startChar, len, Option.get tokenId, modifiers))

                let response =
                    { Data =
                        Seq.zip
                            (seq {
                                yield (0u, 0u, 0u, 0u, 0u)
                                yield! tokens
                            })
                            tokens
                        |> Seq.map computePosition
                        |> Seq.map (fun (a, b, c, d, e) -> [ a; b; c; d; e ])
                        |> Seq.concat
                        |> Seq.toArray
                      ResultId = None } // TODO: add a result id after we support delta semantic tokens

                return Some response |> LspResult.success
        }

    let private dynamicRegistration (cc: ClientCapabilities) =
        cc.TextDocument
        |> Option.bind _.SemanticTokens
        |> Option.bind _.DynamicRegistration
        |> Option.defaultValue false

    let provider (cc: ClientCapabilities) : U2<SemanticTokensOptions, SemanticTokensRegistrationOptions> option =
        match dynamicRegistration cc with
        | true -> None
        | false ->
            let semanticTokensOptions: SemanticTokensOptions =
                { Legend =
                    { TokenTypes = semanticTokenTypes |> Seq.toArray
                      TokenModifiers = semanticTokenModifiers |> Seq.toArray }
                  Range = Some(U2.C1 true)
                  Full = Some(U2.C1 true)
                  WorkDoneProgress = None }

            Some(U2.C1 semanticTokensOptions)

    let registration (config: CSharpConfiguration) (cc: ClientCapabilities) : Registration option =
        match dynamicRegistration cc with
        | false -> None
        | true ->
            let registerOptions: SemanticTokensRegistrationOptions =
                { Legend =
                    { TokenTypes = semanticTokenTypes |> Seq.toArray
                      TokenModifiers = semanticTokenModifiers |> Seq.toArray }
                  Range = Some(U2.C1 true)
                  Full = Some(U2.C1 true)
                  Id = None
                  WorkDoneProgress = None
                  DocumentSelector = documentSelectorForCSharpAndRazorDocuments config |> Some }

            Some
                { Id = Guid.NewGuid() |> string
                  Method = "textDocument/semanticTokens"
                  RegisterOptions = registerOptions |> serialize |> Some }

    // TODO: Everytime the server will re-compute semantic tokens, is it possible to cache the result?
    let handleFull
        (context: RequestContext)
        (p: SemanticTokensParams)
        : Async<LspResult<SemanticTokens option> * LspWorkspaceUpdate> =
        async {
            let! result = getSemanticTokensRange context p.TextDocument.Uri None
            return result, LspWorkspaceUpdate.Empty
        }

    let handleFullDelta
        (_context: RequestContext)
        (_p: SemanticTokensDeltaParams)
        : Async<LspResult<U2<SemanticTokens, SemanticTokensDelta> option> * LspWorkspaceUpdate> =
        async {
            return LspResult.notImplemented<U2<SemanticTokens, SemanticTokensDelta> option>, LspWorkspaceUpdate.Empty
        }

    let handleRange
        (context: RequestContext)
        (p: SemanticTokensRangeParams)
        : Async<LspResult<SemanticTokens option> * LspWorkspaceUpdate> =
        async {
            let! result = getSemanticTokensRange context p.TextDocument.Uri (Some p.Range)
            return result, LspWorkspaceUpdate.Empty
        }
