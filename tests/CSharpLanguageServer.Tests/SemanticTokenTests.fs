module CSharpLanguageServer.Tests.SemanticTokenTests

open System
open NUnit.Framework
open Ionide.LanguageServerProtocol.Types
open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.Classification
open Microsoft.CodeAnalysis.Host
open Microsoft.CodeAnalysis.Text

open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures
open CSharpLanguageServer.Roslyn.WorkspaceServices

type DecodedToken =
    { Line: uint
      StartChar: uint
      Length: uint
      TokenType: string
      TokenModifiers: string[] }

let decodeSemanticToken legend (semanticToken: SemanticTokens) : DecodedToken[] =
    let decodeTokenWithLegend (legend: SemanticTokensLegend) (token: uint[]) : DecodedToken =
        if token.Length <> 5 then
            failwith "invalid size of `token`, must be 5!"

        let bitIndexes (n: int) =
            seq {
                let mutable x = n
                let mutable i = 0

                while x <> 0 do
                    if (x &&& 1) <> 0 then
                        yield i

                    x <- x >>> 1
                    i <- i + 1
            }
            |> Seq.toArray

        let tokenModifiers =
            token[4] |> int |> bitIndexes |> Array.map (fun i -> legend.TokenModifiers[i])

        { Line = token[0]
          StartChar = token[1]
          Length = token[2]
          TokenType = legend.TokenTypes[int token[3]]
          TokenModifiers = tokenModifiers }

    let offsetMappingFn (prevTok: option<DecodedToken>) (tok: DecodedToken) =
        let mappedTok =
            match prevTok with
            | None -> tok
            | Some prevTok ->
                match tok.Line with
                | 0u ->
                    { tok with
                        Line = prevTok.Line
                        StartChar = prevTok.StartChar + tok.StartChar }
                | _ ->
                    { tok with
                        Line = prevTok.Line + tok.Line }

        mappedTok, Some mappedTok

    let tokens, _ =
        semanticToken.Data
        |> Seq.chunkBySize 5
        |> Seq.map (decodeTokenWithLegend legend)
        |> Seq.mapFold offsetMappingFn None

    tokens |> Array.ofSeq


[<Test>]
let testSemanticTokens () =
    use client = rentFixture "genericProject"

    let semanticTokensOptions =
        client.ServerCapabilities
        |> Option.bind (fun c -> c.SemanticTokensProvider)
        |> Option.bind (fun s ->
            match s with
            | U2.C1 c1 -> Some c1
            | _ -> None)

    Assert.That(semanticTokensOptions.IsSome, Is.True)

    let legend = semanticTokensOptions.Value.Legend
    Assert.That(legend.TokenModifiers, Is.EqualTo(box [| "static" |]))
    Assert.That(legend.TokenTypes.Length, Is.EqualTo(41))

    // Make sure the server exposes the capability.
    let haveFullSemanticTokenCapability =
        semanticTokensOptions
        |> Option.bind (fun c1 -> c1.Full)
        |> Option.bind (fun f ->
            match f with
            | U2.C1 full -> Some full
            | _ -> None)
        |> Option.defaultValue false

    Assert.That(haveFullSemanticTokenCapability, Is.True)

    use file = client.Open "Project/SemanticTokenTest.cs"
    let fileContentsLen = file.GetFileContents().Length

    let semanticTokenParams: SemanticTokensParams =
        { PartialResultToken = None
          WorkDoneToken = None
          TextDocument = { Uri = file.Uri } }

    let semanticToken: SemanticTokens =
        client.Request("textDocument/semanticTokens/full", semanticTokenParams)

    Assert.That(semanticToken.ResultId.IsNone, Is.True)

    // Test if anything is out-of-bound (that might indicates an underflow)
    Assert.That(
        semanticToken.Data
        |> Array.chunkBySize 5
        |> Array.fold (fun st -> fun datum -> st || datum[2] > uint32 fileContentsLen) false,
        Is.False
    )

    let tokens = semanticToken |> decodeSemanticToken legend
    Assert.That(tokens.Length, Is.EqualTo(129))

    Assert.That(
        tokens |> Array.take 8,
        Is.EqualTo(
            box
                [| { Line = 0u
                     StartChar = 0u
                     Length = 5u
                     TokenType = "keyword"
                     TokenModifiers = [||] }
                   { Line = 0u
                     StartChar = 6u
                     Length = 6u
                     TokenType = "namespace"
                     TokenModifiers = [||] }
                   { Line = 2u
                     StartChar = 0u
                     Length = 9u
                     TokenType = "keyword"
                     TokenModifiers = [||] }
                   { Line = 2u
                     StartChar = 10u
                     Length = 7u
                     TokenType = "namespace"
                     TokenModifiers = [||] }
                   { Line = 4u
                     StartChar = 4u
                     Length = 9u
                     TokenType = "keyword"
                     TokenModifiers = [||] }
                   { Line = 4u
                     StartChar = 14u
                     Length = 10u
                     TokenType = "interface"
                     TokenModifiers = [||] }
                   { Line = 6u
                     StartChar = 8u
                     Length = 6u
                     TokenType = "keyword"
                     TokenModifiers = [||] }
                   { Line = 6u
                     StartChar = 15u
                     Length = 11u
                     TokenType = "method"
                     TokenModifiers = [||] } |]
        )
    )


[<Test>]
let testStringSyntaxEmbeddedLanguageSemanticTokens () =
    use client = rentFixture "genericProject"

    let semanticTokensOptions =
        client.ServerCapabilities
        |> Option.bind (fun c -> c.SemanticTokensProvider)
        |> Option.bind (fun s ->
            match s with
            | U2.C1 c1 -> Some c1
            | _ -> None)

    Assert.That(semanticTokensOptions.IsSome, Is.True)

    let legend = semanticTokensOptions.Value.Legend

    let expectedEmbeddedLanguageTokenTypes =
        [| "regexComment"
           "regexCharacterClass"
           "regexAnchor"
           "regexQuantifier"
           "regexGrouping"
           "regexAlternation"
           "regexText"
           "regexSelfEscapedCharacter"
           "regexOtherEscape"
           "jsonComment"
           "jsonNumber"
           "jsonString"
           "jsonKeyword"
           "jsonText"
           "jsonOperator"
           "jsonPunctuation"
           "jsonArray"
           "jsonObject"
           "jsonPropertyName"
           "jsonConstructorName" |]

    let legendTokenTypes = legend.TokenTypes |> Set.ofArray

    for expectedTokenType in expectedEmbeddedLanguageTokenTypes do
        Assert.That(
            legendTokenTypes,
            Does.Contain expectedTokenType,
            sprintf "Expected '%s' in the semantic-token legend" expectedTokenType
        )

    use file = client.Open "Project/StringSyntaxSemanticTokenTest.cs"

    let semanticTokenParams: SemanticTokensParams =
        { PartialResultToken = None
          WorkDoneToken = None
          TextDocument = { Uri = file.Uri } }

    let semanticToken: SemanticTokens =
        client.Request("textDocument/semanticTokens/full", semanticTokenParams)

    let actualTokenTypes =
        semanticToken
        |> decodeSemanticToken legend
        |> Array.map _.TokenType
        |> Set.ofArray

    for expectedTokenType in expectedEmbeddedLanguageTokenTypes do
        Assert.That(
            actualTokenTypes,
            Does.Contain expectedTokenType,
            sprintf
                "Expected semantic token type '%s', got: %s"
                expectedTokenType
                (actualTokenTypes |> String.concat ", ")
        )

let private classifyRegexCommentWithHost (hostServices: HostServices) =
    use workspace = new AdhocWorkspace(hostServices)

    let project = workspace.AddProject("EmbeddedLanguageProbe", LanguageNames.CSharp)

    let projectWithCoreLib =
        project.AddMetadataReference(MetadataReference.CreateFromFile(typeof<obj>.Assembly.Location))

    if not (workspace.TryApplyChanges projectWithCoreLib.Solution) then
        failwith "Could not add the core library metadata reference to the probe workspace"

    let source =
        """
class C
{
    void M()
    {
        var pattern = /* lang=regex */ @"\A(?:a|b)+\z";
    }
}
"""

    let document = workspace.AddDocument(project.Id, "Probe.cs", SourceText.From source)

    Classifier.GetClassifiedSpansAsync(document, TextSpan(0, source.Length))
    |> Async.AwaitTask
    |> Async.RunSynchronously
    |> Seq.map _.ClassificationType
    |> Set.ofSeq


[<Test>]
let testCSharpLspHostSupportsEmbeddedLanguageClassification () =
    CSharpLanguageServer.Logging.Logging.setupLogging Microsoft.Extensions.Logging.LogLevel.None

    let classificationTypes =
        classifyRegexCommentWithHost (CSharpLspHostServices() :> HostServices)

    Assert.That(classificationTypes, Does.Contain ClassificationTypeNames.RegexAnchor)

let private semanticTokensLegend (client: PooledLspTestClient) =
    match client.ServerCapabilities |> Option.bind _.SemanticTokensProvider with
    | Some(U2.C1 options) -> options.Legend
    | other -> failwithf "static semantic tokens capability was expected, got %A" other

[<Test>]
let testSemanticTokensForCSharpInRazorFile () =
    use client = rentFixture "razorProject"
    let legend = semanticTokensLegend client

    use indexCshtmlFile = client.Open("Project/Views/Home/Index.cshtml")


    let tokensOf (semanticTokens: SemanticTokens option) =
        semanticTokens
        |> Option.map (decodeSemanticToken legend)
        |> Option.defaultValue [||]
        |> Array.map (fun t -> t.Line, t.StartChar, t.Length, t.TokenType)

    let semanticTokensParams: SemanticTokensParams =
        { PartialResultToken = None
          WorkDoneToken = None
          TextDocument = { Uri = indexCshtmlFile.Uri } }

    let semanticTokens: SemanticTokens option =
        client.Request("textDocument/semanticTokens/full", semanticTokensParams)

    // @model Project.Models.IndexViewModel
    // @Model.Output
    Assert.That(
        tokensOf semanticTokens
        |> Array.filter (fun (_, _, _, tokenType) -> tokenType <> "keyword"),
        Is.EqualTo<(uint32 * uint32 * uint32 * string) array>(
            [| (0u, 7u, 7u, "namespace")
               (0u, 14u, 1u, "operator")
               (0u, 15u, 6u, "namespace")
               (0u, 21u, 1u, "operator")
               (0u, 22u, 14u, "class")
               (1u, 1u, 5u, "property")
               (1u, 6u, 1u, "operator")
               (1u, 7u, 6u, "property") |]
        )
    )

    // a range request returns the tokens in that range only
    let semanticTokensRangeParams: SemanticTokensRangeParams =
        { PartialResultToken = None
          WorkDoneToken = None
          TextDocument = { Uri = indexCshtmlFile.Uri }
          Range =
            { Start = { Line = 1u; Character = 1u }
              End = { Line = 1u; Character = 13u } } }

    let rangeSemanticTokens: SemanticTokens option =
        client.Request("textDocument/semanticTokens/range", semanticTokensRangeParams)

    Assert.That(
        tokensOf rangeSemanticTokens,
        Is.EqualTo<(uint32 * uint32 * uint32 * string) array>(
            [| (1u, 1u, 5u, "property")
               (1u, 6u, 1u, "operator")
               (1u, 7u, 6u, "property") |]
        )
    )

// Razor and markup tokens come from each SDK's tag-helper-rewritten syntax tree, whose
// accessor changes between SDKs
// (older 10.0 bands only: the newest is what razorProject's own global.json resolves to)
[<TestCase("10.0.100")>]
[<TestCase("10.0.300")>]
let testSemanticTokensForRazorAndMarkupInRazorFileWithEachSdk (sdkVersion: string) =
    use client = rentFixtureWithSdk "razorProject" sdkVersion "latestPatch" "net10.0"
    let legend = semanticTokensLegend client

    use markupCshtmlFile = client.Open("Project/Views/Home/Markup.cshtml")


    let semanticTokensParams: SemanticTokensParams =
        { PartialResultToken = None
          WorkDoneToken = None
          TextDocument = { Uri = markupCshtmlFile.Uri } }

    let semanticTokens: SemanticTokens option =
        client.Request("textDocument/semanticTokens/full", semanticTokensParams)

    let lines = markupCshtmlFile.GetFileContents().ReplaceLineEndings("\n").Split('\n')

    // (token text, token type), easier to read than positions
    let tokens =
        semanticTokens
        |> Option.map (decodeSemanticToken legend)
        |> Option.defaultValue [||]
        |> Array.map (fun t -> lines[int t.Line].Substring(int t.StartChar, int t.Length), t.TokenType)

    // Tag helper elements are classes, their bound attributes properties; plain HTML
    // elements are types, their attributes properties, literal attribute values (with their
    // quotes) strings.  `<a asp-action>` is a tag helper element: AnchorTagHelper targets `a`
    // by name.
    let expected: (string * string) array =
        [| ("@", "keyword")
           ("model", "keyword")
           ("Project", "namespace")
           (".", "operator")
           ("Models", "namespace")
           (".", "operator")
           ("IndexViewModel", "class")
           ("@* razor comment *@", "comment")
           ("<!-- html comment -->", "comment")
           ("div", "type")
           ("class", "property")
           ("\"", "string")
           ("box", "string")
           ("\"", "string")
           ("a", "class")
           ("asp-action", "property")
           ("href", "property")
           ("\"", "string")
           ("#", "string")
           ("\"", "string")
           ("a", "class")
           ("environment", "class")
           ("include", "property")
           ("p", "type")
           ("p", "type")
           ("environment", "class")
           ("input", "class")
           ("asp-for", "property")
           ("Output", "property")
           ("disabled", "property")
           ("div", "type") |]

    Assert.That(tokens, Is.EqualTo<(string * string) array>(expected))
