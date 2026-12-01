module CSharpLanguageServer.Tests.DocumentHighlightTests

open System
open System.Threading

open NUnit.Framework
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.Server

open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures

[<Test>]
let ``test textDocument/documentHighlight works in .cs file`` () =
    use client = rentFixture "genericProject"
    use classFile = client.Open "Project/Class.cs"

    let highlightParams: DocumentHighlightParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 12u; Character = 8u }
          WorkDoneToken = None
          PartialResultToken = None }

    let highlights: DocumentHighlight[] option =
        client.Request("textDocument/documentHighlight", highlightParams)

    let expectedHighlights: DocumentHighlight list =
        [ { Range =
              { Start = { Line = 4u; Character = 16u }
                End = { Line = 4u; Character = 23u } }
            Kind = Some DocumentHighlightKind.Read }

          { Range =
              { Start = { Line = 12u; Character = 8u }
                End = { Line = 12u; Character = 15u } }
            Kind = Some DocumentHighlightKind.Read } ]

    Assert.That(highlights |> Option.map List.ofArray, Is.EqualTo(Some expectedHighlights))

[<Test>]
let ``test textDocument/documentHighlight works in .cshtml file`` () =
    use client = rentFixture "razorProject"
    use indexCshtmlFile = client.Open "Project/Views/Test/Index.cshtml"


    let highlightParams: DocumentHighlightParams =
        { TextDocument = { Uri = indexCshtmlFile.Uri }
          Position = { Line = 1u; Character = 1u }
          WorkDoneToken = None
          PartialResultToken = None }

    let highlights: DocumentHighlight[] option =
        client.Request("textDocument/documentHighlight", highlightParams)

    let expectedHighlights: DocumentHighlight list =
        [ { Range =
              { Start = { Line = 1u; Character = 1u }
                End = { Line = 1u; Character = 6u } }
            Kind = Some DocumentHighlightKind.Read } ]

    Assert.That(highlights |> Option.map List.ofArray, Is.EqualTo(Some expectedHighlights))

[<Test>]
let ``test textDocument/documentHighlight works on tag helpers in .cshtml file`` () =
    use client = rentFixture "razorProject"
    use markupCshtmlFile = client.Open("Project/Views/Home/Markup.cshtml")

    // <environment include="Development">...</environment>
    let highlightParams: DocumentHighlightParams =
        { TextDocument = { Uri = markupCshtmlFile.Uri }
          Position = { Line = 5u; Character = 6u }
          WorkDoneToken = None
          PartialResultToken = None }

    let highlights: DocumentHighlight[] option =
        client.Request("textDocument/documentHighlight", highlightParams)

    let ranges =
        highlights
        |> Option.defaultValue [||]
        |> Array.map (fun h -> h.Range.Start.Line, h.Range.Start.Character, h.Range.End.Character)
        |> Array.sort

    Assert.That(ranges, Is.EqualTo<(uint32 * uint32 * uint32) array>([| (5u, 5u, 16u); (5u, 51u, 62u) |]))

[<Test>]
let ``test textDocument/documentHighlight highlights matching tags in .cshtml markup`` () =
    use client = rentFixture "razorProject"
    use cshtmlFile = client.Open "Project/Views/Home/HtmlMarkup.cshtml"

    let highlightsAt line character =
        let highlightParams: DocumentHighlightParams =
            { TextDocument = { Uri = cshtmlFile.Uri }
              Position = { Line = line; Character = character }
              WorkDoneToken = None
              PartialResultToken = None }

        let highlights: DocumentHighlight[] option =
            client.Request("textDocument/documentHighlight", highlightParams)

        highlights
        |> Option.map (Array.map (fun h -> h.Range.Start.Line, h.Range.Start.Character, h.Range.End.Character))

    let divTags = Some [| (1u, 1u, 4u); (6u, 2u, 5u) |]

    // <d|iv class="box"> and </d|iv>
    Assert.That(highlightsAt 1u 2u, Is.EqualTo divTags)
    Assert.That(highlightsAt 6u 3u, Is.EqualTo divTags)

    // <input ... />: no end tag to match
    Assert.That(highlightsAt 5u 6u, Is.EqualTo None)
