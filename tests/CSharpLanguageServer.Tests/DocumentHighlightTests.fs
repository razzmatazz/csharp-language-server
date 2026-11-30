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
    use client = rentFixture "aspnetProject"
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
