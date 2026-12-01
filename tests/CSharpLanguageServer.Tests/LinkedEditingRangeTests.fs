module CSharpLanguageServer.Tests.LinkedEditingRangeTests

open NUnit.Framework
open Ionide.LanguageServerProtocol.Types

open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures

[<Test>]
let ``textDocument/linkedEditingRange links an element's start and end tag names in .cshtml`` () =
    use client = rentFixture "razorProject"
    use cshtmlFile = client.Open "Project/Views/Home/HtmlMarkup.cshtml"

    let rangesAt line character =
        let linkedEditingRangeParams: LinkedEditingRangeParams =
            { TextDocument = { Uri = cshtmlFile.Uri }
              Position = { Line = line; Character = character }
              WorkDoneToken = None }

        let ranges: LinkedEditingRanges option =
            client.Request("textDocument/linkedEditingRange", linkedEditingRangeParams)

        ranges
        |> Option.map (fun r ->
            r.Ranges
            |> Array.map (fun r -> r.Start.Line, r.Start.Character, r.End.Character))

    let ulTags = Some [| (2u, 5u, 7u); (4u, 6u, 8u) |]

    // <u|l> and </ul|>
    Assert.That(rangesAt 2u 6u, Is.EqualTo ulTags)
    Assert.That(rangesAt 4u 8u, Is.EqualTo ulTags)

    // inside the element's content, and in C#
    Assert.That(rangesAt 3u 13u, Is.EqualTo None)
    Assert.That(rangesAt 8u 9u, Is.EqualTo None)

[<Test>]
let ``textDocument/linkedEditingRange returns nothing in .cs files`` () =
    use client = rentFixture "genericProject"
    use classFile = client.Open "Project/Class.cs"

    let linkedEditingRangeParams: LinkedEditingRangeParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 0u; Character = 0u }
          WorkDoneToken = None }

    let ranges: LinkedEditingRanges option =
        client.Request("textDocument/linkedEditingRange", linkedEditingRangeParams)

    Assert.That(ranges, Is.EqualTo None)
