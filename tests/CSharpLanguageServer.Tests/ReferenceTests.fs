module CSharpLanguageServer.Tests.ReferenceTests

open System
open System.Threading

open NUnit.Framework
open Ionide.LanguageServerProtocol.Types

open CSharpLanguageServer.Types
open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures

[<Test>]
let testReferenceWorks () =
    use client = rentFixture "genericProject"
    use classFile = client.Open("Project/Class.cs")

    //
    // try references request at `using` token in the file on line 0 -- should return 0 results
    //
    let referenceParams0: ReferenceParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 0u; Character = 0u }
          WorkDoneToken = None
          PartialResultToken = None
          Context = { IncludeDeclaration = false } }

    let locations0: Location[] option =
        client.Request("textDocument/references", referenceParams0)

    Assert.That(locations0.IsNone, Is.True)

    //
    // try references request at MethodA declaration on line 2
    //
    let referenceParams1: ReferenceParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 4u; Character = 16u }
          WorkDoneToken = None
          PartialResultToken = None
          Context = { IncludeDeclaration = false } }

    let locations1: Location[] option =
        client.Request("textDocument/references", referenceParams1)

    let expectedLocations1: Location array =
        [| { Uri = classFile.Uri
             Range =
               { Start = { Line = 12u; Character = 8u }
                 End = { Line = 12u; Character = 15u } } } |]

    Assert.That(locations1.Value, Is.EqualTo(box expectedLocations1))

    //
    // try references request at MethodA declaration on line 2
    // (with IncludeDeclaration=true)
    //
    let referenceParams2: ReferenceParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 4u; Character = 16u }
          WorkDoneToken = None
          PartialResultToken = None
          Context = { IncludeDeclaration = true } }

    let locations2: Location[] option =
        client.Request("textDocument/references", referenceParams2)

    let expectedLocations2: Location array =
        [| { Uri = classFile.Uri
             Range =
               { Start = { Line = 4u; Character = 16u }
                 End = { Line = 4u; Character = 23u } } }

           { Uri = classFile.Uri
             Range =
               { Start = { Line = 12u; Character = 8u }
                 End = { Line = 12u; Character = 15u } } } |]

    Assert.That(locations2.Value, Is.EqualTo(box expectedLocations2))

[<Test>]
let testReferenceWithIncludeDeclarationDecompilesForBclSymbol () =
    // Regression test: textDocument/references with IncludeDeclaration=true on a BCL
    // method (Console.WriteLine) should include the decompiled definition location as a
    // csharp: URI when useMetadataUris=true, just like textDocument/definition does.
    use client = rentFixture "genericProject"
    use classFile = client.Open "Project/Class.cs"

    // Class.cs line 7 (0-indexed): Console.WriteLine(str);
    //                                       ^^^^^^^^^
    //                                       char 16-25
    let referenceParams: ReferenceParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 7u; Character = 16u }
          WorkDoneToken = None
          PartialResultToken = None
          Context = { IncludeDeclaration = true } }

    let locations: Location[] option =
        client.Request("textDocument/references", referenceParams)

    let expectedDefUri =
        client.SolutionDir
        |> Uri
        |> string
        |> _.Substring("file:///".Length)
        |> sprintf "csharp:/%s/Project/Project.csproj/decompiled/System.Console.cs"

    Assert.That(locations.IsSome, Is.True, "Expected Some locations")

    let defLocations =
        locations.Value |> Array.filter (fun l -> l.Uri.StartsWith "csharp:")

    Assert.That(defLocations.Length > 0, Is.True, "Expected at least one decompiled definition location")

    for loc in defLocations do
        Assert.That(loc.Uri, Is.EqualTo(expectedDefUri))

[<Test>]
let testReferenceIncludeDeclarationWorksAcrossProjectsWithDifferentMetadataReferences () =
    // Regression test for a crash observed in the wild (csharp-ls-rpc.log): a
    // textDocument/references request with IncludeDeclaration=true on a symbol whose
    // declaration lives in metadata (e.g. a NuGet package) crashed with
    //   -32603 Internal error: Exception
    //   "A non-null value was expected: compilation.GetMetadataReference(containingAssembly)"
    //
    // Root cause: References.fs resolves decompiled/metadata locations using
    // `let anyProject = solution.Projects |> Seq.head` -- an arbitrary "first" project in
    // the solution, not necessarily one that references the symbol's containing assembly.
    // `compilation.GetMetadataReference(containingAssembly)` returns null when the chosen
    // project's compilation has no reference to that assembly, which `Util.nonNull` then
    // turns into an unhandled exception.
    //
    // This fixture reproduces that: ProjectA is listed first in Solution.sln and does NOT
    // reference Newtonsoft.Json; ProjectB (listed second) does, and uses
    // JsonConvert.SerializeObject. `solution.Projects |> Seq.head` picks ProjectA, whose
    // compilation has no metadata reference for the Newtonsoft.Json assembly.
    //
    // The server's restore on load (like in the platformSpecificTfm regression test) is
    // what makes this meaningful: it produces a project.assets.json for ProjectB so
    // JsonConvert actually resolves to a real (metadata) symbol instead of a compile error.
    use client = rentFixture "multiProjectReferencesMetadata"

    use classBFile = client.Open "ProjectB/ClassB.cs"

    // ClassB.cs line 4 (0-indexed): `        return Newtonsoft.Json.JsonConvert.SerializeObject(value);`
    //                                                                ^^^^^^^^^^^^^^^^
    //                                                                char 43-58
    let referenceParams: ReferenceParams =
        { TextDocument = { Uri = classBFile.Uri }
          Position = { Line = 4u; Character = 48u }
          WorkDoneToken = None
          PartialResultToken = None
          Context = { IncludeDeclaration = true } }

    let locations: Location[] option =
        client.Request("textDocument/references", referenceParams)

    Assert.That(locations.IsSome, Is.True, "Expected Some locations")
    Assert.That(locations.Value.Length > 0, Is.True, "Expected at least one location")

[<Test>]
let testReferenceWorksToRazorPageReferencedValue () =
    use client = rentFixture "razorProject"

    use testIndexViewModelCsFile = client.Open "Project/Models/Test/IndexViewModel.cs"
    use testControllerCsFile = client.Open "Project/Controllers/TestController.cs"
    use indexCshtmlFile = client.Open "Project/Views/Test/Index.cshtml"

    use completionTestsCshtmlFile =
        client.Open "Project/Views/Test/CompletionTests.cshtml"


    let referenceParams0: ReferenceParams =
        { TextDocument = { Uri = testIndexViewModelCsFile.Uri }
          Position = { Line = 3u; Character = 20u }
          WorkDoneToken = None
          PartialResultToken = None
          Context = { IncludeDeclaration = false } }

    let locations0: Location[] option =
        client.Request("textDocument/references", referenceParams0)

    Assert.That(locations0.IsSome, Is.True)
    Assert.That(locations0.Value.Length, Is.EqualTo(3))

    let expectedLocations0: Location array =
        [| { Uri = testControllerCsFile.Uri
             Range =
               { Start = { Line = 11u; Character = 12u }
                 End = { Line = 11u; Character = 18u } } }

           { Uri = completionTestsCshtmlFile.Uri
             Range =
               { Start = { Line = 3u; Character = 13u }
                 End = { Line = 3u; Character = 19u } } }

           { Uri = indexCshtmlFile.Uri
             Range =
               { Start = { Line = 1u; Character = 7u }
                 End = { Line = 1u; Character = 13u } } } |]

    let sortedLocations0 =
        locations0.Value
        |> Array.sortBy (fun f -> f.Uri, f.Range.Start.Line, f.Range.Start.Character)

    Assert.That(sortedLocations0, Is.EqualTo(box expectedLocations0))

    //
    // do same but with IncludeDeclaration=true
    //
    let referenceParams1: ReferenceParams =
        { TextDocument = { Uri = testIndexViewModelCsFile.Uri }
          Position = { Line = 3u; Character = 20u }
          WorkDoneToken = None
          PartialResultToken = None
          Context = { IncludeDeclaration = true } }

    let locations1: Location[] option =
        client.Request("textDocument/references", referenceParams1)

    Assert.That(locations1.IsSome, Is.True)
    Assert.That(locations1.Value.Length, Is.EqualTo(6))

    let expectedLocations1: Location array =
        [| { Uri = testControllerCsFile.Uri
             Range =
               { Start = { Line = 11u; Character = 12u }
                 End = { Line = 11u; Character = 18u } } }

           { Uri = testIndexViewModelCsFile.Uri
             Range =
               { Start = { Line = 3u; Character = 19u }
                 End = { Line = 3u; Character = 25u } } }

           { Uri = testIndexViewModelCsFile.Uri
             Range =
               { Start = { Line = 3u; Character = 28u }
                 End = { Line = 3u; Character = 31u } } }

           { Uri = testIndexViewModelCsFile.Uri
             Range =
               { Start = { Line = 3u; Character = 33u }
                 End = { Line = 3u; Character = 36u } } }

           { Uri = completionTestsCshtmlFile.Uri
             Range =
               { Start = { Line = 3u; Character = 13u }
                 End = { Line = 3u; Character = 19u } } }

           { Uri = indexCshtmlFile.Uri
             Range =
               { Start = { Line = 1u; Character = 7u }
                 End = { Line = 1u; Character = 13u } } } |]

    let sortedLocations1 =
        locations1.Value
        |> Array.sortBy (fun f -> f.Uri, f.Range.Start.Line, f.Range.Start.Character)

    Assert.That(sortedLocations1, Is.EqualTo(box expectedLocations1))

[<Test>]
let testReferenceWorksFromRazorPageReferencedValue () =
    use client = rentFixture "razorProject"

    use testIndexViewModelCsFile = client.Open "Project/Models/Test/IndexViewModel.cs"
    use testControllerCsFile = client.Open "Project/Controllers/TestController.cs"
    use indexCshtmlFile = client.Open "Project/Views/Test/Index.cshtml"

    use completionTestsCshtmlFile =
        client.Open "Project/Views/Test/CompletionTests.cshtml"


    let referenceParams0: ReferenceParams =
        { TextDocument = { Uri = indexCshtmlFile.Uri }
          Position = { Line = 1u; Character = 7u }
          WorkDoneToken = None
          PartialResultToken = None
          Context = { IncludeDeclaration = true } }

    let locations0: Location[] option =
        client.Request("textDocument/references", referenceParams0)

    Assert.That(locations0.IsSome, Is.True)
    Assert.That(locations0.Value.Length, Is.EqualTo(6))

    let expectedLocations0: Location array =
        [| { Uri = testControllerCsFile.Uri
             Range =
               { Start = { Line = 11u; Character = 12u }
                 End = { Line = 11u; Character = 18u } } }

           { Uri = testIndexViewModelCsFile.Uri
             Range =
               { Start = { Line = 3u; Character = 19u }
                 End = { Line = 3u; Character = 25u } } }

           { Uri = testIndexViewModelCsFile.Uri
             Range =
               { Start = { Line = 3u; Character = 28u }
                 End = { Line = 3u; Character = 31u } } }

           { Uri = testIndexViewModelCsFile.Uri
             Range =
               { Start = { Line = 3u; Character = 33u }
                 End = { Line = 3u; Character = 36u } } }

           { Uri = completionTestsCshtmlFile.Uri
             Range =
               { Start = { Line = 3u; Character = 13u }
                 End = { Line = 3u; Character = 19u } } }

           { Uri = indexCshtmlFile.Uri
             Range =
               { Start = { Line = 1u; Character = 7u }
                 End = { Line = 1u; Character = 13u } } } |]

    let sortedLocations0 =
        locations0.Value
        |> Array.sortBy (fun f -> f.Uri, f.Range.Start.Line, f.Range.Start.Character)

    Assert.That(sortedLocations0, Is.EqualTo(box expectedLocations0))

[<Test>]
let testReferencesOfTagHelperAreItsTagsAndAttributesInRazorFiles () =
    use client = rentFixture "razorProject"
    use markupCshtmlFile = client.Open("Project/Views/Home/Markup.cshtml")

    let referencesAt line character =
        let referenceParams: ReferenceParams =
            { TextDocument = { Uri = markupCshtmlFile.Uri }
              Position = { Line = line; Character = character }
              WorkDoneToken = None
              PartialResultToken = None
              Context = { IncludeDeclaration = false } }

        let locations: Location[] option =
            client.Request("textDocument/references", referenceParams)

        locations
        |> Option.defaultValue [||]
        |> Array.filter (fun l -> l.Uri = markupCshtmlFile.Uri)
        |> Array.map (fun l -> l.Range.Start.Line, l.Range.Start.Character, l.Range.End.Character)
        |> Array.sort

    // <environment include="Development">...</environment>: both tags
    Assert.That(referencesAt 5u 6u, Is.EqualTo<(uint32 * uint32 * uint32) array>([| (5u, 5u, 16u); (5u, 51u, 62u) |]))

    // <a asp-action="Index" href="#">
    Assert.That(referencesAt 4u 8u, Is.EqualTo<(uint32 * uint32 * uint32) array>([| (4u, 7u, 17u) |]))

[<Test>]
let ``test textDocument/references works in a decompiled csharp:/ document`` () =
    use client = rentFixture "genericProject"

    let csharpUriForSystemString =
        client.SolutionDir
        |> Uri
        |> string
        |> _.Substring("file:///".Length)
        |> sprintf "csharp:/%s/Project/Project.csproj/decompiled/System.String.cs"

    let metadataParams: CSharpMetadataParams =
        { TextDocument = { Uri = csharpUriForSystemString } }

    let _: CSharpMetadataResponse option =
        client.Request("csharp/metadata", metadataParams)

    // `Empty` in `public static readonly string Empty;`
    let referenceParams: ReferenceParams =
        { TextDocument = { Uri = csharpUriForSystemString }
          Position = { Line = 15u; Character = 31u }
          WorkDoneToken = None
          PartialResultToken = None
          Context = { IncludeDeclaration = true } }

    let locations: Location[] option =
        client.Request("textDocument/references", referenceParams)

    let expectedLocations: Location array =
        [| { Uri = csharpUriForSystemString
             Range =
               { Start = { Line = 15u; Character = 31u }
                 End = { Line = 15u; Character = 36u } } } |]

    Assert.That(locations, Is.EqualTo(Some expectedLocations))

[<Test>]
let ``test textDocument/references on an override leaves out sibling overrides`` () =
    // Like Roslyn's own Find References: from Derived.Name the search goes up to Base.Name (a call
    // through Base may reach Derived.Name) but not back down to Other.Name, whose calls never
    // reach Derived.Name. Cascading both ways also made this search walk every override of a
    // widely overridden member, such as object.ToString.
    use client = rentFixture "genericProject"

    use classFile =
        client.OpenWithText(
            "Project/Class.cs",
            """class Base { public virtual string Name() => "b"; }
class Derived : Base { public override string Name() => "d"; }
class Other : Base { public override string Name() => "o"; }
class Use {
    string A(Derived d) => d.Name();
    string B(Other o) => o.Name();
    string C(Base b) => b.Name();
}
"""
        )

    let referenceParams: ReferenceParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 1u; Character = 46u }
          WorkDoneToken = None
          PartialResultToken = None
          Context = { IncludeDeclaration = false } }

    let locations: Location[] option =
        client.Request("textDocument/references", referenceParams)

    let referencedLines =
        locations
        |> Option.defaultValue [||]
        |> Array.map _.Range.Start.Line
        |> Array.sort

    Assert.That(referencedLines, Is.EqualTo(box [| 4u; 6u |]))
