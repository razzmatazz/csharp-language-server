module CSharpLanguageServer.Tests.DefinitionTests

open System

open NUnit.Framework
open Ionide.LanguageServerProtocol.Types

open CSharpLanguageServer.Types
open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures

[<Test>]
let testDefinitionWorks () =
    use client = rentFixture "genericProject"
    use classFile = client.Open("Project/Class.cs")

    let definitionParams0: DefinitionParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 0u; Character = 0u }
          WorkDoneToken = None
          PartialResultToken = None }

    let declaration0: Declaration option =
        client.Request("textDocument/definition", definitionParams0)

    Assert.That(declaration0.IsNone, Is.True)

    let definitionParams1: DefinitionParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 4u; Character = 16u }
          WorkDoneToken = None
          PartialResultToken = None }

    let declaration1: Declaration option =
        client.Request("textDocument/definition", definitionParams1)

    match declaration1 with
    | Some(U2.C2 declaration1Locations) ->
        let expectedLocations1: Location array =
            [| { Uri = classFile.Uri
                 Range =
                   { Start = { Line = 4u; Character = 16u }
                     End = { Line = 4u; Character = 23u } } } |]

        Assert.That(declaration1Locations, Is.EqualTo(box expectedLocations1))
    | _ -> failwith "U2.C2 Location[] was expected"

[<Test>]
let testDefinitionWorksInAspNetProject () =
    use client = rentFixture "razorProject"

    use testIndexViewModelCsFile = client.Open("Project/Models/Test/IndexViewModel.cs")
    use testControllerCsFile = client.Open("Project/Controllers/TestController.cs")

    let definitionParams0: DefinitionParams =
        { TextDocument = { Uri = testControllerCsFile.Uri }
          Position = { Line = 11u; Character = 12u }
          WorkDoneToken = None
          PartialResultToken = None }

    let definition0: Declaration option =
        client.Request("textDocument/definition", definitionParams0)

    let expectedLocations0: Location array =
        [| { Uri = testIndexViewModelCsFile.Uri
             Range =
               { Start = { Line = 3u; Character = 19u }
                 End = { Line = 3u; Character = 25u } } } |]

    match definition0 with
    | Some(U2.C2 definition0Locations) -> Assert.That(definition0Locations, Is.EqualTo(box expectedLocations0))
    | _ -> failwithf "Some Location[] was expected but %s received" (string definition0)

[<Test>]
let testDefinitionWorksOnTagHelperInRazorFile () =
    use client = rentFixture "razorProject"
    use markupCshtmlFile = client.Open("Project/Views/Home/Markup.cshtml")

    // <environment include="Development">
    let definitionParams: DefinitionParams =
        { TextDocument = { Uri = markupCshtmlFile.Uri }
          Position = { Line = 5u; Character = 6u }
          WorkDoneToken = None
          PartialResultToken = None }

    let definition: Declaration option =
        client.Request("textDocument/definition", definitionParams)

    match definition with
    | Some(U2.C2 [| location |]) -> Assert.That(location.Uri, Does.Contain "EnvironmentTagHelper")
    | _ -> failwithf "one Location was expected but %A received" definition

[<Test>]
let testDefinitionOnNamespaceFromMetadataReturnsNothing () =
    use client = rentFixture "genericProject"
    use classFile = client.Open("Project/Class.cs")

    // using System;
    let definitionParams: DefinitionParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 0u; Character = 6u }
          WorkDoneToken = None
          PartialResultToken = None }

    let definition: Declaration option =
        client.Request("textDocument/definition", definitionParams)

    match definition with
    | None
    | Some(U2.C2 [||]) -> ()
    | _ -> failwithf "no location was expected but %A received" definition

[<Test>]
let testDefinitionOnNamespaceFromMetadataInRazorFileReturnsNothing () =
    use client = rentFixture "razorProject"
    use definitionCshtmlFile = client.Open("Project/Views/Home/Definition.cshtml")

    // @inject Microsoft.AspNetCore.Mvc.Localization.IViewLocalizer Localizer — on `AspNetCore`
    let definitionParams: DefinitionParams =
        { TextDocument = { Uri = definitionCshtmlFile.Uri }
          Position = { Line = 0u; Character = 20u }
          WorkDoneToken = None
          PartialResultToken = None }

    let definition: Declaration option =
        client.Request("textDocument/definition", definitionParams)

    match definition with
    | None
    | Some(U2.C2 [||]) -> ()
    | _ -> failwithf "no location was expected but %A received" definition

[<Test>]
let ``definition of a type's own name in a decompiled csharp:/ document`` () =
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

    // `String` in `public sealed class String`
    let definitionParams: DefinitionParams =
        { TextDocument = { Uri = csharpUriForSystemString }
          Position = { Line = 12u; Character = 20u }
          WorkDoneToken = None
          PartialResultToken = None }

    let declaration: Declaration option =
        client.Request("textDocument/definition", definitionParams)

    let expectedLocations: Location array =
        [| { Uri = csharpUriForSystemString
             Range =
               { Start = { Line = 12u; Character = 20u }
                 End = { Line = 12u; Character = 26u } } } |]

    Assert.That(declaration, Is.EqualTo(Some(U2<Location, Location array>.C2 expectedLocations)))
