module CSharpLanguageServer.Tests.TypeHierarchyTests

open System

open NUnit.Framework
open Ionide.LanguageServerProtocol.Types

open CSharpLanguageServer.Types
open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures

[<Test>]
let ``prepareTypeHierarchy works in a decompiled csharp:/ document`` () =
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
    let prepareParams: TypeHierarchyPrepareParams =
        { TextDocument = { Uri = csharpUriForSystemString }
          Position = { Line = 12u; Character = 20u }
          WorkDoneToken = None }

    let prepareResult: TypeHierarchyItem[] option =
        client.Request("textDocument/prepareTypeHierarchy", prepareParams)

    match prepareResult with
    | Some [| item |] ->
        Assert.That(item.Name, Is.EqualTo("String"))
        Assert.That(item.Uri, Is.EqualTo(csharpUriForSystemString))
        Assert.That(item.SelectionRange.Start, Is.EqualTo({ Line = 12u; Character = 20u }))
    | _ -> failwithf "one TypeHierarchyItem was expected, got %A" prepareResult
