module CSharpLanguageServer.Tests.HoverTests

open System.Threading

open NUnit.Framework
open Ionide.LanguageServerProtocol.Types

open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures

[<Test>]
let testHoverWorksInCSharpFile () =
    use client = rentFixture "genericProject"
    use classFile = client.Open("Project/Class.cs")

    //
    // check hover at method name
    //
    let hover0Params: HoverParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 4u; Character = 16u }
          WorkDoneToken = None }

    let hover0: Hover option = client.Request("textDocument/hover", hover0Params)

    match hover0 with
    | Some hover ->
        match hover.Contents with
        | U3.C1 c ->
            Assert.That(c.Kind, Is.EqualTo(MarkupKind.Markdown))
            Assert.That(c.Value.ReplaceLineEndings("\n"), Is.EqualTo("```csharp\nvoid Class.MethodA(string arg)\n```"))
        | _ -> failwith "C1 was expected"

        // the hovered token, `MethodA`
        Assert.That(
            hover.Range,
            Is.EqualTo(
                Some
                    { Start = { Line = 4u; Character = 16u }
                      End = { Line = 4u; Character = 23u } }
            )
        )

    | _ -> failwith "Some (U3.C1 c) was expected"

    //
    // check hover on `string` value (external System.String type)
    //
    let hover1Params: HoverParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 6u; Character = 8u }
          WorkDoneToken = None }

    let hover1: Hover option = client.Request("textDocument/hover", hover1Params)

    match hover1 with
    | Some { Contents = U3.C1 c } ->
        Assert.That(c.Kind, Is.EqualTo(MarkupKind.Markdown))

        Assert.That(
            c.Value.ReplaceLineEndings("\n"),
            Is.EqualTo("```csharp\nstring\n```\n\nRepresents text as a sequence of UTF-16 code units.")
        )
    | _ -> failwith "Some (U3.C1 c) was expected"

    //
    // check hover at beginning of the file (nothing should come up)
    //
    let hover2Params: HoverParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 0u; Character = 0u }
          WorkDoneToken = None }

    let hover2: Hover option = client.Request("textDocument/hover", hover2Params)

    Assert.That(hover2.IsNone, Is.True)

[<Test>]
let testHoverWorksInRazorFile () =
    use client = rentFixture "aspnetProject"

    use indexCshtmlFile = client.Open("Project/Views/Test/Index.cshtml")


    let hover0Params: HoverParams =
        { TextDocument = { Uri = indexCshtmlFile.Uri }
          Position = { Line = 1u; Character = 7u }
          WorkDoneToken = None }

    let hover0: Hover option = client.Request("textDocument/hover", hover0Params)

    Assert.That(hover0.IsSome, Is.True)

    match hover0 with
    | Some { Contents = U3.C1 c } ->
        Assert.That(c.Kind, Is.EqualTo(MarkupKind.Markdown))
        Assert.That(c.Value.ReplaceLineEndings("\n"), Is.EqualTo("```csharp\nstring? IndexViewModel.Output\n```"))

    | _ -> failwith "Some (U3.C1 c) was expected"

// Finding the generated document and the position in it goes through each SDK's Razor
// generator differently (SDK 8 through #line, the rest through the code document)
[<TestCaseSource(typeof<RazorSdks>, "All")>]
let testHoverWorksInRazorFileWithEachSdk (sdkVersion: string, rollForward: string, tfm: string) =
    use client = rentFixtureWithSdk "razorProject" sdkVersion rollForward tfm

    use indexCshtmlFile = client.Open("Project/Views/Home/Index.cshtml")


    let hoverParams: HoverParams =
        { TextDocument = { Uri = indexCshtmlFile.Uri }
          Position = { Line = 1u; Character = 7u }
          WorkDoneToken = None }

    let hover: Hover option = client.Request("textDocument/hover", hoverParams)

    match hover with
    | Some { Contents = U3.C1 c } ->
        Assert.That(c.Value.ReplaceLineEndings("\n"), Is.EqualTo("```csharp\nstring? IndexViewModel.Output\n```"))
    | _ -> failwithf "Some (U3.C1 c) was expected, got %A" hover

    // a bound tag helper attribute: SDK 9 keeps its type and property names in metadata
    use markupCshtmlFile = client.Open("Project/Views/Home/Markup.cshtml")

    let tagHelperHoverParams: HoverParams =
        { TextDocument = { Uri = markupCshtmlFile.Uri }
          Position = { Line = 4u; Character = 8u }
          WorkDoneToken = None }

    let tagHelperHover: Hover option =
        client.Request("textDocument/hover", tagHelperHoverParams)

    match tagHelperHover with
    | None when sdkVersion.StartsWith "8." -> () // no code document, so no tag helpers
    | Some { Contents = U3.C1 c } -> Assert.That(c.Value, Does.Contain "AnchorTagHelper.Action")
    | _ -> failwithf "Some (U3.C1 c) was expected, got %A" tagHelperHover

[<Test>]
let testHoverWorksOnTagHelpersInRazorFile () =
    use client = rentFixture "razorProject"
    use markupCshtmlFile = client.Open("Project/Views/Home/Markup.cshtml")

    let hoverAt line character : Hover option =
        let hoverParams: HoverParams =
            { TextDocument = { Uri = markupCshtmlFile.Uri }
              Position = { Line = line; Character = character }
              WorkDoneToken = None }

        client.Request("textDocument/hover", hoverParams)

    let hoverText line character =
        match hoverAt line character with
        | Some { Contents = U3.C1 c } -> c.Value
        | other -> failwithf "Some (U3.C1 c) was expected, got %A" other

    // <environment include="Development">: the element is EnvironmentTagHelper, its
    // attribute the Include property
    Assert.That(hoverText 5u 6u, Does.Contain "EnvironmentTagHelper")
    Assert.That(hoverText 5u 18u, Does.Contain "EnvironmentTagHelper.Include")

    // <a asp-action="Index" href="#">: asp-action is bound, href isn't
    Assert.That(hoverText 4u 8u, Does.Contain "AnchorTagHelper.Action")
    Assert.That(hoverAt 4u 27u, Is.EqualTo(None: Hover option))

    // the hover covers the whole name: the client would split `asp-action` at `-`
    let hoverRange line character =
        hoverAt line character
        |> Option.bind _.Range
        |> Option.map (fun r -> r.Start.Line, r.Start.Character, r.End.Line, r.End.Character)

    Assert.That(hoverRange 4u 12u, Is.EqualTo(Some(4u, 7u, 4u, 17u)))
    Assert.That(hoverRange 5u 6u, Is.EqualTo(Some(5u, 5u, 5u, 16u)))

    // <input asp-for="Output">: the C# in the value
    Assert.That(hoverRange 6u 22u, Is.EqualTo(Some(6u, 20u, 6u, 26u)))

[<Test>]
let testHoverWorksOnDirectivesInRazorFile () =
    use client = rentFixture "razorProject"
    use markupCshtmlFile = client.Open("Project/Views/Home/Markup.cshtml")

    let hoverAt line character : Hover option =
        let hoverParams: HoverParams =
            { TextDocument = { Uri = markupCshtmlFile.Uri }
              Position = { Line = line; Character = character }
              WorkDoneToken = None }

        client.Request("textDocument/hover", hoverParams)

    // @mo|del Project.Models.IndexViewModel: the directive's description, over its keyword
    match hoverAt 0u 3u with
    | Some { Contents = U3.C1 c; Range = range } ->
        Assert.That(c.Value, Does.Contain "@model")
        Assert.That(c.Value, Does.Contain "model for the page")

        Assert.That(
            range,
            Is.EqualTo(
                Some
                    { Start = { Line = 0u; Character = 1u }
                      End = { Line = 0u; Character = 6u } }
            )
        )
    | other -> failwithf "Some (U3.C1 c) was expected, got %A" other

    // @model Project.Models.Index|ViewModel: still the C# type
    match hoverAt 0u 30u with
    | Some { Contents = U3.C1 c } -> Assert.That(c.Value, Does.Contain "IndexViewModel")
    | other -> failwithf "Some (U3.C1 c) was expected, got %A" other

[<Test>]
let testHoverWorksWithLowercasedDriveLetterUri () =
    use client = activateFixture "genericProject"
    use classFile = client.Open("Project/Class.cs")

    // A client may send a lowercase drive letter while the workspace root was
    // announced with an uppercase one; on windows both name the same file.
    // On non-windows paths (no drive letter) the rewrite is a no-op.
    let lowercasedUri =
        System.Text.RegularExpressions.Regex.Replace(
            classFile.Uri,
            "^file:///([A-Z]):",
            fun m -> "file:///" + m.Groups[1].Value.ToLowerInvariant() + ":"
        )

    // a didOpen with the mismatched casing must reach the document too
    let didOpenParams: DidOpenTextDocumentParams =
        { TextDocument =
            { Uri = lowercasedUri
              LanguageId = "csharp"
              Version = 1
              Text = System.IO.File.ReadAllText(System.Uri(classFile.Uri).LocalPath) } }

    client.Notify("textDocument/didOpen", didOpenParams)

    let hoverParams: HoverParams =
        { TextDocument = { Uri = lowercasedUri }
          Position = { Line = 4u; Character = 16u }
          WorkDoneToken = None }

    let hover: Hover option = client.Request("textDocument/hover", hoverParams)

    match hover with
    | Some { Contents = U3.C1 c } ->
        Assert.That(c.Value.ReplaceLineEndings("\n"), Is.EqualTo("```csharp\nvoid Class.MethodA(string arg)\n```"))
    | _ -> Assert.Fail("hover through a lowercased drive-letter uri should answer contents")
