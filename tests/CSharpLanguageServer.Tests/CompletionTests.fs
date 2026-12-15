module CSharpLanguageServer.Tests.CompletionTests

open System
open System.Threading
open System.Text.Json.Nodes

open NUnit.Framework
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.Server

open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures

[<Test>]
let ``completion works in a .cs file`` () =
    use client = rentFixture "genericProject"

    // resolve provider is necessary for lsp client to resolve
    // detail and documentation props for a completion item
    let haveResolveProvider =
        client.ServerCapabilities
        |> Option.bind _.CompletionProvider
        |> Option.bind _.ResolveProvider
        |> Option.defaultValue false

    Assert.That(haveResolveProvider, Is.True)

    use classFile = client.Open("Project/ClassForCompletionTests.cs")

    let completionParams0: CompletionParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 4u; Character = 13u }
          WorkDoneToken = None
          PartialResultToken = None
          Context = None }

    let completion0: U2<CompletionItem array, CompletionList> option =
        client.Request("textDocument/completion", completionParams0)

    match completion0 with
    | Some(U2.C2 cl) ->
        Assert.That(cl.IsIncomplete, Is.False)
        Assert.That(cl.ItemDefaults.IsSome, Is.False)
        Assert.That(cl.Items.Length, Is.EqualTo(6))

        let methodAItem = cl.Items |> Seq.tryFind (fun i -> i.Label = "MethodA")

        match methodAItem with
        | None -> failwith "an item with Label 'MethodA' was expected for completion at this position"
        | Some item ->
            Assert.That(item.Label, Is.EqualTo("MethodA"))
            Assert.That(item.Detail.IsSome, Is.False)
            Assert.That(item.Documentation.IsSome, Is.False)
            Assert.That(item.Tags.IsSome, Is.False)
            Assert.That(item.InsertText, Is.EqualTo(Some "MethodA"))
            Assert.That(item.Kind, Is.EqualTo(Some CompletionItemKind.Method))
            Assert.That(item.SortText |> Option.defaultValue "", Does.EndWith("MethodA"))
            Assert.That(item.FilterText, Is.EqualTo(Some "MethodA"))
            Assert.That(item.InsertTextFormat, Is.EqualTo(None))
            Assert.That(item.CommitCharacters.IsSome, Is.False)
            Assert.That(item.TextEdit.IsSome, Is.False)
            Assert.That(item.Data.IsSome, Is.True)

            let itemResolved: CompletionItem = client.Request("completionItem/resolve", item)

            Assert.That(itemResolved.Detail, Is.EqualTo(Some "void ClassForCompletion.MethodA(string arg)"))
            Assert.That(itemResolved.Documentation.IsSome, Is.False)

        let getHashCodeItem = cl.Items |> Seq.tryFind (fun i -> i.Label = "GetHashCode")

        match getHashCodeItem with
        | None -> failwith "an item with Label 'GetHashCode' was expected for completion at this position"
        | Some item ->
            Assert.That(item.Label, Is.EqualTo("GetHashCode"))
            Assert.That(item.Detail.IsSome, Is.False)
            Assert.That(item.Documentation.IsSome, Is.False)
            Assert.That(item.Tags.IsSome, Is.False)
            Assert.That(item.InsertText, Is.EqualTo(Some "GetHashCode"))
            Assert.That(item.Kind, Is.EqualTo(Some CompletionItemKind.Method))
            Assert.That(item.SortText |> Option.defaultValue "", Does.EndWith("GetHashCode"))
            Assert.That(item.FilterText, Is.EqualTo(Some "GetHashCode"))
            Assert.That(item.InsertTextFormat, Is.EqualTo(None))
            Assert.That(item.CommitCharacters.IsSome, Is.False)
            Assert.That(item.TextEdit.IsSome, Is.False)
            Assert.That(item.Data.IsSome, Is.True)

            let itemResolved: CompletionItem = client.Request("completionItem/resolve", item)

            Assert.That(itemResolved.Detail, Is.EqualTo(Some "int object.GetHashCode()"))
            Assert.That(itemResolved.Documentation.IsSome, Is.True)

            match itemResolved.Documentation with
            | Some(U2.C2 markup) ->
                Assert.That(markup.Kind, Is.EqualTo(MarkupKind.PlainText))
                Assert.That(markup.Value, Is.EqualTo("Serves as the default hash function."))
            | _ -> failwith "Documentation w/ Kind=Markdown was expected for GetHashCode"

            ()

    | _ -> failwith "Some U2.C1 was expected"

    ()

[<Test>]
let ``completion works for extension methods`` () =
    use client = rentFixture "genericProject"

    use classFile =
        client.Open("Project/ClassForCompletionTestsWithExtensionMethods.cs")

    let completionParams0: CompletionParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 4u; Character = 13u }
          WorkDoneToken = None
          PartialResultToken = None
          Context = None }

    let completion0: U2<CompletionItem array, CompletionList> option =
        client.Request("textDocument/completion", completionParams0)

    match completion0 with
    | Some(U2.C2 cl) ->
        Assert.That(cl.Items.Length, Is.EqualTo(7))

        let methodBItem = cl.Items |> Seq.tryFind (fun i -> i.Label = "MethodB")

        match methodBItem with
        | None -> failwith "an item with Label 'MethodB' was expected for completion at this position"
        | Some item ->
            Assert.That(item.Label, Is.EqualTo("MethodB"))
            Assert.That(item.Detail.IsSome, Is.False)
            Assert.That(item.Documentation.IsSome, Is.False)
            Assert.That(item.Kind, Is.EqualTo(Some CompletionItemKind.Method))

            let itemResolved: CompletionItem = client.Request("completionItem/resolve", item)

            Assert.That(
                itemResolved.Detail,
                Is.EqualTo(Some "(extension) string ClassForCompletionWithExtensionMethods.MethodB()")
            )

            Assert.That(itemResolved.Documentation.IsSome, Is.False)

    | _ -> failwith "Some U2.C1 was expected"

[<Test>]
let ``completion works in cshtml files`` () =
    use client = rentFixture "razorProject"

    use cshtmlFile = client.Open "Project/Views/Test/CompletionTests.cshtml"


    let testCompletionResultContainsItem
        line
        character
        expectedLabel
        expectedCompletionItemKind
        (expectedDetail: string)
        (documentationTestFn: U2<string, MarkupContent> option -> bool)
        =
        let completionParams0: CompletionParams =
            { TextDocument = { Uri = cshtmlFile.Uri }
              Position = { Line = line; Character = character }
              WorkDoneToken = None
              PartialResultToken = None
              Context = None }

        let completion: U2<CompletionItem array, CompletionList> option =
            client.Request("textDocument/completion", completionParams0)

        match completion with
        | Some(U2.C2 cl) ->
            let expectedItem = cl.Items |> Seq.tryFind (fun i -> i.Label = expectedLabel)

            match expectedItem with
            | None -> failwithf "an item with Label '%s' was expected for completion at this position" expectedLabel
            | Some item ->
                Assert.That(item.Label, Is.EqualTo(expectedLabel))
                Assert.That(item.Detail.IsSome, Is.False)
                Assert.That(item.Documentation.IsSome, Is.False)
                Assert.That(item.Kind, Is.EqualTo(Some expectedCompletionItemKind))

                let itemResolved: CompletionItem = client.Request("completionItem/resolve", item)

                Assert.That(itemResolved.Detail, Is.EqualTo(Some expectedDetail))
                Assert.That(documentationTestFn itemResolved.Documentation, Is.True)

        | _ -> failwith "Some U2.C1 was expected"

    //
    // 1st completion test: (@Model.|)
    //
    testCompletionResultContainsItem
        1u
        14u
        "Output"
        CompletionItemKind.Property
        "string? Project.Models.Test.IndexViewModel.Output { get; set; }"
        _.IsNone

    //
    // 2nd completion test: @Model.|
    //
    testCompletionResultContainsItem
        2u
        13u
        "Output"
        CompletionItemKind.Property
        "string? Project.Models.Test.IndexViewModel.Output { get; set; }"
        _.IsNone

    //
    // 3nd completion test: @Model.Output.|
    //
    testCompletionResultContainsItem 3u 13u "ToString" CompletionItemKind.Method "string? object.ToString()" _.IsSome

    //
    // 4nd completion test: x.
    //
    testCompletionResultContainsItem
        6u
        6u
        "TryFormat"
        CompletionItemKind.Method
        "bool int.TryFormat(Span<byte> utf8Destination, out int bytesWritten, [ReadOnlySpan<char> format = default], [IFormatProvider? provider = null])"
        _.IsSome

[<Test>]
let ``completion works in Razor Pages cshtml files`` () =
    use client = rentFixture "razorPagesProject"

    use cshtmlFile = client.Open "Project/Pages/CompletionTests.cshtml"


    let completionLabelsAt line character =
        let completionParams: CompletionParams =
            { TextDocument = { Uri = cshtmlFile.Uri }
              Position = { Line = line; Character = character }
              WorkDoneToken = None
              PartialResultToken = None
              Context = None }

        let completion: U2<CompletionItem array, CompletionList> option =
            client.Request("textDocument/completion", completionParams)

        match completion with
        | Some(U2.C2 cl) -> cl.Items |> Array.map _.Label
        | _ -> failwith "Some U2.C2 was expected"

    // <p>@Model.|</p>
    Assert.That(completionLabelsAt 2u 10u, Does.Contain "Greeting")

    // <p>@(Model.|)</p>
    Assert.That(completionLabelsAt 3u 11u, Does.Contain "Greeting")

    // <p>@Model.|Greeting</p>
    Assert.That(completionLabelsAt 4u 10u, Does.Contain "Greeting")

// The position in the generated C# comes from each SDK's Razor generator differently, and
// `@Model.|` leaves the `.` out of what's mapped
// (older 10.0 bands only: the newest is what razorProject's own global.json resolves to)
[<TestCase("10.0.100")>]
[<TestCase("10.0.300")>]
let ``completion works in cshtml files with each Razor SDK`` (sdkVersion: string) =
    use client = rentFixtureWithSdk "razorProject" sdkVersion "latestPatch" "net10.0"

    use completionCshtmlFile = client.Open("Project/Views/Home/Completion.cshtml")


    let completionLabelsAt line character =
        let completionParams: CompletionParams =
            { TextDocument = { Uri = completionCshtmlFile.Uri }
              Position = { Line = line; Character = character }
              WorkDoneToken = None
              PartialResultToken = None
              Context = None }

        let completion: U2<CompletionItem array, CompletionList> option =
            client.Request("textDocument/completion", completionParams)

        match completion with
        | Some(U2.C2 cl) -> cl.Items |> Array.map _.Label
        | _ -> failwithf "Some (U2.C2 cl) was expected, got %A" completion

    // <p>@Model.|</p>
    Assert.That(completionLabelsAt 1u 10u, Does.Contain "Output")

    // <p>@(Model.|)</p>
    Assert.That(completionLabelsAt 2u 11u, Does.Contain "Output")

    // <env|: the tag helpers in scope are read differently per SDK
    Assert.That(completionLabelsAt 3u 4u, Does.Contain "environment")

[<Test>]
let ``completion offers tag helper elements and attributes in cshtml markup`` () =
    use client = rentFixture "razorProject"

    use cshtmlFile = client.Open("Project/Views/Home/TagHelperCompletion.cshtml")

    let completionAt line character (triggerCharacter: string option) =
        let completionParams: CompletionParams =
            { TextDocument = { Uri = cshtmlFile.Uri }
              Position = { Line = line; Character = character }
              WorkDoneToken = None
              PartialResultToken = None
              Context =
                triggerCharacter
                |> Option.map (fun c ->
                    { TriggerKind = CompletionTriggerKind.TriggerCharacter
                      TriggerCharacter = Some c }) }

        let completion: U2<CompletionItem array, CompletionList> option =
            client.Request("textDocument/completion", completionParams)

        match completion with
        | Some(U2.C2 cl) -> cl.Items
        | _ -> [||]

    let labelsAt line character =
        completionAt line character None |> Array.map _.Label

    // <env|
    let elements = completionAt 1u 4u None
    Assert.That(elements |> Array.map _.Label, Does.Contain "environment")
    Assert.That(elements |> Array.map _.Label, Does.Contain "partial")

    Assert.That(
        elements
        |> Array.tryFind (fun i -> i.Label = "environment")
        |> Option.bind _.Detail,
        Is.EqualTo(Some "Microsoft.AspNetCore.Mvc.TagHelpers.EnvironmentTagHelper")
    )

    // typing `<` itself
    Assert.That(completionAt 1u 1u (Some "<") |> Array.map _.Label, Does.Contain "environment")

    // <a href="#" |: AnchorTagHelper's attributes, not EnvironmentTagHelper's
    let anchorAttributes = labelsAt 2u 12u
    Assert.That(anchorAttributes, Does.Contain "asp-action")
    Assert.That(anchorAttributes, Does.Contain "asp-route-")
    Assert.That(anchorAttributes, Does.Not.Contain "include")

    // <environment |
    let environmentAttributes = labelsAt 3u 13u
    Assert.That(environmentAttributes, Does.Contain "include")
    Assert.That(environmentAttributes, Does.Contain "exclude")
    Assert.That(environmentAttributes, Does.Not.Contain "asp-action")

    // <a href="|#": an attribute value, not an attribute name
    Assert.That(labelsAt 2u 9u, Is.Empty)

[<Test>]
let ``completion lists in cshtml files are incomplete only without C# items`` () =
    use client = rentFixture "razorProject"

    let isIncompleteAt (file: string) line character =
        use cshtmlFile = client.Open(file)

        let completionParams: CompletionParams =
            { TextDocument = { Uri = cshtmlFile.Uri }
              Position = { Line = line; Character = character }
              WorkDoneToken = None
              PartialResultToken = None
              Context = None }

        let completion: U2<CompletionItem array, CompletionList> option =
            client.Request("textDocument/completion", completionParams)

        match completion with
        | Some(U2.C2 cl) -> cl.IsIncomplete
        | _ -> failwith "a completion list was expected at this position"

    // @mo|: directives and C#; the client filters the list as the user types
    Assert.That(isIncompleteAt "Project/Views/Home/DirectiveCompletion.cshtml" 1u 3u, Is.False)

    // <env|: tag helpers only; the next keystroke may reach C#
    Assert.That(isIncompleteAt "Project/Views/Home/TagHelperCompletion.cshtml" 1u 4u, Is.True)

[<Test>]
let ``completion offers directives after the Razor transition in cshtml files`` () =
    use client = rentFixture "razorProject"

    use cshtmlFile = client.Open("Project/Views/Home/DirectiveCompletion.cshtml")

    let itemsAt line character (triggerCharacter: string option) =
        let completionParams: CompletionParams =
            { TextDocument = { Uri = cshtmlFile.Uri }
              Position = { Line = line; Character = character }
              WorkDoneToken = None
              PartialResultToken = None
              Context =
                triggerCharacter
                |> Option.map (fun c ->
                    { TriggerKind = CompletionTriggerKind.TriggerCharacter
                      TriggerCharacter = Some c }) }

        let completion: U2<CompletionItem array, CompletionList> option =
            client.Request("textDocument/completion", completionParams)

        match completion with
        | Some(U2.C2 cl) -> cl.Items
        | _ -> [||]

    let labelsAt line character triggerCharacter =
        itemsAt line character triggerCharacter |> Array.map _.Label

    let sortTextOf label (items: CompletionItem array) =
        items |> Array.tryFind (fun i -> i.Label = label) |> Option.bind _.SortText

    // @mo|: directives, alongside the C# an implicit expression may start with
    let afterDirectivePrefix = labelsAt 1u 3u None
    Assert.That(afterDirectivePrefix, Does.Contain "model")
    Assert.That(afterDirectivePrefix, Does.Contain "inject")
    Assert.That(afterDirectivePrefix, Does.Contain "section")
    Assert.That(afterDirectivePrefix, Does.Contain "Model")

    // but not the generated code's own fields, our completion copy of the class, or the
    // RazorPage members only generated code calls; the ones views use stay
    Assert.That(afterDirectivePrefix, Does.Not.Contain "__tagHelperRunner")
    Assert.That(afterDirectivePrefix, Does.Not.Contain "__tagHelperExecutionContext")
    Assert.That(afterDirectivePrefix, Does.Not.Contain "Views_Home_DirectiveCompletion__Completion")
    Assert.That(afterDirectivePrefix, Does.Not.Contain "BeginContext")
    Assert.That(afterDirectivePrefix, Does.Not.Contain "WriteLiteral")
    Assert.That(afterDirectivePrefix, Does.Contain "Html")
    Assert.That(afterDirectivePrefix, Does.Contain "ViewBag")
    Assert.That(afterDirectivePrefix, Does.Contain "RenderBody")
    Assert.That(afterDirectivePrefix, Does.Contain "Write")

    // typing `@` itself
    let afterTransition = labelsAt 2u 1u (Some "@")
    Assert.That(afterTransition, Does.Contain "model")
    Assert.That(afterTransition, Does.Contain "using")

    // someone@|example.com: an email address in markup, not a transition
    Assert.That(labelsAt 3u 11u (Some "@"), Does.Not.Contain "model")

    // at the start of a line, directives and keywords sort before C#
    let atLineStart = itemsAt 1u 3u None
    Assert.That(sortTextOf "model" atLineStart, Is.EqualTo(Some "0model"))
    Assert.That(sortTextOf "if" atLineStart, Is.EqualTo(Some "0if"))
    Assert.That(sortTextOf "Model" atLineStart |> Option.defaultValue "", Does.StartWith "1")

    // <p>@Mo|</p>: inline, only keywords are valid, sorting after C#
    let midLine = itemsAt 5u 6u None
    Assert.That(midLine |> Array.map _.Label, Does.Not.Contain "model")
    Assert.That(midLine |> Array.map _.Label, Does.Contain "Model")
    Assert.That(sortTextOf "if" midLine, Is.EqualTo(Some "2if"))

    // an indented line still starts with the `@`
    Assert.That(labelsAt 6u 7u None, Does.Contain "using")

[<TestCase("<")>]
[<TestCase("@")>]
[<TestCase("\"")>]
let ``completion triggered by a Razor trigger character does nothing in cs files`` (triggerCharacter: string) =
    use client = rentFixture "genericProject"
    use classFile = client.Open("Project/ClassForCompletionTests.cs")

    // `this.|`, where completion without the trigger character offers members
    let completionParams: CompletionParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 4u; Character = 13u }
          WorkDoneToken = None
          PartialResultToken = None
          Context =
            Some
                { TriggerKind = CompletionTriggerKind.TriggerCharacter
                  TriggerCharacter = Some triggerCharacter } }

    let completion: U2<CompletionItem array, CompletionList> option =
        client.Request("textDocument/completion", completionParams)

    Assert.That(completion, Is.EqualTo(None: U2<CompletionItem array, CompletionList> option))

[<Test>]
let ``completion works in tag helper asp-for values`` () =
    use client = rentFixture "razorProject"

    use aspForCshtmlFile = client.Open("Project/Views/Home/AspFor.cshtml")

    let completionLabelsAtWith (triggerCharacter: string option) line character =
        let completionParams: CompletionParams =
            { TextDocument = { Uri = aspForCshtmlFile.Uri }
              Position = { Line = line; Character = character }
              WorkDoneToken = None
              PartialResultToken = None
              Context =
                triggerCharacter
                |> Option.map (fun c ->
                    { TriggerKind = CompletionTriggerKind.TriggerCharacter
                      TriggerCharacter = Some c }) }

        let completion: U2<CompletionItem array, CompletionList> option =
            client.Request("textDocument/completion", completionParams)

        match completion with
        | Some(U2.C2 cl) -> cl.Items |> Array.map _.Label
        | _ -> failwithf "Some (U2.C2 cl) was expected, got %A" completion

    let completionLabelsAt = completionLabelsAtWith None

    // The value is a model expression: members of the model, not everything in the page's scope.
    let assertModelMembers (labels: string array) =
        Assert.That(labels, Does.Contain "Output")
        Assert.That(labels, Does.Not.Contain "ViewData")

    // <input asp-for="Out|" />
    completionLabelsAt 1u 19u |> assertModelMembers

    // <input asp-for="|" />
    completionLabelsAt 2u 16u |> assertModelMembers

    // typing the `"` that opens the value (or the client auto-inserting `""`) triggers it
    completionLabelsAtWith (Some "\"") 2u 16u |> assertModelMembers

[<Test>]
let ``completion ranks values of the attribute's type first in tag helper attribute values`` () =
    use client = rentFixture "razorProject"

    use cshtmlFile = client.Open("Project/Views/Home/EnumAttribute.cshtml")

    let completionItemsAt character =
        let completionParams: CompletionParams =
            { TextDocument = { Uri = cshtmlFile.Uri }
              Position = { Line = 1u; Character = character }
              WorkDoneToken = None
              PartialResultToken = None
              Context =
                Some
                    { TriggerKind = CompletionTriggerKind.TriggerCharacter
                      TriggerCharacter = Some "\"" } }

        let completion: U2<CompletionItem array, CompletionList> option =
            client.Request("textDocument/completion", completionParams)

        match completion with
        | Some(U2.C2 cl) -> cl.Items
        | _ -> failwithf "Some (U2.C2 cl) was expected, got %A" completion

    // the client orders by sortText (label when absent)
    let topLabels count (items: CompletionItem array) =
        items
        |> Array.sortBy (fun i -> i.SortText |> Option.defaultValue i.Label)
        |> Array.truncate count
        |> Array.map _.Label

    // <span return-status="|" return-delay=""></span>
    let statusItems = completionItemsAt 21u

    // the value can be any expression of the property's type, so the rest of the scope stays
    Assert.That(statusItems |> Array.map _.Label, Does.Contain "Model")

    let statusTopLabels = statusItems |> topLabels 3
    Assert.That(statusTopLabels, Does.Contain "Project.TagHelpers.ReturnStatus.Draft")
    Assert.That(statusTopLabels, Does.Contain "Project.TagHelpers.ReturnStatus.Approved")
    Assert.That(statusItems |> Array.exists (fun i -> i.Preselect = Some true), Is.True)

    // <span return-status="" return-delay="|"></span>: a type's static members of that type
    let delayTopLabels = completionItemsAt 37u |> topLabels 3
    Assert.That(delayTopLabels, Does.Contain "TimeSpan.Zero")

[<Test>]
let ``completionItem/resolve handles sentinel -1 positions in textEdit`` () =
    // Some editors (e.g. Neovim's built-in LSP client) echo back a completionItem
    // with "line": -1, "character": -1 as sentinel values when no real range is
    // known. Position is typed as uint32 in the LSP library, so these values
    // overflow during deserialization and the server crashes with -32603.
    // This test constructs the offending payload as a raw JObject (bypassing the
    // F# type system, just as the editor does) and asserts the server responds
    // successfully rather than erroring.
    use client = rentFixture "genericProject"
    use classFile = client.Open("Project/ClassForCompletionTests.cs")

    // First get a real completion item so we have a valid Data/cache key.
    let completionParams: CompletionParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 4u; Character = 13u }
          WorkDoneToken = None
          PartialResultToken = None
          Context = None }

    let completion: U2<CompletionItem array, CompletionList> option =
        client.Request("textDocument/completion", completionParams)

    let item =
        match completion with
        | Some(U2.C2 cl) -> cl.Items |> Seq.find (fun i -> i.Label = "MethodA")
        | _ -> failwith "expected a CompletionList"

    // Serialize the item to a mutable JsonObject, then inject a textEdit with -1
    // sentinel positions — exactly what a misbehaving editor would send back.
    let itemJson =
        match JsonObject.Create((serialize item).JsonElement) with
        | null -> failwith "expected completion item to serialize as a JSON object"
        | obj -> obj

    let makeSentinelPosition () =
        let pos = JsonObject()
        pos["line"] <- JsonValue.Create(-1)
        pos["character"] <- JsonValue.Create(-1)
        pos

    let sentinelRange = JsonObject()
    sentinelRange["start"] <- makeSentinelPosition ()
    sentinelRange["end"] <- makeSentinelPosition ()

    let sentinelTextEdit = JsonObject()
    sentinelTextEdit["newText"] <- JsonValue.Create("")
    sentinelTextEdit["range"] <- sentinelRange

    itemJson["textEdit"] <- sentinelTextEdit

    // This must not throw (i.e. the server must not return a -32603 error).
    let resolved: CompletionItem = client.Request("completionItem/resolve", itemJson)

    Assert.That(resolved.Detail, Is.EqualTo(Some "void ClassForCompletion.MethodA(string arg)"))

[<Test>]
let ``completion offers HTML elements, attributes and values in cshtml markup`` () =
    use client = rentFixture "razorProject"

    /// The completion items at `|` in `text`
    let itemsIn (text: string) =
        let line, character =
            let before = text.Substring(0, text.IndexOf '|')
            let lines = before.Split '\n'
            uint32 (lines.Length - 1), uint32 (Array.last lines).Length

        use cshtmlFile =
            client.OpenWithText("Project/Views/Home/HtmlMarkup.cshtml", text.Replace("|", ""))

        let completionParams: CompletionParams =
            { TextDocument = { Uri = cshtmlFile.Uri }
              Position = { Line = line; Character = character }
              WorkDoneToken = None
              PartialResultToken = None
              Context = None }

        let completion: U2<CompletionItem array, CompletionList> option =
            client.Request("textDocument/completion", completionParams)

        match completion with
        | Some(U2.C2 cl) -> cl.Items
        | _ -> [||]

    let labels text = itemsIn text |> Array.map _.Label

    // <se|: HTML elements, described, beside the tag helpers
    let elements = itemsIn "<se|"
    Assert.That(elements |> Array.map _.Label, Does.Contain "section")
    Assert.That(elements |> Array.map _.Label, Does.Contain "select")
    Assert.That(elements |> Array.map _.Label, Does.Contain "environment")

    let section = elements |> Array.find (fun i -> i.Label = "section")
    Assert.That(section.Kind, Is.EqualTo(Some CompletionItemKind.Property))

    match section.Documentation with
    | Some(U2.C2 markup) -> Assert.That(markup.Value, Does.Contain "MDN Reference")
    | _ -> failwith "documentation was expected on the section element"

    // <input |: the element's own attributes, global ones and the tag helpers'
    let inputAttributes = labels "<input |"
    Assert.That(inputAttributes, Does.Contain "type")
    Assert.That(inputAttributes, Does.Contain "class")
    Assert.That(inputAttributes, Does.Contain "asp-for")
    Assert.That(inputAttributes |> Array.filter ((=) "type"), Has.Length.EqualTo 1)

    // <input type="|": the attribute's values
    Assert.That(labels "<input type=\"|\" />", Does.Contain "checkbox")
    Assert.That(labels "<input type='|' />", Does.Contain "checkbox")

    // </|: the open element to close
    let endTag = itemsIn "<div>\n    <section>\n    </|\n</div>"
    Assert.That(endTag |> Array.map _.Label, Is.EqualTo<string array>([| "section" |]))
    Assert.That(endTag |> Array.map _.InsertText, Is.EqualTo<string option array>([| Some "section>" |]))

    // in element content: nothing
    Assert.That(labels "<p>some |text</p>", Is.Empty)

[<Test>]
let ``completion ranks a local above a type whose name only contains the typed word`` () =
    use client = rentFixture "genericProject"

    use classFile = client.Open("Project/ClassForCompletionLocalRanking.cs")

    // `        viewmodel|` inside MethodA, which takes `OrderSummaryViewModel viewModel`
    let completionParams: CompletionParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 8u; Character = 17u }
          WorkDoneToken = None
          PartialResultToken = None
          Context =
            Some
                { TriggerKind = CompletionTriggerKind.Invoked
                  TriggerCharacter = None } }

    let completion: U2<CompletionItem array, CompletionList> option =
        client.Request("textDocument/completion", completionParams)

    let items =
        match completion with
        | Some(U2.C2 cl) -> cl.Items
        | _ -> failwithf "Some (U2.C2 cl) was expected, got %A" completion

    let paramItem = items |> Array.find (fun i -> i.Label = "viewModel")
    let typeItem = items |> Array.find (fun i -> i.Label = "OrderSummaryViewModel")

    // both match `viewmodel` for the client's filter, which then orders by sortText
    // (label when absent)
    let sortKey (i: CompletionItem) =
        i.SortText |> Option.defaultValue i.Label

    Assert.That(String.CompareOrdinal(sortKey paramItem, sortKey typeItem), Is.LessThan(0))
