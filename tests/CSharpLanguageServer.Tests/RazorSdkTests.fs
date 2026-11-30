module CSharpLanguageServer.Tests.RazorSdkTests

open System
open System.Diagnostics
open System.IO
open System.Threading

open NUnit.Framework
open Ionide.LanguageServerProtocol.Types

open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures

// The Razor source generator ships with the SDK that evaluates the project, not with
// csharp-ls, and the way we find its output differs between SDKs: SDK 8's generator has no
// host outputs (we guess hint names), SDK 9+ reports them, and the hint name format changed
// in 10.0.3xx.  These tests pin each SDK through the fixture's global.json; SDKs that aren't
// installed are skipped, so run them on a machine that has them before changing that code.

let private installedSdkVersions =
    lazy
        (let psi = ProcessStartInfo("dotnet", "--list-sdks")
         psi.RedirectStandardOutput <- true
         psi.UseShellExecute <- false
         use proc = Process.Start psi
         let output = proc.StandardOutput.ReadToEnd()
         proc.WaitForExit()

         output.Split('\n', StringSplitOptions.RemoveEmptyEntries)
         |> Array.choose (fun line ->
             // "10.0.101 [/usr/local/share/dotnet/sdk]"; drop any prerelease suffix
             let version = line.Split(' ').[0].Split('-').[0]

             match Version.TryParse version with
             | true, v -> Some v
             | _ -> None))

/// Whether global.json's `rollForward` would find an installed SDK for `sdkVersion`.
let private sdkInstalled (sdkVersion: string) (rollForward: string) =
    let wanted = Version.Parse sdkVersion

    installedSdkVersions.Value
    |> Array.exists (fun v ->
        v.Major = wanted.Major
        && v.Minor = wanted.Minor
        && v >= wanted
        && (rollForward = "latestFeature" || v.Build / 100 = wanted.Build / 100))

let private patchFixtureWithSdk (sdkVersion: string) (rollForward: string) (tfm: string) (fixtureDir: string) =
    let globalJson =
        sprintf """{ "sdk": { "version": "%s", "rollForward": "%s" } }""" sdkVersion rollForward

    File.WriteAllText(Path.Combine(fixtureDir, "global.json"), globalJson)
    patchFixtureWithTfm tfm fixtureDir

[<TestCase("8.0.100", "latestFeature", "net8.0")>]
[<TestCase("9.0.100", "latestFeature", "net9.0")>]
[<TestCase("10.0.100", "latestPatch", "net10.0")>]
[<TestCase("10.0.300", "latestPatch", "net10.0")>]
[<TestCase("10.0.400", "latestPatch", "net10.0")>]
[<TestCase("11.0.100", "latestFeature", "net11.0")>]
let ``hover works in cshtml file with SDK`` (sdkVersion: string, rollForward: string, tfm: string) =
    if not (sdkInstalled sdkVersion rollForward) then
        Assert.Ignore(sprintf "no .NET SDK %s (%s) installed" sdkVersion rollForward)

    use client =
        activateFixtureExt
            "razorMultiSdkProject"
            defaultClientProfile
            (patchFixtureWithSdk sdkVersion rollForward tfm)
            id

    use indexCshtmlFile = client.Open("Project/Views/Home/Index.cshtml")

    Thread.Sleep(250)

    let hoverParams: HoverParams =
        { TextDocument = { Uri = indexCshtmlFile.Uri }
          Position = { Line = 1u; Character = 7u }
          WorkDoneToken = None }

    let hover: Hover option = client.Request("textDocument/hover", hoverParams)

    match hover with
    | Some { Contents = U3.C1 c } ->
        Assert.That(c.Value.ReplaceLineEndings("\n"), Is.EqualTo("```csharp\nstring? IndexViewModel.Output\n```"))
    | _ -> failwithf "Some (U3.C1 c) was expected, got %A" hover

[<TestCase("8.0.100", "latestFeature", "net8.0")>]
[<TestCase("9.0.100", "latestFeature", "net9.0")>]
[<TestCase("10.0.100", "latestPatch", "net10.0")>]
[<TestCase("10.0.300", "latestPatch", "net10.0")>]
[<TestCase("10.0.400", "latestPatch", "net10.0")>]
[<TestCase("11.0.100", "latestFeature", "net11.0")>]
let ``completion works in cshtml file with SDK`` (sdkVersion: string, rollForward: string, tfm: string) =
    if not (sdkInstalled sdkVersion rollForward) then
        Assert.Ignore(sprintf "no .NET SDK %s (%s) installed" sdkVersion rollForward)

    use client =
        activateFixtureExt
            "razorMultiSdkProject"
            defaultClientProfile
            (patchFixtureWithSdk sdkVersion rollForward tfm)
            id

    use completionCshtmlFile = client.Open("Project/Views/Home/Completion.cshtml")

    Thread.Sleep(250)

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

[<TestCase("8.0.100", "latestFeature", "net8.0")>]
[<TestCase("9.0.100", "latestFeature", "net9.0")>]
[<TestCase("10.0.100", "latestPatch", "net10.0")>]
[<TestCase("10.0.300", "latestPatch", "net10.0")>]
[<TestCase("10.0.400", "latestPatch", "net10.0")>]
[<TestCase("11.0.100", "latestFeature", "net11.0")>]
let ``pull diagnostics in cshtml file with SDK list only the file's own``
    (sdkVersion: string, rollForward: string, tfm: string)
    =
    if not (sdkInstalled sdkVersion rollForward) then
        Assert.Ignore(sprintf "no .NET SDK %s (%s) installed" sdkVersion rollForward)

    use client =
        activateFixtureExt
            "razorMultiSdkProject"
            defaultClientProfile
            (patchFixtureWithSdk sdkVersion rollForward tfm)
            id

    let diagnosticsFor (cshtmlFile: LspDocumentHandle) =
        let diagnosticParams: DocumentDiagnosticParams =
            { WorkDoneToken = None
              PartialResultToken = None
              TextDocument = { Uri = cshtmlFile.Uri }
              Identifier = None
              PreviousResultId = None }

        let report: DocumentDiagnosticReport option =
            client.Request("textDocument/diagnostic", diagnosticParams)

        match report with
        | Some(U2.C1 report) -> report.Items
        | _ -> failwithf "Some (U2.C1 report) was expected, got %A" report

    use indexCshtmlFile = client.Open("Project/Views/Home/Index.cshtml")
    use withErrorsCshtmlFile = client.Open("Project/Views/Home/WithErrors.cshtml")

    Thread.Sleep(250)

    // none from the generator's own code, like CS8019 on its default usings
    Assert.That(diagnosticsFor indexCshtmlFile, Is.Empty)

    match diagnosticsFor withErrorsCshtmlFile with
    | [| diagnostic |] ->
        Assert.That(diagnostic.Code, Is.EqualTo(Some(U2<int, string>.C2 "CS1061")))
        Assert.That(diagnostic.Range.Start.Line, Is.EqualTo(1))
        Assert.That(diagnostic.Range.Start.Character, Is.EqualTo(7))
    | diagnostics -> failwithf "one CS1061 diagnostic was expected, got %A" diagnostics

[<TestCase("8.0.100", "latestFeature", "net8.0")>]
[<TestCase("9.0.100", "latestFeature", "net9.0")>]
[<TestCase("10.0.100", "latestPatch", "net10.0")>]
[<TestCase("10.0.300", "latestPatch", "net10.0")>]
[<TestCase("10.0.400", "latestPatch", "net10.0")>]
[<TestCase("11.0.100", "latestFeature", "net11.0")>]
let ``semantic tokens in cshtml file with SDK`` (sdkVersion: string, rollForward: string, tfm: string) =
    if not (sdkInstalled sdkVersion rollForward) then
        Assert.Ignore(sprintf "no .NET SDK %s (%s) installed" sdkVersion rollForward)

    use client =
        activateFixtureExt
            "razorMultiSdkProject"
            defaultClientProfile
            (patchFixtureWithSdk sdkVersion rollForward tfm)
            id

    let legend =
        match client.GetState().ServerCapabilities |> Option.bind _.SemanticTokensProvider with
        | Some(U2.C1 options) -> options.Legend
        | other -> failwithf "static semantic tokens capability was expected, got %A" other

    use indexCshtmlFile = client.Open("Project/Views/Home/Index.cshtml")

    Thread.Sleep(250)

    let semanticTokensParams: SemanticTokensParams =
        { PartialResultToken = None
          WorkDoneToken = None
          TextDocument = { Uri = indexCshtmlFile.Uri } }

    let semanticTokens: SemanticTokens option =
        client.Request("textDocument/semanticTokens/full", semanticTokensParams)

    let tokens =
        semanticTokens
        |> Option.map (SemanticTokenTests.decodeSemanticToken legend)
        |> Option.defaultValue [||]
        |> Array.map (fun t -> t.Line, t.StartChar, t.Length, t.TokenType)

    if sdkVersion.StartsWith "8." then
        // SDK 8's Razor generator has no source mappings: no tokens, the client's own colours stay
        Assert.That(tokens, Is.Empty)
    else
        // @model Project.Models.IndexViewModel
        // @Model.Output
        Assert.That(
            tokens,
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
                { Start = { Line = 1u; Character = 0u }
                  End = { Line = 1u; Character = 13u } } }

        let rangeSemanticTokens: SemanticTokens option =
            client.Request("textDocument/semanticTokens/range", semanticTokensRangeParams)

        let rangeTokens =
            rangeSemanticTokens
            |> Option.map (SemanticTokenTests.decodeSemanticToken legend)
            |> Option.defaultValue [||]
            |> Array.map (fun t -> t.Line, t.StartChar, t.Length, t.TokenType)

        Assert.That(
            rangeTokens,
            Is.EqualTo<(uint32 * uint32 * uint32 * string) array>(
                [| (1u, 1u, 5u, "property")
                   (1u, 6u, 1u, "operator")
                   (1u, 7u, 6u, "property") |]
            )
        )
