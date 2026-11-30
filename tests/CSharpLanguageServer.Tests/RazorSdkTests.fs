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
