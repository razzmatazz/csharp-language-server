module CSharpLanguageServer.Tests.SourceGeneratorTests

open System
open System.IO

open NUnit.Framework
open Ionide.LanguageServerProtocol.Types

open CSharpLanguageServer.Types
open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures

/// Client profile with pull diagnostics enabled (both textDocument and workspace).
let private pullDiagnosticsClientProfile =
    { defaultClientProfile with
        ClientCapabilities =
            { defaultClientCapabilities with
                TextDocument =
                    Some
                        { defaultClientCapabilities.TextDocument.Value with
                            Diagnostic =
                                Some
                                    { RelatedInformation = None
                                      TagSupport = None
                                      CodeDescriptionSupport = None
                                      DataSupport = None
                                      DynamicRegistration = Some true
                                      RelatedDocumentSupport = None
                                      MarkupMessageSupport = None } }
                Workspace =
                    Some
                        { defaultClientCapabilities.Workspace.Value with
                            Diagnostics = Some { RefreshSupport = Some true } } } }

/// Build the generator DLL before the server starts, so Roslyn can load it as an analyzer.
/// The fixture temp dir has no bin/ or obj/, so the DLL does not exist until we build it.
let private prebuildGenerator (solutionDir: string) =
    let generatorDir = Path.Combine(solutionDir, "Generator")
    let exitCode, stdout, stderr = runDotnetBuild generatorDir

    if exitCode <> 0 then
        failwithf "Pre-build of generator failed (exit %d):\nstdout:\n%s\nstderr:\n%s" exitCode stdout stderr

// Class.cs line 5 (0-based): "    static void Main() => System.Console.WriteLine(Hello.World);"
// "Hello" starts at character 52.
let private helloPosition: Position = { Line = 5u; Character = 52u }

/// Build the exact URI that the server emits for the source-generated file.
/// Format: csharp:/<projectFile>/generated/<hintName>
/// where <projectFile> is the .csproj path passed through Uri then stripped of "file:///".
let private expectedGeneratedUriFor (hintName: string) (solutionDir: string) =
    let projectFilePath = Path.Combine(solutionDir, "Project", "Project.csproj")

    let projectFile =
        projectFilePath
        |> Uri
        |> string
        |> fun s -> if s.StartsWith "file:///" then s.Substring(8) else s
        |> _.TrimEnd('/')

    sprintf "csharp:/%s/generated/%s" projectFile hintName

let private expectedGeneratedUri = expectedGeneratedUriFor "Generated.g.cs"

// Patterns.cs line 6 (0-based): "    public static partial Regex Hs();"
// "Hs" starts at character 32. The SDK's Regex generator writes its implementing part.
let private partialRegexPosition: Position = { Line = 6u; Character = 32u }

/// Regression guard for issue #312 (generator DLL locking on Windows).
///
/// Older Roslyn versions (≤4.13) locked analyzer/generator DLLs via
/// DefaultAnalyzerAssemblyLoader, preventing rebuilds while the server was running.
/// Roslyn 5.3.0 (used by this project) shadow-copies by default via
/// ShadowCopyAnalyzerPathResolver, so the bug no longer manifests — this test
/// passes today and serves as a guard against future regressions.
///
/// Test sequence:
///   1. Pre-build the generator so the DLL exists on disk
///   2. Start the server (loads the DLL as an analyzer reference)
///   3. Hover on a generated symbol to force GetCompilationAsync (loads the DLL)
///   4. Rebuild the generator — succeeds only if the DLL is not locked
[<Test>]
let ``rebuilding a loaded source generator does not fail due to DLL locking`` () =
    // On Linux/macOS file replacement works even with memory-mapped files, so the
    // locking issue only ever manifested on Windows.
    Assume.That(Environment.OSVersion.Platform = PlatformID.Win32NT, "DLL locking only occurs on Windows")

    use client =
        activateFixtureExt "projectWithSourceGenerator" defaultClientProfile prebuildGenerator id

    use classFile = client.Open "Project/Class.cs"

    // Force the server to call GetCompilationAsync by issuing a hover request.
    // This loads the generator DLL into the server process.
    let hoverParams: HoverParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 5u; Character = 52u } // "Hello" in Hello.World
          WorkDoneToken = None }

    let _: Hover option = client.Request("textDocument/hover", hoverParams)

    // Attempt to rebuild the generator. Without shadow-copying this would fail on
    // Windows with an IOException (file in use).
    let generatorDir = Path.Combine(client.SolutionDir, "Generator")

    let exitCode, stdout, stderr = runDotnetBuild generatorDir

    Assert.That(
        exitCode,
        Is.EqualTo(0),
        sprintf
            "dotnet build failed (exit %d) — generator DLL is likely locked:\nstdout:\n%s\nstderr:\n%s"
            exitCode
            stdout
            stderr
    )

[<Test>]
let ``go-to-definition on a generated symbol returns a csharp:/<proj>/generated/ URI`` () =
    use client =
        rentFixtureVariant "projectWithSourceGenerator" "prebuilt" prebuildGenerator

    use classFile = client.Open "Project/Class.cs"

    let definitionParams: DefinitionParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = helloPosition
          WorkDoneToken = None
          PartialResultToken = None }

    let definition: Declaration option =
        client.Request("textDocument/definition", definitionParams)

    let expectedUri = expectedGeneratedUri client.SolutionDir

    match definition with
    | Some(U2.C2 locations) ->
        Assert.That(locations.Length, Is.EqualTo(1))
        Assert.That(string locations.[0].Uri, Is.EqualTo(expectedUri))
    | _ -> Assert.Fail(sprintf "expected Some Location[], got: %A" definition)

[<Test>]
let ``csharp/metadata returns source text for a generated document`` () =
    use client =
        rentFixtureVariant "projectWithSourceGenerator" "prebuilt" prebuildGenerator

    use classFile = client.Open "Project/Class.cs"

    // Resolve the generated URI via go-to-definition
    let definitionParams: DefinitionParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = helloPosition
          WorkDoneToken = None
          PartialResultToken = None }

    let definition: Declaration option =
        client.Request("textDocument/definition", definitionParams)

    let expectedUri = expectedGeneratedUri client.SolutionDir

    let generatedUri =
        match definition with
        | Some(U2.C2 [| loc |]) -> loc.Uri
        | _ -> failwithf "expected single Location from go-to-definition, got: %A" definition

    Assert.That(string generatedUri, Is.EqualTo(expectedUri))

    let metadataParams: CSharpMetadataParams = { TextDocument = { Uri = generatedUri } }

    let metadata: CSharpMetadataResponse option =
        client.Request("csharp/metadata", metadataParams)

    Assert.That(metadata.IsSome, Is.True, "expected Some response from csharp/metadata")

    Assert.That(
        metadata.Value.Source,
        Does.Contain "public static class Hello",
        sprintf "expected generated source to contain 'public static class Hello', got:\n%s" metadata.Value.Source
    )

    let content: TextDocumentContentResult =
        client.Request("workspace/textDocumentContent", { Uri = generatedUri })

    Assert.That(content.Text, Is.EqualTo(metadata.Value.Source))

[<Test>]
let ``go-to-definition on generated symbol works without obj directory`` () =
    // The generator DLL itself is pre-built (so Roslyn loads the analyzer), but the
    // generated .g.cs file is never written to disk — it lives only inside the
    // Roslyn in-memory compilation. This validates that our virtual URI path works
    // even when the generated file does not exist on disk.
    use client =
        rentFixtureVariant "projectWithSourceGenerator" "prebuilt" prebuildGenerator

    use classFile = client.Open "Project/Class.cs"

    let definitionParams: DefinitionParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = helloPosition
          WorkDoneToken = None
          PartialResultToken = None }

    let definition: Declaration option =
        client.Request("textDocument/definition", definitionParams)

    let expectedUri = expectedGeneratedUri client.SolutionDir

    match definition with
    | Some(U2.C2 locations) when locations.Length > 0 -> Assert.That(string locations.[0].Uri, Is.EqualTo(expectedUri))
    | _ ->
        Assert.Fail(
            sprintf "expected Some Location[] with csharp:/<proj>/generated/ URI even without obj/, got: %A" definition
        )

[<Test>]
let ``go-to-implementation on a partial method returns its source-generated implementing part`` () =
    use client =
        rentFixtureVariant "projectWithSourceGenerator" "prebuilt" prebuildGenerator

    use patternsFile = client.Open "Project/Patterns.cs"

    let implementationParams: ImplementationParams =
        { TextDocument = { Uri = patternsFile.Uri }
          Position = partialRegexPosition
          WorkDoneToken = None
          PartialResultToken = None }

    let implementation: U2<Definition, DefinitionLink array> option =
        client.Request("textDocument/implementation", implementationParams)

    let locations =
        match implementation with
        | Some(U2.C1(U2.C2 locations)) -> locations
        | _ -> failwithf "expected Some Location[], got: %A" implementation

    let expectedUri = expectedGeneratedUriFor "RegexGenerator.g.cs" client.SolutionDir

    Assert.That(
        locations |> Array.map (fun l -> string l.Uri),
        Does.Contain expectedUri,
        sprintf "expected a location in %s, got: %A" expectedUri locations
    )

[<Test>]
let ``csharp/metadata returns source text for a partial method's generated implementing part`` () =
    use client =
        rentFixtureVariant "projectWithSourceGenerator" "prebuilt" prebuildGenerator

    use patternsFile = client.Open "Project/Patterns.cs"

    let implementationParams: ImplementationParams =
        { TextDocument = { Uri = patternsFile.Uri }
          Position = partialRegexPosition
          WorkDoneToken = None
          PartialResultToken = None }

    let implementation: U2<Definition, DefinitionLink array> option =
        client.Request("textDocument/implementation", implementationParams)

    let locations =
        match implementation with
        | Some(U2.C1(U2.C2 locations)) -> locations
        | _ -> failwithf "expected Some Location[], got: %A" implementation

    let expectedUri = expectedGeneratedUriFor "RegexGenerator.g.cs" client.SolutionDir

    let generatedLocation =
        match locations |> Array.tryFind (fun l -> string l.Uri = expectedUri) with
        | Some loc -> loc
        | None -> failwithf "expected a location in %s, got: %A" expectedUri locations

    let metadataParams: CSharpMetadataParams =
        { TextDocument = { Uri = generatedLocation.Uri } }

    let metadata: CSharpMetadataResponse option =
        client.Request("csharp/metadata", metadataParams)

    Assert.That(metadata.IsSome, Is.True, "expected Some response from csharp/metadata")

    let lines = metadata.Value.Source.Split('\n')
    let line = lines[int generatedLocation.Range.Start.Line]

    Assert.That(
        line,
        Does.Contain "Hs",
        sprintf "expected the returned location to point at the Hs implementation, got line: %s" line
    )

[<Test>]
let ``workspace diagnostics do not include diagnostics from source-generated files`` () =
    // The generator fixture emits Generated.g.cs with a deliberate CS8600 warning
    // (assigning null to a non-nullable string). Users cannot edit generated files, so
    // the server should suppress diagnostics that originate from them.
    use client =
        activateFixtureExt "projectWithSourceGenerator" pullDiagnosticsClientProfile prebuildGenerator id

    let diagnosticParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          Identifier = None
          PreviousResultIds = Array.empty }

    let report: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", diagnosticParams)

    match report with
    | None -> Assert.Fail("expected Some WorkspaceDiagnosticReport")
    | Some report ->
        // Collect all URIs that appear in the workspace diagnostic report
        let reportedUris =
            report.Items
            |> Array.choose (fun item ->
                match item with
                | U2.C1 full -> Some full.Uri
                | U2.C2 unchanged -> Some unchanged.Uri)

        // Source-generated file paths contain "/obj/" in their on-disk path, which
        // the server converts to a file:// URI. No diagnostic URI should point there.
        let generatedFileUris =
            reportedUris
            |> Array.filter (fun uri ->
                // Roslyn places generated files under obj/ in the temp build directory
                uri.Contains("/obj/") || uri.Contains("\\obj\\"))

        Assert.That(
            generatedFileUris,
            Is.EqualTo(box [||]),
            sprintf
                "workspace/diagnostic should not report diagnostics from source-generated files, but got URIs: %A"
                generatedFileUris
        )

[<Test>]
let ``generated code catches up with an edit once the file is saved`` () =
    // Generators run in Roslyn's Balanced mode: an edit reuses their last output, and a save
    // reruns them. NamesGenerator emits Generated.Names.<X> for each class named *Model, so
    // code using a member generated from a class added in this edit compiles once saved.
    use client =
        activateFixtureExt "projectWithSourceGenerator" pullDiagnosticsClientProfile prebuildGenerator id

    use classFile = client.Open "Project/Class.cs"

    let diagnosticParams: DocumentDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          TextDocument = { Uri = classFile.Uri }
          Identifier = None
          PreviousResultId = None }

    let diagnosticCodes () =
        match client.Request<_, DocumentDiagnosticReport option>("textDocument/diagnostic", diagnosticParams) with
        | Some(U2.C1 report) ->
            report.Items
            |> Array.choose (fun d ->
                match d.Code with
                | Some(U2.C2 code) -> Some code
                | Some(U2.C1 code) -> Some(string code)
                | None -> None)
        | other -> failwithf "expected a full diagnostic report, got %A" other

    // compile once so the generators have run and their output is cached
    diagnosticCodes () |> ignore

    classFile.Change(
        classFile.GetFileContents()
        + "\nclass FooModel { }\nclass UsesGenerated { string X => Generated.Names.FooModel; }\n"
    )

    classFile.Save()

    Assert.That(diagnosticCodes (), Does.Not.Contain "CS0117", "Generated.Names.FooModel should exist after save")

[<Test>]
let ``diagnostics pulled before a save are not reused after the save reruns generators`` () =
    use client =
        activateFixtureExt "projectWithSourceGenerator" pullDiagnosticsClientProfile prebuildGenerator id

    use classFile = client.Open "Project/Class.cs"

    let diagnosticParams: DocumentDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          TextDocument = { Uri = classFile.Uri }
          Identifier = None
          PreviousResultId = None }

    let diagnosticCodes () =
        match client.Request<_, DocumentDiagnosticReport option>("textDocument/diagnostic", diagnosticParams) with
        | Some(U2.C1 report) ->
            report.Items
            |> Array.choose (fun d ->
                match d.Code with
                | Some(U2.C2 code) -> Some code
                | Some(U2.C1 code) -> Some(string code)
                | None -> None)
        | other -> failwithf "expected a full diagnostic report, got %A" other

    diagnosticCodes () |> ignore

    classFile.Change(
        classFile.GetFileContents()
        + "\nclass FooModel { }\nclass UsesGenerated { string X => Generated.Names.FooModel; }\n"
    )

    // an edit reuses the generators' last output, so the new member doesn't exist yet
    Assert.That(diagnosticCodes (), Does.Contain "CS0117")

    // the save reruns them, which leaves the project's version as it was
    classFile.Save()

    Assert.That(diagnosticCodes (), Does.Not.Contain "CS0117", "Generated.Names.FooModel should exist after save")
