module CSharpLanguageServer.Roslyn.Diagnostics

open System
open System.Collections.Concurrent
open System.Collections.Immutable
open System.IO
open System.Runtime.CompilerServices
open System.Threading
open System.Threading.Tasks

open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.Diagnostics

open CSharpLanguageServer.Roslyn.Conversions
open CSharpLanguageServer.Types

type private LspDiagnostic = Ionide.LanguageServerProtocol.Types.Diagnostic

type private SolutionAnalysisCache = ConcurrentDictionary<ProjectId, Lazy<Task<ImmutableArray<Diagnostic>>>>

/// Keyed by Solution snapshot; an edited snapshot misses.
type AnalyzerDiagnosticsCache() =
    let solutionCaches = ConditionalWeakTable<Solution, SolutionAnalysisCache>()

    member _.GetOrStartAnalysis
        (solution: Solution, projectId: ProjectId, startAnalysis: unit -> Task<ImmutableArray<Diagnostic>>)
        : Task<ImmutableArray<Diagnostic>> =
        solutionCaches
            .GetValue(solution, fun _ -> SolutionAnalysisCache())
            .GetOrAdd(projectId, fun _ -> lazy (startAnalysis ()))
            .Value

let private projectAnalyzers (project: Project) =
    project.AnalyzerReferences
    |> Seq.collect _.GetAnalyzers(LanguageNames.CSharp)
    |> ImmutableArray.CreateRange

let private getSharedProjectAnalysis
    (cache: AnalyzerDiagnosticsCache)
    (project: Project)
    (compilation: Compilation)
    (analyzers: ImmutableArray<DiagnosticAnalyzer>)
    : Async<ImmutableArray<Diagnostic>> =
    async {
        let analysisTask =
            cache.GetOrStartAnalysis(
                project.Solution,
                project.Id,
                fun () ->
                    // Cancellation applies to each waiter, not to the shared analysis.
                    // MSBuildWorkspace supplies the .editorconfig-aware analyzer options.
                    // Keep per-project parallelism; workspace diagnostics process projects
                    // sequentially to avoid starving interactive requests.
                    let analysisOptions =
                        CompilationWithAnalyzersOptions(
                            options = project.AnalyzerOptions,
                            onAnalyzerException = null,
                            concurrentAnalysis = true,
                            logAnalyzerExecutionTime = false
                        )

                    let cwa = compilation.WithAnalyzers(analyzers, analysisOptions)
                    cwa.GetAllDiagnosticsAsync(CancellationToken.None)
            )

        let! ct = Async.CancellationToken
        return! analysisTask.WaitAsync(ct) |> Async.AwaitTask
    }

/// Returns compiler diagnostics + all analyzer diagnostics for an entire compilation.
/// Falls back to compiler-only if the project has no analyzer references.
let diagnosticsForCompilationWithAnalyzers
    (cache: AnalyzerDiagnosticsCache)
    (project: Project)
    (compilation: Compilation)
    : Async<Diagnostic list> =
    async {
        let! ct = Async.CancellationToken

        let analyzers = projectAnalyzers project

        if analyzers.IsEmpty then
            return compilation.GetDiagnostics(ct) |> List.ofSeq
        else
            let! allDiags = getSharedProjectAnalysis cache project compilation analyzers
            return allDiags |> List.ofSeq
    }

/// Returns compiler diagnostics + analyzer diagnostics for a single document's semantic model.
/// Falls back to compiler-only if the project has no analyzer references.
///
/// Uses GetAllDiagnosticsAsync on the full compilation and filters to the document's file
/// path rather than GetAnalyzerSemanticDiagnosticsAsync, because some IDE analyzers (e.g.
/// IDE0040 "accessibility modifiers") emit diagnostics whose reported location causes them
/// to be missed by the span-based semantic filter.
let diagnosticsForDocumentWithAnalyzers
    (cache: AnalyzerDiagnosticsCache)
    (project: Project)
    (semanticModel: SemanticModel)
    : Async<Diagnostic list> =
    async {
        let! ct = Async.CancellationToken

        let analyzers = projectAnalyzers project

        if analyzers.IsEmpty then
            return semanticModel.GetDiagnostics(cancellationToken = ct) |> List.ofSeq
        else
            let! allDiags = getSharedProjectAnalysis cache project semanticModel.Compilation analyzers

            // Filter to only diagnostics whose source location is within this document.
            // Diagnostics with no source location (e.g. compilation-level errors) are excluded
            // so they aren't duplicated across every open document.
            let mappedPathMatchesDocFilePath (d: Diagnostic) =
                let path = d.Location.GetMappedLineSpan().Path
                path = semanticModel.SyntaxTree.FilePath

            return allDiags |> Seq.filter mappedPathMatchesDocFilePath |> List.ofSeq
    }

let private analyzersEnabled (config: CSharpConfiguration) =
    config.analyzersEnabled |> Option.defaultValue false

/// A project's resultId: its dependent version, plus whether analyzers ran, so that toggling
/// `analyzersEnabled` invalidates any "unchanged" result the client holds.
let diagnosticsProjectResultId (config: CSharpConfiguration) (project: Project) = async {
    let! ct = Async.CancellationToken
    let! version = project.GetDependentVersionAsync(ct) |> Async.AwaitTask
    return sprintf "%s/%b" (string version) (analyzersEnabled config)
}

/// A document's diagnostics, with analyzers when enabled and its `project` is known (a `.cshtml`
/// has none: compiler diagnostics of the Razor generator's output only).
let diagnosticsForDocument
    (config: CSharpConfiguration)
    (cache: AnalyzerDiagnosticsCache)
    (pathToUri: string -> string)
    (project: Project option)
    (semanticModel: SemanticModel)
    (uri: string)
    : Async<LspDiagnostic array> =
    async {
        let! ct = Async.CancellationToken

        let! allDiags =
            match project, analyzersEnabled config with
            | Some project, true -> diagnosticsForDocumentWithAnalyzers cache project semanticModel
            | _ -> async { return semanticModel.GetDiagnostics(cancellationToken = ct) |> List.ofSeq }

        // A .cshtml's diagnostics come from its generated C#: only those #line maps back to the
        // file are the user's.  The rest are in the generator's own code (e.g. CS8019 on its
        // default usings) or in another file, like _ViewImports.cshtml.
        let isListed (_: LspDiagnostic, diagnosticUri: string) =
            not (uri.EndsWith(".cshtml", StringComparison.OrdinalIgnoreCase))
            || diagnosticUri = uri

        return
            allDiags
            |> Seq.map (Diagnostic.fromRoslynDiagnostic pathToUri)
            |> Seq.filter isListed
            |> Seq.map fst
            |> Array.ofSeq
    }

/// A project's diagnostics by file uri, with analyzers when enabled, for files `isOwnedByProject`
/// accepts. Left out: diagnostics with no location (e.g. CS5001, no Main), and those in
/// source-generated files or under `obj/` (AssemblyInfo.cs, …), which users can't edit.
/// `None` if the project has no compilation.
let diagnosticsForProjectByUri
    (config: CSharpConfiguration)
    (cache: AnalyzerDiagnosticsCache)
    (pathToUri: string -> string)
    (isOwnedByProject: string -> bool)
    (project: Project)
    : Async<Map<string, LspDiagnostic array> option> =
    async {
        let! ct = Async.CancellationToken
        let! compilation = project.GetCompilationAsync(ct) |> Async.AwaitTask

        match compilation |> Option.ofObj with
        | None -> return None
        | Some compilation ->
            let! generatedDocs = project.GetSourceGeneratedDocumentsAsync(ct).AsTask() |> Async.AwaitTask

            let sourceGeneratedFilePaths =
                generatedDocs |> Seq.choose (fun d -> d.FilePath |> Option.ofObj) |> Set.ofSeq

            let sep = string Path.DirectorySeparatorChar

            let isUserFacing (d: Diagnostic) =
                let path = d.Location.GetMappedLineSpan().Path

                not (String.IsNullOrEmpty path)
                && not (sourceGeneratedFilePaths.Contains path)
                && not (path.Contains(sep + "obj" + sep))

            let! allDiags =
                if analyzersEnabled config then
                    diagnosticsForCompilationWithAnalyzers cache project compilation
                else
                    async { return compilation.GetDiagnostics(ct) |> List.ofSeq }

            return
                allDiags
                |> Seq.filter isUserFacing
                |> Seq.map (Diagnostic.fromRoslynDiagnostic pathToUri)
                |> Seq.filter (snd >> isOwnedByProject)
                |> Seq.groupBy snd
                |> Seq.map (fun (uri, items) -> uri, items |> Seq.map fst |> Array.ofSeq)
                |> Map.ofSeq
                |> Some
    }
