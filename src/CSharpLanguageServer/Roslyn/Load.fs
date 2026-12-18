/// Loads a solution, or a set of projects, into a Roslyn workspace, the projects' design-time
/// builds running in parallel.
///
/// `MSBuildWorkspace.OpenSolutionAsync` builds one project at a time. Here one build host runs
/// up to `loadMaxNodeCount` design-time builds at once (as Roslyn's language server
/// does), and Roslyn's own `MSBuildProjectLoader` still turns their results into `ProjectInfo`s:
/// its internal `LoadInfosAsync` takes an `IProjectFileInfoProvider` (as Roslyn's Hot Reload
/// workspace uses it), and the provider passed in hands out builds already started.
///
/// Roslyn's internals are reached by reflection: see `plans/faster-solution-load.md`.
module CSharpLanguageServer.Roslyn.Load

open System
open System.Collections.Concurrent
open System.Collections.Immutable
open System.IO
open System.Reflection
open System.Reflection.Emit
open System.Threading
open System.Threading.Tasks

open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.Host
open Microsoft.CodeAnalysis.MSBuild

open CSharpLanguageServer.Util

let private allMembers =
    BindingFlags.Public
    ||| BindingFlags.NonPublic
    ||| BindingFlags.Instance
    ||| BindingFlags.Static

let private msbuildType (name: string) : Type =
    typeof<MSBuildProjectLoader>.Assembly.GetType("Microsoft.CodeAnalysis.MSBuild." + name, throwOnError = true)
    |> nonNull name

let private projectFileInfoProviderType = msbuildType "IProjectFileInfoProvider"

let private loadProjectFileInfosMethod =
    projectFileInfoProviderType.GetMethod("LoadProjectFileInfosAsync")
    |> nonNull "IProjectFileInfoProvider.LoadProjectFileInfosAsync"

let private getProjectOutputPathsMethod =
    projectFileInfoProviderType.GetMethod("GetProjectOutputPathsAsync")
    |> nonNull "IProjectFileInfoProvider.GetProjectOutputPathsAsync"

/// `ImmutableArray<ProjectFileInfo>`, what `LoadProjectFileInfosAsync`'s task returns.
let private projectFileInfosType =
    loadProjectFileInfosMethod.ReturnType.GetGenericArguments()[0]

let private throwForAllReportingOptions =
    (msbuildType "DiagnosticReportingOptions").GetProperty("ThrowForAll", allMembers)
    |> nonNull "DiagnosticReportingOptions.ThrowForAll"
    |> _.GetValue(null)

let private loaderField (name: string) : FieldInfo =
    typeof<MSBuildProjectLoader>.GetField(name, allMembers)
    |> nonNull ("MSBuildProjectLoader." + name)

let private loadInfosMethod =
    typeof<MSBuildProjectLoader>.GetMethod("LoadInfosAsync", allMembers)
    |> nonNull "MSBuildProjectLoader.LoadInfosAsync"

let private readSolutionFileMethod =
    (msbuildType "SolutionFileReader").GetMethods(allMembers)
    |> Array.find (fun m -> m.Name = "ReadSolutionFileAsync" && m.GetParameters().Length = 3)

let private reportingModeLog =
    Enum.Parse(msbuildType "DiagnosticReportingMode", "Log")

/// How many design-time builds run at once: half the cores, like Roslyn's language server
/// ("don't overload the machine, so leave some CPU cores open").
let loadMaxNodeCount = max (Environment.ProcessorCount / 2) 1

/// Hands Roslyn's loader design-time builds started up front: see `PrefetchingProvider`.
[<AbstractClass>]
type ProjectFileInfoPrefetcher() =
    member val Inner: obj = null with get, set

    /// Starts the design-time builds of `projectPaths`, at most `maxNodeCount` at a time, in
    /// the order given.
    abstract Prefetch: projectPaths: string seq * maxNodeCount: int * ct: CancellationToken -> unit

/// Roslyn's internal `IProjectFileInfoProvider`, over its `BuildHostProjectFileInfoProvider`
/// (`Inner`). 'Infos is the internal `ImmutableArray<ProjectFileInfo>` and 'Options the internal
/// `DiagnosticReportingOptions`: a subclass emitted at runtime (`prefetchingProviderType`)
/// closes them and declares the interface, which these public virtual methods implement.
/// Generic code here instead of the emitted type's own: the runtime would refuse a method body
/// in the emitted assembly that names the internal types.
type PrefetchingProvider<'Infos, 'Options>() =
    inherit ProjectFileInfoPrefetcher()

    let prefetched =
        ConcurrentDictionary<string, Task<'Infos>>(StringComparer.OrdinalIgnoreCase)

    member private this.InnerLoad(projectPath: string, options: obj, ct: CancellationToken) : Task<'Infos> =
        loadProjectFileInfosMethod.Invoke(this.Inner, [| box projectPath; options; box ct |]) :?> Task<'Infos>

    override this.Prefetch(projectPaths, maxNodeCount, ct) =
        let gate = new SemaphoreSlim(maxNodeCount)

        for projectPath in projectPaths do
            prefetched[projectPath] <- task {
                do! gate.WaitAsync(ct)

                try
                    return! this.InnerLoad(projectPath, throwForAllReportingOptions, ct)
                finally
                    gate.Release() |> ignore
            }

    abstract LoadProjectFileInfosAsync: string * 'Options * CancellationToken -> Task<'Infos>

    default this.LoadProjectFileInfosAsync(projectPath, options, ct) =
        match prefetched.TryRemove projectPath with
        | true, build -> build
        | false, _ -> this.InnerLoad(projectPath, box options, ct)

    abstract GetProjectOutputPathsAsync: string * CancellationToken -> Task<ImmutableArray<string>>

    default this.GetProjectOutputPathsAsync(projectPath, ct) =
        getProjectOutputPathsMethod.Invoke(this.Inner, [| box projectPath; box ct |]) :?> Task<ImmutableArray<string>>

/// `PrefetchingProvider<ImmutableArray<ProjectFileInfo>, DiagnosticReportingOptions>` declaring
/// `IProjectFileInfoProvider`: an empty class emitted into a dynamic assembly allowed to see
/// Roslyn's internals (`IgnoresAccessChecksToAttribute`, as `DispatchProxy` does it).
let private prefetchingProviderType: Type =
    let assemblyBuilder =
        AssemblyBuilder.DefineDynamicAssembly(
            AssemblyName "CSharpLanguageServer.RoslynAccess",
            AssemblyBuilderAccess.Run
        )

    let moduleBuilder =
        assemblyBuilder.DefineDynamicModule "CSharpLanguageServer.RoslynAccess"

    // The runtime recognizes the attribute by name, so the assembly defines its own.
    let attributeBuilder =
        moduleBuilder.DefineType(
            "System.Runtime.CompilerServices.IgnoresAccessChecksToAttribute",
            TypeAttributes.Public ||| TypeAttributes.Class,
            typeof<Attribute>
        )

    let attributeCtor =
        attributeBuilder.DefineConstructor(MethodAttributes.Public, CallingConventions.Standard, [| typeof<string> |])

    let il = attributeCtor.GetILGenerator()
    il.Emit OpCodes.Ldarg_0

    il.Emit(OpCodes.Call, typeof<Attribute>.GetConstructor(allMembers, [||]) |> nonNull "Attribute()")

    il.Emit OpCodes.Ret
    attributeBuilder.CreateType() |> ignore

    let baseType =
        typedefof<PrefetchingProvider<_, _>>
            .MakeGenericType(projectFileInfosType, msbuildType "DiagnosticReportingOptions")

    // `ProjectFileInfo` lives in Roslyn's MSBuild contracts assembly, the rest in its MSBuild one.
    let internalTypes =
        [ projectFileInfoProviderType
          projectFileInfosType.GetGenericArguments()[0]
          msbuildType "DiagnosticReportingOptions" ]

    for assemblyName in internalTypes |> List.map _.Assembly.GetName().Name |> List.distinct do
        assemblyBuilder.SetCustomAttribute(CustomAttributeBuilder(attributeCtor, [| box assemblyName |]))

    let typeBuilder =
        moduleBuilder.DefineType(
            "PrefetchingProjectFileInfoProvider",
            TypeAttributes.Public ||| TypeAttributes.Sealed ||| TypeAttributes.Class,
            baseType,
            [| projectFileInfoProviderType |]
        )

    typeBuilder.DefineDefaultConstructor MethodAttributes.Public |> ignore
    typeBuilder.CreateType()

/// A workspace for a solution assembled from `ProjectInfo`s, as `MSBuildWorkspace` does it.
type LoadedWorkspace(hostServices: HostServices) =
    inherit Workspace(hostServices, WorkspaceKind.MSBuild)

    member this.SetLoadedSolution(solutionInfo: SolutionInfo) : Solution =
        this.OnSolutionAdded solutionInfo
        this.UpdateReferencesAfterAdd()
        this.CurrentSolution

type LoadResult =
    {
        Workspace: LoadedWorkspace
        Solution: Solution
        /// What `MSBuildWorkspace.Diagnostics` would hold.
        Diagnostics: WorkspaceDiagnostic list
        /// Projects neither C# nor VB, or missing.
        SkippedProjects: string list
    }

/// Loads `projectPaths` (and the projects they reference) into a new workspace, the
/// design-time builds in parallel, as one solution at `solutionPath` if given.
let private loadProjectPaths
    (hostServices: HostServices)
    (properties: Map<string, string>)
    (progress: IProgress<ProjectLoadProgress>)
    (solutionPath: string option)
    (projectPaths: string list)
    (ct: CancellationToken)
    : Task<LoadResult> =
    task {
        let workspace = new LoadedWorkspace(hostServices)
        let diagnostics = ConcurrentQueue<WorkspaceDiagnostic>()

        use _ =
            workspace.RegisterWorkspaceFailedHandler(fun e -> diagnostics.Enqueue e.Diagnostic)

        let isLoadable (projectPath: string) =
            match Path.GetExtension(projectPath).ToLowerInvariant() with
            | ".csproj"
            | ".vbproj" -> File.Exists projectPath
            | _ -> false

        let loadablePaths, skippedPaths =
            projectPaths |> List.distinct |> List.partition isLoadable

        let loader =
            MSBuildProjectLoader(workspace, properties |> Map.toSeq |> dict |> ImmutableDictionary.CreateRange)

        let buildHostProcessManager =
            Activator.CreateInstance(
                msbuildType "BuildHostProcessManager",
                allMembers,
                null,
                [| loaderField("_knownCommandLineParserLanguages").GetValue(loader)
                   box loader.Properties
                   null
                   box loadMaxNodeCount
                   null |],
                null
            )
            |> nonNull "BuildHostProcessManager"

        // Shuts the build host processes down once the load is done; awaited (`task` disposes
        // an `IAsyncDisposable` with `DisposeAsync`).
        use _ = buildHostProcessManager :?> IAsyncDisposable

        let innerProvider =
            Activator.CreateInstance(
                msbuildType "BuildHostProjectFileInfoProvider",
                allMembers,
                null,
                [| box workspace.CurrentSolution.Services
                   buildHostProcessManager
                   loaderField("_projectFileExtensionRegistry").GetValue(loader)
                   loaderField("_diagnosticReporter").GetValue(loader)
                   box progress |],
                null
            )
            |> nonNull "BuildHostProjectFileInfoProvider"

        let provider =
            Activator.CreateInstance prefetchingProviderType :?> ProjectFileInfoPrefetcher

        provider.Inner <- innerProvider
        provider.Prefetch(loadablePaths, loadMaxNodeCount, ct)

        let! projectInfos =
            loadInfosMethod.Invoke(
                loader,
                [| box (ImmutableArray.CreateRange loadablePaths)
                   box provider
                   null
                   box progress
                   box ct |]
            )
            :?> Task<ImmutableArray<ProjectInfo>>

        let solutionInfo =
            SolutionInfo.Create(
                SolutionId.CreateNewId(debugName = (solutionPath |> Option.defaultValue "")),
                VersionStamp.Default,
                (solutionPath |> Option.toObj),
                projectInfos
            )

        let solution = workspace.SetLoadedSolution solutionInfo

        return
            { Workspace = workspace
              Solution = solution
              Diagnostics = List.ofSeq diagnostics
              SkippedProjects = skippedPaths }
    }

/// Loads `solutionPath` (.sln, .slnx or .slnf) like `MSBuildWorkspace.OpenSolutionAsync`, the
/// design-time builds in parallel.
let loadSolution
    (hostServices: HostServices)
    (properties: Map<string, string>)
    (progress: IProgress<ProjectLoadProgress>)
    (solutionPath: string)
    (ct: CancellationToken)
    : Task<LoadResult> =
    task {
        // Roslyn's own reader, for the same projects in the same order (and .slnf filtering).
        let! struct (absoluteSolutionPath, solutionProjects) =
            readSolutionFileMethod.Invoke(null, [| box solutionPath; reportingModeLog; box ct |])
            :?> Task<struct (string * ImmutableArray<struct (string * string)>)>

        let solutionDir =
            Path.GetDirectoryName absoluteSolutionPath
            |> nonNull "Path.GetDirectoryName(absoluteSolutionPath)"

        // As `MSBuildProjectLoader.LoadSolutionInfoAsync` does: some projects use $(SolutionDir).
        let properties =
            match Directory.Exists solutionDir with
            | true ->
                properties
                |> Map.add "SolutionDir" (solutionDir + string Path.DirectorySeparatorChar)
            | false -> properties

        let projectPaths =
            solutionProjects
            |> Seq.map (fun struct (projectPath, _) -> Path.GetFullPath(Path.Combine(solutionDir, projectPath)))
            |> List.ofSeq

        return! loadProjectPaths hostServices properties progress (Some absoluteSolutionPath) projectPaths ct
    }

/// Loads `projectPaths` without a solution file, the design-time builds in parallel.
let loadProjects
    (hostServices: HostServices)
    (properties: Map<string, string>)
    (progress: IProgress<ProjectLoadProgress>)
    (projectPaths: string list)
    (ct: CancellationToken)
    : Task<LoadResult> =
    loadProjectPaths hostServices properties progress None projectPaths ct
