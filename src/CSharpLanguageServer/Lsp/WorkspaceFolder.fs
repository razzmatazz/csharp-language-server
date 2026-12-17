module CSharpLanguageServer.Lsp.WorkspaceFolder

open System
open System.IO
open System.Threading

open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.Text
open Microsoft.CodeAnalysis.FindSymbols
open Ionide.LanguageServerProtocol
open Ionide.LanguageServerProtocol.Types
open ICSharpCode.Decompiler
open ICSharpCode.Decompiler.CSharp
open ICSharpCode.Decompiler.CSharp.Transforms
open Microsoft.Extensions.Logging

open CSharpLanguageServer.Util
open CSharpLanguageServer.Types
open CSharpLanguageServer.Roslyn.Symbol
open CSharpLanguageServer.Roslyn.Solution
open CSharpLanguageServer.Roslyn.Analyzers
open CSharpLanguageServer.Roslyn.Conversions
open CSharpLanguageServer.Logging

let logger = Logging.getLoggerByName "Lsp.WorkspaceFolder"

type LspWorkspaceDecompiledMetadataDocument =
    { Metadata: CSharpMetadataInformation
      Document: Document }

type LspWorkspaceOpenDocInfo = { Version: int; Touched: DateTime }

type LspWorkspaceFolderSolution =
    | Uninitialized
    | Loading
    | Loaded of Workspace * Solution
    | Defunct of string

type LspWorkspaceFolder =
    {
        Uri: string
        Name: string

        /// When set, the solution loader uses this path directly instead of
        /// auto-discovering a solution under Uri. Set from the --solution CLI flag.
        SolutionPathOverride: string option

        /// Opaque identity token, used to detect and discard stale async
        /// completion events (e.g. from a cancelled solution load.)
        Generation: Guid

        Solution: LspWorkspaceFolderSolution

        AnalyzerDiagnostics: AnalyzerDiagnosticsCache

        /// The projects a `workspace/diagnostic` sweep last found clean, with the resultId
        /// (the project's dependent version) they were clean at.  A clean project sends no
        /// reports, so the client holds no resultIds for it: without this, every poll would
        /// diagnose it again.  Keyed by `ProjectId.Id`.
        CleanProjects: Map<Guid, string>

        /// key is (project.Path * symbol metadata name)
        DecompiledSymbolMetadata: Map<string * string, LspWorkspaceDecompiledMetadataDocument>

        OpenDocs: Map<string, LspWorkspaceOpenDocInfo>

        PushDiagnosticsBacklogUpdatePending: bool
    }

    static member Empty =
        { Uri = Directory.GetCurrentDirectory() |> Uri |> string
          Name = "(no name)"
          SolutionPathOverride = None
          Generation = Guid.NewGuid()
          Solution = Uninitialized
          AnalyzerDiagnostics = AnalyzerDiagnosticsCache()
          CleanProjects = Map.empty
          DecompiledSymbolMetadata = Map.empty
          OpenDocs = Map.empty
          PushDiagnosticsBacklogUpdatePending = false }

type LspWorkspaceFolderUpdateFn = LspWorkspaceFolder -> LspWorkspaceFolder

type LspWorkspaceFolderDocumentType =
    | UserDocument // user Document from solution, on disk
    | DecompiledDocument // Document decompiled from metadata, served via csharp:/<proj>/decompiled/<symbol>.cs URI
    | GeneratedDocument // source-generated document, served via csharp:/<proj>/generated/<hint>.g.cs URI
    | AnyDocument

/// Represents a parsed virtual csharp: URI for a non-user document.
type CSharpDocumentUri =
    | DecompiledDocumentUri of projectFilePath: string * symbolMetadataName: string
    | GeneratedDocumentUri of projectFilePath: string * hintName: string
    | UnrecognizedDocumentUri

let workspaceFolderLoadedSolution (wf: LspWorkspaceFolder) : Solution option =
    match wf.Solution with
    | Loaded(_, solution) -> Some solution
    | _ -> None

let workspaceFolderLoadedSolutionUpdated (update: Solution -> Solution) wf =
    match wf.Solution with
    | Loaded(workspace, solution) ->
        let updatedSolution = update solution

        { wf with
            Solution = Loaded(workspace, updatedSolution) }

    | Uninitialized -> failwith "wf.Solution in Uninitialized state!"
    | Loading -> failwith "wf.Solution in Loading state!"
    | Defunct _ -> failwith "wf.Solution in Defunct state!"

let workspaceFolderLoadedSolutionReplaced (sln: Solution) wf =
    workspaceFolderLoadedSolutionUpdated (fun _ -> sln) wf

// Unescape some necessary char before passing string to Uri.
// Can't use Uri.UnescapeDataString here. For example, if uri is "file:///z%3a/src/c%23/ProjDir" ("%3a" is
// ":" and "%23" is "#"), Uri.UnescapeDataString will unescape both "%3a" and "%23". Then Uri will think
/// "#/ProjDir" is Fragment instead of part of LocalPath.
let workspaceFolderUriUnescape (uri: string) (_wf: LspWorkspaceFolder) : string = uri.Replace("%3a", ":", true, null)

let workspaceFolderUriToPath (uri: string) (wf: LspWorkspaceFolder) : option<string> =
    try
        workspaceFolderUriUnescape uri wf
        |> Uri
        |> _.LocalPath
        |> Uri.UnescapeDataString
        |> Some
    with _ex ->
        None

let workspaceFolderPathToUri (path: string) (_wf: LspWorkspaceFolder) : string =
    let metadataPrefix = "$metadata$/"

    if path.StartsWith metadataPrefix then
        "csharp:/metadata/" + path.Substring metadataPrefix.Length
    else
        Uri(path).ToString()

let workspaceFolderMetadataUriBase (wf: LspWorkspaceFolder) =
    wf.Uri
    |> fun s -> if s.StartsWith "file:///" then s.Substring(8) else s
    |> _.TrimEnd('/')
    |> sprintf "csharp:/%s"

/// Build a virtual URI for a document decompiled from metadata.
/// Format: csharp:/<projectFile>/decompiled/<symbolMetadataName>.cs
let encodeDecompiledDocumentUri (projectFilePath: string) (symbolMetadataName: string) : string =
    let projectFile =
        projectFilePath
        |> Uri
        |> string
        |> fun s -> if s.StartsWith "file:///" then s.Substring(8) else s
        |> _.TrimEnd('/')

    sprintf "csharp:/%s/decompiled/%s.cs" projectFile (Uri.EscapeDataString symbolMetadataName)

let workspaceFolderMetadataSymbolSourceViewUri
    (project: Microsoft.CodeAnalysis.Project)
    (symbol: Microsoft.CodeAnalysis.ISymbol)
    _wf
    =
    encodeDecompiledDocumentUri project.FilePath (symbolGetMetadataName symbol)

/// Build a virtual URI for a source-generated document.
/// Format: csharp:/<projectFile>/generated/<hintName>
/// where <projectFile> is the .csproj path normalised the same way as decompiled URIs
/// (passed through Uri then stripped of the "file:///" prefix).
/// HintName is unique within a project (Roslyn API guarantee).
let encodeGeneratedDocumentUri (projectFilePath: string) (hintName: string) : string =
    let projectFile =
        projectFilePath
        |> Uri
        |> string
        |> fun s -> if s.StartsWith "file:///" then s.Substring(8) else s
        |> _.TrimEnd('/')

    sprintf "csharp:/%s/generated/%s" projectFile hintName

/// Parse a virtual csharp: URI into a CSharpDocumentUri (decompiled or generated).
/// Returns UnrecognizedDocumentUri if the URI does not match a known csharp: URI pattern.
let workspaceFolderParseCSharpDocumentUri (uri: string) (_wf: LspWorkspaceFolder) : CSharpDocumentUri =
    try
        let u = Uri uri

        match u.Scheme with
        | "csharp" ->
            let path = u.LocalPath

            let decompiledPrefix =
                sprintf
                    ".csproj%sdecompiled%s"
                    (string Path.DirectorySeparatorChar)
                    (string Path.DirectorySeparatorChar)

            let generatedPrefix =
                sprintf ".csproj%sgenerated%s" (string Path.DirectorySeparatorChar) (string Path.DirectorySeparatorChar)

            match path.IndexOf decompiledPrefix with
            | idx when idx >= 0 ->
                let projectFilePath = path.Substring(0, idx + ".csproj".Length)
                let symbolPath = path.Substring(idx + decompiledPrefix.Length)

                if symbolPath.EndsWith(".cs", StringComparison.Ordinal) then
                    let symbolMetadataName =
                        symbolPath.Substring(0, symbolPath.Length - ".cs".Length)
                        |> Uri.UnescapeDataString

                    DecompiledDocumentUri(projectFilePath, symbolMetadataName)
                else
                    UnrecognizedDocumentUri
            | _ ->
                match path.IndexOf generatedPrefix with
                | idx when idx >= 0 ->
                    let projectFilePath = path.Substring(0, idx + ".csproj".Length)
                    let hintName = path.Substring(idx + generatedPrefix.Length)
                    GeneratedDocumentUri(projectFilePath, hintName)
                | _ -> UnrecognizedDocumentUri
        | _ -> UnrecognizedDocumentUri
    with _ ->
        UnrecognizedDocumentUri

let documentFromMetadata
    (project: Microsoft.CodeAnalysis.Project)
    (containingAssembly: Microsoft.CodeAnalysis.IAssemblySymbol)
    (symbolMetadataName: string)
    =
    async {
        let! ct = Async.CancellationToken
        let! compilation = project.GetCompilationAsync(ct) |> Async.AwaitTask

        let reference =
            compilation.GetMetadataReference containingAssembly
            |> nonNull "compilation.GetMetadataReference(containingAssembly)"

        let peReference = reference :?> PortableExecutableReference |> Option.ofObj

        let assemblyLocation =
            peReference |> Option.map _.FilePath |> Option.defaultValue "???"

        let decompilerSettings = DecompilerSettings()
        decompilerSettings.ThrowOnAssemblyResolveErrors <- false // this shouldn't be a showstopper for us

        let decompiler = CSharpDecompiler(assemblyLocation, decompilerSettings)

        // Escape invalid identifiers to prevent Roslyn from failing to parse the generated code.
        // (This happens for example, when there is compiler-generated code that is not yet recognized/transformed by the decompiler.)
        decompiler.AstTransforms.Add(EscapeInvalidIdentifiers())

        let text =
            symbolMetadataName
            |> TypeSystem.FullTypeName
            |> decompiler.DecompileTypeAsString

        let mdDocumentFilename =
            $"$metadata$/assemblies/{containingAssembly.Name}/symbols/{symbolMetadataName}.cs"

        return project.AddDocument(mdDocumentFilename, text = text), text
    }

let workspaceFolderDecompiledDocumentFromMetadata
    (project: Microsoft.CodeAnalysis.Project)
    (symbol: Microsoft.CodeAnalysis.ISymbol)
    wf
    =
    async {
        let symbolMetadataName = symbolGetMetadataName symbol

        match Map.tryFind (project.FilePath, symbolMetadataName) wf.DecompiledSymbolMetadata with
        | Some md -> return md, []
        | None ->
            let! documentFromMd, text = documentFromMetadata project symbol.ContainingAssembly symbolMetadataName

            let csharpMetadata =
                { ProjectName = project.Name
                  AssemblyName = symbol.ContainingAssembly.Name
                  SymbolName = symbolMetadataName
                  Source = text }

            let symbolMetadata =
                { Metadata = csharpMetadata
                  Document = documentFromMd }

            let updateFn wf =
                { wf with
                    DecompiledSymbolMetadata =
                        wf.DecompiledSymbolMetadata
                        |> Map.add (project.FilePath, symbolMetadataName) symbolMetadata }

            return symbolMetadata, [ updateFn ]
    }

let workspaceFolderDocumentFromMetadata
    (project: Microsoft.CodeAnalysis.Project)
    (symbol: Microsoft.CodeAnalysis.ISymbol)
    wf
    =
    async {
        let! symbolMetadata, wfUpdates = workspaceFolderDecompiledDocumentFromMetadata project symbol wf
        let updatedWf = Seq.fold (|>) wf wfUpdates
        return updatedWf, symbolMetadata
    }

/// Source text and origin of the decompiled or source-generated `csharp:/` document at `uri`,
/// decompiling it first if needed; None if there is no such document.
let workspaceFolderCSharpDocumentContent
    (uri: string)
    (wf: LspWorkspaceFolder)
    : Async<CSharpMetadataInformation option * LspWorkspaceFolderUpdateFn list> =
    async {
        let! ct = Async.CancellationToken

        match workspaceFolderLoadedSolution wf with
        | None -> return None, []
        | Some solution ->

            match workspaceFolderParseCSharpDocumentUri uri wf with
            | UnrecognizedDocumentUri -> return None, []

            // --- Path A: source-generated document ---
            | GeneratedDocumentUri(projectFilePath, hintName) ->
                let project =
                    solution.Projects |> Seq.tryFind (fun p -> p.FilePath = projectFilePath)

                match project with
                | Some project ->
                    let! generatedDocs = project.GetSourceGeneratedDocumentsAsync(ct).AsTask() |> Async.AwaitTask
                    let doc = generatedDocs |> Seq.tryFind (fun d -> d.HintName = hintName)

                    match doc with
                    | Some doc ->
                        let! sourceText = doc.GetTextAsync(ct) |> Async.AwaitTask

                        let metadata: CSharpMetadataInformation =
                            { ProjectName = project.Name
                              AssemblyName = project.AssemblyName
                              SymbolName = hintName
                              Source = sourceText.ToString() }

                        return Some metadata, []

                    | None -> return None, []
                | None -> return None, []

            // --- Path B: decompiled metadata symbol ---
            | DecompiledDocumentUri(projectFilePath, symbolMetadataName) ->
                let project =
                    solution.Projects |> Seq.tryFind (fun p -> p.FilePath = projectFilePath)

                match project with
                | Some project ->
                    let! compilation = project.GetCompilationAsync(ct) |> Async.AwaitTask
                    let symbol = compilation.GetTypeByMetadataName(symbolMetadataName) |> Option.ofObj

                    match symbol with
                    | Some symbol ->
                        let! symbolMetadata, wfUpdates = workspaceFolderDecompiledDocumentFromMetadata project symbol wf
                        return Some symbolMetadata.Metadata, wfUpdates

                    | None -> return None, []
                | None -> return None, []
    }

let workspaceFolderSymbolLocationsInMetadata project symbol wf = async {
    let! ct = Async.CancellationToken

    let! symbolMetadata, wfUpdates = workspaceFolderDecompiledDocumentFromMetadata project symbol wf

    // figure out location on the document (approx implementation)
    let! syntaxTree = symbolMetadata.Document.GetSyntaxTreeAsync(ct) |> Async.AwaitTask

    let symbolMetadataUri = workspaceFolderMetadataSymbolSourceViewUri project symbol wf

    let collector =
        DocumentSymbolCollectorForMatchingSymbolName(symbolMetadataUri, symbol)

    let! root = syntaxTree.GetRootAsync(ct) |> Async.AwaitTask
    collector.Visit(root)

    let fallbackLocationInMetadata =
        { Uri = symbolMetadataUri
          Range =
            { Start = { Line = 0u; Character = 0u }
              End = { Line = 0u; Character = 1u } } }

    return
        match collector.GetLocations() with
        | [] -> [ fallbackLocationInMetadata ], wfUpdates
        | ls -> ls, wfUpdates
}

/// If `l` points into a document decompiled from metadata in `wf`, which has no file on disk,
/// returns a Location with that document's virtual csharp:/<proj>/decompiled/<symbol>.cs URI.
let workspaceFolderDecompiledLocation (wf: LspWorkspaceFolder) (l: Microsoft.CodeAnalysis.Location) : Location option =
    let isDocumentOfLocation (md: LspWorkspaceDecompiledMetadataDocument) =
        match md.Document.TryGetSyntaxTree() with
        | true, tree -> tree = l.SourceTree
        | false, _ -> false

    wf.DecompiledSymbolMetadata
    |> Map.tryFindKey (fun _ md -> isDocumentOfLocation md)
    |> Option.map (fun (projectFilePath, symbolMetadataName) ->
        { Uri = encodeDecompiledDocumentUri projectFilePath symbolMetadataName
          Range = l.GetLineSpan().Span |> Range.fromLinePositionSpan })

/// A Location for a source location `l` in `wf`: on disk, in a decompiled document or nowhere.
let workspaceFolderSourceLocation (wf: LspWorkspaceFolder) (l: Microsoft.CodeAnalysis.Location) : Location option =
    let wfPathToUri path = workspaceFolderPathToUri path wf

    Location.fromRoslynLocation wfPathToUri l
    |> Option.orElseWith (fun () -> workspaceFolderDecompiledLocation wf l)

/// If useMetadataUris is enabled and `l` points into a source-generated document in
/// `wf`'s solution, returns a virtual csharp:/<proj>/generated/<hint> Location for it;
/// otherwise returns None.
let workspaceFolderSourceGeneratedLocation
    (config: CSharpConfiguration)
    (l: Microsoft.CodeAnalysis.Location)
    (wf: LspWorkspaceFolder)
    : Location option =
    let useMetadataUris = config.useMetadataUris |> Option.defaultValue false

    match useMetadataUris, wf.Solution with
    | true, Loaded(_, solution) ->
        l.SourceTree
        |> Option.ofObj
        |> Option.bind (fun tree -> solution.GetDocument(tree) |> Option.ofObj)
        |> Option.bind (fun doc ->
            match doc with
            | :? SourceGeneratedDocument as genDoc -> Some genDoc
            | _ -> None)
        |> Option.map (fun genDoc ->
            let span = l.GetLineSpan().Span
            Location.fromSourceGeneratedDocument encodeGeneratedDocumentUri genDoc span)
    | _, _ -> None

let workspaceFolderResolveSymbolLocation
    (config: CSharpConfiguration)
    (project: Microsoft.CodeAnalysis.Project)
    (symbol: Microsoft.CodeAnalysis.ISymbol)
    (l: Microsoft.CodeAnalysis.Location)
    (wf: LspWorkspaceFolder)
    : Async<Location list * LspWorkspaceFolderUpdateFn list> =
    match l.IsInMetadata, l.IsInSource with
    | true, _ ->
        // a namespace has no type to decompile, so no document to show
        let hasTypeToDecompile = symbol |> symbolGetContainingTypeOrThis |> isNull |> not

        match config.useMetadataUris |> Option.defaultValue false, hasTypeToDecompile with
        | true, true -> workspaceFolderSymbolLocationsInMetadata project symbol wf
        | _ -> async.Return([], [])

    | false, true ->
        let locations: Location list =
            workspaceFolderSourceGeneratedLocation config l wf
            |> Option.orElseWith (fun () -> workspaceFolderSourceLocation wf l)
            |> Option.toList

        async.Return(locations, [])

    | _, _ -> async.Return([], [])

/// The process of retrieving locations may update LspWorkspaceFolder itself,
/// thus return value is a pair of symbol location list * LspWorkspaceFolder
let workspaceFolderSymbolLocations
    (config: CSharpConfiguration)
    (symbol: Microsoft.CodeAnalysis.ISymbol)
    (project: Microsoft.CodeAnalysis.Project)
    wf
    =
    async {
        let mutable wf = wf
        let mutable aggregatedWfUpdates = []
        let mutable aggregatedLspLocations = []

        for l in symbol.Locations do
            let! symLspLocations, wfUpdates = workspaceFolderResolveSymbolLocation config project symbol l wf

            wf <- wfUpdates |> List.fold (|>) wf
            aggregatedLspLocations <- aggregatedLspLocations @ symLspLocations
            aggregatedWfUpdates <- aggregatedWfUpdates @ wfUpdates

        return aggregatedLspLocations, aggregatedWfUpdates
    }

/// Resolve locations (via workspaceFolderSymbolLocations) for a whole sequence of
/// symbols at once, threading the LspWorkspaceFolder through each resolution and
/// aggregating all resulting updates. Returns each symbol paired with its resolved
/// locations, in input order, leaving it to the caller to flatten/map as needed
/// (e.g. discarding the symbol for plain Location lists, or pairing it with each
/// location to build a richer per-symbol shape such as a TypeHierarchyItem).
let workspaceFolderSymbolsLocations
    (config: CSharpConfiguration)
    (project: Microsoft.CodeAnalysis.Project)
    (symbols: Microsoft.CodeAnalysis.ISymbol seq)
    wf
    : Async<(Microsoft.CodeAnalysis.ISymbol * Location list) list * LspWorkspaceFolderUpdateFn list> =
    async {
        let mutable wf = wf
        let mutable aggregatedWfUpdates = []
        let mutable results = []

        for symbol in symbols do
            let! locations, wfUpdates = wf |> workspaceFolderSymbolLocations config symbol project

            wf <- wfUpdates |> List.fold (|>) wf
            aggregatedWfUpdates <- aggregatedWfUpdates @ wfUpdates
            results <- (symbol, locations) :: results

        return results |> List.rev, aggregatedWfUpdates
    }

/// Pick which target-framework flavor of a multi-targeted project answers for
/// a document. MSBuildWorkspace names the flavors "Project(net10.0)" style, so
/// the TFM is recovered from the project name and the same bestTfm rule that
/// drives workspace-global TFM selection picks the winner -- mirroring how
/// Visual Studio auto-selects a default project context for a document. When
/// no name yields a TFM, fall back to a stable name sort so the answer is
/// deterministic but never None.
let private selectMultiTfmFlavor (docs: Document list) : Document =
    let flavorTfm (d: Document) =
        let name = d.Project.Name
        let openIdx = name.LastIndexOf '('

        if openIdx >= 0 && name.EndsWith ")" then
            name.Substring(openIdx + 1, name.Length - openIdx - 2) |> tryNormalizeTfm
        else
            None

    let parsedFlavors =
        docs |> List.choose (fun d -> flavorTfm d |> Option.map (fun tfm -> d, tfm))

    let bestFlavorMaybe =
        parsedFlavors
        |> List.map snd
        |> bestTfm
        |> Option.bind (fun best -> parsedFlavors |> List.tryFind (fun (_, tfm) -> tfm = best))
        |> Option.map fst

    match bestFlavorMaybe with
    | Some doc -> doc
    | None -> docs |> List.sortBy (fun d -> d.Project.Name) |> List.head

let workspaceFolderDocumentDetails docType (u: string) (wf: LspWorkspaceFolder) =
    match workspaceFolderLoadedSolution wf with
    | None -> None
    | Some solution ->
        // Indexed lookup instead of scanning every document of every project:
        // this runs on every position-based request, so on a large solution
        // the scan (which also allocated a Uri per document for the
        // comparison) dominates the per-request cost.
        let matchingUserDocumentMaybe =
            workspaceFolderUriToPath u wf
            |> Option.bind (fun path ->
                // The ids can include non-source documents (additional /
                // analyzer-config files, depending on the Roslyn version), so
                // resolve through GetDocument first and only count SOURCE
                // documents, matching the previous scan over
                // project.Documents only.
                match
                    solution.GetDocumentIdsWithFilePath path
                    |> Seq.choose (fun docId -> solution.GetDocument docId |> Option.ofObj)
                    |> List.ofSeq
                with
                | [ doc ] -> Some doc
                | [] -> None
                | (doc :: _) as docs ->
                    // Several source documents for one path: a multi-targeted
                    // project loads as one Roslyn project per target framework,
                    // all sharing the same project FilePath, and every source
                    // file in it appears once per flavor. Those are the same
                    // file, so pick a flavor rather than answer None -- None
                    // here makes every position-based request on the project
                    // answer null (#75, #198). A path shared by *different*
                    // project files (a linked file) stays ambiguous, as before.
                    let projectFilePath = doc.Project.FilePath

                    let allFlavorsOfOneProject =
                        not (String.IsNullOrEmpty projectFilePath)
                        && docs |> List.forall (fun d -> d.Project.FilePath = projectFilePath)

                    if allFlavorsOfOneProject then
                        Some(selectMultiTfmFlavor docs)
                    else
                        None)
            |> Option.map (fun d -> d, UserDocument)

        let matchingDecompiledDocumentMaybe =
            match workspaceFolderParseCSharpDocumentUri u wf with
            | DecompiledDocumentUri(projectFilePath, symbolMetadataName) ->
                Map.tryFind (projectFilePath, symbolMetadataName) wf.DecompiledSymbolMetadata
                |> Option.map (fun x -> x.Document, DecompiledDocument)
            | _ -> None

        let matchingGeneratedDocumentMaybe =
            match workspaceFolderParseCSharpDocumentUri u wf with
            | GeneratedDocumentUri(projectFilePath, hintName) ->
                solution.Projects
                |> Seq.tryFind (fun p -> p.FilePath = projectFilePath)
                |> Option.bind (fun project ->
                    project.GetSourceGeneratedDocumentsAsync()
                    |> _.AsTask()
                    |> Async.AwaitTask
                    |> Async.RunSynchronously
                    |> Seq.tryFind (fun (d: SourceGeneratedDocument) -> d.HintName = hintName))
                |> Option.map (fun d -> d :> Document, GeneratedDocument)
            | _ -> None

        match docType with
        | UserDocument -> matchingUserDocumentMaybe
        | DecompiledDocument -> matchingDecompiledDocumentMaybe
        | GeneratedDocument -> matchingGeneratedDocumentMaybe
        | AnyDocument ->
            matchingUserDocumentMaybe
            |> Option.orElse matchingDecompiledDocumentMaybe
            |> Option.orElse matchingGeneratedDocumentMaybe

let workspaceFolderDocument docType u wf =
    workspaceFolderDocumentDetails docType u wf |> Option.map fst

let workspaceFolderProjectForPath (filePath: string) wf : Project option =
    let docDir = Path.GetDirectoryName filePath

    let fileIsOnProjectDir (p: Project) =
        let projectDir = Path.GetDirectoryName p.FilePath
        let projectDirWithDirSepChar = projectDir + string Path.DirectorySeparatorChar

        docDir = projectDir || docDir.StartsWith projectDirWithDirSepChar

    let findMatchingFileInSolution (sln: Solution) =
        sln.Projects
        |> Seq.filter fileIsOnProjectDir
        |> Seq.sortByDescending (fun p -> Path.GetDirectoryName(p.FilePath).Length)
        |> Seq.tryHead

    wf |> workspaceFolderLoadedSolution |> Option.bind findMatchingFileInSolution

let workspaceFolderAdditionalTextDocumentForPath (filePath: string) (wf: LspWorkspaceFolder) : TextDocument option =
    let project = workspaceFolderProjectForPath filePath wf

    match project with
    | None -> None
    | Some project ->
        project.AdditionalDocuments
        |> Seq.filter (fun d -> d.FilePath = filePath)
        |> Seq.tryHead

let workspaceFolderDocumentAdd
    (docFilePath: string)
    (text: string)
    wf
    : Document option * LspWorkspaceFolderUpdateFn list =
    let projectOnPath = workspaceFolderProjectForPath docFilePath wf

    match projectOnPath with
    | Some proj ->
        let projectBaseDir = Path.GetDirectoryName proj.FilePath
        let docName = docFilePath.Substring(projectBaseDir.Length + 1)

        let newDoc =
            proj.AddDocument(name = docName, text = SourceText.From text, folders = null, filePath = docFilePath)

        let updateWf = workspaceFolderLoadedSolutionReplaced newDoc.Project.Solution

        Some newDoc, [ updateWf ]

    | None ->
        logger.LogTrace(
            "workspaceFolderDocumentAdded: No parent project could be resolved to add file \"{file}\" to workspace!",
            docFilePath
        )

        None, []

let workspaceFolderAdditionalTextDocumentTextUpdated
    (textDoc: TextDocument)
    (newSourceText: SourceText)
    (wf: LspWorkspaceFolder)
    =
    let sln =
        textDoc.Project
        |> _.RemoveAdditionalDocument(textDoc.Id)
        |> _.AddAdditionalDocument(textDoc.Name, newSourceText, textDoc.Folders, textDoc.FilePath)
        |> _.Project.Solution

    workspaceFolderLoadedSolutionReplaced sln wf

let workspaceFolderDocumentTextUpdated (doc: Document) (newSourceText: SourceText) (wf: LspWorkspaceFolder) =
    // didOpen sends the text the solution usually already has, and didClose reloads an
    // unchanged file from disk. Forking the solution for the same text still invalidates the
    // project's compilation and those of the projects that depend on it, which reruns their
    // source generators and rebinds on the next semantic request.
    match doc.TryGetText() with
    | true, currentText when currentText.ContentEquals newSourceText -> wf
    | _ ->
        let sln = newSourceText |> doc.WithText |> _.Project.Solution

        workspaceFolderLoadedSolutionReplaced sln wf

/// Rerun the solution's source generators on the next compilation (see
/// solutionWithSourceGeneratorsRerun): edits reuse their last output until then.
let workspaceFolderSourceGeneratorsRerun (wf: LspWorkspaceFolder) : LspWorkspaceFolder =
    match wf.Solution with
    | Loaded _ -> workspaceFolderLoadedSolutionUpdated solutionWithSourceGeneratorsRerun wf
    | _ -> wf

let workspaceFolderDocumentRemoved (uri: string) (wf: LspWorkspaceFolder) : LspWorkspaceFolder =
    let removeDoc (solution: Solution) =
        let filename = workspaceFolderUriToPath uri wf

        let doc =
            solution.Projects
            |> Seq.collect _.Documents
            |> Seq.tryFind (fun d -> Some d.FilePath = filename)

        match doc with
        | Some doc -> solution.RemoveDocument(doc.Id)
        | None ->
            logger.LogTrace("workspaceFolderDocumentRemoved: No document found for uri \"{uri}\"", uri)
            solution

    workspaceFolderLoadedSolutionUpdated removeDoc wf

let workspaceFolderAdditionalTextDocumentAdd
    (docFilePath: string)
    (text: string)
    (wf: LspWorkspaceFolder)
    : TextDocument option * LspWorkspaceFolderUpdateFn list =
    let projectOnPath = workspaceFolderProjectForPath docFilePath wf

    match projectOnPath with
    | Some project ->
        let projectBaseDir = Path.GetDirectoryName project.FilePath
        let relativePath = Path.GetRelativePath(projectBaseDir, docFilePath)

        let folders = relativePath.Split Path.DirectorySeparatorChar
        let folders = folders |> Seq.take (folders.Length - 1)

        let newDoc =
            project.AddAdditionalDocument(
                name = Path.GetFileName docFilePath,
                text = SourceText.From text,
                folders = folders,
                filePath = docFilePath
            )

        let updateWf = workspaceFolderLoadedSolutionReplaced (newDoc.Project.Solution)

        Some newDoc, [ updateWf ]

    | None ->
        logger.LogTrace(
            "workspaceFolderAdditionalTextDocumentAdded: No parent project could be resolved to add file \"{file}\" to workspace!",
            docFilePath
        )

        None, []

let workspaceFolderAdditionalDocumentRemoved (uri: string) (wf: LspWorkspaceFolder) : LspWorkspaceFolder =
    match wf.Solution with
    | Uninitialized
    | Loading
    | Defunct _ -> wf
    | Loaded(workspace, solution) ->
        let filename = workspaceFolderUriToPath uri wf

        let doc =
            solution.Projects
            |> Seq.collect _.AdditionalDocuments
            |> Seq.tryFind (fun d -> Some d.FilePath = filename)

        match doc with
        | Some doc ->
            { wf with
                Solution = Loaded(workspace, solution.RemoveAdditionalDocument(doc.Id)) }
        | None ->
            logger.LogTrace(
                "workspaceFolderAdditionalDocumentRemoved: No additional document found for uri \"{uri}\"",
                uri
            )

            wf

/// The symbol at `pos` in the document at `uri`, with the range of the token or (in a
/// `.cshtml`) the tag helper name that names it.
let workspaceFolderDocumentSymbolWithRange
    docType
    (uri: DocumentUri)
    (pos: Ionide.LanguageServerProtocol.Types.Position)
    (wf: LspWorkspaceFolder)
    =
    async {
        match uri.EndsWith ".cshtml" with
        | true ->
            let cshtmlPath = workspaceFolderUriToPath uri wf

            match
                wf.Solution,
                cshtmlPath,
                workspaceFolderAdditionalTextDocumentForPath (cshtmlPath |> Option.defaultValue "") wf
            with
            | Loaded(_, solution), Some cshtmlPath, Some cshtmlDocument ->
                let! ct = Async.CancellationToken
                let! cshtmlText = cshtmlDocument.GetTextAsync(ct) |> Async.AwaitTask
                let! symbolAndSpan = solutionFindSymbolAndSpanForRazorDocumentPath solution cshtmlPath pos

                return
                    symbolAndSpan
                    |> Option.map (fun (symbol, project, span) ->
                        symbol, project, None, Some(Range.fromTextSpan cshtmlText.Lines span))

            | _ -> return None

        | false ->
            let docForUri = workspaceFolderDocument docType uri wf

            match docForUri with
            | None -> return None
            | Some doc ->
                let! ct = Async.CancellationToken
                let! sourceText = doc.GetTextAsync(ct) |> Async.AwaitTask
                let position = Position.toRoslynPosition sourceText.Lines pos
                let! symbol = SymbolFinder.FindSymbolAtPositionAsync(doc, position, ct) |> Async.AwaitTask
                let! root = doc.GetSyntaxRootAsync(ct) |> Async.AwaitTask

                let tokenRange =
                    root
                    |> Option.ofObj
                    |> Option.map (fun root -> root.FindToken position)
                    |> Option.filter (fun token -> token.Span.Start <= position && position <= token.Span.End)
                    |> Option.map (fun token -> Range.fromTextSpan sourceText.Lines token.Span)

                return
                    symbol
                    |> Option.ofObj
                    |> Option.map (fun sym -> sym, doc.Project, Some doc, tokenRange)
    }

let workspaceFolderDocumentSymbol
    docType
    (uri: DocumentUri)
    (pos: Ionide.LanguageServerProtocol.Types.Position)
    (wf: LspWorkspaceFolder)
    =
    async {
        let! symbolInfo = workspaceFolderDocumentSymbolWithRange docType uri pos wf
        return symbolInfo |> Option.map (fun (symbol, project, doc, _) -> symbol, project, doc)
    }

let workspaceFolderDocumentSemanticModel (uri: DocumentUri) (wf: LspWorkspaceFolder) = async {
    if uri.EndsWith ".cshtml" then
        let cshtmlPath = workspaceFolderUriToPath uri wf

        match wf.Solution, cshtmlPath with
        | Loaded(_, solution), Some cshtmlPath ->
            match! solutionGetRazorDocumentForPath solution cshtmlPath with
            | None -> return None
            | Some(_, compilation, cshtmlTree) ->
                let semanticModel = compilation.GetSemanticModel(cshtmlTree) |> Option.ofObj
                return semanticModel

        | _, _ -> return None
    else
        let doc = workspaceFolderDocument AnyDocument uri wf

        match doc with
        | None -> return None
        | Some doc ->
            let! ct = Async.CancellationToken
            let! semanticModel = doc.GetSemanticModelAsync(ct) |> Async.AwaitTask |> Async.map Option.ofObj
            return semanticModel
}

let workspaceFolderDocumentVersion (uri: string) (wf: LspWorkspaceFolder) : int option =
    wf.OpenDocs |> Map.tryFind uri |> Option.map _.Version

let workspaceFolderDocOpened
    (uri: string)
    (ver: int)
    (timestamp: DateTime)
    (wf: LspWorkspaceFolder)
    : LspWorkspaceFolder =
    let openDocInfo = { Version = ver; Touched = timestamp }

    { wf with
        OpenDocs = wf.OpenDocs |> Map.add uri openDocInfo
        PushDiagnosticsBacklogUpdatePending = true }

let workspaceFolderDocClosed (uri: string) (wf: LspWorkspaceFolder) : LspWorkspaceFolder =
    { wf with
        OpenDocs = wf.OpenDocs |> Map.remove uri
        PushDiagnosticsBacklogUpdatePending = true }

let workspaceFolderDocTouched (uri: string) (timestamp: DateTime) (wf: LspWorkspaceFolder) : LspWorkspaceFolder option =
    match wf.OpenDocs |> Map.tryFind uri with
    | None -> None
    | Some openDocInfo ->
        let updated = { openDocInfo with Touched = timestamp }

        Some
            { wf with
                OpenDocs = wf.OpenDocs |> Map.add uri updated
                PushDiagnosticsBacklogUpdatePending = true }

let workspaceFolderSolutionLoad
    (lspClient: ILspClient)
    (clientCapabilities: ClientCapabilities)
    (config: CSharpConfiguration)
    wf
    =
    async {
        let solutionLoadDelayMs = config.debug |> Option.bind _.solutionLoadDelay

        match solutionLoadDelayMs with
        | Some delayMs ->
            logger.LogDebug("workspaceFolderSolutionLoad: solutionLoadDelay={delay}ms, sleeping..", delayMs)
            do! Async.Sleep delayMs
        | None -> ()

        let progressReporter = ProgressReporter(lspClient, clientCapabilities)

        let wfRootDir = workspaceFolderUriToPath wf.Uri wf |> _.Value

        // Clients show progress as "<title>: <message>" in narrow places like a status
        // bar, so name just the solution (or folder) here; full paths go to the log.
        let loadTarget =
            wf.SolutionPathOverride
            |> Option.map Path.GetFileName
            |> Option.defaultValue (Path.GetFileName(Path.TrimEndingDirectorySeparator wfRootDir))

        do! progressReporter.Begin(sprintf "Loading %s" loadTarget)

        let! newSolution =
            solutionLoadSolutionWithPathOrOnDir lspClient progressReporter wf.SolutionPathOverride wfRootDir

        let endMessage =
            match newSolution with
            | Some _ -> sprintf "Loaded %s" loadTarget
            | None -> sprintf "Failed to load %s" loadTarget

        do! progressReporter.End(endMessage)

        return
            match newSolution with
            | Some(workspace, solution) -> Loaded(workspace, solution)
            | None -> Defunct(sprintf "Solution could not be loaded on path \"%s\"" wfRootDir)
    }

let workspaceFolderTeardown (wf: LspWorkspaceFolder) : LspWorkspaceFolder =
    match wf.Solution with
    | Defunct _ -> ()
    | Uninitialized -> ()
    | Loading -> ()
    | Loaded(workspace, _) -> workspace.Dispose()

    { wf with
        Generation = Guid.NewGuid()
        Solution = Uninitialized
        AnalyzerDiagnostics = AnalyzerDiagnosticsCache()
        CleanProjects = Map.empty
        DecompiledSymbolMetadata = Map.empty
        OpenDocs = Map.empty }
