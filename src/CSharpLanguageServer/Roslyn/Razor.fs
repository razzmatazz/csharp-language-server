/// Access to the Razor compiler loaded in-process by Roslyn's analyzer loader (the SDK's
/// Razor source generator).  Its types are internal, so everything here goes through
/// reflection; nothing outside this module touches Razor types.
module CSharpLanguageServer.Roslyn.Razor

// GeneratorRunResult.HostOutputs is [Experimental] in Roslyn
#nowarn "57"

open System.IO
open System.Reflection
open System.Threading
open System.Threading.Tasks

open Microsoft.CodeAnalysis

let private instanceFlags =
    BindingFlags.Instance ||| BindingFlags.Public ||| BindingFlags.NonPublic

let private getSourceGeneratorRunResultAsyncMethod =
    typeof<Project>.GetMethod("GetSourceGeneratorRunResultAsync", instanceFlags, [| typeof<CancellationToken> |])
    |> Option.ofObj
    |> Option.defaultWith (fun () -> failwith "Project.GetSourceGeneratorRunResultAsync was not found")

/// The Razor generator's `RazorGeneratorResult` host output for the project, if the project
/// runs the Razor source generator and it is SDK 9 or later (SDK 8's has no host outputs).
let private tryGetRazorGeneratorResult (project: Project) : Async<obj option> = async {
    let! ct = Async.CancellationToken

    let runResultTask =
        getSourceGeneratorRunResultAsyncMethod.Invoke(project, [| box ct |])
        |> unbox<ValueTask<GeneratorDriverRunResult>>

    let! runResult = runResultTask.AsTask() |> Async.AwaitTask

    return
        runResult
        |> Option.ofObj
        |> Option.bind (fun runResult ->
            runResult.Results
            |> Seq.tryPick (fun generatorResult ->
                match generatorResult.HostOutputs.TryGetValue "RazorGeneratorResult" with
                | true, razorResult -> Option.ofObj razorResult
                | _ -> None))
}

/// The hint name the Razor generator used for `cshtmlPath`, as the generator reports it.
let private tryGetRazorHintName (project: Project) (cshtmlPath: string) : Async<string option> = async {
    match! tryGetRazorGeneratorResult project with
    | None -> return None
    | Some razorResult ->
        let getHintNameMethod =
            razorResult.GetType().GetMethod("GetHintName", instanceFlags, [| typeof<string> |])
            |> Option.ofObj
            |> Option.defaultWith (fun () -> failwith "RazorGeneratorResult.GetHintName was not found")

        return
            getHintNameMethod.Invoke(razorResult, [| box cshtmlPath |])
            |> Option.ofObj
            |> Option.map string
}

/// Hint names the Razor generator may have used for `cshtmlPath`, derived from its
/// project-relative path: flat (`Views_Test_Index_cshtml.g.cs`, SDK 8 to 10.0.1xx) or
/// hierarchical (`Views/Test/Index_cshtml.g.cs`, from 10.0.3xx).
let private guessRazorHintNames (project: Project) (cshtmlPath: string) =
    let relativeCshtmlPath =
        Path.GetRelativePath(Path.GetDirectoryName project.FilePath, cshtmlPath)

    let flat =
        relativeCshtmlPath
        |> _.Replace(".", "_")
        |> _.Replace(Path.DirectorySeparatorChar, '_')
        |> (fun s -> s + ".g.cs")

    let hierarchical =
        relativeCshtmlPath
        |> _.Replace(Path.DirectorySeparatorChar, '/')
        |> _.Replace(".", "_")
        |> (fun s -> s + ".g.cs")

    [ flat; hierarchical ]

/// The source-generated document the Razor generator produced for `cshtmlPath`.  Asks the
/// generator for the hint name, and falls back to guessing it where the generator can't
/// say (SDK 8).
let tryGetRazorGeneratedDocument (project: Project) (cshtmlPath: string) : Async<SourceGeneratedDocument option> = async {
    let! ct = Async.CancellationToken

    let! hintName = tryGetRazorHintName project cshtmlPath

    let! generatedDocs = project.GetSourceGeneratedDocumentsAsync(ct).AsTask() |> Async.AwaitTask

    return
        match hintName with
        | Some hintName -> generatedDocs |> Seq.tryFind (fun d -> d.HintName = hintName)
        | None ->
            let guessedHintNames = guessRazorHintNames project cshtmlPath

            generatedDocs
            |> Seq.tryFind (fun d -> guessedHintNames |> List.exists d.HintName.EndsWith)
}
