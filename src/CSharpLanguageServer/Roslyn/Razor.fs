/// Access to the Razor compiler loaded in-process by Roslyn's analyzer loader (the SDK's
/// Razor source generator).  Its types are internal, so everything here goes through
/// reflection; nothing outside this module touches Razor types.
module CSharpLanguageServer.Roslyn.Razor

// GeneratorRunResult.HostOutputs is [Experimental] in Roslyn
#nowarn "57"

open System
open System.IO
open System.Reflection
open System.Threading
open System.Threading.Tasks

open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.Text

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

/// A span of the `.cshtml` that the Razor generator copied verbatim into the generated C#.
type RazorSourceMapping =
    { OriginalSpan: TextSpan
      GeneratedSpan: TextSpan }

/// The code document's C# document.  SDK 10 has it as an instance method; SDK 9 and 11 as
/// an extension method (SDK 11's instance method takes a declaration/implementation flag).
let private getCSharpDocument (codeDocument: obj) : obj =
    let codeDocumentType = codeDocument.GetType()

    match
        codeDocumentType.GetMethod("GetCSharpDocument", instanceFlags, Type.EmptyTypes)
        |> Option.ofObj
    with
    | Some getCSharpDocumentMethod -> getCSharpDocumentMethod.Invoke(codeDocument, [||])
    | None ->
        let getCSharpDocumentExtensionMethod =
            codeDocumentType.Assembly.GetType(codeDocumentType.Namespace + ".RazorCodeDocumentExtensions")
            |> Option.ofObj
            |> Option.bind (fun extensionsType ->
                extensionsType.GetMethod(
                    "GetCSharpDocument",
                    BindingFlags.Static ||| BindingFlags.Public ||| BindingFlags.NonPublic,
                    [| codeDocumentType |]
                )
                |> Option.ofObj)
            |> Option.defaultWith (fun () -> failwith "RazorCodeDocument.GetCSharpDocument was not found")

        getCSharpDocumentExtensionMethod.Invoke(null, [| codeDocument |])

let private getPropertyValue (name: string) (o: obj) : obj =
    o.GetType().GetProperty(name, instanceFlags)
    |> Option.ofObj
    |> Option.defaultWith (fun () -> failwithf "%s.%s was not found" (o.GetType().Name) name)
    |> _.GetValue(o)

let private toTextSpan (sourceSpan: obj) =
    TextSpan(
        sourceSpan |> getPropertyValue "AbsoluteIndex" |> unbox<int>,
        sourceSpan |> getPropertyValue "Length" |> unbox<int>
    )

/// Source mappings between `cshtmlPath` and its generated C#, or `None` where the generator
/// has no code document to give (SDK 8, or a file outside the project).
let private tryGetRazorSourceMappings (project: Project) (cshtmlPath: string) : Async<RazorSourceMapping list option> = async {
    match! tryGetRazorGeneratorResult project with
    | None -> return None
    | Some razorResult ->
        let getCodeDocumentMethod =
            razorResult.GetType().GetMethod("GetCodeDocument", instanceFlags, [| typeof<string> |])
            |> Option.ofObj
            |> Option.defaultWith (fun () -> failwith "RazorGeneratorResult.GetCodeDocument was not found")

        match getCodeDocumentMethod.Invoke(razorResult, [| box cshtmlPath |]) |> Option.ofObj with
        | None -> return None
        | Some codeDocument ->
            let csharpDocument = getCSharpDocument codeDocument

            // SourceMappings until SDK 10.0.1xx, SourceMappingsSortedByOriginal from 10.0.3xx
            let mappingsProperty =
                [ "SourceMappingsSortedByOriginal"; "SourceMappings" ]
                |> List.tryPick (fun name -> csharpDocument.GetType().GetProperty(name, instanceFlags) |> Option.ofObj)
                |> Option.defaultWith (fun () -> failwith "RazorCSharpDocument.SourceMappings was not found")

            let mappings =
                mappingsProperty.GetValue(csharpDocument) :?> System.Collections.IEnumerable
                |> Seq.cast<obj>
                |> Seq.map (fun mapping ->
                    { OriginalSpan = mapping |> getPropertyValue "OriginalSpan" |> toTextSpan
                      GeneratedSpan = mapping |> getPropertyValue "GeneratedSpan" |> toTextSpan })
                |> List.ofSeq

            return Some mappings
}

/// Of the spans that cover `offset`, the one to map through: a span's end counts as
/// covered, so a cursor just after `@Model.Out` maps, but a span the offset is inside
/// wins over one it ends, and then the narrowest.
let private tryPickCoveringSpan (spanOf: 'a -> TextSpan) (offset: int) (candidates: 'a seq) : 'a option =
    candidates
    |> Seq.filter (fun c -> (spanOf c).Start <= offset && offset <= (spanOf c).End)
    |> Seq.sortBy (fun c -> (if (spanOf c).Contains offset then 0 else 1), (spanOf c).Length)
    |> Seq.tryHead

/// A function mapping an offset in `cshtmlText` to the generated C# in `generatedTree`.
/// Uses the code document's source mappings; on SDK 8, whose generator has none, the
/// generated tree's #line directives instead.
let getRazorOffsetMapper
    (project: Project)
    (cshtmlPath: string)
    (cshtmlText: SourceText)
    (generatedTree: SyntaxTree)
    : Async<int -> int option> =
    async {
        match! tryGetRazorSourceMappings project cshtmlPath with
        | Some mappings ->
            return
                fun cshtmlOffset ->
                    mappings
                    |> tryPickCoveringSpan _.OriginalSpan cshtmlOffset
                    |> Option.map (fun m -> m.GeneratedSpan.Start + (cshtmlOffset - m.OriginalSpan.Start))

        | None ->
            // #line directives map whole lines; the generator pads the generated C# so
            // columns line up within a token, which is all this relies on.
            let tokensWithMappedSpans =
                generatedTree.GetRoot().DescendantTokens()
                |> Seq.choose (fun t ->
                    let span = generatedTree.GetMappedLineSpan(t.Span)

                    if
                        span.Path = cshtmlPath
                        && span.StartLinePosition.Line = span.EndLinePosition.Line
                    then
                        Some(t, span)
                    else
                        None)
                |> List.ofSeq

            return
                fun cshtmlOffset ->
                    let linePos = cshtmlText.Lines.GetLinePosition(cshtmlOffset)

                    tokensWithMappedSpans
                    |> Seq.filter (fun (_, span) -> span.StartLinePosition.Line = linePos.Line)
                    |> tryPickCoveringSpan
                        (fun (_, span) ->
                            TextSpan.FromBounds(span.StartLinePosition.Character, span.EndLinePosition.Character))
                        linePos.Character
                    |> Option.map (fun (t, span) ->
                        t.Span.Start + (linePos.Character - span.StartLinePosition.Character))
    }

/// A function mapping a span of the generated C# back to `cshtmlPath`, for spans that lie
/// within a source mapping; `None` on SDK 8, whose generator has no code document.
let tryGetRazorGeneratedSpanMapper
    (project: Project)
    (cshtmlPath: string)
    : Async<(TextSpan -> TextSpan option) option> =
    async {
        match! tryGetRazorSourceMappings project cshtmlPath with
        | None -> return None
        | Some mappings ->
            return
                Some(fun generatedSpan ->
                    mappings
                    |> List.tryFind (fun m -> m.GeneratedSpan.Contains generatedSpan)
                    |> Option.map (fun m ->
                        TextSpan(
                            m.OriginalSpan.Start + (generatedSpan.Start - m.GeneratedSpan.Start),
                            generatedSpan.Length
                        )))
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
