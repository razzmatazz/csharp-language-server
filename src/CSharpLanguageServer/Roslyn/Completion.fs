/// Wrappers over Roslyn's completion internals, which csharp-ls reaches through reflection.
module CSharpLanguageServer.Roslyn.Completion

open System
open System.Reflection

open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.Text

open CSharpLanguageServer.Util

// the tag Roslyn puts on the values it offers of the type the position expects
let roslynTargetTypeMatchTag: string =
    typeof<Microsoft.CodeAnalysis.Tags.WellKnownTags>
    |> _.GetField("TargetTypeMatch", BindingFlags.Static ||| BindingFlags.NonPublic)
    |> nonNull "Microsoft.CodeAnalysis.Tags.WellKnownTags.TargetTypeMatch"
    |> _.GetValue(null)
    |> string

let private emptyRoslynOptionSet: Microsoft.CodeAnalysis.Options.OptionSet =
    let osEmptyOptionSetField =
        typeof<Microsoft.CodeAnalysis.Options.OptionSet>
        |> _.GetField("Empty", BindingFlags.Static ||| BindingFlags.NonPublic)
        |> nonNull "Microsoft.CodeAnalysis.Options.OptionSet.Empty"

    osEmptyOptionSetField.GetValue(null)
    |> nonNull "Microsoft.CodeAnalysis.Options.OptionSet.Empty"
    :?> Microsoft.CodeAnalysis.Options.OptionSet

/// the type reflects on internal class Microsoft.CodeAnalysis.Completion.CompletionOptions
/// see https://github.com/dotnet/roslyn/blob/main/src/Features/Core/Portable/Completion/CompletionOptions.cs
type private RoslynCompletionOptions =
    { Object: obj
      CompletionOptionsType: Type }

    member rco.WithBool(optionName: string, optionValue: bool) =
        let cloneCompletionOptionsMI =
            rco.CompletionOptionsType.GetMethod("<Clone>$")
            |> nonNull "rco.CompletionOptionsType.GetMethod('<Clone>$')"

        let updatedCompletionOptions = cloneCompletionOptionsMI.Invoke(rco.Object, null)

        let newCo =
            rco.CompletionOptionsType.GetProperty(optionName)
            |> nonNull (sprintf "rco.CompletionOptionsType.GetProperty('%s')" optionName)

        newCo.SetValue(updatedCompletionOptions, optionValue)

        { rco with
            Object = updatedCompletionOptions }

    static member Default() =
        let featuresAssembly = Assembly.Load("Microsoft.CodeAnalysis.Features")

        let coType =
            featuresAssembly.GetType("Microsoft.CodeAnalysis.Completion.CompletionOptions")
            |> nonNull "GetType('Microsoft.CodeAnalysis.Completion.CompletionOptions')"

        let defaultCo: obj =
            coType.GetField("Default")
            |> nonNull "Microsoft.CodeAnalysis.Completion.CompletionOptions.Default"
            |> _.GetValue(null)

        { Object = defaultCo
          CompletionOptionsType = coType }

type private RoslynCompletionServiceWrapper(service: Microsoft.CodeAnalysis.Completion.CompletionService) =
    member __.GetCompletionsAsync
        (doc, position, completionOptions, completionTrigger, ct)
        : Async<Microsoft.CodeAnalysis.Completion.CompletionList> =
        let completionServiceType = service.GetType()

        let getCompletionsAsync7MI =
            completionServiceType.GetMethods(BindingFlags.Instance ||| BindingFlags.NonPublic)
            |> Seq.filter (fun mi -> mi.Name = "GetCompletionsAsync" && mi.GetParameters().Length = 7)
            |> Seq.head

        let parameters: obj array =
            [| doc
               position
               completionOptions.Object
               emptyRoslynOptionSet
               completionTrigger
               (null: obj)
               ct |]

        let result =
            getCompletionsAsync7MI.Invoke(service, parameters)
            |> nonNull "result of getCompletionsAsync7MI"

        (result :?> System.Threading.Tasks.Task<Microsoft.CodeAnalysis.Completion.CompletionList>)
        |> Async.AwaitTask

/// Orders the items by how well they match the word typed before the cursor (exact, prefix,
/// camel case, substring) with Roslyn's internal pattern matcher, as Roslyn's LSP server does.
/// Equal matches, and the items that don't match, which go last, keep Roslyn's alphabetical
/// order, which alone would put `OrderSummaryViewModel` ahead of a `viewModel` local.
let rankCompletionItemsByTypedText
    (sourceText: SourceText)
    (position: int)
    (trigger: Microsoft.CodeAnalysis.Completion.CompletionTrigger)
    (completionList: Microsoft.CodeAnalysis.Completion.CompletionList)
    : Microsoft.CodeAnalysis.Completion.CompletionItem array =
    let items = completionList.ItemsList |> Array.ofSeq
    let spanStart = completionList.Span.Start

    match sourceText.ToString(TextSpan.FromBounds(spanStart, max spanStart position)) with
    | "" -> items
    | typedText ->
        let completionType name =
            typeof<Microsoft.CodeAnalysis.Completion.CompletionService>.Assembly
                .GetType("Microsoft.CodeAnalysis.Completion." + name)
            |> nonNull name

        let helperType = completionType "PatternMatchHelper"
        let matchResultType = completionType "MatchResult"

        let filterReason =
            match trigger.Kind with
            | Microsoft.CodeAnalysis.Completion.CompletionTriggerKind.Insertion -> "Insertion"
            | Microsoft.CodeAnalysis.Completion.CompletionTriggerKind.Deletion -> "Deletion"
            | _ -> "Other"
            |> fun name -> Enum.Parse(completionType "CompletionFilterReason", name)

        use helper = Activator.CreateInstance(helperType, typedText) :?> IDisposable

        let tryCreateMatchResult =
            helperType.GetMethod("TryCreateMatchResult") |> nonNull "TryCreateMatchResult"

        let tryMatch index item =
            let args: obj array =
                [| item
                   trigger.Kind
                   filterReason
                   -1
                   false
                   index
                   Unchecked.defaultof<obj> |]

            match tryCreateMatchResult.Invoke(helper, args) :?> bool with
            | true -> Some args[6]
            | false -> None

        // MatchResult.SortingComparer is an IComparer<MatchResult>
        let sortingComparer = matchResultType.GetProperty("SortingComparer").GetValue(null)

        let compareMI =
            typedefof<System.Collections.Generic.IComparer<_>>.MakeGenericType(matchResultType).GetMethod("Compare")
            |> nonNull "IComparer<MatchResult>.Compare"

        let compareMatches (_, x) (_, y) =
            match x, y with
            | Some x, Some y -> compareMI.Invoke(sortingComparer, [| x; y |]) :?> int
            | Some _, None -> -1
            | None, Some _ -> 1
            | None, None -> 0

        // List.sortWith is stable, keeping Roslyn's order among the items that don't match
        items
        |> Array.mapi (fun index item -> item, tryMatch index item)
        |> List.ofArray
        |> List.sortWith compareMatches
        |> List.map fst
        |> Array.ofList

/// Roslyn's completions at the position, without items from unimported namespaces or name
/// suggestions, ranked by the word typed before it; `None` when Roslyn has none.
let getCompletionsAsync
    (doc: Document)
    (position: int)
    (trigger: Microsoft.CodeAnalysis.Completion.CompletionTrigger)
    : Async<Microsoft.CodeAnalysis.Completion.CompletionItem array option> =
    async {
        let! ct = Async.CancellationToken
        let! sourceText = doc.GetTextAsync(ct) |> Async.AwaitTask

        let completionService =
            Microsoft.CodeAnalysis.Completion.CompletionService.GetService(doc)
            |> nonNull "Microsoft.CodeAnalysis.Completion.CompletionService.GetService(doc)"
            |> RoslynCompletionServiceWrapper

        let completionOptions =
            RoslynCompletionOptions.Default()
            |> _.WithBool("ShowItemsFromUnimportedNamespaces", false)
            |> _.WithBool("ShowNameSuggestions", false)

        let! completionList = completionService.GetCompletionsAsync(doc, position, completionOptions, trigger, ct)

        return
            completionList
            |> Option.ofObj
            |> Option.map (rankCompletionItemsByTypedText sourceText position trigger)
    }
