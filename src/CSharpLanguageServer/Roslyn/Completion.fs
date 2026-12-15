/// Wrappers over Roslyn's completion internals, which csharp-ls reaches through reflection.
module CSharpLanguageServer.Roslyn.Completion

open System
open System.Reflection

open CSharpLanguageServer.Util

// the tag Roslyn puts on the values it offers of the type the position expects
let roslynTargetTypeMatchTag: string =
    typeof<Microsoft.CodeAnalysis.Tags.WellKnownTags>
    |> _.GetField("TargetTypeMatch", BindingFlags.Static ||| BindingFlags.NonPublic)
    |> nonNull "Microsoft.CodeAnalysis.Tags.WellKnownTags.TargetTypeMatch"
    |> _.GetValue(null)
    |> string

let emptyRoslynOptionSet: Microsoft.CodeAnalysis.Options.OptionSet =
    let osEmptyOptionSetField =
        typeof<Microsoft.CodeAnalysis.Options.OptionSet>
        |> _.GetField("Empty", BindingFlags.Static ||| BindingFlags.NonPublic)
        |> nonNull "Microsoft.CodeAnalysis.Options.OptionSet.Empty"

    osEmptyOptionSetField.GetValue(null)
    |> nonNull "Microsoft.CodeAnalysis.Options.OptionSet.Empty"
    :?> Microsoft.CodeAnalysis.Options.OptionSet

/// the type reflects on internal class Microsoft.CodeAnalysis.Completion.CompletionOptions
/// see https://github.com/dotnet/roslyn/blob/main/src/Features/Core/Portable/Completion/CompletionOptions.cs
type RoslynCompletionOptions =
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

type RoslynCompletionServiceWrapper(service: Microsoft.CodeAnalysis.Completion.CompletionService) =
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

    member __.ShouldTriggerCompletion(sourceText, position, completionTrigger) =
        service.ShouldTriggerCompletion(sourceText, position, completionTrigger)

    member __.GetDescriptionAsync(doc, item, ct) =
        service.GetDescriptionAsync(doc, item, ct)
