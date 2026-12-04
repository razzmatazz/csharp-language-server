namespace CSharpLanguageServer.Handlers

open System

open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.CSharp
open Microsoft.CodeAnalysis.CSharp.Syntax
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.JsonRpc
open Ionide.LanguageServerProtocol.Server

open CSharpLanguageServer
open CSharpLanguageServer.Runtime.RequestScheduling
open CSharpLanguageServer.Util
open CSharpLanguageServer.Roslyn.Conversions
open CSharpLanguageServer.Lsp.Workspace
open CSharpLanguageServer.Lsp.WorkspaceFolder
open CSharpLanguageServer.Types

module SignatureInformation =
    let internal fromMethod (compilation: Compilation) (m: IMethodSymbol) =
        let parameters =
            m.Parameters
            |> Seq.map (fun p ->
                { Label = SymbolName.fromSymbol SymbolDisplayFormat.MinimallyQualifiedFormat p |> U2.C1
                  Documentation = None })
            |> Array.ofSeq

        let documentation =
            { MarkupContent.Kind = MarkupKind.Markdown
              Value = DocumentationUtil.markdownDocForSymbol compilation m }
            |> U2.C2

        { Label = SymbolName.fromSymbol SymbolDisplayFormat.MinimallyQualifiedFormat m
          Documentation = Some documentation
          Parameters = Some parameters
          ActiveParameter = None }

[<RequireQualifiedAccess>]
module SignatureHelp =
    type InvocationContext =
        { Receiver: SyntaxNode
          ArgumentTypes: TypeInfo list
          Separators: SyntaxToken list }

    // Algorithm from omnisharp-roslyn (https://github.com/OmniSharp/omnisharp-roslyn/blob/2d582b05839dbd23baf6e78fa2279163723a824c/src/OmniSharp.Roslyn.CSharp/Services/Signatures/SignatureHelpService.cs#L139C1-L166C10)
    let private methodScore (types: TypeInfo list) (m: IMethodSymbol) =
        let score (invocation: TypeInfo, definition: IParameterSymbol) =
            if isNull invocation.ConvertedType then
                1
            else if SymbolEqualityComparer.Default.Equals(invocation.ConvertedType, definition.Type) then
                2
            else
                0

        if m.Parameters.Length < types.Length then
            Microsoft.FSharp.Core.int.MinValue
        else
            Seq.zip types m.Parameters |> Seq.map score |> Seq.sum

    let private dynamicRegistration (cc: ClientCapabilities) =
        cc.TextDocument
        |> Option.bind _.SignatureHelp
        |> Option.bind _.DynamicRegistration
        |> Option.defaultValue false

    let provider (cc: ClientCapabilities) : SignatureHelpOptions option =
        match dynamicRegistration cc with
        | true -> None
        | false ->
            Some
                { TriggerCharacters = Some([| "("; ","; "<"; "{"; "[" |])
                  WorkDoneProgress = None
                  RetriggerCharacters = None }

    let registration (config: CSharpConfiguration) (cc: ClientCapabilities) : Registration option =
        match dynamicRegistration cc with
        | false -> None
        | true ->
            let registerOptions: SignatureHelpRegistrationOptions =
                { TriggerCharacters = Some([| "("; ","; "<"; "{"; "[" |])
                  RetriggerCharacters = None
                  WorkDoneProgress = None
                  DocumentSelector = documentSelectorForCSharpAndRazorDocuments config |> Some }

            Some
                { Id = Guid.NewGuid() |> string
                  Method = "textDocument/signatureHelp"
                  RegisterOptions = registerOptions |> serialize |> Some }

    let handle
        (context: RequestContext)
        (p: SignatureHelpParams)
        : Async<LspResult<SignatureHelp option> * LspWorkspaceUpdate> =
        async {
            let! wf, _ = context.LoadWorkspaceFolder(p.TextDocument.Uri)

            let docMaybe =
                wf |> Option.bind (workspaceFolderDocument UserDocument p.TextDocument.Uri)

            match docMaybe with
            | None -> return None |> LspResult.success, LspWorkspaceUpdate.Empty
            | Some doc ->
                let! ct = Async.CancellationToken
                let! sourceText = doc.GetTextAsync(ct) |> Async.AwaitTask
                let! semanticModel = doc.GetSemanticModelAsync(ct) |> Async.AwaitTask

                let position = p.Position |> Position.toRoslynPosition sourceText.Lines

                let! syntaxTree = doc.GetSyntaxTreeAsync(ct) |> Async.AwaitTask
                let! root = syntaxTree.GetRootAsync(ct) |> Async.AwaitTask

                let rec findInvocationContext (node: SyntaxNode) : InvocationContext option =
                    match node with
                    | :? InvocationExpressionSyntax as invocation when invocation.ArgumentList.Span.Contains(position) ->
                        Some
                            { Receiver = invocation.Expression
                              ArgumentTypes =
                                invocation.ArgumentList.Arguments
                                |> Seq.map (fun a -> semanticModel.GetTypeInfo(a.Expression))
                                |> List.ofSeq
                              Separators = invocation.ArgumentList.Arguments.GetSeparators() |> List.ofSeq }

                    | :? BaseObjectCreationExpressionSyntax as objectCreation when
                        objectCreation.ArgumentList
                        |> Option.ofObj
                        |> Option.map (fun argList -> argList.Span.Contains(position))
                        |> Option.defaultValue false
                        ->
                        let argumentList = objectCreation.ArgumentList |> Option.ofObj

                        Some
                            { Receiver = objectCreation
                              ArgumentTypes =
                                argumentList
                                |> Option.map (fun al -> al.Arguments |> List.ofSeq)
                                |> Option.defaultValue []
                                |> List.map (fun a -> semanticModel.GetTypeInfo(a.Expression))
                              Separators =
                                argumentList
                                |> Option.map (fun al -> al.Arguments.GetSeparators() |> List.ofSeq)
                                |> Option.defaultValue [] }

                    | :? AttributeSyntax as attributeSyntax when
                        attributeSyntax.ArgumentList
                        |> Option.ofObj
                        |> Option.map (fun argList -> argList.Span.Contains(position))
                        |> Option.defaultValue false
                        ->
                        let argumentList = attributeSyntax.ArgumentList |> Option.ofObj

                        Some
                            { Receiver = attributeSyntax
                              ArgumentTypes =
                                argumentList
                                |> Option.map (fun al -> al.Arguments |> List.ofSeq)
                                |> Option.defaultValue []
                                |> List.map (fun a -> semanticModel.GetTypeInfo(a.Expression))
                              Separators =
                                argumentList
                                |> Option.map (fun al -> al.Arguments.GetSeparators() |> List.ofSeq)
                                |> Option.defaultValue [] }

                    | _ ->
                        node
                        |> Option.ofObj
                        |> Option.bind (fun n -> n.Parent |> Option.ofObj)
                        |> Option.bind findInvocationContext

                match root.FindToken(position).Parent |> findInvocationContext with
                | None -> return None |> LspResult.success, LspWorkspaceUpdate.Empty
                | Some invocation ->
                    let methodGroup =
                        semanticModel.GetMemberGroup(invocation.Receiver).OfType<IMethodSymbol>()
                        |> List.ofSeq

                    let matchingMethodMaybe =
                        methodGroup
                        |> Seq.map (fun m -> m, methodScore (invocation.ArgumentTypes) m)
                        |> Seq.tryMaxBy snd
                        |> Option.map fst

                    let argumentIndex =
                        invocation.Separators
                        |> List.filter (fun comma -> comma.Span.Start < position)
                        |> List.length

                    let noActiveParameterSupport =
                        context.ClientCapabilities.TextDocument
                        |> Option.bind _.SignatureHelp
                        |> Option.bind _.SignatureInformation
                        |> Option.bind _.NoActiveParameterSupport
                        |> Option.defaultValue false

                    // None is omitted (the client then defaults to the first parameter),
                    // Some None is `null`: no parameter is active.
                    let activeParameter =
                        match matchingMethodMaybe with
                        | Some m when argumentIndex >= m.Parameters.Length ->
                            match Seq.tryLast m.Parameters with
                            | Some p when p.IsParams -> Some(Some(uint (m.Parameters.Length - 1)))
                            | Some _ when noActiveParameterSupport -> Some None
                            | _ -> None
                        | _ -> Some(Some(uint argumentIndex))

                    let signatureHelpResult =
                        { Signatures =
                            methodGroup
                            |> Seq.map (SignatureInformation.fromMethod semanticModel.Compilation)
                            |> Array.ofSeq
                          ActiveSignature =
                            matchingMethodMaybe
                            |> Option.map (fun m -> List.findIndex ((=) m) methodGroup |> uint32)
                          ActiveParameter = activeParameter }

                    return Some signatureHelpResult |> LspResult.success, LspWorkspaceUpdate.Empty
        }
