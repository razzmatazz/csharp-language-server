namespace CSharpLanguageServer.Handlers

open System

open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.JsonRpc
open Ionide.LanguageServerProtocol.Server

open CSharpLanguageServer.Runtime.RequestScheduling
open CSharpLanguageServer.Roslyn
open CSharpLanguageServer.Roslyn.Razor
open CSharpLanguageServer.Roslyn.Conversions
open CSharpLanguageServer.Lsp.Workspace
open CSharpLanguageServer.Lsp.WorkspaceFolder
open CSharpLanguageServer.Types

/// Renaming an element's start and end tags together in `.cshtml` markup.
[<RequireQualifiedAccess>]
module LinkedEditingRange =
    let private dynamicRegistration (cc: ClientCapabilities) =
        cc.TextDocument
        |> Option.bind _.LinkedEditingRange
        |> Option.bind _.DynamicRegistration
        |> Option.defaultValue false

    let provider
        (cc: ClientCapabilities)
        : U3<bool, LinkedEditingRangeOptions, LinkedEditingRangeRegistrationOptions> option =
        match dynamicRegistration cc with
        | true -> None
        // one capability for every file: `handle` answers in .cshtml only
        | false -> Some(U3.C1 true)

    let registration (config: CSharpConfiguration) (cc: ClientCapabilities) : Registration option =
        match dynamicRegistration cc, config.razorSupport |> Option.defaultValue false with
        | true, true ->
            let registerOptions: LinkedEditingRangeRegistrationOptions =
                { DocumentSelector = Some [| razorCsharpDocumentFilter |> U2.C1 |]
                  WorkDoneProgress = None
                  Id = None }

            Some
                { Id = Guid.NewGuid() |> string
                  Method = "textDocument/linkedEditingRange"
                  RegisterOptions = registerOptions |> serialize |> Some }
        | _ -> None

    let handle
        (context: RequestContext)
        (p: LinkedEditingRangeParams)
        : Async<LspResult<LinkedEditingRanges option> * LspWorkspaceUpdate> =
        async {
            let! wf, _ = context.LoadWorkspaceFolder(p.TextDocument.Uri)

            let cshtmlDocument =
                wf
                |> Option.bind (fun wf ->
                    workspaceFolderUriToPath p.TextDocument.Uri wf
                    |> Option.bind (fun path ->
                        workspaceFolderAdditionalTextDocumentForPath path wf
                        |> Option.map (fun d -> path, d)))

            match cshtmlDocument with
            | None -> return None |> LspResult.success, LspWorkspaceUpdate.Empty
            | Some(cshtmlPath, cshtmlDocument) ->
                let! ct = Async.CancellationToken
                let! text = cshtmlDocument.GetTextAsync(ct) |> Async.AwaitTask
                let offset = Position.toRoslynPosition text.Lines p.Position

                let! tagNames = razorMatchingTagNamesAt cshtmlDocument.Project cshtmlPath offset

                let ranges =
                    tagNames
                    |> Option.map (fun (startTag, endTag) ->
                        { Ranges =
                            [| Range.fromTextSpan text.Lines startTag
                               Range.fromTextSpan text.Lines endTag |]
                          WordPattern = None })

                return ranges |> LspResult.success, LspWorkspaceUpdate.Empty
        }
