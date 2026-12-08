namespace CSharpLanguageServer.Handlers

open System
open System.IO
open System.Text

open Microsoft.CodeAnalysis.Text
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.JsonRpc
open Ionide.LanguageServerProtocol.Server

open CSharpLanguageServer.Util
open CSharpLanguageServer.Roslyn.Conversions
open CSharpLanguageServer.Runtime.RequestScheduling
open CSharpLanguageServer.Roslyn.Solution
open CSharpLanguageServer.Roslyn.Document
open CSharpLanguageServer.Lsp.Workspace
open CSharpLanguageServer.Lsp.WorkspaceFolder
open CSharpLanguageServer.Logging
open CSharpLanguageServer.Types

[<RequireQualifiedAccess>]
module TextDocumentSync =
    let private logger = Logging.getLoggerByName "TextDocumentSync"

    let private applyLspContentChangesOnRoslynSourceText
        (changes: TextDocumentContentChangeEvent[])
        (initialSourceText: SourceText)
        =

        let applyLspContentChangeOnRoslynSourceText (sourceText: SourceText) (change: TextDocumentContentChangeEvent) =
            match change with
            | U2.C1 change ->
                let changeTextSpan =
                    change.Range
                    |> Range.toLinePositionSpan sourceText.Lines
                    |> sourceText.Lines.GetTextSpan

                TextChange(changeTextSpan, change.Text) |> sourceText.WithChanges
            | U2.C2 changeWoRange -> SourceText.From(changeWoRange.Text)

        changes |> Seq.fold applyLspContentChangeOnRoslynSourceText initialSourceText

    let private dynamicRegistration (cc: ClientCapabilities) =
        cc.TextDocument
        |> Option.bind (fun x -> x.Synchronization)
        |> Option.bind (fun x -> x.DynamicRegistration)
        |> Option.defaultValue false

    let provider (cc: ClientCapabilities) : TextDocumentSyncOptions option =
        match dynamicRegistration cc with
        | true -> None
        | false ->
            Some
                { TextDocumentSyncOptions.Default with
                    OpenClose = Some true
                    Save = Some(U2.C2 { IncludeText = Some true })
                    Change = Some TextDocumentSyncKind.Incremental }

    let didOpenRegistration (config: CSharpConfiguration) (cc: ClientCapabilities) : Registration option =
        match dynamicRegistration cc with
        | false -> None
        | true ->
            let registerOptions =
                { DocumentSelector = documentSelectorForNavigableDocuments config |> Some }

            Some
                { Id = Guid.NewGuid() |> string
                  Method = "textDocument/didOpen"
                  RegisterOptions = registerOptions |> serialize |> Some }

    let didChangeRegistration (config: CSharpConfiguration) (cc: ClientCapabilities) : Registration option =
        match dynamicRegistration cc with
        | false -> None
        | true ->
            let registerOptions =
                { DocumentSelector = documentSelectorForNavigableDocuments config |> Some
                  SyncKind = TextDocumentSyncKind.Incremental }

            Some
                { Id = Guid.NewGuid() |> string
                  Method = "textDocument/didChange"
                  RegisterOptions = registerOptions |> serialize |> Some }

    let didSaveRegistration (config: CSharpConfiguration) (cc: ClientCapabilities) : Registration option =
        match dynamicRegistration cc with
        | false -> None
        | true ->
            let registerOptions =
                { DocumentSelector = documentSelectorForNavigableDocuments config |> Some
                  IncludeText = Some true }

            Some
                { Id = Guid.NewGuid() |> string
                  Method = "textDocument/didSave"
                  RegisterOptions = registerOptions |> serialize |> Some }

    let didCloseRegistration (config: CSharpConfiguration) (cc: ClientCapabilities) : Registration option =
        match dynamicRegistration cc with
        | false -> None
        | true ->
            let registerOptions =
                { DocumentSelector = documentSelectorForNavigableDocuments config |> Some }

            Some
                { Id = Guid.NewGuid() |> string
                  Method = "textDocument/didClose"
                  RegisterOptions = registerOptions |> serialize |> Some }

    let willSaveRegistration (_config: CSharpConfiguration) (_cc: ClientCapabilities) : Registration option = None

    let willSaveWaitUntilRegistration (_config: CSharpConfiguration) (_cc: ClientCapabilities) : Registration option =
        None

    let didOpenCshtmlFile wf (p: DidOpenTextDocumentParams) : LspWorkspaceFolderUpdateFn list =
        let cshtmlPath = workspaceFolderUriToPath p.TextDocument.Uri wf
        let newSourceText = SourceText.From(p.TextDocument.Text, Encoding.UTF8)

        match cshtmlPath with
        | None -> []
        | Some cshtmlPath ->
            match workspaceFolderAdditionalTextDocumentForPath cshtmlPath wf with
            | Some doc ->
                let updateWf = workspaceFolderAdditionalTextDocumentTextUpdated doc newSourceText

                let updateWf2 =
                    workspaceFolderDocOpened p.TextDocument.Uri p.TextDocument.Version DateTime.Now

                [ updateWf; updateWf2 ]

            | None ->
                let updateWf wf =
                    let _, wfUpdates =
                        workspaceFolderAdditionalTextDocumentAdd cshtmlPath p.TextDocument.Text wf

                    wfUpdates |> List.fold (|>) wf

                let updateWf2 =
                    workspaceFolderDocOpened p.TextDocument.Uri p.TextDocument.Version DateTime.Now

                [ updateWf; updateWf2 ]

    let didOpenCsharpFile
        wf
        (context: RequestContext)
        (p: DidOpenTextDocumentParams)
        : LspWorkspaceFolderUpdateFn list =
        let docInfo = workspaceFolderDocumentDetails AnyDocument p.TextDocument.Uri wf

        match docInfo with
        | Some(doc, docType) ->
            match docType with
            | UserDocument ->
                // we want to load the document in case it has been changed since we have the solution loaded
                // also, as a bonus we can recover from corrupted document view in case document in roslyn solution
                // went out of sync with editor
                let updateWf =
                    workspaceFolderDocumentTextUpdated doc (p.TextDocument.Text |> SourceText.From)

                let updateWf2 =
                    workspaceFolderDocOpened p.TextDocument.Uri p.TextDocument.Version DateTime.Now

                [ updateWf; updateWf2 ]

            | _ -> []

        | None ->
            let docFilePathMaybe = workspaceFolderUriToPath p.TextDocument.Uri wf

            match docFilePathMaybe with
            | None -> []
            | Some docFilePath ->
                // ok, this document is not in solution, register a new document
                let _, wfUpdates = wf |> workspaceFolderDocumentAdd docFilePath p.TextDocument.Text

                let updateWfDocOpened =
                    workspaceFolderDocOpened p.TextDocument.Uri p.TextDocument.Version DateTime.Now

                wfUpdates @ [ updateWfDocOpened ]

    let didOpen (context: RequestContext) (p: DidOpenTextDocumentParams) : Async<LspResult<unit> * LspWorkspaceUpdate> = async {
        let! wf, _ = context.LoadWorkspaceFolder(p.TextDocument.Uri)

        match wf with
        | None -> return Ok(), LspWorkspaceUpdate.Empty
        | Some wf ->
            if p.TextDocument.Uri.StartsWith("csharp:", StringComparison.Ordinal) then
                // decompiled and source-generated documents are never added to the solution as files;
                // one we don't know yet (e.g. after a server restart) is decompiled again instead
                let! _, wfUpdates = workspaceFolderCSharpDocumentContent p.TextDocument.Uri wf
                return Ok(), LspWorkspaceUpdate.Empty.WithFolderUpdates(wf.Uri, wfUpdates)
            else
                let wfUpdates =
                    if p.TextDocument.Uri.EndsWith ".cshtml" then
                        didOpenCshtmlFile wf p
                    else
                        didOpenCsharpFile wf context p

                let wsUpdate = LspWorkspaceUpdate.Empty.WithFolderUpdates(wf.Uri, wfUpdates)

                return Ok(), wsUpdate
    }

    let didChangeCshtmlFile wf (p: DidChangeTextDocumentParams) = async {
        let cshtmlPath = workspaceFolderUriToPath p.TextDocument.Uri wf

        let additionalDoc =
            cshtmlPath
            |> Option.bind (fun path -> workspaceFolderAdditionalTextDocumentForPath path wf)

        match additionalDoc with
        | None -> return []
        | Some doc ->
            let! ct = Async.CancellationToken
            let! sourceText = doc.GetTextAsync(ct) |> Async.AwaitTask

            let updatedSourceText =
                sourceText |> applyLspContentChangesOnRoslynSourceText p.ContentChanges

            let updateWf =
                workspaceFolderAdditionalTextDocumentTextUpdated doc updatedSourceText

            let updateWf2 =
                workspaceFolderDocOpened p.TextDocument.Uri p.TextDocument.Version DateTime.Now

            return [ updateWf; updateWf2 ]
    }

    let didChangeCsharpFile wf (context: RequestContext) (p: DidChangeTextDocumentParams) = async {
        let doc = workspaceFolderDocument UserDocument p.TextDocument.Uri wf

        match doc with
        | None -> return []
        | Some doc ->
            let! ct = Async.CancellationToken
            let! sourceText = doc.GetTextAsync(ct) |> Async.AwaitTask

            let updatedSourceText =
                sourceText |> applyLspContentChangesOnRoslynSourceText p.ContentChanges

            let updateWf = workspaceFolderDocumentTextUpdated doc updatedSourceText

            let updateWf2 =
                workspaceFolderDocOpened p.TextDocument.Uri p.TextDocument.Version DateTime.Now

            return [ updateWf; updateWf2 ]
    }

    let didChange
        (context: RequestContext)
        (p: DidChangeTextDocumentParams)
        : Async<LspResult<unit> * LspWorkspaceUpdate> =
        async {
            let! wf, _ = context.LoadWorkspaceFolder(p.TextDocument.Uri)

            match wf with
            | None -> return Ok(), LspWorkspaceUpdate.Empty
            | Some wf ->
                let! wfUpdates =
                    if p.TextDocument.Uri.EndsWith ".cshtml" then
                        didChangeCshtmlFile wf p
                    else
                        didChangeCsharpFile wf context p

                let wsUpdate = LspWorkspaceUpdate.Empty.WithFolderUpdates(wf.Uri, wfUpdates)

                return Ok(), wsUpdate
        }

    let willSave
        (_context: RequestContext)
        (_p: WillSaveTextDocumentParams)
        : Async<LspResult<unit> * LspWorkspaceUpdate> =
        async { return Ok(), LspWorkspaceUpdate.Empty }

    let willSaveWaitUntil
        (_context: RequestContext)
        (_p: WillSaveTextDocumentParams)
        : Async<LspResult<TextEdit[] option> * LspWorkspaceUpdate> =
        async { return LspResult.notImplemented<TextEdit[] option>, LspWorkspaceUpdate.Empty }

    let didSave (context: RequestContext) (p: DidSaveTextDocumentParams) : Async<LspResult<unit> * LspWorkspaceUpdate> = async {
        // Source generators run in Roslyn's Balanced mode (see WorkspaceServices.fs): an edit
        // reuses their last output. Like Roslyn's own language server, rerun them on save.
        let! wf, _ = context.LoadWorkspaceFolder(p.TextDocument.Uri)

        match wf with
        | None -> return Ok(), LspWorkspaceUpdate.Empty
        | Some wf ->
            let wsUpdate =
                LspWorkspaceUpdate.Empty.WithFolderUpdates(wf.Uri, [ workspaceFolderSourceGeneratorsRerun ])

            return Ok(), wsUpdate
    }

    let didCloseCshtmlFile wf (p: DidCloseTextDocumentParams) =
        // reload this particular file from disk into Solution as there
        // could've been changes made to the in-memory file using didChange
        // and not persisted to disk before didClose (i.e. no didSave)
        //
        // if file does not exist on disk, remove it from the solution

        let cshtmlPath = workspaceFolderUriToPath p.TextDocument.Uri wf

        let additionalDoc =
            cshtmlPath
            |> Option.bind (fun path -> workspaceFolderAdditionalTextDocumentForPath path wf)

        match additionalDoc, cshtmlPath with
        | Some doc, Some filename ->
            if File.Exists filename then
                let sourceFromDisk = sourceTextFromFile filename

                let updateWf = workspaceFolderAdditionalTextDocumentTextUpdated doc sourceFromDisk

                [ updateWf ]
            else
                let updateWf = workspaceFolderAdditionalDocumentRemoved p.TextDocument.Uri
                [ updateWf ]

        | _, _ -> []

    let didCloseCsharpFile wf (context: RequestContext) (p: DidCloseTextDocumentParams) =
        // reload this particular file from disk into Solution as there
        // could've been changes made to the in-memory file using didChange
        // and not persisted to disk before didClose (i.e. no didSave)

        let docInfo = workspaceFolderDocumentDetails AnyDocument p.TextDocument.Uri wf

        let filename = workspaceFolderUriToPath p.TextDocument.Uri wf

        match docInfo, filename with
        | Some(doc, docType), Some filename ->
            match docType with
            | UserDocument ->
                if File.Exists filename then
                    // reverting the file to original contents
                    let sourceFromDisk = sourceTextFromFile filename
                    let updateWf = workspaceFolderDocumentTextUpdated doc sourceFromDisk
                    [ updateWf ]
                else
                    let updateWf = workspaceFolderDocumentRemoved p.TextDocument.Uri
                    [ updateWf ]

            | _ -> []

        | _, _ -> []

    let didClose
        (context: RequestContext)
        (p: DidCloseTextDocumentParams)
        : Async<LspResult<unit> * LspWorkspaceUpdate> =
        async {
            let! wf, _ = context.LoadWorkspaceFolder(p.TextDocument.Uri)

            match wf with
            | None -> return Ok(), LspWorkspaceUpdate.Empty
            | Some wf ->
                let wfUpdates =
                    if p.TextDocument.Uri.EndsWith ".cshtml" then
                        didCloseCshtmlFile wf p
                    else
                        didCloseCsharpFile wf context p

                let wfUpdates = wfUpdates @ [ workspaceFolderDocClosed p.TextDocument.Uri ]

                let wsUpdate = LspWorkspaceUpdate.Empty.WithFolderUpdates(wf.Uri, wfUpdates)

                return Ok(), wsUpdate
        }
