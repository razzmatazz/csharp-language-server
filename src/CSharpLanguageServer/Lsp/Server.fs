module CSharpLanguageServer.Lsp.Server

open System
open System.Diagnostics
open System.Globalization
open System.Threading.Tasks

open Ionide.LanguageServerProtocol.Server
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.JsonRpc
open Microsoft.Extensions.Logging
open System.Text.Json
open System.Text.Json.Nodes

open CSharpLanguageServer.Types
open CSharpLanguageServer.Handlers
open CSharpLanguageServer.Logging
open CSharpLanguageServer.Runtime
open JsonRpc.Framing
open JsonRpc.Transport
open CSharpLanguageServer.Runtime.RequestScheduling
open CSharpLanguageServer.Runtime.ServerStateLoop
open CSharpLanguageServer.Lsp.Client
open CSharpLanguageServer.Lsp.Workspace
open CSharpLanguageServer.Util

let logger = Logging.getLoggerByName "Lsp.Server"

let getDynamicRegistrations (config: CSharpConfiguration) (clientCapabilities: ClientCapabilities) : Registration list =
    [ CallHierarchy.registration
      CodeAction.registration
      CodeLens.registration
      Color.registration
      Declaration.registration
      Definition.registration
      Diagnostic.registration
      DocumentFormatting.registration
      DocumentHighlight.registration
      DocumentLink.registration
      DocumentRangeFormatting.registration
      DocumentSymbol.registration
      ExecuteCommand.registration
      FoldingRange.registration
      Hover.registration
      Implementation.registration
      InlayHint.registration
      InlineValue.registration
      LinkedEditingRange.registration
      Moniker.registration
      References.registration
      Rename.registration
      SelectionRange.registration
      SemanticTokens.registration
      SignatureHelp.registration
      TextDocumentSync.didOpenRegistration
      TextDocumentSync.didChangeRegistration
      TextDocumentSync.didSaveRegistration
      TextDocumentSync.didCloseRegistration
      TextDocumentSync.willSaveRegistration
      TextDocumentSync.willSaveWaitUntilRegistration
      TextDocumentContent.registration
      TypeDefinition.registration
      TypeHierarchy.registration
      Workspace.didChangeWatchedFilesRegistration
      WorkspaceSymbol.registration ]
    |> List.choose (fun regFunc -> regFunc config clientCapabilities)
    |> List.append (Completion.registrations config clientCapabilities)
    |> List.append (DocumentOnTypeFormatting.registrations config clientCapabilities)

let getServerCapabilities (config: CSharpConfiguration) (lspClient: InitializeParams) =
    { ServerCapabilities.Default with
        TextDocumentSync = TextDocumentSync.provider lspClient.Capabilities |> Option.map U2.C1
        CompletionProvider = Completion.provider lspClient.Capabilities
        HoverProvider = Hover.provider lspClient.Capabilities
        SignatureHelpProvider = SignatureHelp.provider lspClient.Capabilities
        // DeclarationProvider = Declaration.provider lspClient.Capabilities
        DefinitionProvider = Definition.provider lspClient.Capabilities
        TypeDefinitionProvider = TypeDefinition.provider lspClient.Capabilities
        ImplementationProvider = Implementation.provider lspClient.Capabilities
        ReferencesProvider = References.provider lspClient.Capabilities
        DocumentHighlightProvider = DocumentHighlight.provider lspClient.Capabilities
        DocumentSymbolProvider = DocumentSymbol.provider lspClient.Capabilities
        CodeActionProvider = CodeAction.provider lspClient.Capabilities
        CodeLensProvider = CodeLens.provider lspClient.Capabilities
        // DocumentLinkProvider = DocumentLink.provider lspClient.Capabilities
        // ColorProvider = Color.provider lspClient.Capabilities
        DocumentFormattingProvider = DocumentFormatting.provider lspClient.Capabilities
        DocumentRangeFormattingProvider = DocumentRangeFormatting.provider lspClient.Capabilities
        DocumentOnTypeFormattingProvider = DocumentOnTypeFormatting.provider lspClient.Capabilities
        RenameProvider = Rename.provider lspClient.Capabilities
        FoldingRangeProvider = FoldingRange.provider lspClient.Capabilities
        ExecuteCommandProvider = ExecuteCommand.provider lspClient.Capabilities
        SelectionRangeProvider = SelectionRange.provider lspClient.Capabilities
        LinkedEditingRangeProvider = LinkedEditingRange.provider lspClient.Capabilities
        CallHierarchyProvider = CallHierarchy.provider lspClient.Capabilities
        SemanticTokensProvider = SemanticTokens.provider lspClient.Capabilities
        // MonikerProvider = Moniker.provider lspClient.Capabilities
        TypeHierarchyProvider = TypeHierarchy.provider lspClient.Capabilities
        // InlineValueProvider = InlineValue.provider lspClient.Capabilities
        InlayHintProvider = InlayHint.provider lspClient.Capabilities
        DiagnosticProvider = Diagnostic.provider config lspClient.Capabilities
        WorkspaceSymbolProvider = WorkspaceSymbol.provider lspClient.Capabilities
        Workspace = Workspace.provider lspClient.Capabilities }

let configureRpcTransport
    (config: CSharpConfiguration)
    (startupWarnings: string list)
    (stateActor: MailboxProcessor<ServerEvent>)
    (rpcTransport: MailboxProcessor<JsonRpcTransportEvent>)
    =
    let lspClient =
        new CSharpLspClient(sendJsonRpcNotification rpcTransport, sendJsonRpcCall rpcTransport)

    let wrapHandler
        (unwrapResult: LspResult<_> -> 'r)
        (requestMode: RequestMode)
        (sanitize: JsonElement -> JsonElement)
        fn
        jsonRpcCtx
        =
        async {
            let mutable wsUpdate = LspWorkspaceUpdate.Empty

            try
                let! ctx =
                    stateActor.PostAndAsyncReply(fun rc ->
                        EnterRequestContext(
                            jsonRpcCtx.RequestOrdinal,
                            jsonRpcCtx.MethodName,
                            requestMode,
                            jsonRpcCtx.CancellationTokenSource,
                            rc
                        ))

                let rawParams = jsonRpcCtx.Params |> Option.defaultValue nullJE

                let fnParams =
                    try
                        rawParams |> sanitize |> LSPAny.fromJsonElement |> deserialize
                    with ex ->
                        logger.LogError(
                            ex,
                            "wrapHandler: failed to deserialize params for {method}; raw JSON: {json}",
                            jsonRpcCtx.MethodName,
                            rawParams.GetRawText()
                        )

                        reraise ()

                let! result, wsUpdate' = fn ctx fnParams
                wsUpdate <- wsUpdate'

                return unwrapResult result
            finally
                stateActor.Post(LeaveRequestContext(jsonRpcCtx.RequestOrdinal, wsUpdate))
        }

    let unwrapResult result =
        match result with
        | Ok value ->
            let lspAny =
                if isNull (box value) then
                    LSPAny.fromJsonElement nullJE
                else
                    serialize value

            lspAny.JsonElement |> Ok
        | Error error -> error |> serialize |> (fun a -> a.JsonElement) |> Error

    let callHandler requestMode fn : JsonRpcCallHandler =
        wrapHandler unwrapResult requestMode id fn

    let callHandlerSanitized requestMode sanitize fn : JsonRpcCallHandler =
        wrapHandler unwrapResult requestMode sanitize fn

    let notificationHandler requestMode fn : JsonRpcNotificationHandler = wrapHandler ignore requestMode id fn

    let callHandlers: JsonRpcCallHandlerMap =
        Map.empty
        |> Map.add
            "initialize"
            (callHandler ReadWrite (LifeCycle.handleInitialize startupWarnings getServerCapabilities))
        |> Map.add "codeAction/resolve" (callHandler ReadOnly CodeAction.resolve)
        |> Map.add "csharp/metadata" (callHandler ReadOnly CSharpMetadata.handle)
        |> Map.add "workspace/textDocumentContent" (callHandler ReadOnly TextDocumentContent.handle)
        |> Map.add "textDocument/codeAction" (callHandler ReadOnly CodeAction.handle)
        |> Map.add "textDocument/completion" (callHandler ReadOnly Completion.handle)
        |> Map.add
            "completionItem/resolve"
            (callHandlerSanitized ReadOnly Completion.sanitizeCompletionItem Completion.resolve)
        |> Map.add "textDocument/definition" (callHandler ReadOnly Definition.handle)
        |> Map.add "textDocument/hover" (callHandler ReadOnly Hover.handle)
        |> Map.add "textDocument/references" (callHandler ReadOnly References.handle)
        |> Map.add "workspace/diagnostic" (callHandler ReadOnlyBackground Diagnostic.handleWorkspaceDiagnostic)
        |> Map.add "textDocument/diagnostic" (callHandler ReadOnly Diagnostic.handle)
        |> Map.add "textDocument/documentSymbol" (callHandler ReadOnly DocumentSymbol.handle)
        |> Map.add "textDocument/documentHighlight" (callHandler ReadOnly DocumentHighlight.handle)
        |> Map.add "workspace/symbol" (callHandler ReadOnly WorkspaceSymbol.handle)
        |> Map.add "textDocument/implementation" (callHandler ReadOnly Implementation.handle)
        |> Map.add "textDocument/prepareRename" (callHandler ReadOnly Rename.prepare)
        |> Map.add "textDocument/rename" (callHandler ReadOnly Rename.handle)
        |> Map.add "textDocument/formatting" (callHandler ReadOnly DocumentFormatting.handle)
        |> Map.add "textDocument/rangeFormatting" (callHandler ReadOnly DocumentRangeFormatting.handle)
        |> Map.add "textDocument/rangesFormatting" (callHandler ReadOnly DocumentRangeFormatting.handleRanges)
        |> Map.add "textDocument/onTypeFormatting" (callHandler ReadOnly DocumentOnTypeFormatting.handle)
        |> Map.add "textDocument/typeDefinition" (callHandler ReadOnly TypeDefinition.handle)
        |> Map.add "textDocument/signatureHelp" (callHandler ReadOnly SignatureHelp.handle)
        |> Map.add "textDocument/semanticTokens/full" (callHandler ReadOnly SemanticTokens.handleFull)
        |> Map.add "textDocument/semanticTokens/full/delta" (callHandler ReadOnly SemanticTokens.handleFullDelta)
        |> Map.add "textDocument/semanticTokens/range" (callHandler ReadOnly SemanticTokens.handleRange)
        |> Map.add "textDocument/prepareCallHierarchy" (callHandler ReadOnly CallHierarchy.prepare)
        |> Map.add "callHierarchy/incomingCalls" (callHandler ReadOnly CallHierarchy.incomingCalls)
        |> Map.add "callHierarchy/outgoingCalls" (callHandler ReadOnly CallHierarchy.outgoingCalls)
        |> Map.add "textDocument/prepareTypeHierarchy" (callHandler ReadOnly TypeHierarchy.prepare)
        |> Map.add "typeHierarchy/supertypes" (callHandler ReadOnly TypeHierarchy.supertypes)
        |> Map.add "typeHierarchy/subtypes" (callHandler ReadOnly TypeHierarchy.subtypes)
        |> Map.add "shutdown" (callHandler ReadWrite LifeCycle.handleShutdown)
        |> Map.add "textDocument/codeLens" (callHandler ReadOnly CodeLens.handle)
        |> Map.add "codeLens/resolve" (callHandler ReadOnly CodeLens.resolve)
        |> Map.add "textDocument/inlayHint" (callHandler ReadOnly InlayHint.handle)
        |> Map.add "textDocument/foldingRange" (callHandler ReadOnly FoldingRange.handle)
        |> Map.add "textDocument/selectionRange" (callHandler ReadOnly SelectionRange.handle)
        |> Map.add "textDocument/linkedEditingRange" (callHandler ReadOnly LinkedEditingRange.handle)
        |> Map.add
            "$/csharp/debugInfo"
            (callHandler OutOfBand (Debug.handle (fun () -> stateActor.PostAndAsyncReply(GetDebugInfo))))

    let notificationHandlers: JsonRpcNotificationHandlerMap =
        Map.empty
        |> Map.add
            "initialized"
            (notificationHandler ReadWrite (LifeCycle.handleInitialized lspClient getDynamicRegistrations))
        |> Map.add "textDocument/didOpen" (notificationHandler ReadWrite TextDocumentSync.didOpen)
        |> Map.add "textDocument/didChange" (notificationHandler ReadWrite TextDocumentSync.didChange)
        |> Map.add "textDocument/didClose" (notificationHandler ReadWrite TextDocumentSync.didClose)
        |> Map.add "textDocument/willSave" (notificationHandler ReadWrite TextDocumentSync.willSave)
        |> Map.add "textDocument/willSaveWaitUntil" (notificationHandler ReadWrite TextDocumentSync.willSaveWaitUntil)
        |> Map.add "textDocument/didSave" (notificationHandler ReadWrite TextDocumentSync.didSave)
        |> Map.add "workspace/didChangeWatchedFiles" (notificationHandler ReadWrite Workspace.didChangeWatchedFiles)
        |> Map.add
            "workspace/didChangeWorkspaceFolders"
            (notificationHandler ReadWrite Workspace.didChangeWorkspaceFolders)
        |> Map.add "workspace/didChangeConfiguration" (notificationHandler ReadWrite Workspace.didChangeConfiguration)
        |> Map.add "$/setTrace" (notificationHandler ReadWrite Trace.handleSetTrace)
        |> Map.add "exit" (notificationHandler ReadWrite LifeCycle.handleExit)

    callHandlers, notificationHandlers

/// Written as a bare message once a `$/csharp/reset` has torn the session down; everything the
/// server wrote for that session precedes it in the output channel. A new document each time:
/// the frame writer disposes what it writes.
let resetDoneMessage () =
    JsonSerializer.SerializeToDocument(
        {| jsonrpc = "2.0"
           ``method`` = "$/csharp/resetDone" |}
    )

/// Wire a session's transport up: its client goes to `stateActor`, and, if `allowReset`, a
/// `$/csharp/reset` completes `resetRequested`. Returns the call and notification handlers.
let private configureSessionTransport
    (config: CSharpConfiguration)
    (startupWarnings: string list)
    (allowReset: bool)
    (stateActor: MailboxProcessor<ServerEvent>)
    (resetRequested: TaskCompletionSource)
    (rpcTransport: MailboxProcessor<JsonRpcTransportEvent>)
    =
    let lspClient =
        new CSharpLspClient(sendJsonRpcNotification rpcTransport, sendJsonRpcCall rpcTransport)

    stateActor.Post(ServerStarted(lspClient, fun () -> getJsonRpcStats rpcTransport))

    let callHandlers, notificationHandlers =
        configureRpcTransport config startupWarnings stateActor rpcTransport

    // bypasses the state actor, so it works in any phase, even after `shutdown`
    let handleReset _ = async { resetRequested.TrySetResult() |> ignore }

    let notificationHandlers =
        if allowReset then
            notificationHandlers |> Map.add "$/csharp/reset" handleReset
        else
            notificationHandlers

    callHandlers, notificationHandlers

/// One LSP session over `stdio`, until `exit` or, if `allowReset`, a `$/csharp/reset`. True if
/// it ended with a reset: the server's state is torn down and `stdio` is ready for the next one.
let private runSession
    (config: CSharpConfiguration)
    (rpcLogCallback: (JsonRpcLogEntry -> unit) option)
    (startupWarnings: string list)
    (allowReset: bool)
    (stdio: JsonRpcStreamChannels)
    =
    let stateActor =
        MailboxProcessor.Start(
            serverEventLoop
                { ServerState.Empty with
                    Config = config
                    Workspace = LspWorkspace.Empty }
        )

    let resetRequested = TaskCompletionSource()

    let rpcTransport =
        startJsonRpcTransport
            stdio.Input
            stdio.Output
            rpcLogCallback
            (configureSessionTransport config startupWarnings allowReset stateActor resetRequested)

    let stopped = awaitJsonRpcTransportShutdown rpcTransport |> Async.StartAsTask

    Task.WaitAny(stopped, resetRequested.Task) |> ignore

    match resetRequested.Task.IsCompleted with
    | true ->
        logger.LogInformation("runSession: $/csharp/reset received, starting a new session")
        shutdownJsonRpcTransport rpcTransport |> Async.RunSynchronously
        stateActor.PostAndReply(SessionReset)
        stdio.Output.TryWrite(resetDoneMessage ()) |> ignore
        true
    | false -> false

/// Runs sessions on stdin/stdout until the input ends. With `allowReset`, a client can end a
/// session with a `$/csharp/reset` notification instead: the transport is detached, the
/// session torn down, `$/csharp/resetDone` written, and a new session — new transport, new
/// state — attached to the same stdin/stdout, as bare as a freshly started process.
let startCore
    (config: CSharpConfiguration)
    (rpcLogCallback: (JsonRpcLogEntry -> unit) option)
    (startupWarnings: string list)
    (allowReset: bool)
    =
    let stdio =
        openStreamChannels (Console.OpenStandardInput()) (Console.OpenStandardOutput())

    // a session may change these (`locale` in workspace/configuration); each starts afresh
    let initialCulture = CultureInfo.DefaultThreadCurrentCulture
    let initialUICulture = CultureInfo.DefaultThreadCurrentUICulture

    // one session after another on the same stdio, for as long as each ends with a reset
    let mutable sessionReset = true

    while sessionReset do
        CultureInfo.DefaultThreadCurrentCulture <- initialCulture
        CultureInfo.DefaultThreadCurrentUICulture <- initialUICulture
        sessionReset <- runSession config rpcLogCallback startupWarnings allowReset stdio

    // everything the transport queued is in the output now: close it and wait for the flush
    stdio.CloseOutput().Wait()
    0 // OK
