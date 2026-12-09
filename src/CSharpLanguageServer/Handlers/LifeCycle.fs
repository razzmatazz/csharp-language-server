namespace CSharpLanguageServer.Handlers

open System
open System.IO
open System.Reflection

open Ionide.LanguageServerProtocol
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.Server
open Ionide.LanguageServerProtocol.JsonRpc
open Microsoft.Extensions.Logging

open CSharpLanguageServer.Runtime.RequestScheduling
open CSharpLanguageServer.Lsp.Workspace
open CSharpLanguageServer.Lsp.Client
open CSharpLanguageServer.Types
open CSharpLanguageServer.Logging
open CSharpLanguageServer.Roslyn.Solution
open CSharpLanguageServer.Util

[<RequireQualifiedAccess>]
module LifeCycle =
    let private logger = Logging.getLoggerByName "LifeCycle"

    let handleInitialize
        (startupWarnings: string list)
        (getServerCapabilities: CSharpConfiguration -> InitializeParams -> ServerCapabilities)
        (context: RequestContext)
        (p: InitializeParams)
        : Async<LspResult<InitializeResult> * LspWorkspaceUpdate> =
        async {
            // Set trace level immediately so logging during initialization is forwarded
            // via $/logTrace (and console stderr is suppressed). The Emit also updates
            // ServerState when the buffered event replays after this handler returns.
            let initialTraceLevel = p.Trace |> Option.defaultValue TraceValue.Off
            Logging.setLspTraceLevel initialTraceLevel

            let windowShowMessage m =
                context.LspClient.WindowLogMessage({ Type = MessageType.Info; Message = m })

            let serverName = "csharp-ls"

            let serverVersion =
                Assembly
                    .GetExecutingAssembly()
                    .GetCustomAttribute<AssemblyInformationalVersionAttribute>()
                    .InformationalVersion

            logger.LogInformation("initializing, {name} version {version}", serverName, serverVersion)

            do! windowShowMessage (sprintf "csharp-ls: initializing, version %s" serverVersion)

            logger.LogInformation(
                "{serverName} is released under MIT license and is not affiliated with Microsoft Corp.; see https://github.com/razzmatazz/csharp-language-server",
                serverName
            )

            do!
                windowShowMessage (
                    sprintf
                        "csharp-ls: %s is released under MIT license and is not affiliated with Microsoft Corp.; see https://github.com/razzmatazz/csharp-language-server"
                        serverName
                )

            for warning in startupWarnings do
                logger.LogWarning(warning)

                do!
                    context.LspClient.WindowLogMessage(
                        { Type = MessageType.Warning
                          Message = warning }
                    )

            initializeMSBuild ()

            logger.LogDebug("handleInitialize: p.ClientInfo: {clientInfo}", p.ClientInfo |> Option.map serialize)

            logger.LogDebug("handleInitialize: p.Capabilities: {caps}", serialize p.Capabilities)

            logger.LogDebug(
                "handleInitialize: p.RootPath={rootPath}, p.RootUri={rootUri}, p.WorkspaceFolders={wf}",
                p.RootPath,
                p.RootUri,
                p.WorkspaceFolders
            )

            let workspaceFoldersFallbackUri: DocumentUri =
                p.RootUri
                |> Option.orElseWith (fun () -> p.RootPath |> Option.flatten |> Option.map (Uri >> string))
                |> Option.defaultWith (fun () -> Directory.GetCurrentDirectory() |> (Uri >> string))

            let workspaceFolders =
                match p.WorkspaceFolders |> Option.flatten with
                | Some wfs -> wfs |> List.ofArray
                | None ->
                    [ { Uri = workspaceFoldersFallbackUri
                        Name = "root" } ]

            logger.LogInformation("handleInitialize: using workspaceFolders: {folders}", serialize workspaceFolders)

            // `initializationOptions` take the same `{ "csharp": { ... } }` shape as
            // `workspace/didChangeConfiguration` settings.  They are applied before the
            // capabilities are computed, so e.g. `razorSupport` is reflected in them.
            let initOptionsConfig =
                p.InitializationOptions
                |> Option.bind deserialize<DidChangeConfigurationSettingsDto option>
                |> Option.bind _.csharp

            let config =
                initOptionsConfig
                |> Option.map (mergeCSharpConfiguration context.Config)
                |> Option.defaultValue context.Config

            initOptionsConfig
            |> Option.iter (fun _ ->
                logger.LogInformation(
                    "handleInitialize: csharp config from initializationOptions: {config}",
                    config |> string
                ))

            let initializeResult =
                let serverCapabilities = getServerCapabilities config p

                let assemblyVersion =
                    Assembly.GetExecutingAssembly().GetName().Version
                    |> Option.ofObj
                    |> Option.map string

                { InitializeResult.Default with
                    Capabilities = serverCapabilities
                    ServerInfo =
                        Some
                            { Name = "csharp-ls"
                              Version = assemblyVersion } }

            let wsUpdate =
                LspWorkspaceUpdate.Empty
                    .WithClientInitialize()
                    .WithTraceLevelChange(initialTraceLevel)
                    .WithClientCapabilityChange(p.Capabilities)
                    .WithFolderReconfiguration(workspaceFolders)

            let wsUpdate =
                match initOptionsConfig with
                | Some _ -> wsUpdate.WithConfigurationChange(config)
                | None -> wsUpdate

            return initializeResult |> LspResult.success, wsUpdate
        }

    let handleInitialized
        (lspClient: ILspClient)
        (getDynamicRegistrations: CSharpConfiguration -> ClientCapabilities -> Registration list)
        (context: RequestContext)
        (_p: unit)
        : Async<LspResult<unit> * LspWorkspaceUpdate> =
        async {
            logger.LogDebug("handleInitialized: \"initialized\" notification received from client")

            logger.LogDebug("handleInitialized: retrieve csharp settings..")

            //
            // retrieve csharp settings
            //
            let mutable wsUpdate = LspWorkspaceUpdate.Empty

            let configurationSupported =
                context.ClientCapabilities.Workspace
                |> Option.bind _.Configuration
                |> Option.defaultValue false

            let! initialConfig = async {
                if not configurationSupported then
                    logger.LogDebug("handleInitialized: client does not support workspace/configuration, skipping")
                    return context.Config
                else
                    let! csharpConfig = CSharpLspClient.TryPullCSharpConfig lspClient

                    match csharpConfig with
                    | None -> return context.Config
                    | Some csharpConfig ->
                        let newConfig = mergeCSharpConfiguration context.Config csharpConfig
                        wsUpdate <- wsUpdate.WithConfigurationChange(newConfig)
                        return newConfig
            }

            logger.LogInformation("initialize: initial csharp config: {config}", initialConfig |> string)

            logger.LogDebug("handleInitialized: registrationParams..")

            let registrations = getDynamicRegistrations initialConfig context.ClientCapabilities

            if registrations.IsEmpty then
                logger.LogDebug("handleInitialized: no dynamic registrations, skipping client/registerCapability")
            else
                let registrationParams = { Registrations = registrations |> List.toArray }

                logger.LogDebug("handleInitialized: ClientRegisterCapability..")
                // TODO: Retry on error?
                try
                    match! lspClient.ClientRegisterCapability registrationParams with
                    | Ok _ -> ()
                    | Error error ->
                        logger.LogWarning("handleInitialized: dynamic cap registration has failed with {error}", error)
                with ex ->
                    logger.LogWarning("handleInitialized: dynamic cap registration has failed with {error}", string ex)

            return Ok(), wsUpdate.WithInitializedGate()
        }

    let handleShutdown (context: RequestContext) (_: unit) : Async<LspResult<unit> * LspWorkspaceUpdate> = async {
        let wsUpdate =
            LspWorkspaceUpdate.Empty.WithClientCapabilityChange(emptyClientCapabilities).WithClientShutdown()

        return Ok(), wsUpdate
    }

    let handleExit (context: RequestContext) (_: unit) : Async<LspResult<unit> * LspWorkspaceUpdate> = async {
        // Per LSP spec: exit with code 0 if shutdown was received first, 1 otherwise.
        let exitCode = if context.ShutdownReceived then 0 else 1

        logger.LogInformation(
            "handleExit: exiting with code {exitCode} (shutdownReceived={shutdownReceived})",
            exitCode,
            context.ShutdownReceived
        )

        Environment.Exit(exitCode)
        return Ok(), LspWorkspaceUpdate.Empty
    }
