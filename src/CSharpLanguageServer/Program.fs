module CSharpLanguageServer.Program

open System
open System.Globalization
open System.IO

open Argu
open Microsoft.FSharp.Quotations
open Microsoft.Extensions.Logging

open CSharpLanguageServer.Types
open CSharpLanguageServer.Lsp
open CSharpLanguageServer.Lsp.Workspace
open CSharpLanguageServer.Lsp.WorkspaceFolder
open CSharpLanguageServer.Logging
open CSharpLanguageServer.Diagnostics
open CSharpLanguageServer.Runtime
open JsonRpc.Transport

type ServerArguments =
    | Stdio
    | [<AltCommandLine("-l")>] LogLevel of level: string
    | [<AltCommandLine("-s")>] Solution of solution: string
    | [<AltCommandLine("-L")>] Locale of locale: string
    | Debug
    | [<AltCommandLine("-f")>] Features of features: string
    | RpcLog of path: string
    | [<Hidden>] Allow_Reset

    interface IArgParserTemplate with
        member s.Usage =
            match s with
            | Stdio -> "communicate over stdin/stdout"
            | Solution _ -> "specify .sln file to load (relative to CWD)"
            | LogLevel _ -> "set log level, <trace|debug|info|warning|error>; default is `info`"
            | Locale _ -> "force output locale, e.g. `en-US` or `de`; overrides DOTNET_CLI_UI_LANGUAGE"
            | Debug -> "enable debug mode"
            | Features _ -> "enable optional features, comma-separated: [metadata-uris, razor-support]"
            | RpcLog _ -> "write RPC wire log to file (READ/WRITE/ERROR/...)"
            | Allow_Reset -> "let the client start over with `$/csharp/reset` (for test suites)"

type DiagnoseArguments =
    | [<AltCommandLine("-s")>] Solution of solution: string
    | [<AltCommandLine("-L")>] Locale of locale: string

    interface IArgParserTemplate with
        member s.Usage =
            match s with
            | Solution _ -> "load this .sln/.slnx file (relative to CWD) instead of finding one in CWD"
            | Locale _ -> "force output locale, e.g. `en-US` or `de`; overrides DOTNET_CLI_UI_LANGUAGE"

/// Options without a subcommand are how csharp-ls was invoked before `server`/`diagnose` existed;
/// they still work but are hidden from --help.
type CLIArguments =
    | [<AltCommandLine("-v")>] Version
    | [<CustomCommandLine("server")>] ServerCmd of ParseResults<ServerArguments>
    | [<CustomCommandLine("diagnose")>] DiagnoseCmd of ParseResults<DiagnoseArguments>
    | [<Hidden; AltCommandLine("-l")>] LogLevel of level: string
    | [<Hidden; AltCommandLine("-s")>] Solution of solution: string
    | [<Hidden; AltCommandLine("-L")>] Locale of locale: string
    | [<Hidden>] Debug
    | [<Hidden>] Diagnose
    | [<Hidden; AltCommandLine("-f")>] Features of features: string
    | [<Hidden>] RpcLog of path: string

    interface IArgParserTemplate with
        member s.Usage =
            match s with
            | Version -> "display versioning information"
            | ServerCmd _ -> "run the language server (see `csharp-ls server --help`)"
            | DiagnoseCmd _ -> "load the solution in the current directory and report problems"
            | Solution _ -> "specify .sln file to load (relative to CWD)"
            | LogLevel _ -> "set log level, <trace|debug|info|warning|error>; default is `info`"
            | Locale _ -> "force output locale, e.g. `en-US` or `de`; overrides DOTNET_CLI_UI_LANGUAGE"
            | Debug -> "enable debug mode"
            | Diagnose -> "run diagnostics"
            | Features _ -> "enable optional features, comma-separated: [metadata-uris, razor-support]"
            | RpcLog _ -> "write RPC wire log to file (READ/WRITE/ERROR/...)"

let parseLogLevel (logLevelArg: string option) =
    match logLevelArg with
    | Some "error" -> LogLevel.Error
    | Some "warning" -> LogLevel.Warning
    | Some "info" -> LogLevel.Information
    | Some "debug" -> LogLevel.Debug
    | Some "trace" -> LogLevel.Trace
    | _ -> LogLevel.Information

[<EntryPoint>]
let entry args =
    try
        let argParser = ArgumentParser.Create<CLIArguments>(programName = "csharp-ls")
        let serverArgs = argParser.Parse args

        let printVersion () =
            printfn "csharp-ls, %s" (ServerVersion.versionString ())

        serverArgs.TryGetResult <@ Version @>
        |> Option.iter (fun _ ->
            printVersion ()
            exit 0)

        let serverCmdArgs = serverArgs.TryGetResult <@ ServerCmd @>
        let diagnoseCmdArgs = serverArgs.TryGetResult <@ DiagnoseCmd @>
        let diagnoseMode = diagnoseCmdArgs.IsSome || serverArgs.Contains Diagnose

        if diagnoseMode && serverCmdArgs.IsSome then
            eprintfn "csharp-ls: `server` and `diagnose` cannot be combined"
            exit 1

        if serverCmdArgs |> Option.exists (fun a -> not (a.Contains Stdio)) then
            eprintfn "csharp-ls server: a transport must be given, e.g. `--stdio`"
            exit 1

        let bareInvocationWarning =
            "csharp-ls: running without a subcommand is deprecated and will stop working in a future release; "
            + "use `csharp-ls server --stdio` instead (it takes the same options)"

        let startupWarnings =
            if diagnoseMode || serverCmdArgs.IsSome then
                []
            else
                eprintfn "%s" bareInvocationWarning
                [ bareInvocationWarning ]

        // options given after `server` win over the same ones given before it
        let tryGetArg (serverCase: Expr<'a -> ServerArguments>) (topLevelCase: Expr<'a -> CLIArguments>) =
            serverCmdArgs
            |> Option.bind (fun a -> a.TryGetResult serverCase)
            |> Option.orElse (serverArgs.TryGetResult topLevelCase)

        let debugMode: bool =
            serverArgs.Contains Debug
            || serverCmdArgs |> Option.exists (fun a -> a.Contains ServerArguments.Debug)

        let logLevel =
            tryGetArg <@ ServerArguments.LogLevel @> <@ LogLevel @>
            |> Option.defaultValue "info"

        // Resolve locale: CLI arg takes priority, then DOTNET_CLI_UI_LANGUAGE env var.
        let locale =
            diagnoseCmdArgs
            |> Option.bind (fun a -> a.TryGetResult <@ DiagnoseArguments.Locale @>)
            |> Option.orElse (tryGetArg <@ ServerArguments.Locale @> <@ Locale @>)
            |> Option.orElseWith (fun () ->
                Environment.GetEnvironmentVariable("DOTNET_CLI_UI_LANGUAGE") |> Option.ofObj)

        // Apply the culture before any Roslyn/MSBuild work begins.
        locale
        |> Option.iter (fun l ->
            let culture =
                if String.IsNullOrWhiteSpace(l) then
                    CultureInfo.InvariantCulture
                else
                    CultureInfo.GetCultureInfo(l)

            CultureInfo.DefaultThreadCurrentCulture <- culture
            CultureInfo.DefaultThreadCurrentUICulture <- culture)

        let features: Set<string> =
            tryGetArg <@ ServerArguments.Features @> <@ Features @>
            |> Option.defaultValue ""
            |> _.Split(",")
            |> Seq.map _.Trim()
            |> Seq.filter (String.IsNullOrWhiteSpace >> not)
            |> Set.ofSeq

        let slnFullPath =
            diagnoseCmdArgs
            |> Option.bind (fun a -> a.TryGetResult <@ DiagnoseArguments.Solution @>)
            |> Option.orElse (tryGetArg <@ ServerArguments.Solution @> <@ Solution @>)
            |> Option.map Path.GetFullPath

        let config =
            { CSharpConfiguration.Default with
                logLevel = Some logLevel
                // left unset without the flag, so other sources (e.g. client capabilities) can decide
                useMetadataUris =
                    if features.Contains "metadata-uris" then
                        Some true
                    else
                        None
                razorSupport = Some(features.Contains "razor-support")
                locale = locale
                debug =
                    Some
                        { CSharpDebugConfiguration.Default with
                            debugMode = Some debugMode }
                solutionPathOverride = slnFullPath }

        let makeRpcLogCallback (path: string) : JsonRpcLogEntry -> unit =
            let writer = new StreamWriter(path, append = false)
            let writerLock = obj ()
            let lastLoggedAt = ref DateTime.UtcNow

            fun entry ->
                let line =
                    match entry with
                    | RpcRead msg -> sprintf "READ  %s" (string msg)
                    | RpcWrite msg -> sprintf "WRITE %s" (string msg)
                    | RpcError text -> sprintf "ERROR %s" text
                    | RpcWarn text -> sprintf "WARN  %s" text
                    | RpcDebug text -> sprintf "DEBUG %s" text

                // called from both the read and the write path of the transport
                lock writerLock (fun () ->
                    let now = DateTime.UtcNow
                    let sinceLast = int (now - lastLoggedAt.Value).TotalMilliseconds
                    lastLoggedAt.Value <- now

                    writer.WriteLine(sprintf "%s +%dms %s" (now.ToString("HH:mm:ss.fff")) sinceLast line)
                    writer.Flush())

        let rpcLogCallback: (JsonRpcLogEntry -> unit) option =
            tryGetArg <@ ServerArguments.RpcLog @> <@ RpcLog @>
            |> Option.map makeRpcLogCallback

        let exitCode =
            match diagnoseMode with
            | true ->
                Logging.setupLogging LogLevel.Trace
                diagnose config |> Async.RunSynchronously
            | _ ->
                Logging.setupLogging (parseLogLevel config.logLevel)

                let jsonRpcLogger = Logging.getLoggerByName "JsonRpcTransport"

                let jsonRpcLogCallback (entry: JsonRpcLogEntry) =
                    match entry with
                    | RpcError text -> jsonRpcLogger.LogError("RPC error: {Message}", text)
                    | RpcWarn text -> jsonRpcLogger.LogWarning("RPC warning: {Message}", text)
                    | RpcDebug text -> jsonRpcLogger.LogDebug("RPC debug: {Message}", text)
                    | RpcRead _ -> ()
                    | RpcWrite _ -> ()

                let combinedRpcLogCallback =
                    match rpcLogCallback with
                    | Some fileCallback ->
                        Some(fun entry ->
                            fileCallback entry
                            jsonRpcLogCallback entry)
                    | None -> Some jsonRpcLogCallback

                let allowReset =
                    serverCmdArgs |> Option.exists (fun a -> a.Contains ServerArguments.Allow_Reset)

                Server.startCore config combinedRpcLogCallback startupWarnings allowReset

        exitCode
    with
    | :? ArguParseException as ex ->
        eprintfn "%s" ex.Message

        match ex.ErrorCode with
        | ErrorCode.HelpText -> 0
        | _ -> 1 // Unrecognised arguments

    | e ->
        eprintfn "Server crashing error - %s \n %s" e.Message e.StackTrace
        3
