module CSharpLanguageServer.Tests.Tooling

open System
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.Reflection
open System.Runtime.InteropServices
open System.Text
open System.Threading
open System.Threading.Tasks
open System.Xml.Linq

open System.Text.Json
open NUnit.Framework
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.Server

open JsonRpc.Framing
open JsonRpc.Transport
open CSharpLanguageServer.Runtime.DebugInfo
open CSharpLanguageServer.Types
open CSharpLanguageServer.Util

/// Local copy of CSharpLanguageServer.Util.nonNull — shadows the one brought in by the
/// `open` above, kept independent of the server's internals so the test project's
/// null-safety plumbing doesn't depend on production code.
/// NOTE: uses the `'T | null` union annotation rather than the classic `'T when 'T: null`
/// constraint, since only the former actually clears the nullability of the return type
/// under F#'s nullness checker (the constraint form still infers 'T as nullable downstream).
let nonNull name (value: 'T | null) : 'T =
    match value |> Option.ofObj with
    | Some v -> v
    | None -> raise (Exception(sprintf "A non-null value was expected: %s" name))

let indexJE (name: string) (je: option<JsonElement>) : option<JsonElement> =
    je
    |> Option.bind (fun p ->
        match p.TryGetProperty(name) with
        | true, v -> Some v
        | _ -> None)

let jeStringProp (name: string) (je: option<JsonElement>) : option<string> =
    je |> indexJE name |> Option.bind (fun v -> v.GetString() |> Option.ofObj)

let emptyClientCapabilities: ClientCapabilities =
    { Workspace = None
      TextDocument = None
      NotebookDocument = None
      Window = None
      General = None
      Experimental = None }

type LspClientProfile =
    { LoggingEnabled: bool
      ClientCapabilities: ClientCapabilities
      ServerConfig: CSharpConfiguration
      ExtraEnv: Map<string, string>
      ExtraArgs: string list }

type Diagnostic with
    /// `Diagnostic.Message` is `string | MarkupContent` since LSP 3.18; csharp-ls only sends strings.
    member d.MessageText =
        match d.Message with
        | U2.C1 s -> s
        | U2.C2 m -> m.Value

let defaultClientCapabilities =
    { emptyClientCapabilities with
        Workspace =
            Some
                { ApplyEdit = None
                  WorkspaceEdit = None
                  DidChangeConfiguration = None
                  DidChangeWatchedFiles = None
                  Symbol = None
                  ExecuteCommand = None
                  WorkspaceFolders = None
                  Configuration = Some true
                  SemanticTokens = None
                  CodeLens = None
                  FileOperations = None
                  InlineValue = None
                  InlayHint = None
                  Diagnostics = None
                  FoldingRange = None
                  TextDocumentContent = None }
        TextDocument =
            Some
                { Hover = None
                  Synchronization = None
                  Filters = None
                  Completion = None
                  SignatureHelp = None
                  Declaration = None
                  Definition = None
                  TypeDefinition = None
                  Implementation = None
                  References = None
                  DocumentHighlight = None
                  DocumentSymbol =
                    Some
                        { DynamicRegistration = None
                          SymbolKind = None
                          HierarchicalDocumentSymbolSupport = Some true
                          TagSupport = None
                          LabelSupport = None }
                  CodeLens = None
                  DocumentLink = None
                  ColorProvider = None
                  Formatting = None
                  RangeFormatting = None
                  OnTypeFormatting = None
                  Rename = None
                  FoldingRange = None
                  SelectionRange = None
                  PublishDiagnostics = None
                  CallHierarchy = None
                  SemanticTokens = None
                  LinkedEditingRange = None
                  Moniker = None
                  TypeHierarchy = None
                  InlineValue = None
                  InlayHint = None
                  Diagnostic = None
                  InlineCompletion = None
                  CodeAction =
                    Some
                        { DynamicRegistration = None
                          IsPreferredSupport = None
                          DisabledSupport = None
                          DataSupport = None
                          ResolveSupport = None
                          HonorsChangeAnnotations = None
                          DocumentationSupport = None
                          TagSupport = None
                          CodeActionLiteralSupport = Some { CodeActionKind = { ValueSet = Array.empty } } } }
        Window =
            Some
                { WorkDoneProgress = Some true
                  ShowMessage = None
                  ShowDocument = None }
        Experimental = {| csharp = {| metadataUris = true |} |} |> serialize |> Some }

let defaultClientProfile =
    { LoggingEnabled = false
      ClientCapabilities = defaultClientCapabilities
      ServerConfig =
        { CSharpConfiguration.Default with
            useMetadataUris = Some true
            debug =
                Some
                    { CSharpDebugConfiguration.Default with
                        debugMode = Some true
                        // most tests expect a second workspace/diagnostic poll to answer at once
                        holdWorkspaceDiagnosticPolls = Some false } }
      ExtraEnv = Map.empty
      ExtraArgs = [] }

let makeServerProcessInfo projectTempDir =
    let serverExe = Path.Combine(Environment.CurrentDirectory)
    let tfm = Path.GetFileName(serverExe) |> nonNull "Path.GetFileName(serverExe)"

    let buildMode =
        Path.GetFileName(Path.GetDirectoryName(serverExe))
        |> nonNull "Path.GetFileName(Path.GetDirectoryName(serverExe))"

    let baseDir =
        serverExe
        |> Path.GetDirectoryName
        |> Path.GetDirectoryName
        |> Path.GetDirectoryName
        |> Path.GetDirectoryName
        |> Path.GetDirectoryName
        |> nonNull "baseDir (walked up 5 directories from serverExe)"

    let baseServerFileName =
        Path.Combine(baseDir, "src", "CSharpLanguageServer", "bin", buildMode, tfm, "CSharpLanguageServer")

    let serverFileName =
        match Environment.OSVersion.Platform with
        | PlatformID.Win32NT -> baseServerFileName + ".exe"
        | _ -> baseServerFileName

    if not (File.Exists(serverFileName)) then
        failwithf "makeServerProcessInfo: no server executable '%s' present" serverFileName

    let processStartInfo = new ProcessStartInfo()
    processStartInfo.FileName <- serverFileName
    processStartInfo.Arguments <- "server --stdio --features razor-support"
    processStartInfo.RedirectStandardInput <- true
    processStartInfo.RedirectStandardOutput <- true
    processStartInfo.RedirectStandardError <- true
    processStartInfo.UseShellExecute <- false
    processStartInfo.CreateNoWindow <- true
    processStartInfo.WorkingDirectory <- projectTempDir

    processStartInfo

/// The CWD of every server process the tests start for LSP sessions: it must outlive any
/// one fixture copy (the process is reused across sessions, fixture dirs are deleted on
/// dispose), and be empty — no `global.json` — so every process registers the same in-proc
/// MSBuild SDK; each project's design-time build still follows its own `global.json`.
let private serverProcessCwd =
    lazy
        (let dir = Path.Combine(Path.GetTempPath(), "CSharpLanguageServer.Tests.cwd")
         Directory.CreateDirectory dir |> ignore
         dir)

/// Start info for a server process able to serve `clientProfile`, and its key: processes
/// with the same key are interchangeable between sessions.
let makeServerProcessStartInfo (clientProfile: LspClientProfile) =
    let processStartInfo = makeServerProcessInfo serverProcessCwd.Value
    processStartInfo.Arguments <- processStartInfo.Arguments + " --allow-reset"

    // Tests need no steady-state code quality: without tiered PGO and call counting, a method
    // stays at its first (quick) JIT instead of being recompiled once it gets hot — most of a
    // server's CPU otherwise. The server's BuildHost and restore processes inherit these.
    processStartInfo.Environment["DOTNET_TieredPGO"] <- "0"
    processStartInfo.Environment["DOTNET_TC_CallCounting"] <- "0"

    for KeyValue(k, v) in clientProfile.ExtraEnv do
        processStartInfo.Environment[k] <- v

    if not clientProfile.ExtraArgs.IsEmpty then
        let extraArgStr = clientProfile.ExtraArgs |> String.concat " "
        processStartInfo.Arguments <- processStartInfo.Arguments + " " + extraArgStr

    // Mirror debugMode=true into the server CLI so the server boots with
    // debugMode already set, rather than waiting for workspace/configuration
    // to deliver it (which races with early GetDebugInfo calls).
    let debugModeInProfile =
        clientProfile.ServerConfig.debug
        |> Option.bind _.debugMode
        |> Option.defaultValue false

    if debugModeInProfile then
        processStartInfo.Arguments <- processStartInfo.Arguments + " --debug"

    let key =
        clientProfile.ExtraEnv
        |> Seq.map (fun (KeyValue(k, v)) -> sprintf "%s=%s" k v)
        |> Seq.append [ processStartInfo.Arguments ]
        |> String.concat "|"

    processStartInfo, key

/// Counters and timings for the whole test run, printed at teardown (see `Fixtures.fs`).
module TestRunStats =
    let private sync = obj ()
    let mutable private counters: Map<string, int> = Map.empty
    let mutable private timings: Map<string, float list> = Map.empty

    let increment (name: string) =
        lock sync (fun () -> counters <- counters |> Map.change name (fun n -> Some(1 + defaultArg n 0)))

    let recordMs (name: string) (ms: float) =
        lock sync (fun () -> timings <- timings |> Map.change name (fun l -> Some(ms :: defaultArg l [])))

    let time (name: string) (f: unit -> 'a) : 'a =
        let sw = Stopwatch.StartNew()

        try
            f ()
        finally
            recordMs name sw.Elapsed.TotalMilliseconds

    let report () =
        let counters, timings = lock sync (fun () -> counters, timings)

        [ for KeyValue(name, n) in counters do
              sprintf "  %-40s %6d" name n
          for KeyValue(name, samples) in timings do
              let sorted = samples |> List.sort |> Array.ofList

              let pct (p: float) =
                  sorted.[min (sorted.Length - 1) (int (float sorted.Length * p))]

              sprintf
                  "  %-40s n=%-4d total=%7.1fs avg=%6.0fms p50=%6.0fms p90=%6.0fms max=%6.0fms"
                  name
                  sorted.Length
                  (Array.sum sorted / 1000.0)
                  (Array.average sorted)
                  (pct 0.5)
                  (pct 0.9)
                  (Array.last sorted) ]
        |> String.concat "\n"

/// A new document each time: the frame writer disposes what it writes.
let private resetMessage () =
    JsonSerializer.SerializeToDocument(
        {| jsonrpc = "2.0"
           ``method`` = "$/csharp/reset" |}
    )

/// A server process started with `--allow-reset`, serving one `LspTestClient` session after
/// another: each session attaches its own transport to `Reader` and `Input`, and ends with
/// `Reset`, after which the process is as bare as a freshly started one.
type ServerProcess(key: string, startInfo: ProcessStartInfo) =
    let proc = new Process(StartInfo = startInfo)
    do proc.Start() |> ignore

    // the process's stdio as frame channels, shared by every session on this process
    let stdio =
        openStreamChannels proc.StandardOutput.BaseStream proc.StandardInput.BaseStream

    let reader = stdio.Input
    let output = stdio.Output

    let stderrSinkLock = obj ()
    let mutable stderrSink: string -> unit = ignore

    let _stderrPump: Task = task {
        let mutable reading = true

        while reading do
            let! line = proc.StandardError.ReadLineAsync()

            match line with
            | null -> reading <- false
            | line -> lock stderrSinkLock (fun () -> stderrSink) line
    }

    let isResetDone (message: JsonDocument) =
        use message = message

        let root = message.RootElement

        match root.ValueKind with
        | JsonValueKind.Object ->
            match root.TryGetProperty("method") with
            | true, m -> m.ValueKind = JsonValueKind.String && m.GetString() = "$/csharp/resetDone"
            | _ -> false
        | _ -> false

    member __.Key = key
    member __.Id = proc.Id
    member __.Reader = reader
    member __.Output = output
    member val SessionCount = 0 with get, set

    member __.HasExited =
        try
            proc.HasExited
        with _ ->
            true

    member __.WorkingSet =
        proc.Refresh()
        proc.WorkingSet64

    /// Where the server's stderr lines go; each session swaps in its own.
    member __.SetStderrSink(sink: string -> unit) =
        lock stderrSinkLock (fun () -> stderrSink <- sink)

    /// End the current session — its transport already shut down, so nothing more of it is
    /// written — with a bare `$/csharp/reset`, then read and discard the session's last
    /// frames up to `$/csharp/resetDone`. False if the server didn't get there in time
    /// (or has exited): the process can't be reused.
    member __.Reset(timeout: TimeSpan) : bool =
        try
            output.TryWrite(resetMessage ()) |> ignore

            use cts = new CancellationTokenSource(timeout)

            // read straight from the channel: no transport is attached between sessions; a
            // closed channel (the server exited) or the timeout throws, so: false
            let rec skipToResetDone () =
                let frame = reader.ReadAsync(cts.Token).AsTask().Result

                match frame with
                | Ok message -> isResetDone message || skipToResetDone ()
                | Error _ -> skipToResetDone ()

            skipToResetDone ()
        with _ ->
            false

    member __.Kill() =
        try
            proc.Kill(entireProcessTree = true)
            proc.WaitForExit()
        with _ ->
            ()

type RpcEndpoint =
    | Server
    | Client

type RpcMessageLogEntry =
    { Source: RpcEndpoint
      TimestampMS: int
      Message: JsonElement }

type LspClientState =
    { ClientProfile: LspClientProfile
      LoggingEnabled: bool
      ProjectDir: string option
      SetupTimestamp: DateTime
      RpcLog: RpcMessageLogEntry list
      ServerInfo: ServerInfo option
      ServerCapabilities: ServerCapabilities option
      PushDiagnostics: Map<string, int option * Diagnostic[]> }

let initialClientState =
    { ClientProfile =
        { LoggingEnabled = false
          ClientCapabilities = emptyClientCapabilities
          ServerConfig = CSharpConfiguration.Default
          ExtraEnv = Map.empty
          ExtraArgs = [] }
      LoggingEnabled = false
      ProjectDir = None
      SetupTimestamp = DateTime.MinValue
      RpcLog = []
      ServerInfo = None
      ServerCapabilities = None
      PushDiagnostics = Map.empty }

type LspClientEvent =
    | UpdateState of (LspClientState -> LspClientState)
    | GetState of AsyncReplyChannel<LspClientState>
    | EmitLogMessage of DateTime * string * string
    | GetRpcLog of AsyncReplyChannel<RpcMessageLogEntry list>

let buildConfigurationResponse (paramsToken: JsonElement option) (clientProfile: LspClientProfile) : JsonElement =
    let getSectionConfiguration (section: string) : LSPAny option =
        match section with
        | "csharp" -> clientProfile.ServerConfig |> serialize |> Some
        | _ -> None

    paramsToken
    |> Option.map (fun p ->
        p
        |> LSPAny.fromJsonElement
        |> deserialize<ConfigurationParams>
        |> _.Items
        |> Seq.choose _.Section
        |> Seq.map getSectionConfiguration
        |> List.ofSeq
        |> serialize
        |> (fun a -> a.JsonElement))
    |> Option.defaultValue emptyArrayJE

let makeRpcLogCallback (post: LspClientEvent -> unit) (entry: JsonRpcLogEntry) =
    match entry with
    | RpcRead je ->
        let message = je.Clone()

        post (
            UpdateState(fun s ->
                { s with
                    RpcLog =
                        s.RpcLog
                        @ [ { Source = Server
                              TimestampMS = 0
                              Message = message } ] })
        )
    | RpcWrite je ->
        let message = je.Clone()

        post (
            UpdateState(fun s ->
                { s with
                    RpcLog =
                        s.RpcLog
                        @ [ { Source = Client
                              TimestampMS = 0
                              Message = message } ] })
        )
    | RpcError msg -> post (EmitLogMessage(DateTime.Now, "JsonRpc", sprintf "ERROR: %s" msg))
    | RpcWarn msg -> post (EmitLogMessage(DateTime.Now, "JsonRpc", sprintf "WARN: %s" msg))
    | RpcDebug msg -> post (EmitLogMessage(DateTime.Now, "JsonRpc", sprintf "DEBUG: %s" msg))

let configureRpcTransport
    (clientProfile: LspClientProfile)
    (post: LspClientEvent -> unit)
    (_transport: MailboxProcessor<JsonRpcTransportEvent>)
    : JsonRpcCallHandlerMap * JsonRpcNotificationHandlerMap =
    let callHandlers =
        Map.ofList
            [ "client/registerCapability",
              (fun (ctx: JsonRpcRequestContext) -> async {
                  post (
                      EmitLogMessage(
                          DateTime.Now,
                          "ClientRpcCall",
                          sprintf "client/registerCapability: params=%s" (string ctx.Params)
                      )
                  )

                  return Ok(nullJE)
              })
              "workspace/configuration",
              (fun (ctx: JsonRpcRequestContext) -> async {
                  post (
                      EmitLogMessage(
                          DateTime.Now,
                          "ClientRpcCall",
                          sprintf "workspace/configuration: params=%s" (string ctx.Params)
                      )
                  )

                  let result = buildConfigurationResponse ctx.Params clientProfile

                  post (
                      EmitLogMessage(
                          DateTime.Now,
                          "ClientRpcCall",
                          sprintf "workspace/configuration: res=%s" (string result)
                      )
                  )

                  return Ok(result)
              })
              "window/workDoneProgress/create",
              (fun (ctx: JsonRpcRequestContext) -> async {
                  post (
                      EmitLogMessage(
                          DateTime.Now,
                          "ClientRpcCall",
                          sprintf "window/workDoneProgress/create: params=%s" (string ctx.Params)
                      )
                  )

                  return Ok(nullJE)
              }) ]

    let notificationHandlers =
        Map.ofList
            [ "window/showMessage",
              (fun (ctx: JsonRpcRequestContext) -> async {
                  match ctx.Params with
                  | Some p ->
                      let mp = p |> LSPAny.fromJsonElement |> deserialize<ShowMessageParams>

                      post (
                          EmitLogMessage(
                              DateTime.Now,
                              "window/showMessage",
                              String.Format("[{0}] \"{1}\"", mp.Type, mp.Message)
                          )
                      )
                  | None -> ()
              })
              "window/logMessage",
              (fun (ctx: JsonRpcRequestContext) -> async {
                  match ctx.Params with
                  | Some p ->
                      let mp = p |> LSPAny.fromJsonElement |> deserialize<LogMessageParams>

                      post (
                          EmitLogMessage(
                              DateTime.Now,
                              "window/logMessage",
                              String.Format("[{0}] \"{1}\"", mp.Type, mp.Message)
                          )
                      )
                  | None -> ()
              })
              "$/progress",
              (fun (ctx: JsonRpcRequestContext) -> async {
                  match ctx.Params with
                  | Some p ->
                      let value = Some p |> indexJE "value"
                      let kind = value |> jeStringProp "kind"
                      let message = value |> jeStringProp "message"
                      let title = value |> jeStringProp "title"

                      post (
                          EmitLogMessage(
                              DateTime.Now,
                              "$/progress",
                              String.Format("{0} {1}", kind, title |> Option.orElse message)
                          )
                      )
                  | None -> ()
              })
              "$/logTrace",
              (fun (ctx: JsonRpcRequestContext) -> async {
                  match ctx.Params with
                  | Some p ->
                      let mp = p |> LSPAny.fromJsonElement |> deserialize<LogTraceParams>
                      let prefix = mp.Verbose |> Option.map (sprintf "%s: ") |> Option.defaultValue ""
                      post (EmitLogMessage(DateTime.Now, "$/logTrace", sprintf "%s%s" prefix mp.Message))
                  | None -> ()
              })
              "textDocument/publishDiagnostics",
              (fun (ctx: JsonRpcRequestContext) -> async {
                  match ctx.Params with
                  | Some p ->
                      post (
                          EmitLogMessage(
                              DateTime.Now,
                              "ClientRpcCall",
                              sprintf "textDocument/publishDiagnostics: %s" (string p)
                          )
                      )

                      let pd = p |> LSPAny.fromJsonElement |> deserialize<PublishDiagnosticsParams>

                      post (
                          UpdateState(fun s ->
                              { s with
                                  PushDiagnostics = s.PushDiagnostics |> Map.add pd.Uri (pd.Version, pd.Diagnostics) })
                      )
                  | None -> ()
              }) ]

    callHandlers, notificationHandlers

let processClientEvent (state: LspClientState) (post: LspClientEvent -> unit) msg : Async<LspClientState> = async {
    match msg with
    | UpdateState stateUpdateFn -> return stateUpdateFn state

    | GetState rc ->
        rc.Reply(state)
        return state

    | EmitLogMessage(timestamp, logger, msg) ->
        let offsetMs = int (timestamp - state.SetupTimestamp).TotalMilliseconds

        let timestampFmt =
            if offsetMs >= 0 then
                sprintf "+%06i" offsetMs
            else
                sprintf "%07i" offsetMs

        if state.LoggingEnabled then
            Console.Error.WriteLine("[{0} {1}] {2}", timestampFmt, logger, msg)

        return state

    | GetRpcLog rc ->
        rc.Reply(state.RpcLog)
        return state
}

let clientEventLoop (initialState: LspClientState) (inbox: MailboxProcessor<LspClientEvent>) =
    let rec loop state = async {
        let! msg = inbox.Receive()
        let! newState = processClientEvent state inbox.Post msg
        return! loop newState
    }

    async {
        try
            do! loop initialState
        with ex ->
            Console.Error.WriteLine("clientEventLoop: failed {0}", ex)
            raise ex
    }

let prepareTempTestDirFrom (sourceTestDir: DirectoryInfo) : string =
    if not sourceTestDir.Exists then
        failwith (sprintf "%s does not exist!" (sourceTestDir.ToString()))

    let tempDir =
        Path.Combine(Path.GetTempPath(), sprintf "CSharpLanguageServer.Tests.%s" (Guid.NewGuid() |> string))

    // a hack for macOS
    let tempTestDirName =
        match RuntimeInformation.IsOSPlatform OSPlatform.OSX, tempDir.StartsWith "/private" with
        | true, false -> "/private" + tempDir
        | _ -> tempDir

    let tempTestDir = new DirectoryInfo(tempTestDirName)
    tempTestDir.Create()

    let fileFilter (file: FileInfo) =
        file.Name = ".editorconfig"
        || file.Name = "global.json"
        || file.Name = "Directory.Packages.props"
        || file.Extension = ".cs"
        || file.Extension = ".csproj"
        || file.Extension = ".sln"
        || file.Extension = ".slnx"
        || file.Extension = ".slnf"
        || file.Extension = ".cshtml"
        || file.Extension = ".txt"

    let dirFilter sourceSubdirName =
        sourceSubdirName <> "bin" && sourceSubdirName <> "obj"

    let rec copyDirWithFilter (sourceDir: DirectoryInfo) (targetDir: DirectoryInfo) : DirectoryInfo =
        for file in sourceDir.GetFiles() do
            if fileFilter file then
                let targetFilename = Path.Combine(targetDir.ToString(), file.Name)
                file.CopyTo(targetFilename) |> ignore

        for sourceSubdir in sourceDir.GetDirectories() do
            if dirFilter sourceSubdir.Name then
                let targetSubdir =
                    DirectoryInfo(Path.Combine(targetDir.ToString(), sourceSubdir.Name))

                targetSubdir.Create()
                copyDirWithFilter sourceSubdir targetSubdir |> ignore

        targetDir

    copyDirWithFilter sourceTestDir tempTestDir |> string

let rec deleteDirectory (path: string) =
    if Directory.Exists path then
        Directory.GetFileSystemEntries(path)
        |> Array.iter (fun item ->
            if File.Exists(item) then
                File.Delete(item)
            else
                deleteDirectory item)

        Directory.Delete(path)


/// Fixtures that must reach the server unrestored: restore is what their tests are about.
let private fixturesNeverPreRestored =
    set [ "projectNotRestored"; "projectRestoredWithoutTargetingPack" ]

let private fixtureRestoreCacheEnabled =
    Environment.GetEnvironmentVariable "CSHARP_LS_TESTS_FIXTURE_RESTORE_CACHE"
    <> "0"

/// Runs `dotnet restore` on `target` in its own directory, so its `global.json` picks the SDK.
let private restoreFixtureTarget (target: string) : bool =
    let psi = ProcessStartInfo("dotnet")
    psi.ArgumentList.Add "restore"
    psi.ArgumentList.Add target
    psi.ArgumentList.Add "-nodeReuse:false"
    psi.WorkingDirectory <- Path.GetDirectoryName target |> nonNull "restore target dir"
    psi.RedirectStandardOutput <- true
    psi.RedirectStandardError <- true
    psi.UseShellExecute <- false

    // MSBuildLocator may have pointed these at another SDK in this process, which would make
    // the CLI run that SDK's MSBuild instead of the one global.json picks
    for variable in [ "MSBUILD_EXE_PATH"; "MSBuildSDKsPath"; "MSBuildExtensionsPath" ] do
        psi.Environment.Remove variable |> ignore

    match Process.Start psi with
    | null -> false
    | proc ->
        use proc = proc
        let stdoutTask = proc.StandardOutput.ReadToEndAsync()
        let stderrTask = proc.StandardError.ReadToEndAsync()
        let exited = proc.WaitForExit(120_000)

        match exited with
        | true -> proc.ExitCode = 0
        | false ->
            proc.Kill(entireProcessTree = true)
            stdoutTask.Wait(5_000) |> ignore
            stderrTask.Wait(5_000) |> ignore
            false

/// Per fixture, a copy of it restored once per run, in its own root (so its `global.json`
/// picks the SDK, as for the server's own restore); per patched variant of a fixture
/// (`variant`: its patched restore inputs, so copies patched alike share one), a copy with
/// the same patch applied. None when the restore failed or the fixture must stay unrestored.
let private restoredFixtureTemplates =
    System.Collections.Concurrent.ConcurrentDictionary<string, Lazy<string option>>()

let private restoredFixtureTemplate
    (sourceDir: DirectoryInfo)
    (variant: string option)
    (patchFixtureDir: string -> unit)
    : string option =
    let restore () =
        let preRestore =
            fixtureRestoreCacheEnabled
            && not (fixturesNeverPreRestored.Contains sourceDir.Name)

        match preRestore with
        | false -> None
        | true ->
            let templateDir = prepareTempTestDirFrom sourceDir

            match variant with
            | Some _ -> patchFixtureDir templateDir
            | None -> ()

            // the root's one solution, else every project (several solutions, or none)
            let rootSolutions =
                [ "*.sln"; "*.slnx" ]
                |> List.collect (fun p -> Directory.GetFiles(templateDir, p) |> List.ofArray)

            let targets =
                match rootSolutions with
                | [ solution ] -> [ solution ]
                | _ ->
                    Directory.GetFiles(templateDir, "*.csproj", SearchOption.AllDirectories)
                    |> List.ofArray

            let restored = not targets.IsEmpty && targets |> List.forall restoreFixtureTarget

            match restored with
            | true -> Some templateDir
            | false -> None

    let key = sourceDir.FullName + "\n" + defaultArg variant ""

    restoredFixtureTemplates.GetOrAdd(key, (fun _ -> lazy (restore ()))).Value

/// Deletes the restored fixture templates; called once at the end of the run.
let deleteRestoredFixtureTemplates () =
    for template in restoredFixtureTemplates.Values do
        if template.IsValueCreated then
            template.Value |> Option.iter deleteDirectory

/// The files a fixture patch may change that a restore depends on.
let private snapshotRestoreInputs (dir: string) =
    Directory.GetFiles(dir, "*", SearchOption.AllDirectories)
    |> Array.filter (fun f ->
        let name = Path.GetFileName f

        name = "global.json"
        || [ ".csproj"; ".props"; ".targets"; ".sln"; ".slnx"; ".slnf" ]
           |> List.contains (Path.GetExtension f |> nonNull "restore input extension"))
    |> Array.sort
    |> Array.map (fun f -> f, File.ReadAllText f)

/// Copies the restore output (`obj` directories) of `templateDir` into `copyDir`, a copy of
/// the same fixture, rewriting the template's absolute paths in it to the copy's — the
/// server then finds the copy restored and skips its own restore.
let private copyRestoreOutput (templateDir: string) (copyDir: string) =
    // the macOS temp dir is also reachable without its /private prefix
    let pathForms (dir: string) =
        match dir.StartsWith "/private/" with
        | true -> [ dir; dir.Substring("/private".Length) ]
        | false -> [ dir ]

    let replacements = List.zip (pathForms templateDir) (pathForms copyDir)

    for objDir in Directory.GetDirectories(templateDir, "obj", SearchOption.AllDirectories) do
        let targetDir = Path.Combine(copyDir, Path.GetRelativePath(templateDir, objDir))
        Directory.CreateDirectory targetDir |> ignore

        for file in Directory.GetFiles(objDir) do
            let text =
                replacements
                |> List.fold
                    (fun (text: string) (fromPath, toPath) -> text.Replace(fromPath, toPath))
                    (File.ReadAllText file)

            File.WriteAllText(Path.Combine(targetDir, Path.GetFileName file |> nonNull "obj file name"), text)

let fileUriForProjectDir projectDir filename =
    match Environment.OSVersion.Platform with
    | PlatformID.Win32NT -> ("file:///" + projectDir + "/" + filename).Replace("\\", "/")
    | _ -> "file://" + projectDir + "/" + filename

type LspDocumentHandle(rpcTransport: MailboxProcessor<JsonRpcTransportEvent>, projectDir: string, filename: string) =

    let mutable fileContents: option<string> = None
    let mutable fileVersion: int = 1

    let notify method (p: JsonElement) =
        sendJsonRpcNotification rpcTransport method p |> Async.RunSynchronously

    member __.FileName = filename

    member __.Uri = filename |> fileUriForProjectDir projectDir

    interface IDisposable with
        member this.Dispose() =
            let didCloseParams: DidCloseTextDocumentParams =
                { TextDocument = { Uri = this.Uri } }

            notify "textDocument/didClose" ((serialize didCloseParams).JsonElement)

    member this.OpenWithText(text: string) =
        fileContents <- Some text

        let textDocument =
            let fileLanguageId =
                if Path.GetExtension filename = ".cshtml" then
                    "razor"
                else
                    "csharp"

            { Uri = this.Uri
              LanguageId = fileLanguageId
              Version = fileVersion
              Text = text }

        let didOpenParams: DidOpenTextDocumentParams = { TextDocument = textDocument }

        notify "textDocument/didOpen" ((serialize didOpenParams).JsonElement)

    member this.OpenWithTextFromDisk() =
        let fileText =
            Path.Combine(projectDir, filename)
            |> File.ReadAllBytes
            |> Encoding.UTF8.GetString

        this.OpenWithText(fileText)

    member this.Change(text: string) =
        fileVersion <- fileVersion + 1
        fileContents <- Some text

        let didChangeParams: DidChangeTextDocumentParams =
            { TextDocument =
                { Uri = this.Uri
                  Version = fileVersion }
              ContentChanges = [| { Text = text } |> U2.C2 |] }

        notify "textDocument/didChange" ((serialize didChangeParams).JsonElement)

    member this.Save() =
        let fullPath = Path.Combine(projectDir, filename)
        File.WriteAllBytes(fullPath, fileContents.Value |> Encoding.UTF8.GetBytes)

        let didSaveParams: DidSaveTextDocumentParams =
            { TextDocument = { Uri = this.Uri }
              Text = fileContents }

        notify "textDocument/didSave" ((serialize didSaveParams).JsonElement)

    member __.GetFileContents() = fileContents.Value

    member __.GetFileContentsWithTextEditsApplied(tes: TextEdit[]) =
        let indexOfPos (c: string) (pos: Position) : int =
            let lines = c.Split([| '\n' |], StringSplitOptions.None)

            let lineOffset =
                lines |> Seq.take (int pos.Line) |> Seq.sumBy (fun l -> l.Length + 1)

            lineOffset + (int pos.Character)

        let applyTextEdit (c: string) (te: TextEdit) =
            c.Substring(0, indexOfPos c te.Range.Start)
            + te.NewText.Replace("\\n", "\n")
            + c.Substring(indexOfPos c te.Range.End)

        tes |> Array.rev |> Array.fold applyTextEdit fileContents.Value

/// Minimal shared contract for anything that can issue LSP requests test-side. Lets
/// helpers (e.g. `getWorkspaceDiagnosticsForUri` below) work uniformly against both a
/// full `LspTestClient` and a pooled, read-only `PooledLspTestClient` (see `Fixtures.fs`)
/// without duplicating their logic for each — `Request` is the only member with an
/// identical signature (and identical read-only-safe meaning) across both, so it's
/// deliberately the only thing on this interface; everything else (`Open`, `GetState`,
/// ...) differs enough between the two (return types, availability) that unifying it
/// would blur the safety boundary `Fixtures.fs`'s doc comment describes, not remove
/// duplication.
type ILspRequestClient =
    abstract member Request<'Request, 'Response> : method: string * request: 'Request -> 'Response

/// `$/csharp/debugInfo` dumps taken by `LspTestClient.Dispose`, by test id, until
/// `DumpDebugInfoOnFailure` knows whether the test failed. Dispose runs while the test's
/// exception (if any) is still propagating, so it can't tell by itself.
let private debugInfoDumpsAwaitingTestOutcome =
    System.Collections.Concurrent.ConcurrentDictionary<string, System.Collections.Concurrent.ConcurrentQueue<string>>()

/// Runs after every test (assembly-wide): writes the test's `$/csharp/debugInfo` dumps to its
/// output if it failed, and drops them otherwise.
[<AttributeUsage(AttributeTargets.Assembly)>]
type DumpDebugInfoOnFailureAttribute() =
    inherit Attribute()

    interface ITestAction with
        member __.BeforeTest(_test: Interfaces.ITest) = ()

        member __.AfterTest(test: Interfaces.ITest) =
            let hadDumps, dumps = debugInfoDumpsAwaitingTestOutcome.TryRemove test.Id
            let status = TestContext.CurrentContext.Result.Outcome.Status

            match hadDumps, status with
            | true, Interfaces.TestStatus.Failed ->
                for dump in dumps do
                    TestContext.Out.WriteLine dump
            | _ -> ()

        member __.Targets = ActionTargets.Test

[<assembly: DumpDebugInfoOnFailure>]
do ()

/// How long `Dispose` waits for a server to confirm `$/csharp/reset`; the server itself
/// waits up to 30s for a cancelled solution load to stop.
let private serverResetTimeout = TimeSpan.FromSeconds 45.0

/// One LSP session on `serverProcess`, which the caller (`Fixtures.fs`'s pool) owns: the
/// session attaches its own transport to the process, and `Dispose` ends the session with a
/// reset instead of killing the process. `releaseProcess` is invoked exactly once, from
/// `Dispose`, telling whether the reset succeeded — i.e. whether the process can serve
/// another session.
type LspTestClient(clientProfile: LspClientProfile, serverProcess: ServerProcess, releaseProcess: bool -> unit) =
    let client = MailboxProcessor.Start(clientEventLoop initialClientState)

    let mutable solutionDir: string option = None
    let mutable solutionLoaded: bool = false
    let mutable firstRequestDone: bool = false
    let mutable rpcTransportOpt: MailboxProcessor<JsonRpcTransportEvent> option = None

    let rpcTransport () =
        rpcTransportOpt
        |> Option.defaultWith (fun () -> failwith "rpcTransport not yet initialised")

    let notify method (p: JsonElement) =
        sendJsonRpcNotification (rpcTransport ()) method p |> Async.RunSynchronously

    let logMessage m msg =
        client.Post(EmitLogMessage(DateTime.Now, sprintf "ClientActorController.%s" m, msg))

    interface IDisposable with
        member this.Dispose() =
            // Take a server debug state snapshot before tearing the session down; it is
            // written to the test's output only if the test fails (see
            // `DumpDebugInfoOnFailure`). Disposals outside a test skip it.
            let debugModeEnabled =
                clientProfile.ServerConfig.debug
                |> Option.bind _.debugMode
                |> Option.defaultValue false

            let testId = TestContext.CurrentContext.Test.ID

            match debugModeEnabled, testId with
            | false, _
            | _, "" -> ()
            | true, testId ->
                // CurrentRepeatCount is 0-based; include it when > 0 so retried tests are
                // clearly labelled (attempt 2, attempt 3, …) without cluttering the common case.
                let attemptSuffix =
                    let n = TestContext.CurrentContext.CurrentRepeatCount
                    if n = 0 then "" else sprintf " attempt %d" (n + 1)

                let dump =
                    try
                        let debugInfo =
                            this.Request<JsonElement, DebugInfo option>("$/csharp/debugInfo", emptyObjectJE)

                        match debugInfo with
                        | Some info -> sprintf "[$/csharp/debugInfo%s] %s" attemptSuffix (serialize info |> string)
                        | None -> sprintf "[$/csharp/debugInfo%s] returned None" attemptSuffix
                    with ex ->
                        sprintf "[$/csharp/debugInfo%s] request failed: %s" attemptSuffix (string ex)

                debugInfoDumpsAwaitingTestOutcome
                    .GetOrAdd(testId, fun _ -> System.Collections.Concurrent.ConcurrentQueue())
                    .Enqueue
                    dump

            let reusable =
                match rpcTransportOpt with
                | Some transport ->
                    shutdownJsonRpcTransport transport |> Async.RunSynchronously
                    logMessage "Dispose" "resetting the server.."

                    let reset =
                        not serverProcess.HasExited
                        && TestRunStats.time "session: reset" (fun () -> serverProcess.Reset(serverResetTimeout))

                    logMessage "Dispose" (sprintf "reset: %b" reset)
                    reset
                | None -> not serverProcess.HasExited // never attached to: still bare

            serverProcess.SetStderrSink ignore

            // We don't care about cleanup when running under GitHub Actions C/I,
            // also Windows version of C/I would fail from time to time due to
            // another process locking the files on the temporary dir for some reason.
            let runningInGithubActions =
                System.Environment.GetEnvironmentVariable("GITHUB_ACTIONS")
                |> Option.ofObj
                |> Option.map (fun v -> v = "true")
                |> Option.defaultValue false

            match solutionDir, runningInGithubActions with
            | Some solutionDir, false ->
                logMessage "Dispose" (sprintf "Removing files on solution dir \"%s\".." solutionDir)
                deleteDirectory solutionDir
            | _ -> ()

            releaseProcess reusable

    member __.SolutionDir: string = solutionDir.Value

    member __.ServerProcess = serverProcess

    member this.LoadSolution
        (
            fixtureName: string,
            patchSolutionDir: string -> unit,
            initializeParamsUpdate: InitializeParams -> InitializeParams
        ) =
        let log = logMessage "LoadSolution"

        // solution can only be loaded once for LspTestClient instance
        if solutionLoaded then
            failwith "Solution has already been loaded for this LspTestClient!"

        solutionLoaded <- true

        // prepare temp dir and copy in solution contents
        let testAssemblyLocationDir =
            Assembly.GetExecutingAssembly().Location
            |> Path.GetDirectoryName
            |> nonNull "Path.GetDirectoryName(Assembly.GetExecutingAssembly().Location)"

        let sourceTestDataDir =
            Path.Combine(testAssemblyLocationDir, "..", "..", "..", "Fixtures", fixtureName)
            |> DirectoryInfo

        if not sourceTestDataDir.Exists then
            failwithf "LspTestClient.LoadSolution(): no such test data dir \"%s\"" sourceTestDataDir.FullName

        let tempSolutionDir = prepareTempTestDirFrom sourceTestDataDir
        let restoreInputs = snapshotRestoreInputs tempSolutionDir
        patchSolutionDir tempSolutionDir
        solutionDir <- Some tempSolutionDir

        // hand the copy the restore output of the fixture's template; if the patch changed
        // what it is restored from (e.g. the TFM or the SDK in global.json), of a template
        // patched the same way
        let patchedRestoreInputs = snapshotRestoreInputs tempSolutionDir

        let variant =
            match patchedRestoreInputs = restoreInputs with
            | true -> None
            | false ->
                patchedRestoreInputs
                |> Array.map (fun (file, text) -> Path.GetRelativePath(tempSolutionDir, file) + "\n" + text)
                |> String.concat "\n"
                |> Some

        match restoredFixtureTemplate sourceTestDataDir variant patchSolutionDir, variant with
        | Some templateDir, None ->
            copyRestoreOutput templateDir tempSolutionDir
            TestRunStats.increment "fixture: restore output copied from its template"
        | Some templateDir, Some _ ->
            copyRestoreOutput templateDir tempSolutionDir
            TestRunStats.increment "fixture: restore output copied from its patched template"
        | None, _ -> TestRunStats.increment "fixture: left unrestored (no template)"

        client.Post(
            UpdateState(fun s ->
                { s with
                    SetupTimestamp = DateTime.Now
                    ClientProfile = clientProfile
                    LoggingEnabled = clientProfile.LoggingEnabled
                    ProjectDir = solutionDir })
        )

        serverProcess.SessionCount <- serverProcess.SessionCount + 1

        log (sprintf "attaching to server process %d (session %d)" serverProcess.Id serverProcess.SessionCount)

        serverProcess.SetStderrSink(fun line -> client.Post(EmitLogMessage(DateTime.Now, "StdErr", line)))

        // a new transport on the process's pipes: we read from server's stdout (through the
        // process's frame reader, which outlives this session), write to server's stdin
        let transport =
            startJsonRpcTransport
                serverProcess.Reader
                serverProcess.Output
                (Some(makeRpcLogCallback client.Post))
                (configureRpcTransport clientProfile client.Post)

        rpcTransportOpt <- Some transport

        let initializeParams: InitializeParams =
            let rootUri = solutionDir.Value |> Uri |> string |> DocumentUri

            { RootPath = None
              RootUri = Some rootUri
              ProcessId = Process.GetCurrentProcess() |> _.Id |> int |> Some
              Capabilities = clientProfile.ClientCapabilities
              WorkDoneToken = None
              ClientInfo = None
              Locale = None
              InitializationOptions = None
              Trace = Some TraceValue.Verbose
              WorkspaceFolders = None }
            |> initializeParamsUpdate

        let initializeResult =
            let initStarted = Stopwatch.StartNew()

            let initResponse =
                sendJsonRpcCallWithTimeout
                    transport
                    "initialize"
                    ((serialize initializeParams).JsonElement)
                    (Some(TimeSpan.FromSeconds 15.0))
                |> Async.RunSynchronously

            TestRunStats.recordMs
                (if serverProcess.SessionCount = 1 then
                     "session: initialize (new process)"
                 else
                     "session: initialize (reused process)")
                initStarted.Elapsed.TotalMilliseconds

            match initResponse with
            | Ok result -> result |> LSPAny.fromJsonElement |> deserialize<InitializeResult>
            | Error error -> failwithf "initialize has failed with %s" (string error)

        client.Post(
            UpdateState(fun s ->
                { s with
                    ServerInfo = initializeResult.ServerInfo
                    ServerCapabilities = Some initializeResult.Capabilities })
        )

        log "OK, 'initialize' request complete"

        notify "initialized" emptyObjectJE

        log "OK, 'initialized' notification sent"

    /// Send only the LSP "shutdown" request and wait for its response.
    /// Use this together with SendExit when you need to observe the server
    /// state (e.g. workspace phase) between "shutdown" and "exit".
    member __.SendShutdown() =
        let transport = rpcTransport ()

        sendJsonRpcCallWithTimeout transport "shutdown" emptyObjectJE (Some(TimeSpan.FromSeconds 15.0))
        |> Async.RunSynchronously
        |> ignore

    /// Send only the LSP "exit" notification (no response expected).
    /// Must be called after SendShutdown.
    member __.SendExit() = notify "exit" emptyObjectJE

    member __.Shutdown() =
        let transport = rpcTransport ()

        let _ =
            sendJsonRpcCallWithTimeout transport "shutdown" emptyObjectJE (Some(TimeSpan.FromSeconds 15.0))
            |> Async.RunSynchronously

        notify "exit" emptyObjectJE

        shutdownJsonRpcTransport transport |> Async.RunSynchronously

    member __.GetState() =
        client.PostAndReply(fun rc -> GetState rc)

    /// Clears accumulated per-lease state (RPC log, push-diagnostics). Used by pooled
    /// fixtures (see `Fixtures.fs`) on check-in, so one test's RPC history/diagnostics
    /// don't leak into the next test that reuses this same warm instance.
    member __.ResetAccumulatedState() =
        client.Post(
            UpdateState(fun s ->
                { s with
                    RpcLog = []
                    PushDiagnostics = Map.empty })
        )

    member __.GetRpcLog() =
        client.PostAndReply(fun rc -> GetRpcLog rc)

    member __.GetProgressParams(token: ProgressToken) =
        client.PostAndReply(fun rc -> GetRpcLog rc)
        |> Seq.filter (fun m -> m.Source = Server)
        |> Seq.filter (fun m -> (Some m.Message |> jeStringProp "method") = Some "$/progress")
        |> Seq.map (fun m ->
            Some m.Message
            |> indexJE "params"
            |> Option.get
            |> LSPAny.fromJsonElement
            |> deserialize<ProgressParams>)
        |> Seq.filter (fun pp -> pp.Token = token)
        |> List.ofSeq

    member __.DumpRpcLog() =
        let rpcLog = client.PostAndReply(fun rc -> GetRpcLog rc)

        for m in rpcLog do
            logMessage "RpcLog" (sprintf "%s; %s" (string m.Source) (string m.Message))

    member __.ServerDidInvoke(rpcMethod: string) =
        let rpcLog = client.PostAndReply(fun rc -> GetRpcLog rc)

        rpcLog
        |> Seq.exists (fun m -> m.Source = Server && (Some m.Message |> jeStringProp "method") = Some rpcMethod)

    member __.ServerDidRespondTo(rpcMethod: string) =
        let rpcLog = client.PostAndReply(fun rc -> GetRpcLog rc)

        let invocation =
            rpcLog
            |> Seq.find (fun m -> m.Source = Client && (Some m.Message |> jeStringProp "method") = Some rpcMethod)

        rpcLog
        |> Seq.exists (fun m ->
            m.Source = Client
            && (Some m.Message |> indexJE "id" |> Option.map _.GetRawText()) = (Some invocation.Message
                                                                                |> indexJE "id"
                                                                                |> Option.map _.GetRawText())
            && (Some m.Message |> jeStringProp "method") = Some rpcMethod)

    member __.ClientDidSendNotification(rpcMethod: string) =
        let rpcLog = client.PostAndReply(fun rc -> GetRpcLog rc)

        rpcLog
        |> Seq.exists (fun m ->
            m.Source = Client
            && (Some m.Message |> jeStringProp "method") = Some rpcMethod
            && (Some m.Message |> indexJE "id") |> Option.isNone)

    member __.ServerMessageLogContains(pred: string -> bool) : bool =
        let rpcLog = client.PostAndReply(fun rc -> GetRpcLog rc)

        let containsPred m =
            let messageParams = Some m.Message |> indexJE "params"

            m.Source = Server
            && (Some m.Message |> jeStringProp "method") = Some "window/logMessage"
            && (pred (messageParams |> jeStringProp "message" |> Option.get))

        rpcLog |> Seq.exists containsPred

    member __.ServerProgressLogContains(pred: string -> bool) : bool =
        let containsPred m =
            let paramsValue = Some m.Message |> indexJE "params" |> indexJE "value"

            m.Source = Server
            && (Some m.Message |> jeStringProp "method") = Some "$/progress"
            && (pred (paramsValue |> jeStringProp "message" |> Option.get))

        let rpcLog = client.PostAndReply(fun rc -> GetRpcLog rc)
        rpcLog |> Seq.exists containsPred

    member self.GetDebugInfo() : DebugInfo =
        match self.Request<LSPAny, DebugInfo option>("$/csharp/debugInfo", LSPAny.fromJsonElement emptyObjectJE) with
        | Some s -> s
        | None ->
            failwith
                "$/csharp/debugInfo returned None — set ServerConfig.debug.debugMode = Some true in the client profile"

    member __.Notify<'Params>(method: string, ``params``: 'Params) : unit =
        notify method ((serialize ``params``).JsonElement)

    member __.Request<'Request, 'Response>(method: string, request: 'Request) : 'Response =
        // Generous: a request waits for the solution load, and a load restores fixtures that
        // haven't been, which on a busy CI runner can take most of 15s by itself. Genuine
        // hangs are caught by `dotnet test --blame-hang-timeout` instead.
        let send () =
            sendJsonRpcCallWithTimeout
                (rpcTransport ())
                method
                ((serialize request).JsonElement)
                (Some(TimeSpan.FromSeconds 60.0))
            |> Async.RunSynchronously

        // the first request of a session usually waits for the solution load
        let result =
            if firstRequestDone then
                TestRunStats.time ("request: " + method) send
            else
                firstRequestDone <- true
                TestRunStats.time "session: first request (solution load)" send

        match result with
        | Ok token -> token |> LSPAny.fromJsonElement |> deserialize<'Response>
        | Error err -> failwithf "request to method \"%s\" has failed with error: %s" method (string err)

    interface ILspRequestClient with
        member this.Request<'Request, 'Response>(method: string, request: 'Request) : 'Response =
            this.Request<'Request, 'Response>(method, request)

    member __.Open(filename: string) : LspDocumentHandle =
        let file = new LspDocumentHandle(rpcTransport (), solutionDir.Value, filename)
        file.OpenWithTextFromDisk()
        file

    member __.OpenWithText(filename: string, text: string) : LspDocumentHandle =
        let file = new LspDocumentHandle(rpcTransport (), solutionDir.Value, filename)
        file.OpenWithText(text)
        file

/// Run `dotnet <command> <args>` in <paramref name="dir"/>.  Returns (exitCode, stdout, stderr).
let private runDotnetCommand (command: string) (args: string) (dir: string) =
    // -nodeReuse:false / UseSharedCompilation=false: MSBuild worker nodes and
    // the shared compiler server outlive the build and inherit the redirected
    // stdout/stderr descriptors, so ReadToEndAsync never sees EOF even after
    // `dotnet build` itself has exited (observed in CI hang dumps as a thread
    // parked forever in Task.GetResultCore inside this function).
    let psi =
        ProcessStartInfo("dotnet", sprintf "%s -nodeReuse:false -p:UseSharedCompilation=false %s" command args)

    psi.WorkingDirectory <- dir
    psi.RedirectStandardOutput <- true
    psi.RedirectStandardError <- true
    psi.UseShellExecute <- false

    let proc =
        match Process.Start(psi) with
        | null -> failwithf "Failed to start dotnet %s process" command
        | p -> p

    use _ = proc
    // Read stdout/stderr asynchronously to prevent deadlocks when pipe buffers fill up.
    let stdoutTask = proc.StandardOutput.ReadToEndAsync()
    let stderrTask = proc.StandardError.ReadToEndAsync()

    let exited = proc.WaitForExit(120_000)

    if not exited then
        // Kill BEFORE reading the output tasks: reading first would block on
        // a hung build and the kill would never run.
        proc.Kill(entireProcessTree = true)
        proc.WaitForExit()

    // Belt and braces: even with the flags above, never block forever on a
    // pipe some straggler child may still hold open.
    let readOrGiveUp (t: Task<string>) =
        if t.Wait(30_000) then
            t.Result
        else
            "(build output unavailable: the pipe is still held open by a child process)"

    let stdout = readOrGiveUp stdoutTask
    let stderr = readOrGiveUp stderrTask

    if not exited then
        failwithf "dotnet %s timed out after 120 seconds\nstdout:\n%s\nstderr:\n%s" command stdout stderr

    proc.ExitCode, stdout, stderr

/// Run `dotnet build` in <paramref name="dir"/>.  Returns (exitCode, stdout, stderr).
let runDotnetBuild (dir: string) = runDotnetCommand "build" "" dir

/// Run `dotnet restore <args>` in <paramref name="dir"/>.  Returns (exitCode, stdout, stderr).
let runDotnetRestore (args: string) (dir: string) = runDotnetCommand "restore" args dir

module TextEdit =
    let normalizeNewText (s: TextEdit) =
        { s with
            NewText = s.NewText.ReplaceLineEndings("\n") }

let waitUntilOrTimeout (timeout: TimeSpan) (predicate: unit -> bool) (failureMessage: string) =
    let stopwatch = Stopwatch.StartNew()

    while not (predicate ()) && stopwatch.Elapsed < timeout do
        Thread.Sleep(50)

    if stopwatch.Elapsed >= timeout then
        Assert.Fail(failureMessage)

/// Wait for the workspace to reach the Configured phase, which it does once the
/// `initialized` handler has completed and the InitializedGate has fired.
let waitUntilWorkspaceConfigured (client: LspTestClient) =
    waitUntilOrTimeout
        (TimeSpan.FromSeconds 5.0)
        (fun () -> client.GetDebugInfo().workspace.phase = "Configured")
        "workspace never reached Configured after initialized"

let getWorkspaceDiagnosticsForUri (client: ILspRequestClient) uri =
    let diagnosticParams: WorkspaceDiagnosticParams =
        { WorkDoneToken = None
          PartialResultToken = None
          Identifier = None
          PreviousResultIds = Array.empty }

    let report: WorkspaceDiagnosticReport option =
        client.Request("workspace/diagnostic", diagnosticParams)

    let matchingDocDiagnosticItemsForUri
        (reportItem: Ionide.LanguageServerProtocol.Types.WorkspaceDocumentDiagnosticReport)
        =
        match reportItem with
        | U2.C2 _ -> failwith "'U2.C1' was expected"
        | U2.C1 fullReport ->
            if fullReport.Uri = uri then
                fullReport.Items |> List.ofArray
            else
                []

    match report with
    | None -> failwith "Some response from workspace/diagnostic was expected"
    | Some report -> report.Items |> Seq.collect matchingDocDiagnosticItemsForUri |> List.ofSeq
