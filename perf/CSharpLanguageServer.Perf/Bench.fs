/// Starting a server session and the `run` command.
module CSharpLanguageServer.Perf.Bench

open System
open System.IO
open System.Text.Json.Nodes

open CSharpLanguageServer.Perf.Json
open CSharpLanguageServer.Perf.LspClient
open CSharpLanguageServer.Perf.Scenarios

let serverCommand (server: string) (solution: string) : string list =
    let p = Path.GetFullPath server

    let p =
        if Directory.Exists p then
            Path.Combine(p, "CSharpLanguageServer")
        else
            p

    let args = [ "-s"; solution; "-l"; "warning" ]

    if Path.GetExtension p = ".dll" then
        "dotnet" :: p :: args
    else
        p :: args

let clientCapabilities () : JsonNode =
    JsonNode.Parse
        """
        {
          "workspace": {
            "configuration": true,
            "workspaceFolders": true,
            "diagnostics": { "refreshSupport": false },
            "symbol": {},
            "semanticTokens": { "refreshSupport": false },
            "inlayHint": { "refreshSupport": false }
          },
          "textDocument": {
            "synchronization": { "didSave": true },
            "completion": {
              "completionItem": {
                "snippetSupport": true,
                "documentationFormat": ["markdown", "plaintext"],
                "resolveSupport": { "properties": ["documentation", "detail", "additionalTextEdits"] },
                "labelDetailsSupport": true
              },
              "contextSupport": true
            },
            "hover": { "contentFormat": ["markdown", "plaintext"] },
            "signatureHelp": { "signatureInformation": { "documentationFormat": ["markdown", "plaintext"] } },
            "documentSymbol": { "hierarchicalDocumentSymbolSupport": true },
            "semanticTokens": {
              "requests": { "full": { "delta": false }, "range": true },
              "tokenTypes": [],
              "tokenModifiers": [],
              "formats": ["relative"]
            },
            "inlayHint": {},
            "codeLens": {},
            "foldingRange": {},
            "diagnostic": { "relatedDocumentSupport": false },
            "publishDiagnostics": {}
          },
          "window": { "workDoneProgress": true }
        }
        """

let private roundMs (seconds: float) = Math.Round(seconds * 1000.0, 1)

/// Start a server, initialize it, and do what an editor does on start-up: open a file and
/// pull its diagnostics. csharp-ls loads the solution lazily, on the first request that needs
/// it. Returns the session and the start-up timings.
let startSession (server: string) (workload: JsonNode) (analyzers: bool) (logPath: string) : Session * JsonObject =
    let root = getStr (workload["root"])

    let settings =
        jobj
            [ "csharp",
              node
                  {| analyzersEnabled = analyzers
                     debug = {| holdWorkspaceDiagnosticPolls = false |} |} ]

    let env =
        [ "MSBUILDDISABLENODEREUSE", "1"
          "DOTNET_CLI_TELEMETRY_OPTOUT", "1"
          "DOTNET_NOLOGO", "1" ]

    let t0 = now ()

    let client =
        LspClient(serverCommand server (getStr (workload["solution"])), root, settings, logPath, env)

    let rootUri = pathToUri root

    let _, initMs =
        client.Request(
            "initialize",
            jobj
                [ "processId", jint Environment.ProcessId
                  "rootUri", jstr rootUri
                  "capabilities", clientCapabilities ()
                  "initializationOptions", clone settings
                  "workspaceFolders",
                  node
                      [| {| uri = rootUri
                            name = Path.GetFileName(Path.TrimEndingDirectorySeparator root) |} |] ],
            120.0
        )

    let initializedAt = now ()
    client.Notify("initialized", JsonObject())
    let session = Session(client, root, workload)
    let doc = session.Open(getStr (workload["typing"]["file"]))

    client.Request("textDocument/diagnostic", node {| textDocument = {| uri = doc.Uri |} |}, 900.0)
    |> ignore

    let firstDiagAt = now ()
    let loadedAt = client.WaitProgressEnd("Loading", initializedAt, 5.0)

    let setup =
        jobj
            [ "spawn_to_initialized_ms", jnum (roundMs (initializedAt - t0))
              "initialize_ms", jnum (Math.Round(initMs, 1))
              "solution_load_ms",
              (match loadedAt with
               | Some t -> jnum (roundMs (t - initializedAt))
               | None -> null)
              "first_diagnostic_ms", jnum (roundMs (firstDiagAt - initializedAt)) ]

    session, setup

let private opsToJson (ops: Collections.Generic.Dictionary<string, ResizeArray<float>>) : JsonNode =
    jobj [ for KeyValue(k, v) in ops -> k, (v |> Seq.map jnum |> jarr :> JsonNode) ]

let private errorsToJson (errors: Collections.Generic.Dictionary<string, int>) : JsonNode =
    jobj [ for KeyValue(k, v) in errors -> k, jint v ]

let latenciesJson (setup: JsonNode) (r: Recorder) : JsonNode =
    jobj
        [ "setup", setup
          "ops", opsToJson r.Ops
          "errors", errorsToJson r.Errors
          "slow", jarr (Seq.map clone r.Slow) ]

let runOnce (serverName: string) (server: string) (sc: Scenario) (workload: JsonNode) (rep: int) (logs: string) =
    let logPath =
        Path.Combine(logs, sprintf "%s-%s-%d.stderr.log" sc.Name serverName rep)

    let session, setup = startSession server workload sc.Analyzers logPath
    let client = session.Client

    try
        let t = now ()
        sc.Setup session
        setup["scenario_setup_ms"] <- jnum (roundMs (now () - t))
        let setupOps = opsToJson session.Rec.Ops
        session.Rec <- Recorder()
        let cpuServer0, cpuTree0 = ProcStats.treeCpu client.Pid
        let t = now ()

        for i in 0 .. sc.Iterations - 1 do
            session.Rec.Prefix <- if i = 0 && sc.Iterations > 1 then "first:" else ""
            sc.Measure session

        let wallMs = roundMs (now () - t)
        let cpuServer1, cpuTree1 = ProcStats.treeCpu client.Pid
        let peakRss, rss = ProcStats.memMb client.Pid
        let _, setupCpuTree = ProcStats.treeCpu client.Pid

        jobj
            [ "scenario", jstr sc.Name
              "server", jstr serverName
              "rep", jint rep
              "setup", setup
              "setup_ops", setupOps
              "measured_wall_ms", jnum wallMs
              "measured_cpu_ms", jnum (roundMs (cpuTree1 - cpuTree0))
              "measured_cpu_server_ms", jnum (roundMs (cpuServer1 - cpuServer0))
              "total_cpu_tree_ms", jnum (roundMs setupCpuTree)
              "peak_rss_mb", jnum peakRss
              "rss_mb", jnum rss
              "ops", opsToJson session.Rec.Ops
              "errors", errorsToJson session.Rec.Errors
              "slow", jarr (Seq.map clone session.Rec.Slow)
              "digests", jobj [ for op, d in session.Rec.Digests() -> op, jstr d ]
              "server_requests", jobj [ for KeyValue(k, v) in client.ServerRequests -> k, jint v ]
              "exit_code",
              (if client.Process.HasExited then
                   jint client.Process.ExitCode
               else
                   null) ]
    finally
        client.Shutdown()

let readWorkload (path: string) = JsonNode.Parse(File.ReadAllText path)

let cmdRun
    (workloadPath: string)
    (servers: (string * string) list)
    (scenarioNames: string list)
    (reps: int)
    (out: string)
    (append: bool)
    =
    let workload = readWorkload workloadPath

    let scenarios =
        scenarioNames
        |> List.map (fun n ->
            match tryFind n with
            | Some sc -> sc
            | None ->
                failwithf "unknown scenario %s; known: %s" n (all |> List.map (fun s -> s.Name) |> String.concat ", "))

    let out = Path.GetFullPath out

    let logs =
        Path.Combine(Path.GetDirectoryName out, Path.GetFileNameWithoutExtension out + "-logs")

    Directory.CreateDirectory logs |> ignore

    let results =
        if append && File.Exists out then
            JsonNode.Parse(File.ReadAllText out).AsObject()
        else
            jobj [ "runs", JsonArray() ]

    results["workload"] <- tryProp "name" workload |> Option.map clone |> Option.toObj
    results["servers"] <- jobj [ for name, path in servers -> name, jstr path ]
    let runs = results["runs"].AsArray()

    for rep in 0 .. reps - 1 do
        for sc in scenarios do
            // ABBA ordering so slow drift (thermal, page cache) hits both builds alike
            let order = if rep % 2 = 0 then servers else List.rev servers

            for name, path in order do
                let t = now ()

                let run =
                    try
                        runOnce name path sc workload rep logs
                    with exn ->
                        // keep going; record the failure
                        jobj
                            [ "scenario", jstr sc.Name
                              "server", jstr name
                              "rep", jint rep
                              "failed", jstr (exn.GetType().Name + ": " + exn.Message) ]

                runs.Add run
                File.WriteAllText(out, toIndented results)

                let status =
                    match tryProp "failed" run with
                    | Some f -> getStr f
                    | None ->
                        let errors =
                            run["errors"].AsObject() |> Seq.sumBy (fun kv -> kv.Value.GetValue<int>())

                        sprintf
                            "wall %.0f ms, cpu %.0f ms, load %s ms, errors %d"
                            (getFloat (run["measured_wall_ms"]))
                            (getFloat (run["measured_cpu_ms"]))
                            (toCompact (run["setup"]["solution_load_ms"]))
                            errors

                printfn "[rep %d] %-32s %-10s %6.1fs  %s" rep sc.Name name (now () - t) status
