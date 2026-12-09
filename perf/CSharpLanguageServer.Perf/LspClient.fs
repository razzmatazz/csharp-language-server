/// Minimal stdio LSP client used by the performance harness.
///
/// Speaks Content-Length framed JSON-RPC to a server process, answers the server->client
/// requests csharp-ls makes (workspace/configuration, progress creation, capability
/// registration, refreshes) and records $/progress and publishDiagnostics notifications
/// with timestamps.
module CSharpLanguageServer.Perf.LspClient

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.Text
open System.Text.Json.Nodes
open System.Threading
open System.Threading.Tasks

open CSharpLanguageServer.Perf.Json

/// Monotonic clock in seconds.
let now () =
    float (Stopwatch.GetTimestamp()) / float Stopwatch.Frequency

let pathToUri (path: string) = Uri(Path.GetFullPath path).AbsoluteUri

type LspError(method: string, error: JsonNode) =
    inherit
        Exception(
            sprintf
                "%s: %s %s"
                method
                (tryProp "code" error |> Option.map toCompact |> Option.defaultValue "")
                (tryProp "message" error |> Option.map toCompact |> Option.defaultValue "")
        )

    member _.Method = method
    member _.Error = error

type Pending() =
    member val Completed = TaskCompletionSource(TaskCreationOptions.RunContinuationsAsynchronously)
    member val Result: JsonNode = null with get, set
    member val Error: JsonNode = null with get, set
    member val DoneAt = 0.0 with get, set

type RequestHandle =
    { Id: int
      Pending: Pending
      Started: float }

type LspClient
    (serverCmd: string list, cwd: string, settings: JsonObject, stderrPath: string, env: (string * string) list) =
    let stderrFile = File.Create(stderrPath)

    let proc =
        let psi =
            ProcessStartInfo(
                List.head serverCmd,
                WorkingDirectory = cwd,
                RedirectStandardInput = true,
                RedirectStandardOutput = true,
                RedirectStandardError = true,
                UseShellExecute = false
            )

        for a in List.tail serverCmd do
            psi.ArgumentList.Add a

        for k, v in env do
            psi.Environment[k] <- v

        Process.Start psi

    let stdin = proc.StandardInput.BaseStream
    let stdout = new BufferedStream(proc.StandardOutput.BaseStream, 1 <<< 16)
    let stderrCopy = proc.StandardError.BaseStream.CopyToAsync(stderrFile)

    let writeLock = obj ()
    let pendingLock = obj ()
    let pending = Dictionary<int, Pending>()
    let mutable nextId = 1

    // progress: (t, token, value), guarded by progressLock, which is also the condition
    let progressLock = obj ()
    let progress = ResizeArray<float * string * JsonNode>()
    let progressTitles = Dictionary<string, string>()
    let publishedDiagnostics = ConcurrentDictionary<string, float * JsonNode>()
    let serverRequests = ConcurrentDictionary<string, int>()
    let mutable closed = false

    let send (msg: JsonObject) =
        let body = Encoding.UTF8.GetBytes(toCompact msg)

        let header =
            Encoding.ASCII.GetBytes(sprintf "Content-Length: %d\r\n\r\n" body.Length)

        lock writeLock (fun () ->
            stdin.Write(header, 0, header.Length)
            stdin.Write(body, 0, body.Length)
            stdin.Flush())

    let readLine () : string option =
        let sb = StringBuilder()
        let mutable fin = false
        let mutable eof = false

        while not fin do
            match stdout.ReadByte() with
            | -1 ->
                eof <- true
                fin <- true
            | 10 -> fin <- true
            | b -> sb.Append(char b) |> ignore

        if eof && sb.Length = 0 then
            None
        else
            Some(sb.ToString().Trim())

    let readMessage () : JsonNode option =
        let mutable length = None
        let mutable headersDone = false
        let mutable eof = false

        while not headersDone && not eof do
            match readLine () with
            | None -> eof <- true
            | Some "" -> headersDone <- true
            | Some line ->
                let i = line.IndexOf ':'

                if i > 0 && line.Substring(0, i).Trim().ToLowerInvariant() = "content-length" then
                    length <- Some(int (line.Substring(i + 1).Trim()))

        match eof, length with
        | false, Some len ->
            let buf = Array.zeroCreate<byte> len
            stdout.ReadExactly(buf, 0, len)
            Some(JsonNode.Parse(ReadOnlySpan buf))
        | _ -> None

    let notifyRaw (method: string) (prms: JsonNode) =
        send (jobj [ "jsonrpc", jstr "2.0"; "method", jstr method; "params", clone prms ])

    let onServerRequest (msg: JsonNode) =
        let method = getStr (msg["method"])
        serverRequests.AddOrUpdate(method, 1, (fun _ n -> n + 1)) |> ignore

        let result: JsonNode =
            if method = "workspace/configuration" then
                let items =
                    msg
                    |> tryProp "params"
                    |> Option.bind (tryProp "items")
                    |> Option.map (fun i -> i.AsArray() |> List.ofSeq)
                    |> Option.defaultValue []

                items
                |> List.map (fun i ->
                    let section = tryProp "section" i |> Option.map getStr |> Option.defaultValue ""

                    if settings.ContainsKey section then
                        clone settings[section]
                    else
                        null)
                |> jarr
                :> JsonNode
            else
                null

        send (jobj [ "jsonrpc", jstr "2.0"; "id", clone (msg["id"]); "result", result ])

    let onNotification (msg: JsonNode) (t: float) =
        let method = getStr (msg["method"])
        let prms = tryProp "params" msg |> Option.defaultValue (JsonObject())

        match method with
        | "$/progress" ->
            let token =
                tryProp "token" prms |> Option.map toCompact |> Option.defaultValue "null"

            let value = tryProp "value" prms |> Option.defaultValue (JsonObject())

            lock progressLock (fun () ->
                if tryProp "kind" value |> Option.map getStr = Some "begin" then
                    progressTitles[token] <- tryProp "title" value |> Option.map getStr |> Option.defaultValue ""

                progress.Add((t, token, value))
                Monitor.PulseAll progressLock)
        | "textDocument/publishDiagnostics" ->
            let uri = tryProp "uri" prms |> Option.map getStr |> Option.defaultValue ""

            let diags =
                tryProp "diagnostics" prms |> Option.defaultValue (JsonArray() :> JsonNode)

            publishedDiagnostics[uri] <- (t, diags)
        | _ -> ()

    let readLoop () =
        let mutable fin = false

        while not fin do
            let msg =
                try
                    readMessage ()
                with _ ->
                    None

            match msg with
            | None -> fin <- true
            | Some msg ->
                let t = now ()
                let hasId = (tryProp "id" msg).IsSome
                let hasMethod = (tryProp "method" msg).IsSome

                if hasId && not hasMethod then
                    let id = msg["id"].GetValue<int>()

                    let p =
                        lock pendingLock (fun () ->
                            match pending.TryGetValue id with
                            | true, p ->
                                pending.Remove id |> ignore
                                Some p
                            | _ -> None)

                    match p with
                    | Some p ->
                        p.Result <- tryProp "result" msg |> Option.toObj
                        p.Error <- tryProp "error" msg |> Option.toObj
                        p.DoneAt <- t
                        p.Completed.TrySetResult() |> ignore
                    | None -> ()
                elif hasMethod && hasId then
                    onServerRequest msg
                elif hasMethod then
                    onNotification msg t

        closed <- true

        lock pendingLock (fun () ->
            for p in pending.Values do
                p.Error <- jobj [ "code", jint -1; "message", jstr "server closed the connection" ]
                p.DoneAt <- now ()
                p.Completed.TrySetResult() |> ignore

            pending.Clear())

        lock progressLock (fun () -> Monitor.PulseAll progressLock)

    let reader = Thread(readLoop, Name = "lsp-reader", IsBackground = true)
    do reader.Start()

    member _.Pid = proc.Id
    member _.Process = proc
    member _.Closed = closed
    member _.ServerRequests = serverRequests
    member _.PublishedDiagnostics = publishedDiagnostics

    member _.Notify(method: string, prms: JsonNode) = notifyRaw method prms

    member _.RequestAsync(method: string, prms: JsonNode) : RequestHandle =
        let p = Pending()

        let id =
            lock pendingLock (fun () ->
                let id = nextId
                nextId <- nextId + 1
                pending[id] <- p
                id)

        let started = now ()

        send (
            jobj
                [ "jsonrpc", jstr "2.0"
                  "id", jint id
                  "method", jstr method
                  "params", clone prms ]
        )

        { Id = id
          Pending = p
          Started = started }

    /// Wait for a request sent with RequestAsync. Returns (result, latency ms).
    member this.Wait(method: string, handle: RequestHandle, timeoutSec: float) : JsonNode * float =
        if not (handle.Pending.Completed.Task.Wait(TimeSpan.FromSeconds timeoutSec)) then
            this.Notify("$/cancelRequest", jobj [ "id", jint handle.Id ])
            raise (TimeoutException(sprintf "%s timed out after %.0fs" method timeoutSec))

        if not (isNull handle.Pending.Error) then
            raise (LspError(method, handle.Pending.Error))

        handle.Pending.Result, (handle.Pending.DoneAt - handle.Started) * 1000.0

    /// Send a request and wait. Returns (result, latency ms).
    member this.Request(method: string, prms: JsonNode, ?timeoutSec: float) =
        this.Wait(method, this.RequestAsync(method, prms), defaultArg timeoutSec 300.0)

    /// Wait until a progress token whose title starts with titlePrefix ends after `since`.
    member _.WaitProgressEnd(titlePrefix: string, since: float, timeoutSec: float) : float option =
        let deadline = now () + timeoutSec

        lock progressLock (fun () ->
            let find () =
                progress
                |> Seq.tryFind (fun (t, token, value) ->
                    t >= since
                    && tryProp "kind" value |> Option.map getStr = Some "end"
                    && (match progressTitles.TryGetValue token with
                        | true, title -> title.StartsWith(titlePrefix, StringComparison.Ordinal)
                        | _ -> false))
                |> Option.map (fun (t, _, _) -> t)

            let mutable result = find ()
            let mutable remaining = deadline - now ()

            while result.IsNone && remaining > 0.0 && not closed do
                Monitor.Wait(progressLock, TimeSpan.FromSeconds remaining) |> ignore
                result <- find ()
                remaining <- deadline - now ()

            result)

    member this.Shutdown(?timeoutSec: float) =
        let timeoutSec = defaultArg timeoutSec 20.0

        try
            if not closed then
                this.Request("shutdown", null, timeoutSec) |> ignore
                this.Notify("exit", null)
        with _ ->
            ()

        if not (proc.WaitForExit(TimeSpan.FromSeconds timeoutSec)) then
            proc.Kill(true)
            proc.WaitForExit()

        try
            stderrCopy.Wait(TimeSpan.FromSeconds 5.0) |> ignore
        with _ ->
            ()

        stderrFile.Dispose()
