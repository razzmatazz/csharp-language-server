/// The `profile` and `analyze` commands: run one scenario in a loop while
/// `perfectionist attach` captures a trace, then write perfectionist's analyses next to it.
module CSharpLanguageServer.Perf.Profile

open System
open System.Diagnostics
open System.IO
open System.Threading
open System.Threading.Tasks

open CSharpLanguageServer.Perf.Json
open CSharpLanguageServer.Perf.Scenarios
open CSharpLanguageServer.Perf.Bench

let analyses =
    [ "hotspots", [ "hotspots"; "--limit"; "60"; "--no-user-code-only" ]
      "hotspots-user", [ "hotspots"; "--limit"; "60"; "--source-namespace"; "CSharpLanguageServer" ]
      "allocations", [ "allocations"; "--limit"; "60"; "--no-user-code-only" ]
      "allocations-by-stack", [ "allocations"; "--limit"; "60"; "--by"; "stack"; "--no-user-code-only" ]
      "gc", [ "gc"; "--limit"; "100" ]
      "contention", [ "contention"; "--limit"; "40"; "--no-user-code-only" ]
      "exceptions", [ "exceptions"; "--limit"; "40" ]
      "blocking", [ "blocking"; "--limit"; "40"; "--no-user-code-only" ]
      "async", [ "async"; "--limit"; "40"; "--no-user-code-only" ]
      "report", [ "report" ] ]

let private startPerfectionist (args: string list) (redirect: bool) =
    let psi =
        ProcessStartInfo(
            "perfectionist",
            UseShellExecute = false,
            RedirectStandardOutput = redirect,
            RedirectStandardError = redirect
        )

    for a in args do
        psi.ArgumentList.Add a

    Process.Start psi

let private attach (pid: int) (duration: int) (trace: string) =
    startPerfectionist [ "attach"; string pid; "-d"; sprintf "%ds" duration; "-o"; trace ] false

let analyze (out: string) =
    let trace = Path.Combine(out, "trace.nettrace")

    for name, argv in analyses do
        for fmt in [ "json"; "md" ] do
            use p = startPerfectionist (argv @ [ trace; "--format"; fmt ]) true
            let stderr = p.StandardError.ReadToEndAsync()
            let stdout = p.StandardOutput.ReadToEnd()
            p.WaitForExit()
            let stderr = stderr.Result

            if p.ExitCode <> 0 then
                let firstLines =
                    stderr.Trim().Split('\n') |> Array.truncate 2 |> String.concat " | "

                printfn "perfectionist %s failed (%d): %s" name p.ExitCode firstLines

            File.WriteAllText(
                Path.Combine(out, sprintf "%s.%s" name fmt),
                if p.ExitCode = 0 then stdout else stdout + stderr
            )

    printfn "trace and analyses in %s" out

let cmdProfile (workloadPath: string) (server: string) (sc: Scenario) (duration: int) (out: string) =
    let workload = readWorkload workloadPath
    Directory.CreateDirectory out |> ignore
    let trace = Path.Combine(out, "trace.nettrace")
    let logPath = Path.Combine(out, "server.stderr.log")

    let session, setup, attached =
        if sc.Name = "load" then
            // capture from process start: attach as soon as the server process exists
            let start = Task.Run(fun () -> startSession server workload sc.Analyzers logPath)
            let mutable procs = []

            while procs.IsEmpty && not start.IsCompleted do
                Thread.Sleep 50
                procs <- ProcStats.childrenOf Environment.ProcessId

            let attached =
                match procs with
                | pid :: _ -> Some(attach pid duration trace)
                | [] -> None

            let session, setup = start.Result
            sc.Setup session
            attached |> Option.iter (fun p -> p.WaitForExit())
            session, setup, attached
        else
            let session, setup = startSession server workload sc.Analyzers logPath
            sc.Setup session
            printfn "setup done: %s; attaching for %ds" (toCompact setup) duration
            let p = attach session.Client.Pid duration trace
            Thread.Sleep 2000 // let the EventPipe session start before driving load
            let mutable rounds = 0

            while not p.HasExited do
                session.Rec.Prefix <- ""
                sc.Measure session
                rounds <- rounds + 1

            printfn "scenario rounds captured: %d" rounds
            session, setup, Some p

    File.WriteAllText(Path.Combine(out, "latencies.json"), toIndented (latenciesJson setup session.Rec))
    session.Client.Shutdown()

    match attached with
    | Some p when p.ExitCode = 0 && File.Exists trace -> analyze out
    | Some p -> failwithf "perfectionist attach failed (%d)" p.ExitCode
    | None -> failwith "perfectionist attach failed (server process not found)"
