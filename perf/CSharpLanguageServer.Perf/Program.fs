/// csharp-ls performance harness.
///
///   run      Run scenarios against one or more server builds (A/B interleaved) and write
///            every run's measurements to a JSON file.
///   compare  Compare two builds from a results file: medians, change, confidence interval,
///            Mann-Whitney p-value, and whether the responses matched.
///   profile  Run one scenario in a loop while `perfectionist attach` captures a trace, then
///            write perfectionist's analyses next to the trace.
///   analyze  Rerun perfectionist's analyses on a profile directory's trace.
///
/// See perf/README.md.
module CSharpLanguageServer.Perf.Program

open System

open Argu

open CSharpLanguageServer.Perf

let private scenarioNames =
    Scenarios.all |> List.map (fun s -> s.Name) |> String.concat ","

type RunArgs =
    | [<Mandatory; Unique>] Workload of path: string
    | [<Mandatory>] Server of spec: string
    | [<Unique>] Scenarios of names: string
    | [<Unique>] Reps of count: int
    | [<Mandatory; Unique>] Out of path: string
    | Append

    interface IArgParserTemplate with
        member s.Usage =
            match s with
            | Workload _ -> "workload JSON file"
            | Server _ -> "NAME=PATH to the server build output dir or binary; repeat for each build"
            | Scenarios _ -> "comma-separated scenarios; default all: " + scenarioNames
            | Reps _ -> "runs per build and scenario; default 5"
            | Out _ -> "results JSON file"
            | Append -> "add runs to an existing results file"

type CompareArgs =
    | [<MainCommand; ExactlyOnce>] Results of path: string
    | [<Mandatory; Unique>] Base of name: string
    | [<Mandatory; Unique>] Cand of name: string
    | [<Unique>] Alpha of p: float
    | [<Unique>] Min_Change of percent: float
    | [<Unique>] Out of path: string

    interface IArgParserTemplate with
        member s.Usage =
            match s with
            | Results _ -> "results JSON file written by `run`"
            | Base _ -> "baseline build name"
            | Cand _ -> "candidate build name"
            | Alpha _ -> "significance level; default 0.05"
            | Min_Change _ -> "ignore changes smaller than this percentage; default 3"
            | Out _ -> "also write the markdown report to this file"

type ProfileArgs =
    | [<Mandatory; Unique>] Workload of path: string
    | [<Mandatory; Unique>] Server of path: string
    | [<Mandatory; Unique>] Scenario of name: string
    | [<Unique>] Duration of seconds: int
    | [<Mandatory; Unique>] Out of dir: string

    interface IArgParserTemplate with
        member s.Usage =
            match s with
            | Workload _ -> "workload JSON file"
            | Server _ -> "server build output dir or binary"
            | Scenario _ -> "one of: " + scenarioNames
            | Duration _ -> "capture length in seconds; default 30"
            | Out _ -> "output directory for the trace and analyses"

type AnalyzeArgs =
    | [<MainCommand; ExactlyOnce>] Dir of dir: string

    interface IArgParserTemplate with
        member s.Usage =
            match s with
            | Dir _ -> "profile directory containing trace.nettrace"

type PerfArgs =
    | [<CliPrefix(CliPrefix.None)>] Run of ParseResults<RunArgs>
    | [<CliPrefix(CliPrefix.None)>] Compare of ParseResults<CompareArgs>
    | [<CliPrefix(CliPrefix.None)>] Profile of ParseResults<ProfileArgs>
    | [<CliPrefix(CliPrefix.None)>] Analyze of ParseResults<AnalyzeArgs>

    interface IArgParserTemplate with
        member s.Usage =
            match s with
            | Run _ -> "measure scenarios against server builds"
            | Compare _ -> "compare two builds in a results file"
            | Profile _ -> "capture a perfectionist trace of one scenario"
            | Analyze _ -> "rerun perfectionist's analyses on a profile directory's trace"

let private parseServer (spec: string) =
    match spec.IndexOf '=' with
    | -1 -> failwithf "--server expects NAME=PATH, got %s" spec
    | i -> spec.Substring(0, i), spec.Substring(i + 1)

[<EntryPoint>]
let main argv =
    let parser =
        ArgumentParser.Create<PerfArgs>(programName = "csharp-ls-perf", errorHandler = ProcessExiter())

    let args = parser.ParseCommandLine argv

    try
        match args.GetSubCommand() with
        | Run r ->
            let scenarios =
                r.TryGetResult RunArgs.Scenarios
                |> Option.map (fun s -> s.Split(',', StringSplitOptions.RemoveEmptyEntries) |> List.ofArray)
                |> Option.defaultValue (Scenarios.all |> List.map (fun s -> s.Name))

            Bench.cmdRun
                (r.GetResult RunArgs.Workload)
                (r.GetResults RunArgs.Server |> List.map parseServer)
                scenarios
                (r.GetResult(RunArgs.Reps, 5))
                (r.GetResult RunArgs.Out)
                (r.Contains RunArgs.Append)
        | Compare c ->
            Compare.cmdCompare
                (c.GetResult Results)
                (c.GetResult Base)
                (c.GetResult Cand)
                (c.GetResult(Alpha, 0.05))
                (c.GetResult(Min_Change, 3.0))
                (c.TryGetResult CompareArgs.Out)
        | Profile p ->
            let name = p.GetResult Scenario

            let sc =
                match Scenarios.tryFind name with
                | Some sc -> sc
                | None -> failwithf "unknown scenario %s; known: %s" name scenarioNames

            Profile.cmdProfile
                (p.GetResult ProfileArgs.Workload)
                (p.GetResult ProfileArgs.Server)
                sc
                (p.GetResult(Duration, 30))
                (p.GetResult ProfileArgs.Out)
        | Analyze a -> Profile.analyze (a.GetResult Dir)

        0
    with exn ->
        eprintfn "%s" exn.Message
        1
