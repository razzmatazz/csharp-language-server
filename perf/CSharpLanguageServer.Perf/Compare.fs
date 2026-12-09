/// The `compare` command: medians, change, bootstrap interval, Mann-Whitney p-value, and
/// whether the responses matched.
module CSharpLanguageServer.Perf.Compare

open System
open System.Globalization
open System.IO
open System.Text.Json.Nodes

open CSharpLanguageServer.Perf.Json

let median (values: float list) =
    let s = List.sort values |> Array.ofList
    let n = s.Length

    if n = 0 then nan
    elif n % 2 = 1 then s[n / 2]
    else (s[n / 2 - 1] + s[n / 2]) / 2.0

let p95 (values: float list) =
    let s = List.sort values |> Array.ofList
    s[min (s.Length - 1) (int (Math.Round(0.95 * float (s.Length - 1), MidpointRounding.ToEven)))]

let private uStat (x: float list) (y: float list) =
    List.sum
        [ for xi in x do
              for yi in y ->
                  if xi > yi then 1.0
                  elif xi = yi then 0.5
                  else 0.0 ]

/// Standard normal CDF, via the Abramowitz-Stegun 7.1.26 approximation of erf.
let private normalCdf (z: float) =
    let erf (x: float) =
        let t = 1.0 / (1.0 + 0.3275911 * abs x)

        let y =
            1.0
            - (((((1.061405429 * t - 1.453152027) * t) + 1.421413741) * t - 0.284496736) * t
               + 0.254829592)
              * t
              * exp (-x * x)

        if x >= 0.0 then y else -y

    0.5 * (1.0 + erf (z / sqrt 2.0))

/// k-element index combinations of 0..n-1, in lexicographic order.
let rec private combinations (k: int) (items: int list) : int list list =
    match k, items with
    | 0, _ -> [ [] ]
    | _, [] -> []
    | k, x :: rest -> (combinations (k - 1) rest |> List.map (fun c -> x :: c)) @ combinations k rest

/// Two-sided Mann-Whitney U p-value; exact by enumeration for small samples.
let mannWhitneyP (a: float list) (b: float list) =
    let n1, n2 = a.Length, b.Length

    if n1 = 0 || n2 = 0 then
        1.0
    else
        let u = uStat a b
        let meanU = float (n1 * n2) / 2.0
        let pooled = Array.ofList (a @ b)

        if n1 + n2 <= 16 then
            let all = combinations n1 [ 0 .. n1 + n2 - 1 ]

            let extreme =
                all
                |> List.filter (fun idx ->
                    let chosen = set idx
                    let x = idx |> List.map (fun i -> pooled[i])

                    let y =
                        [ 0 .. n1 + n2 - 1 ]
                        |> List.filter (fun i -> not (chosen.Contains i))
                        |> List.map (fun i -> pooled[i])

                    abs (uStat x y - meanU) >= abs (u - meanU) - 1e-9)
                |> List.length

            float extreme / float all.Length
        else
            let sd = sqrt (float (n1 * n2 * (n1 + n2 + 1)) / 12.0)
            let z = (abs (u - meanU) - 0.5) / sd
            2.0 * (1.0 - normalCdf z)

let bootstrapRatioCi (a: float list) (b: float list) =
    let rng = Random(1234)
    let aa, ba = Array.ofList a, Array.ofList b

    let resample (xs: float[]) =
        List.init xs.Length (fun _ -> xs[rng.Next xs.Length])

    let ratios =
        [ for _ in 1..4000 do
              let ma = median (resample aa)
              let mb = median (resample ba)

              if ma > 0.0 then
                  yield mb / ma ]
        |> List.sort
        |> Array.ofList

    if ratios.Length = 0 then
        nan, nan
    else
        ratios[int (0.025 * float ratios.Length)], ratios[int (0.975 * float ratios.Length) - 1]

let private floats (n: JsonNode) =
    n.AsArray() |> Seq.map getFloat |> List.ofSeq

/// Flatten one run into named metrics (lower is better for all of them).
let runMetrics (run: JsonNode) : (string * float) list =
    [ yield "measured wall ms", getFloat (run["measured_wall_ms"])
      yield "measured cpu ms (process tree)", getFloat (run["measured_cpu_ms"])
      yield "peak rss mb", getFloat (run["peak_rss_mb"])

      for key in [ "solution_load_ms"; "first_diagnostic_ms" ] do
          match tryProp key run["setup"] with
          | Some v -> yield sprintf "setup: %s" key, getFloat v
          | None -> ()

      match tryProp "setup_ops" run with
      | Some ops ->
          for KeyValue(op, values) in props ops do
              yield sprintf "setup: %s ms" op, median (floats values)
      | None -> ()

      for KeyValue(op, values) in props (run["ops"]) do
          if not (op.EndsWith ":reports") then
              let values = floats values
              yield sprintf "%s p50" op, median values

              if values.Length >= 5 then
                  yield sprintf "%s p95" op, p95 values ]

let private fmtN1 (x: float) =
    x.ToString("N1", CultureInfo.InvariantCulture)

let private fmtF (digits: int) (x: float) =
    x.ToString("F" + string digits, CultureInfo.InvariantCulture)

let private errorCount (run: JsonNode) =
    props (run["errors"]) |> Seq.sumBy (fun kv -> kv.Value.GetValue<int>())

let private digestKey (run: JsonNode) =
    props (run["digests"])
    |> Seq.map (fun kv -> kv.Key + "=" + getStr kv.Value)
    |> Seq.sort
    |> String.concat ";"

let private digestOf (op: string) (run: JsonNode) =
    tryProp op run["digests"] |> Option.map getStr

let cmdCompare
    (resultsPath: string)
    (baseName: string)
    (candName: string)
    (alpha: float)
    (minChange: float)
    (out: string option)
    =
    let results = JsonNode.Parse(File.ReadAllText resultsPath)
    let allRuns = results["runs"].AsArray() |> List.ofSeq
    let isFailed r = (tryProp "failed" r).IsSome
    let runs = allRuns |> List.filter (isFailed >> not)
    let failed = allRuns |> List.filter isFailed
    let lines = ResizeArray<string>([ sprintf "# %s vs %s" baseName candName; "" ])

    if not failed.IsEmpty then
        failed
        |> List.map (fun r ->
            sprintf
                "%s/%s#%s: %s"
                (getStr (r["scenario"]))
                (getStr (r["server"]))
                (toCompact (r["rep"]))
                (getStr (r["failed"])))
        |> String.concat "; "
        |> sprintf "**%d failed runs:** %s" failed.Length
        |> lines.Add

        lines.Add ""

    let mutable better = 0
    let mutable worse = 0

    for sc in runs |> List.map (fun r -> getStr (r["scenario"])) |> List.distinct do
        let ofServer name =
            runs
            |> List.filter (fun r -> getStr (r["scenario"]) = sc && getStr (r["server"]) = name)

        let aRuns, bRuns = ofServer baseName, ofServer candName

        if not aRuns.IsEmpty && not bRuns.IsEmpty then
            lines.Add(sprintf "## %s  (n=%d vs %d)" sc aRuns.Length bRuns.Length)
            lines.Add ""
            let aDig = aRuns |> List.map digestKey |> set
            let bDig = bRuns |> List.map digestKey |> set

            if aDig <> bDig then
                let both = aRuns @ bRuns

                let ops =
                    both
                    |> List.collect (fun r -> props (r["digests"]) |> Seq.map (fun kv -> kv.Key) |> List.ofSeq)
                    |> List.distinct
                    |> List.filter (fun op -> (both |> List.map (digestOf op) |> List.distinct).Length > 1)
                    |> List.sort

                let sameWithin = aDig.Count = 1 && bDig.Count = 1

                lines.Add(
                    sprintf
                        "**Responses differ** (%s): %s"
                        (if sameWithin then
                             "deterministic within each build"
                         else
                             "also vary between runs of one build")
                        (String.concat ", " ops)
                )

                lines.Add ""

            let errsA = aRuns |> List.sumBy errorCount
            let errsB = bRuns |> List.sumBy errorCount

            if errsA > 0 || errsB > 0 then
                lines.Add(sprintf "Errors: %s %d, %s %d" baseName errsA candName errsB)
                lines.Add ""

            lines.Add(
                sprintf "| metric | %s median | %s median | change | 95%% CI of ratio | p | verdict |" baseName candName
            )

            lines.Add "|---|---:|---:|---:|---|---:|---|"
            let aMetrics = aRuns |> List.map (runMetrics >> Map.ofList)
            let bMetrics = bRuns |> List.map (runMetrics >> Map.ofList)

            let names = aRuns |> List.collect (runMetrics >> List.map fst) |> List.distinct

            for name in names do
                let a = aMetrics |> List.choose (Map.tryFind name)
                let b = bMetrics |> List.choose (Map.tryFind name)

                if not a.IsEmpty && not b.IsEmpty then
                    let ma, mb = median a, median b
                    let change = if ma <> 0.0 then (mb / ma - 1.0) * 100.0 else nan
                    let lo, hi = bootstrapRatioCi a b
                    let p = mannWhitneyP a b

                    let verdict =
                        if p < alpha && abs change >= minChange then
                            if mb < ma then better <- better + 1 else worse <- worse + 1

                            match name.Contains "rss", mb < ma with
                            | true, true -> "less memory"
                            | true, false -> "more memory"
                            | false, true -> "faster"
                            | false, false -> "slower"
                        else
                            ""

                    let changeText = (if change >= 0.0 then "+" else "") + fmtF 1 change + "%"

                    lines.Add(
                        sprintf
                            "| %s | %s | %s | %s | %s-%s | %s | %s |"
                            name
                            (fmtN1 ma)
                            (fmtN1 mb)
                            changeText
                            (fmtF 2 lo)
                            (fmtF 2 hi)
                            (fmtF 3 p)
                            verdict
                    )

            lines.Add ""

    lines.Insert(
        2,
        sprintf
            "Significant (p < %s, |change| >= %s%%): %d better, %d worse.\n"
            (string alpha)
            (string minChange)
            better
            worse
    )

    let text = String.concat "\n" lines
    printfn "%s" text

    match out with
    | Some path -> File.WriteAllText(path, text)
    | None -> ()
