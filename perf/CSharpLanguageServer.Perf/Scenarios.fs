/// Editor-session scenarios for the performance harness.
///
/// A scenario has two parts. `Setup` brings a freshly loaded server to the point the scenario
/// starts from (files open, first diagnostics computed). `Measure` replays one round of editor
/// traffic and leaves the server's documents as it found them, so a round can be repeated: the
/// harness records `Iterations` rounds, and the profiler loops rounds for as long as the trace
/// runs.
///
/// Latencies of round 0 are recorded under `first:<op>` (first use after load, caches cold)
/// and later rounds under `<op>` (steady state).
module CSharpLanguageServer.Perf.Scenarios

open System
open System.Collections.Generic
open System.IO
open System.Security.Cryptography
open System.Text
open System.Text.Json
open System.Text.Json.Nodes
open System.Text.RegularExpressions

open CSharpLanguageServer.Perf.Json
open CSharpLanguageServer.Perf.LspClient

let keywords =
    set (
        """abstract as base bool break byte case catch char checked class const continue decimal default
        delegate do double else enum event explicit extern false finally fixed float for foreach goto if
        implicit in int interface internal is lock long namespace new null object operator out override
        params private protected public readonly ref return sbyte sealed short sizeof stackalloc static
        string struct switch this throw true try typeof uint ulong unchecked unsafe ushort using virtual
        void volatile while var async await get set init record required nameof when where yield value
        global partial file let select from orderby group into join equals on by ascending descending"""
            .Split([| ' '; '\n'; '\r' |], StringSplitOptions.RemoveEmptyEntries)
    )

let ident = Regex(@"\b[A-Za-z_][A-Za-z0-9_]*\b", RegexOptions.Compiled)

let private stringLiteral = Regex(@"""(?:\\.|[^""\\])*""", RegexOptions.Compiled)

/// PERF_DUMP_RESPONSES=<dir>: also write every canonical response, one file per op, to find
/// what makes two digests differ.
let dumpDir =
    Environment.GetEnvironmentVariable "PERF_DUMP_RESPONSES" |> Option.ofObj

/// Response fields that legitimately differ between runs or builds.
let volatileKeys = set [ "resultId"; "data" ]

/// Requests at least this slow are listed with where they were made, to attribute outliers.
let slowMs = 1000.0

/// Keys sorted, volatile keys removed, and lists of objects sorted: lists of objects
/// (locations, diagnostics, completion items) can come back in whatever order parallel work
/// finished, and the digest checks the answers, not the order.
let rec canonical (value: JsonNode) : JsonNode =
    match value with
    | :? JsonObject as o ->
        jobj (
            o
            |> Seq.filter (fun kv -> not (volatileKeys.Contains kv.Key))
            |> Seq.sortWith (fun a b -> String.CompareOrdinal(a.Key, b.Key))
            |> Seq.map (fun kv -> kv.Key, canonical kv.Value)
        )
        :> JsonNode
    | :? JsonArray as a ->
        let items = a |> Seq.map canonical |> List.ofSeq

        let items =
            if not items.IsEmpty && items |> List.forall (fun i -> i :? JsonObject) then
                items
                |> List.map (fun i -> toCompact i, i)
                |> List.sortWith (fun (x, _) (y, _) -> String.CompareOrdinal(x, y))
                |> List.map snd
            else
                items

        jarr items :> JsonNode
    | null -> null
    | v -> v.DeepClone()

/// Collects per-op latencies, errors and a digest of every response.
type Recorder() =
    let digests = SortedDictionary<string, IncrementalHash>(StringComparer.Ordinal)

    member val Ops = Dictionary<string, ResizeArray<float>>()
    member val Errors = Dictionary<string, int>()
    member val Prefix = "" with get, set
    member val Slow = ResizeArray<JsonNode>()

    member this.Add(op: string, ms: float, ?result: JsonNode) =
        let name = this.Prefix + op

        match this.Ops.TryGetValue name with
        | true, l -> l.Add(Math.Round(ms, 3))
        | _ -> this.Ops[name] <- ResizeArray [ Math.Round(ms, 3) ]

        let h =
            match digests.TryGetValue op with
            | true, h -> h
            | _ ->
                let h = IncrementalHash.CreateHash HashAlgorithmName.SHA256
                digests[op] <- h
                h

        let text = toCompact (canonical (Option.toObj result))
        h.AppendData(Encoding.UTF8.GetBytes text)

        match dumpDir with
        | Some dir -> File.AppendAllText(Path.Combine(dir, op.Replace("/", "_") + ".jsonl"), text + "\n")
        | None -> ()

    member this.Error(op: string) =
        let name = this.Prefix + op

        this.Errors[name] <-
            match this.Errors.TryGetValue name with
            | true, n -> n + 1
            | _ -> 1

    member _.Digests() : (string * string) list =
        [ for KeyValue(op, h) in digests -> op, Convert.ToHexStringLower(h.GetCurrentHash()).Substring(0, 16) ]

type OpenDoc =
    { Path: string
      Uri: string
      Text: string
      mutable Version: int }

    member this.Lines = this.Text.Split '\n'

type Session(client: LspClient, root: string, workload: JsonNode) =
    member val Client = client
    member val Root = root
    member val Workload = workload
    member val Rec = Recorder() with get, set
    member val Docs = Dictionary<string, OpenDoc>()
    member val TimeoutSec = 600.0 with get, set

    member this.Open(rel: string) : OpenDoc =
        match this.Docs.TryGetValue rel with
        | true, d -> d
        | _ ->
            let path = Path.Combine(this.Root, rel)
            // like an editor buffer: BOM dropped, line endings normalised
            let text = File.ReadAllText(path).Replace("\r\n", "\n").Replace('\r', '\n')

            let doc =
                { Path = path
                  Uri = pathToUri path
                  Text = text
                  Version = 1 }

            this.Client.Notify(
                "textDocument/didOpen",
                node
                    {| textDocument =
                        {| uri = doc.Uri
                           languageId = "csharp"
                           version = 1
                           text = text |} |}
            )

            this.Docs[rel] <- doc
            doc

    member this.Close(rel: string) =
        let doc = this.Docs[rel]
        this.Docs.Remove rel |> ignore
        this.Client.Notify("textDocument/didClose", node {| textDocument = {| uri = doc.Uri |} |})

    member this.Save(doc: OpenDoc) =
        this.Client.Notify("textDocument/didSave", node {| textDocument = {| uri = doc.Uri |} |})

    member this.Change(doc: OpenDoc, line: int, ch: int, endLine: int, endCh: int, text: string) =
        doc.Version <- doc.Version + 1

        this.Client.Notify(
            "textDocument/didChange",
            node
                {| textDocument =
                    {| uri = doc.Uri
                       version = doc.Version |}
                   contentChanges =
                    [| {| range =
                           {| start = {| line = line; character = ch |}
                              ``end`` = {| line = endLine; character = endCh |} |}
                          text = text |} |] |}
        )

    member this.Call(op: string, method: string, prms: JsonNode, ?record: bool) : JsonNode =
        let record = defaultArg record true

        let res =
            try
                Some(this.Client.Request(method, prms, this.TimeoutSec))
            with
            | :? LspError
            | :? TimeoutException ->
                this.Rec.Error op
                None

        match res with
        | None -> null
        | Some(result, ms) ->
            if record then
                this.Rec.Add(op, ms, result)

                if ms >= slowMs then
                    this.Rec.Slow.Add(this.SlowEntry(op, ms, prms, result))

            result

    /// Send several requests at once, as an editor does after opening a file. Records each
    /// latency and returns the time until the last one answered.
    member this.CallMany(calls: (string * string * JsonNode) list) : float =
        let started = now ()

        let handles =
            calls
            |> List.map (fun (op, method, prms) -> op, method, this.Client.RequestAsync(method, prms))

        for op, method, handle in handles do
            try
                let result, ms = this.Client.Wait(method, handle, this.TimeoutSec)
                this.Rec.Add(op, ms, result)
            with
            | :? LspError
            | :? TimeoutException -> this.Rec.Error op

        (now () - started) * 1000.0

    member this.Diagnostic(doc: OpenDoc, ?op: string) : JsonNode =
        this.Call(
            defaultArg op "textDocument/diagnostic",
            "textDocument/diagnostic",
            node {| textDocument = {| uri = doc.Uri |} |}
        )

    member private this.SlowEntry(op: string, ms: float, prms: JsonNode, result: JsonNode) : JsonNode =
        let entry =
            jobj [ "op", jstr (this.Rec.Prefix + op); "ms", jnum (Math.Round(ms, 1)) ]

        let uri =
            prms
            |> tryProp "textDocument"
            |> Option.bind (tryProp "uri")
            |> Option.map getStr

        let docOfUri u =
            this.Docs |> Seq.tryFind (fun kv -> kv.Value.Uri = u)

        match uri with
        | Some u -> entry["file"] <- docOfUri u |> Option.map (fun kv -> kv.Key) |> Option.defaultValue u |> jstr
        | None -> ()

        match uri, tryProp "position" prms with
        | Some u, Some pos ->
            let line = pos["line"].GetValue<int>()
            let ch = pos["character"].GetValue<int>()
            entry["line"] <- jint line
            entry["character"] <- jint ch

            match docOfUri u with
            | Some kv when line < kv.Value.Lines.Length ->
                let text = kv.Value.Lines[line]
                let m = ident.Match(text, min text.Length (max 0 (ch - 1)))
                entry["word"] <- if m.Success then jstr m.Value else null
            | _ -> ()
        | _ -> ()

        match tryProp "query" prms with
        | Some q -> entry["query"] <- clone q
        | None -> ()

        match result with
        | :? JsonArray as a -> entry["result_count"] <- jint a.Count
        | _ -> ()

        entry

let td (doc: OpenDoc) : JsonNode =
    node {| textDocument = {| uri = doc.Uri |} |}

let tdp (doc: OpenDoc) (line: int) (ch: int) : JsonNode =
    node
        {| textDocument = {| uri = doc.Uri |}
           position = {| line = line; character = ch |} |}

let fullRange (doc: OpenDoc) : JsonNode =
    let lines = doc.Lines

    node
        {| start = {| line = 0; character = 0 |}
           ``end`` =
            {| line = lines.Length - 1
               character = lines[lines.Length - 1].Length |} |}

let withProp (key: string) (value: JsonNode) (o: JsonNode) = merge o (jobj [ key, value ])

/// Evenly spaced identifier occurrences in code lines: deterministic for a given file.
let identifierPositions (doc: OpenDoc) (count: int) : (int * int * string) list =
    let found = ResizeArray<int * int * string>()
    let mutable inBlockComment = false

    doc.Lines
    |> Array.iteri (fun lineNo line ->
        let stripped = line.Trim()

        if inBlockComment then
            if stripped.Contains "*/" then
                inBlockComment <- false
        elif stripped.StartsWith "/*" then
            inBlockComment <- not (stripped.Contains "*/")
        elif
            stripped = ""
            || [ "//"; "using "; "namespace "; "#"; "[" ]
               |> List.exists (fun p -> stripped.StartsWith(p, StringComparison.Ordinal))
        then
            ()
        else
            let beforeComment =
                match line.IndexOf("//", StringComparison.Ordinal) with
                | -1 -> line
                | i -> line.Substring(0, i)

            let code = stringLiteral.Replace(beforeComment, (fun m -> String(' ', m.Length)))

            for m in ident.Matches code do
                if not (keywords.Contains m.Value) && m.Value.Length >= 3 then
                    found.Add((lineNo, m.Index + 1, m.Value)))

    if found.Count <= count then
        List.ofSeq found
    else
        let step = float found.Count / float count
        [ for i in 0 .. count - 1 -> found[int (float i * step)] ]

let findAnchor (doc: OpenDoc) (anchor: string) : int =
    let matches =
        doc.Lines
        |> Array.indexed
        |> Array.filter (fun (_, l) -> l.Contains anchor)
        |> Array.map fst

    if matches.Length <> 1 then
        failwithf "anchor %A matches %d lines in %s" anchor matches.Length doc.Path

    matches[0]

type Scenario =
    { Name: string
      Description: string
      Setup: Session -> unit
      Measure: Session -> unit
      Iterations: int
      Analyzers: bool }

/// The session start already opened the primary file and pulled its diagnostics.
let private setupPrimary (_: Session) = ()

let private noop (_: Session) = ()

let private isIdentRune (r: Text.Rune) =
    Text.Rune.IsLetterOrDigit r || r.Value = int '_'

/// Open each file and fire the requests an editor sends on open, concurrently.
let private openBurstMeasure (s: Session) =
    for rel in getStrs (s.Workload["openFiles"]) do
        let doc = s.Open rel

        let total =
            s.CallMany
                [ "documentSymbol", "textDocument/documentSymbol", td doc
                  "foldingRange", "textDocument/foldingRange", td doc
                  "semanticTokens/full", "textDocument/semanticTokens/full", td doc
                  "codeLens", "textDocument/codeLens", td doc
                  "inlayHint", "textDocument/inlayHint", td doc |> withProp "range" (fullRange doc)
                  "diagnostic", "textDocument/diagnostic", td doc ]

        s.Rec.Add("open:all-answered", total)
        s.Close rel

let private resolveFirst (s: Session) (result: JsonNode) =
    let items =
        match result with
        | :? JsonObject as o -> tryProp "items" o |> Option.toObj
        | r -> r

    match items with
    | :? JsonArray as a when a.Count > 0 -> s.Call("completionItem/resolve", "completionItem/resolve", a[0]) |> ignore
    | _ -> ()

let private isIncomplete (result: JsonNode) =
    match result with
    | :? JsonObject as o ->
        tryProp "isIncomplete" o
        |> Option.map (isKind JsonValueKind.True)
        |> Option.defaultValue false
    | _ -> false

/// Type one statement into a method body keystroke by keystroke, then undo it.
///
/// Completion on '.' and at the start of each word (re-requested while the list is
/// incomplete), signature help on '(' and ',', and the diagnostics and semantic tokens an
/// editor pulls at word boundaries.
let private typingMeasure (s: Session) =
    let cfg = s.Workload["typing"]
    let doc = s.Open(getStr (cfg["file"]))
    let line = findAnchor doc (getStr (cfg["anchor"]))
    let lineText = doc.Lines[line]
    let indent = lineText.Substring(0, lineText.Length - lineText.TrimStart().Length)
    s.Change(doc, line, 0, line, 0, indent + "\n")
    let mutable col = indent.Length
    let mutable incomplete = false
    let mutable prevIsIdent = false

    for r in (getStr (cfg["text"])).EnumerateRunes() do
        let ch = r.ToString()
        s.Change(doc, line, col, line, col, ch)
        col <- col + r.Utf16SequenceLength
        let isIdent = isIdentRune r

        if ch = "." then
            let result =
                s.Call(
                    "completion:trigger",
                    "textDocument/completion",
                    tdp doc line col
                    |> withProp
                        "context"
                        (node
                            {| triggerKind = 2
                               triggerCharacter = "." |})
                )

            incomplete <- isIncomplete result
            resolveFirst s result
        elif isIdent && (not prevIsIdent || incomplete) then
            let result =
                s.Call(
                    "completion:word",
                    "textDocument/completion",
                    tdp doc line col
                    |> withProp "context" (node {| triggerKind = (if incomplete then 3 else 1) |})
                )

            incomplete <- isIncomplete result
        elif not isIdent then
            incomplete <- false

        if ch = "(" || ch = "," then
            s.Call(
                "signatureHelp",
                "textDocument/signatureHelp",
                tdp doc line col
                |> withProp
                    "context"
                    (node
                        {| triggerKind = 2
                           triggerCharacter = ch
                           isRetrigger = (ch = ",") |})
            )
            |> ignore

        if " .();".Contains ch then
            s.Diagnostic(doc, "typing:diagnostic") |> ignore

            s.Call("typing:semanticTokens/full", "textDocument/semanticTokens/full", td doc)
            |> ignore

        prevIsIdent <- isIdent

    s.Call("typing:hover", "textDocument/hover", tdp doc line (col - 2)) |> ignore

    s.Call("typing:inlayHint", "textDocument/inlayHint", td doc |> withProp "range" (fullRange doc))
    |> ignore

    // undo the whole line, save, and check the file is clean again
    s.Change(doc, line, 0, line + 1, 0, "")
    s.Save doc
    s.Diagnostic(doc, "typing:diagnostic-after-save") |> ignore

let private navigationMeasure (s: Session) =
    let perFile =
        tryProp "navigationSamplesPerFile" s.Workload
        |> Option.map (fun n -> n.GetValue<int>())
        |> Option.defaultValue 12

    for rel in getStrs (s.Workload["navigationFiles"]) do
        let doc = s.Open rel

        for line, ch, _ in identifierPositions doc perFile do
            let pos = tdp doc line ch
            s.Call("hover", "textDocument/hover", pos) |> ignore
            s.Call("definition", "textDocument/definition", pos) |> ignore
            s.Call("documentHighlight", "textDocument/documentHighlight", pos) |> ignore

            s.Call(
                "references",
                "textDocument/references",
                pos |> withProp "context" (node {| includeDeclaration = true |})
            )
            |> ignore

            s.Call("implementation", "textDocument/implementation", pos) |> ignore

        s.Close rel

/// A full workspace/diagnostic poll, then the follow-up poll that sends back every resultId
/// and should find nothing changed.
let private workspaceDiagnosticsMeasure (s: Session) =
    let report =
        s.Call("workspace/diagnostic:full", "workspace/diagnostic", node {| previousResultIds = Array.empty<obj> |})

    let items =
        tryProp "items" report
        |> Option.map (fun i -> i.AsArray() |> List.ofSeq)
        |> Option.defaultValue []

    s.Rec.Add("workspace/diagnostic:reports", float items.Length)

    let previous =
        items
        |> List.choose (fun i ->
            match tryProp "resultId" i with
            | Some rid when not (isKind JsonValueKind.String rid && getStr rid = "") ->
                Some(jobj [ "uri", clone (i["uri"]); "value", clone rid ] :> JsonNode)
            | _ -> None)

    s.Call("workspace/diagnostic:unchanged", "workspace/diagnostic", jobj [ "previousResultIds", jarr previous ])
    |> ignore

/// Symbol search as the user types each query, one prefix at a time.
let private workspaceSymbolMeasure (s: Session) =
    for query in getStrs (s.Workload["symbolQueries"]) do
        for n in 1 .. query.Length do
            s.Call("workspace/symbol", "workspace/symbol", node {| query = query.Substring(0, n) |})
            |> ignore

let private crossEditSetup (s: Session) =
    let cfg = s.Workload["crossProjectEdit"]

    s.Diagnostic(s.Open(getStr (cfg["file"])), "setup:textDocument/diagnostic")
    |> ignore

    for rel in getStrs (cfg["dependents"]) do
        s.Diagnostic(s.Open rel, "setup:textDocument/diagnostic") |> ignore

/// Change a public member in a shared project, then pull diagnostics in the projects that
/// depend on it; undo and pull again.
let private crossEditMeasure (s: Session) =
    let cfg = s.Workload["crossProjectEdit"]
    let dependents = getStrs (cfg["dependents"])
    let doc = s.Docs[getStr (cfg["file"])]
    let line = findAnchor doc (getStr (cfg["anchor"]))
    s.Change(doc, line, 0, line, 0, getStr (cfg["insert"]) + "\n")
    s.Diagnostic(doc, "edit:diagnostic-edited-file") |> ignore

    for rel in dependents do
        s.Diagnostic(s.Docs[rel], "edit:diagnostic-dependent") |> ignore

    let hoverDoc = s.Docs[List.head dependents]

    for lineNo, ch, _ in identifierPositions hoverDoc 4 do
        s.Call("edit:hover-dependent", "textDocument/hover", tdp hoverDoc lineNo ch)
        |> ignore

    s.Change(doc, line, 0, line + 1, 0, "")
    s.Save doc
    s.Diagnostic(doc, "undo:diagnostic-edited-file") |> ignore

    for rel in dependents do
        s.Diagnostic(s.Docs[rel], "undo:diagnostic-dependent") |> ignore

let private largeFileMeasure (s: Session) =
    let rel = getStr (s.Workload["largeFile"])
    let doc = s.Open rel
    s.Call("large:documentSymbol", "textDocument/documentSymbol", td doc) |> ignore
    s.Call("large:foldingRange", "textDocument/foldingRange", td doc) |> ignore

    s.Call("large:semanticTokens/full", "textDocument/semanticTokens/full", td doc)
    |> ignore

    s.Call("large:diagnostic", "textDocument/diagnostic", td doc) |> ignore
    let lines = doc.Lines
    let mid = lines.Length / 2

    let range =
        node
            {| start = {| line = mid; character = 0 |}
               ``end`` =
                {| line = min (mid + 60) (lines.Length - 1)
                   character = 0 |} |}

    s.Call("large:inlayHint-viewport", "textDocument/inlayHint", td doc |> withProp "range" range)
    |> ignore

    s.Close rel

let private scenario name description setup measure iterations analyzers =
    { Name = name
      Description = description
      Setup = setup
      Measure = measure
      Iterations = iterations
      Analyzers = analyzers }

let all: Scenario list =
    [ scenario
          "load"
          "Start the server, load the solution, time to first answers (setup metrics only)"
          setupPrimary
          noop
          0
          false
      scenario "open-burst" "Open files and fire the on-open request burst" setupPrimary openBurstMeasure 2 false
      scenario
          "typing"
          "Type a statement with completion, signature help and diagnostics"
          setupPrimary
          typingMeasure
          3
          false
      scenario
          "navigation"
          "Hover, definition, highlights, references, implementation"
          setupPrimary
          navigationMeasure
          2
          false
      scenario
          "workspace-diagnostics"
          "Full workspace/diagnostic poll, then an unchanged poll"
          noop
          workspaceDiagnosticsMeasure
          2
          false
      scenario
          "workspace-diagnostics-analyzers"
          "workspace-diagnostics with analyzers enabled"
          noop
          workspaceDiagnosticsMeasure
          2
          true
      scenario
          "workspace-symbol"
          "workspace/symbol for each prefix of typed queries"
          setupPrimary
          workspaceSymbolMeasure
          2
          false
      scenario
          "cross-project-edit"
          "Edit a shared project, re-diagnose dependents"
          crossEditSetup
          crossEditMeasure
          3
          false
      scenario "large-file" "Whole-document requests on a very large file" setupPrimary largeFileMeasure 3 false ]

let tryFind (name: string) =
    all |> List.tryFind (fun s -> s.Name = name)
