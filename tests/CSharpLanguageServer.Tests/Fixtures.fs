/// A pool of warm, reusable `LspTestClient` instances for read-only test fixtures.
///
/// Motivation: many tests (e.g. `InlayHintTests`) each spin up their own server process
/// and load the same, unchanging fixture solution just to issue a handful of read-only
/// requests. That solution-load cost dominates their runtime. Since these tests never
/// mutate documents, many of them can safely take turns using a small number of shared,
/// already-loaded server instances instead of each paying for their own.
///
/// Ownership: this module owns every server process the tests run LSP sessions on
/// (`ServerProcess`, `Tooling.fs`), and with them the cap on how many may be alive at once
/// (`maxProcesses`). A process outlives the sessions it serves: an `LspTestClient` attaches
/// to one, and its `Dispose` ends the session with `$/csharp/reset` and hands the process
/// back (`ProcessReleased`) instead of killing it. So the goal is to start as few processes
/// as possible: every boot — pooled or ad-hoc (`activateFixture`/`activateFixtureExt`, used
/// by tests that mutate documents and so can never be pooled) — asks for a process
/// (`ProcessWaiter`), served in this order (`drainProcessWaiters`):
///   1. a bare (reset, unused) process with the same key (same args/env);
///   2. start a new process, if below the cap (keys other than the default profile's may go
///      `maxExtraProcessesForOtherKeys` over it);
///   3. at the cap: repurpose an idle pooled instance with the same key: its session is
///      reset, and the process it frees serves the waiter — a loaded solution is lost, so
///      only once no new process can be started;
///   4. at the cap: kill a bare process of another key (or repurpose an idle instance of
///      another key, then kill its process), then start one;
///   5. else wait for a release.
/// Funnelling both paths through the same actor means it can see every idle instance and
/// every bare process at once, so a waiter can never be starved by instances that just sit
/// idle.
///
/// Processes are killed only when a reset fails (or the process exited), when one has
/// grown past `recycleWorkingSet`, after sitting bare for `bareTtl`, to make room for
/// another key at the cap, and at the end of the run. Idle pooled instances are reset back
/// to bare after `idleTtl`, on a timer (`EvictExpiredIdle`) whose lifecycle `poolManager`
/// owns via `Initialize`/`Shutdown`. Setting `CSHARP_LS_TESTS_PROCESS_REUSE=0` turns reuse
/// off (every released process is killed), for debugging a suspected leak between sessions.
///
/// Implementation note: pool bookkeeping (idle instances + their idle-since timestamp,
/// pending waiters, per-fixture created counts, bare processes, boots waiting for a
/// process, and the sweep timer handle -- all of
/// it, see `PoolState`) lives as plain immutable state inside a `MailboxProcessor` actor,
/// `poolManager`. Because it processes messages strictly one at a time, no `SemaphoreSlim`,
/// `Interlocked`, or explicit locks are needed for that bookkeeping. Booting itself is
/// *not* awaited inline inside `poolManager`'s message loop (that would block every other
/// fixture's `Rent`/`CheckIn` for as long as the boot takes) -- instead `startPooledBoot`/`AdHocBoot` fire the boot as a plain
/// `Async.StartWithContinuations` and let `poolManager` continue servicing other messages;
/// the boot reports its own outcome back via a `BootCompleted`/`AdHocBootCompleted`
/// message once it finishes, whenever that ends up being. There's deliberately no separate
/// actor/thread for this (an earlier version had one, `bootWorker`) -- a self-contained
/// fire-and-post-back `Async` keeps all pool state in exactly one place or MailboxProcessor,
/// easier to reason about than coordinating two.
///
/// This module is deliberately narrow in scope beyond that:
///   - `PooledLspTestClient` / `PooledLspDocumentHandle` deliberately do not expose
///     `Change`/`Save` — pooled fixtures must stay read-only, since the same instance is
///     handed to many tests in sequence.
///   - `PooledLspTestClient.Request` only accepts LSP methods on the `readOnlyRequestMethods`
///     allow-list (default-deny) — this is the actual mutation boundary that matters, since
///     `Request` is otherwise a generic escape hatch that could reach a mutating method
///     (e.g. `workspace/executeCommand`, which can alter files as a side effect of running
///     a command) even with `Change`/`Save` gone. A fixture-name allow-list wouldn't guard
///     against that, so there deliberately isn't one — any fixture name can be leased;
///     typos are still caught for free by `LoadSolution`'s existing "no such test data dir"
///     check the first time an instance for that name is booted.
///   - Ad-hoc (`activateFixture`/`activateFixtureExt`) instances are never added to any
///     fixture's `Idle` list — they're leased exactly once, to exactly one caller, and their
///     session ends for good (never checked back in) with that caller's own `Dispose`. Only
///     their process (getting one, and handing it back) goes through the pool.
module CSharpLanguageServer.Tests.Fixtures

// `drainWaiters`/`processMessage`/`poolManager`/`startPooledBoot` below are a mutually
// recursive group of `let rec ... and ...` bindings (some of them MailboxProcessor
// *values*, not functions), which triggers FS0040 ("recursive references ... checked for
// initialization-soundness at runtime through a delayed reference"). This is the standard,
// sound pattern for actors/helpers that post to each other: none of their bodies touch
// `poolManager` until a message is actually processed, which can only happen after the
// whole group is fully constructed (nothing posts to `poolManager` during module
// initialization) — so the delayed-reference check FS0040 warns about always succeeds here.
#nowarn "40"

open System
open System.IO
open System.Threading
open System.Threading.Tasks
open System.Xml.Linq

open NUnit.Framework
open Ionide.LanguageServerProtocol.Types

open CSharpLanguageServer.Tests.Tooling

/// No-op fixture-dir patch, for use when `activateFixtureExt` doesn't need to modify the
/// fixture's temp-copied files before the server starts.
let emptyFixturePatch _ = ()

/// Returns a `patchFixtureDir` callback (see `activateFixtureExt`) that rewrites
/// `<TargetFramework>` in every `.csproj` under the fixture — used to run the same
/// fixture against multiple target framework monikers.
let patchFixtureWithTfm newTfm =
    let updateTfmInSubdir (rootDir: string) =
        let csprojs = Directory.GetFiles(rootDir, "*.csproj", SearchOption.AllDirectories)

        for file in csprojs do
            let doc = file |> XDocument.Load

            let tfm =
                doc.Descendants() |> Seq.tryFind (fun e -> e.Name.LocalName = "TargetFramework")

            match tfm with
            | Some elem ->
                elem.Value <- newTfm
                doc.Save file
            | None -> ()

    updateTfmInSubdir

/// LSP request methods considered safe to issue through a pooled client: read-only
/// queries whose server-side handling doesn't mutate documents or workspace state.
/// Deliberately an allow-list rather than a block-list of known-dangerous methods — an
/// unrecognized method fails immediately instead of silently being let through. Extend
/// this as more read-only test files opt into pooling.
let private readOnlyRequestMethods =
    Set.ofList
        [ "textDocument/hover"
          "textDocument/definition"
          "textDocument/declaration"
          "textDocument/typeDefinition"
          "textDocument/implementation"
          "textDocument/references"
          "textDocument/documentHighlight"
          "textDocument/documentSymbol"
          "textDocument/foldingRange"
          "textDocument/linkedEditingRange"
          "textDocument/onTypeFormatting"
          "textDocument/selectionRange"
          "textDocument/semanticTokens/full"
          "textDocument/semanticTokens/range"
          "textDocument/inlayHint"
          "textDocument/inlineValue"
          "textDocument/moniker"
          "textDocument/prepareCallHierarchy"
          "callHierarchy/incomingCalls"
          "callHierarchy/outgoingCalls"
          "textDocument/prepareTypeHierarchy"
          "typeHierarchy/supertypes"
          "typeHierarchy/subtypes"
          "textDocument/signatureHelp"
          "textDocument/completion"
          "completionItem/resolve"
          "textDocument/codeLens"
          "codeLens/resolve"
          "textDocument/diagnostic"
          "workspace/diagnostic"
          "workspace/symbol"
          "workspaceSymbol/resolve"
          "textDocument/documentColor"
          "textDocument/colorPresentation"
          "textDocument/linkedEditingRange"
          "csharp/metadata"
          "workspace/textDocumentContent"
          // `rename` only computes a `WorkspaceEdit` description; the server never applies
          // it (that would require a separate `workspace/applyEdit` round trip, which
          // pooled fixtures can't reach — only `PooledLspTestClient.Request` is exposed,
          // and it isn't on this list). Actually applying edits to a document still
          // requires `Change`/`Save`, which pooled document handles don't expose at all.
          "textDocument/prepareRename"
          "textDocument/rename"
          // Same reasoning as `rename` above: `codeAction` only returns `CodeAction[]`
          // descriptions (each possibly carrying an unapplied `WorkspaceEdit`), and
          // `formatting` only returns `TextEdit[]` — neither handler mutates the document
          // or workspace itself, and pooled fixtures have no way to apply the result back
          // (no `Change`/`Save`, no `workspace/applyEdit`, no `workspace/executeCommand`).
          "textDocument/codeAction"
          "textDocument/formatting"
          "textDocument/rangesFormatting" ]

/// Deliberately generous: idle pooled instances cost memory/handles but essentially no
/// CPU (they're just sitting there between leases), and `maxProcesses` is the actual, hard
/// ceiling on how many server processes (pooled *and* ad-hoc, across *every* fixture
/// combined) can be alive at once regardless of what this returns -- so setting this above
/// `Environment.ProcessorCount` doesn't let one fixture actually monopolize more processes
/// than that, it just stops this per-fixture count from ever being the *binding* constraint
/// on its own. And if one fixture's pool does grow large, other boots repurpose its idle
/// instances on demand (see the module doc comment).
let private maxPoolSize () = 2 * Environment.ProcessorCount

/// How many instances of one fixture may boot at once. A boot is cheap now — a reused
/// process and a ~2s solution load — so a burst of rents needn't wait on boots one by one.
let private maxConcurrentBootsPerFixture = 3

let private isHealthy (client: LspTestClient) = not client.ServerProcess.HasExited

/// How long a pooled instance may sit idle before the periodic sweep (`EvictExpiredIdle`)
/// resets it, freeing its process (bare) for any other boot.
let private idleTtl = TimeSpan.FromMinutes 2.0

/// How long a bare process may sit unused before the sweep kills it.
let private bareTtl = TimeSpan.FromMinutes 2.0

let private idleSweepInterval = TimeSpan.FromSeconds 30.0

/// How many server processes may be alive at once — busy, idle-pooled or bare. NUnit runs
/// one test per logical core at a time; the extra half lets idle pooled instances stay
/// loaded instead of being repurposed for every other boot (measured on 10 cores: 1.0× 62s,
/// 1.4× 53s, 2.0× 56s). `CSHARP_LS_TESTS_MAX_PROCESSES` overrides it.
let private maxProcesses =
    match Int32.TryParse(Environment.GetEnvironmentVariable "CSHARP_LS_TESTS_MAX_PROCESSES") with
    | true, n -> n
    | _ -> Environment.ProcessorCount * 3 / 2

/// A process whose working set grew past this is killed instead of reused.
let private recycleWorkingSet = 4L * 1024L * 1024L * 1024L

/// The part of a process key that differs from the default profile's, for stats.
let private shortKey (key: string) =
    let marker = "--allow-reset"

    match key.Substring(key.IndexOf marker + marker.Length).Trim() with
    | "" -> "(default)"
    | rest -> rest

/// How far over `maxProcesses` boots of a key other than the default profile's may go, so
/// that a few rare-key sessions (locale, extra args/env) don't displace default-key processes.
let private maxExtraProcessesForOtherKeys = 2

let private defaultProcessKey =
    lazy (snd (makeServerProcessStartInfo defaultClientProfile))

let private processReuseEnabled =
    Environment.GetEnvironmentVariable "CSHARP_LS_TESTS_PROCESS_REUSE" <> "0"

/// Reply payload for a boot: either a fresh client, or the exception that occurred while
/// trying to boot one (so a boot failure surfaces on the caller's thread instead of
/// hanging `PostAndReply` forever or killing the pool actor).
type private RentReply = Result<LspTestClient, exn>

/// Pool keys of fixture variants (see `rentFixtureVariant`/`rentFixtureWithProfile`), each
/// naming the fixture to boot, the client profile to boot it with and the patch to apply to
/// its copy.  Any other pool key is a fixture name, booted unpatched with the default profile.
let private fixtureVariants =
    System.Collections.Concurrent.ConcurrentDictionary<string, string * LspClientProfile * (string -> unit)>()

/// Constructs and loads an `LspTestClient` on `serverProcess` — the only place in this
/// assembly that does either. With `preload`, also has the server load the solution before
/// returning, so a pooled instance is handed out loaded: otherwise its first lessee would
/// hold the lease through the ~2-5s load while every other test renting the fixture waits.
/// On failure (including a `LoadSolution` failure after the client was already constructed)
/// the client's own `Dispose` resets the process and hands it back via `releaseProcess`, so
/// callers never need to.
let private bootClientAsync
    (preload: bool)
    (serverProcess: ServerProcess)
    (releaseProcess: bool -> unit)
    (fixtureName: string)
    (clientProfile: LspClientProfile)
    (patchFixtureDir: string -> unit)
    (initializeParamsUpdate: InitializeParams -> InitializeParams)
    : Async<RentReply> =
    async {
        // started from `poolManager`'s thread: leave it before anything blocks
        do! Async.SwitchToThreadPool()

        let client = new LspTestClient(clientProfile, serverProcess, releaseProcess)

        try
            client.LoadSolution(fixtureName, patchFixtureDir, initializeParamsUpdate)

            if preload then
                // workspace/symbol loads every workspace folder before searching it
                let preloadParams: WorkspaceSymbolParams =
                    { Query = "PoolPreloadMatchesNothing"
                      WorkDoneToken = None
                      PartialResultToken = None }

                TestRunStats.time "pool: preload a pooled instance's solution" (fun () ->
                    client.Request<WorkspaceSymbolParams, LSPAny option>("workspace/symbol", preloadParams)
                    |> ignore)

                client.ResetAccumulatedState()

            return Ok client
        with ex ->
            (client :> IDisposable).Dispose()
            return Error ex
    }

/// Ends a client's session off the calling thread — used for repurposing and the idle TTL,
/// where we don't want `poolManager`'s single-threaded message loop to wait on the reset.
/// The freed process comes back via `ProcessReleased`.
let private disposeInBackground (client: LspTestClient) =
    Async.Start(async { (client :> IDisposable).Dispose() })

let private killInBackground (serverProcess: ServerProcess) =
    Async.Start(async { serverProcess.Kill() })

/// Per-fixture-name pool state. `CreatedCount` tracks how many live instances exist (idle
/// + currently leased, *including* ones a boot has been reserved for but hasn't finished
/// yet) so we never kick off more than `maxPoolSize ()` concurrent boots for this fixture.
/// `Idle` instances carry the `DateTime` they became idle at, used both by TTL eviction and
/// to pick which of a fixture's instances to repurpose (`tryRepurposeIdle`).
/// `LastRented` is when this fixture was last rented: idle instances of the fixture rented
/// least recently are repurposed first — its tests are likely done, while one still being
/// rented would only reload.
/// `Waiters` holds reply channels for `Rent` calls that arrived while the pool had no idle
/// instance and no room to grow — satisfied in order as instances become available.
/// `Booting` counts this fixture's boots in flight: at most `maxConcurrentBootsPerFixture`,
/// so a burst of `Rent` calls mostly queues for a warm instance (each lease of which is
/// typically milliseconds long) instead of booting one server per waiter, all competing
/// for CPU with each other — the pool only grows while waiters outlast the boots.
type private FixturePoolState =
    { Idle: (LspTestClient * DateTime) list
      Waiters: AsyncReplyChannel<RentReply> list
      CreatedCount: int
      Booting: int
      LastRented: DateTime }

let private emptyFixturePoolState =
    { Idle = []
      Waiters = []
      CreatedCount = 0
      Booting = 0
      LastRented = DateTime.MinValue }

/// A boot waiting for a server process: `Key`/`StartInfo` from `makeServerProcessStartInfo`.
/// `Give` starts the boot on the process (off `poolManager`'s thread); `Fail` reports a
/// process that couldn't be started.
[<NoComparison; NoEquality>]
type private ProcessWaiter =
    { Key: string
      StartInfo: Diagnostics.ProcessStartInfo
      Enqueued: Diagnostics.Stopwatch
      Give: ServerProcess -> unit
      Fail: exn -> unit }

/// All state `poolManager` owns: the per-fixture pools, bare processes (with the time they
/// became bare), the number of live processes, boots waiting for one, processes being freed
/// from idle instances for those waiters (by process id), and the idle-TTL sweep timer's
/// handle. `SweepTimer` is `None` until `Initialize` runs (right after the actor starts)
/// and disposed/cleared again by `Shutdown` (at assembly teardown, via `disposeAll`).
type private PoolState =
    {
        Fixtures: Map<string, FixturePoolState>
        Bare: (ServerProcess * DateTime) list
        ProcessCount: int
        ProcessWaiters: ProcessWaiter list
        Repurposing: Set<int>
        /// Processes started and sessions started on them so far, reported at teardown.
        StartedCount: int
        SessionCount: int
        PeakProcessCount: int
        SweepTimer: Timer option
    }

let private emptyPoolState =
    { Fixtures = Map.empty
      Bare = []
      ProcessCount = 0
      ProcessWaiters = []
      Repurposing = Set.empty
      StartedCount = 0
      SessionCount = 0
      PeakProcessCount = 0
      SweepTimer = None }

/// Repurposes one idle instance whose process matches `keyFilter` — the oldest idle one of
/// the fixture rented least recently that has any (see `LastRented`): its session is reset in the
/// background, and its process comes back bare via `ProcessReleased`. None if there is no
/// such instance.
let private tryRepurposeIdle (keyFilter: string -> bool) (state: PoolState) : PoolState option =
    let leastPopular =
        state.Fixtures
        |> Map.toSeq
        |> Seq.collect (fun (name, fps) ->
            fps.Idle
            |> Seq.filter (fun (client, _) -> keyFilter client.ServerProcess.Key)
            |> Seq.map (fun (client, since) -> name, client, (fps.LastRented, since)))
        |> Seq.sortBy (fun (_, _, key) -> key)
        |> Seq.tryHead

    match leastPopular with
    | None -> None
    | Some(fixtureName, client, _) ->
        disposeInBackground client

        Some
            { state with
                Repurposing = state.Repurposing |> Set.add client.ServerProcess.Id
                Fixtures =
                    state.Fixtures
                    |> Map.change
                        fixtureName
                        (Option.map (fun fps ->
                            { fps with
                                Idle = fps.Idle |> List.filter (fun (c, _) -> not (obj.ReferenceEquals(c, client)))
                                CreatedCount = fps.CreatedCount - 1 })) }

/// Serves waiting boots with processes, in the order described in the module doc comment.
/// FIFO: the first waiter that can't be served yet holds up the rest.
let rec private drainProcessWaiters (state: PoolState) : PoolState =
    match state.ProcessWaiters with
    | [] -> state
    | waiter :: restWaiters ->
        let sameKey (proc: ServerProcess) = proc.Key = waiter.Key
        // repurposings already in flight will serve the waiters ahead of them
        let mayRepurpose = state.Repurposing.Count < state.ProcessWaiters.Length

        let give (proc: ServerProcess) (how: string) =
            TestRunStats.recordMs "pool: wait for a process" waiter.Enqueued.Elapsed.TotalMilliseconds
            TestRunStats.increment ("pool: session on " + how)
            waiter.Give proc

        match state.Bare |> List.tryFind (fst >> sameKey) with
        | Some(proc, _) ->
            give proc "a reused (bare) process"

            drainProcessWaiters
                { state with
                    Bare = state.Bare |> List.filter (fun (p, _) -> not (obj.ReferenceEquals(p, proc)))
                    ProcessWaiters = restWaiters
                    SessionCount = state.SessionCount + 1 }
        | None ->
            // rare keys may go a little over the cap rather than displace default-key processes
            let cap =
                if waiter.Key = defaultProcessKey.Value then
                    maxProcesses
                else
                    maxProcesses + maxExtraProcessesForOtherKeys

            if state.ProcessCount < cap then
                let state =
                    { state with
                        ProcessWaiters = restWaiters }

                match
                    (try
                        Ok(ServerProcess(waiter.Key, waiter.StartInfo))
                     with ex ->
                         Error ex)
                with
                | Ok proc ->
                    TestRunStats.increment ("pool: process started, key: " + shortKey waiter.Key)
                    give proc "a new process"

                    drainProcessWaiters
                        { state with
                            ProcessCount = state.ProcessCount + 1
                            PeakProcessCount = max state.PeakProcessCount (state.ProcessCount + 1)
                            StartedCount = state.StartedCount + 1
                            SessionCount = state.SessionCount + 1 }
                | Error ex ->
                    waiter.Fail ex
                    drainProcessWaiters state
            else
                let repurposed =
                    if mayRepurpose then
                        tryRepurposeIdle ((=) waiter.Key) state
                    else
                        None

                match repurposed with
                | Some state ->
                    TestRunStats.increment "pool: repurposed an idle instance (same key, at the cap)"
                    state
                | None ->
                    // at the cap, nothing of this key to reuse: make room by killing a bare
                    // process of another key, or by freeing one from an idle instance first
                    match state.Bare |> List.sortBy snd |> List.tryHead with
                    | Some(proc, _) ->
                        TestRunStats.increment "pool: process killed (bare, other key, at the cap)"
                        killInBackground proc

                        drainProcessWaiters
                            { state with
                                Bare = state.Bare |> List.filter (fun (p, _) -> not (obj.ReferenceEquals(p, proc)))
                                ProcessCount = state.ProcessCount - 1 }
                    | None ->
                        let repurposed =
                            if mayRepurpose then
                                tryRepurposeIdle (fun _ -> true) state
                            else
                                None

                        match repurposed with
                        | Some state ->
                            TestRunStats.increment "pool: repurposed an idle instance (other key, at the cap)"
                            state
                        | None -> state

/// Every message `poolManager` handles. Ad-hoc boots (`AdHocBoot`/`AdHocBootCompleted`)
/// are deliberately not `Rent`/`CheckIn`: a booted ad-hoc instance is never tracked in any
/// `FixturePoolState` — it's leased exactly once and its session ends with its caller's
/// `Dispose`, so there's nothing to check back in, only a process to hand back
/// (`ProcessReleased`). `Initialize`/`Shutdown` own the sweep timer's setup/teardown.
[<NoComparison; NoEquality>]
type private PoolMessage =
    | Initialize
    | Rent of fixtureName: string * AsyncReplyChannel<RentReply>
    | CheckIn of fixtureName: string * LspTestClient * testFailed: bool
    | BootCompleted of fixtureName: string * AsyncReplyChannel<RentReply> * RentReply
    | AdHocBoot of
        fixtureName: string *
        clientProfile: LspClientProfile *
        patchFixtureDir: (string -> unit) *
        initializeParamsUpdate: (InitializeParams -> InitializeParams) *
        AsyncReplyChannel<RentReply>
    | AdHocBootCompleted of AsyncReplyChannel<RentReply> * RentReply
    | ProcessReleased of ServerProcess * reusable: bool
    | EvictExpiredIdle
    | Shutdown of AsyncReplyChannel<unit>

/// After any change that might free up capacity or add an idle instance, satisfies as
/// many pending waiters as possible from `Idle`. If none are idle, no boot for this fixture
/// has too many boots in flight already (`Booting`), and there's still room to grow (`CreatedCount <
/// maxPoolSize ()`), reserves the slot immediately (so a burst of concurrent `Rent` calls
/// can't over-request boots) and asks for a process to boot on (`requestProcess`) — this
/// function itself never blocks, regardless of how long that boot ends up taking.
let rec private drainWaiters (fixtureName: string) (state: PoolState) : PoolState =
    let fps =
        state.Fixtures
        |> Map.tryFind fixtureName
        |> Option.defaultValue emptyFixturePoolState

    match fps.Waiters, fps.Idle with
    | rc :: restWaiters, (client, _since) :: restIdle ->
        rc.Reply(Ok client)

        drainWaiters
            fixtureName
            { state with
                Fixtures =
                    state.Fixtures
                    |> Map.add
                        fixtureName
                        { fps with
                            Waiters = restWaiters
                            Idle = restIdle } }
    | rc :: restWaiters, [] when fps.Booting < maxConcurrentBootsPerFixture && fps.CreatedCount < maxPoolSize () ->
        let state =
            { state with
                Fixtures =
                    state.Fixtures
                    |> Map.add
                        fixtureName
                        { fps with
                            Waiters = restWaiters
                            CreatedCount = fps.CreatedCount + 1
                            Booting = fps.Booting + 1 } }

        drainWaiters fixtureName (startPooledBoot fixtureName rc state)
    | _ -> state

and private processMessage (state: PoolState) (msg: PoolMessage) : PoolState =
    match msg with
    | Initialize ->
        match state.SweepTimer with
        | Some _ -> state // already initialized; stay idempotent rather than leak a second timer
        | None ->
            let timer =
                new Timer((fun _ -> poolManager.Post EvictExpiredIdle), null, idleSweepInterval, idleSweepInterval)

            { state with SweepTimer = Some timer }

    | Rent(fixtureName, rc) ->
        let fps =
            state.Fixtures
            |> Map.tryFind fixtureName
            |> Option.defaultValue emptyFixturePoolState

        drainWaiters
            fixtureName
            { state with
                Fixtures =
                    state.Fixtures
                    |> Map.add
                        fixtureName
                        { fps with
                            Waiters = fps.Waiters @ [ rc ]
                            LastRented = DateTime.UtcNow } }

    | CheckIn(fixtureName, client, testFailed) ->
        let fps =
            state.Fixtures
            |> Map.tryFind fixtureName
            |> Option.defaultValue emptyFixturePoolState

        let fps =
            match testFailed, isHealthy client with
            | false, true ->
                client.ResetAccumulatedState()

                { fps with
                    Idle = (client, DateTime.UtcNow) :: fps.Idle }
            | _ ->
                // a failed test may have left the session in any state: end it, so the next
                // lessee gets a freshly loaded instance
                if testFailed then
                    TestRunStats.increment "pool: lease reset (its test failed)"

                disposeInBackground client

                { fps with
                    CreatedCount = fps.CreatedCount - 1 }

        // this fixture's own waiters get the instance first; only then may a boot waiting
        // for a process repurpose it
        { state with
            Fixtures = state.Fixtures |> Map.add fixtureName fps }
        |> drainWaiters fixtureName
        |> drainProcessWaiters

    | BootCompleted(fixtureName, rc, result) ->
        rc.Reply(result)

        let fps =
            state.Fixtures
            |> Map.tryFind fixtureName
            |> Option.defaultValue emptyFixturePoolState

        // The slot was already reserved (CreatedCount bumped) when the boot was kicked off
        // in `drainWaiters`; on failure it never materialized, so free it back up. Either
        // way the boot is no longer in flight, so a still-pending waiter (if any) may now
        // trigger the next one.
        let fps =
            match result with
            | Ok _ -> { fps with Booting = fps.Booting - 1 }
            | Error _ ->
                { fps with
                    Booting = fps.Booting - 1
                    CreatedCount = fps.CreatedCount - 1 }

        drainWaiters
            fixtureName
            { state with
                Fixtures = state.Fixtures |> Map.add fixtureName fps }

    | AdHocBoot(fixtureName, clientProfile, patchFixtureDir, initializeParamsUpdate, rc) ->
        requestProcess
            clientProfile
            (fun proc ->
                Async.StartWithContinuations(
                    bootClientAsync
                        false
                        proc
                        (releaseProcess proc)
                        fixtureName
                        clientProfile
                        patchFixtureDir
                        initializeParamsUpdate,
                    (fun result -> poolManager.Post(AdHocBootCompleted(rc, result))),
                    (fun ex -> poolManager.Post(AdHocBootCompleted(rc, Error ex))),
                    (fun _ -> ())
                ))
            (fun ex -> poolManager.Post(AdHocBootCompleted(rc, Error ex)))
            state

    | AdHocBootCompleted(rc, result) ->
        rc.Reply(result)
        state

    | ProcessReleased(proc, reusable) ->
        let state =
            { state with
                Repurposing = state.Repurposing |> Set.remove proc.Id }

        let killReason =
            if not processReuseEnabled then
                Some "reuse disabled"
            elif not reusable || proc.HasExited then
                Some "reset failed or exited"
            elif proc.WorkingSet >= recycleWorkingSet then
                Some "recycled, working set"
            else
                None

        match killReason with
        | Some reason -> TestRunStats.increment ("pool: process killed (" + reason + ")")
        | None -> ()

        if killReason.IsNone then
            { state with
                Bare = (proc, DateTime.UtcNow) :: state.Bare }
            |> drainProcessWaiters
        else
            killInBackground proc

            { state with
                ProcessCount = state.ProcessCount - 1 }
            |> drainProcessWaiters

    | EvictExpiredIdle ->
        let now = DateTime.UtcNow

        let expiredBare, freshBare =
            state.Bare |> List.partition (fun (_, since) -> now - since > bareTtl)

        for proc, _ in expiredBare do
            TestRunStats.increment "pool: process killed (bare TTL)"
            killInBackground proc

        { state with
            Bare = freshBare
            ProcessCount = state.ProcessCount - expiredBare.Length
            Fixtures =
                state.Fixtures
                |> Map.map (fun _ fps ->
                    let expired, fresh =
                        fps.Idle |> List.partition (fun (_, since) -> now - since > idleTtl)

                    for client, _ in expired do
                        TestRunStats.increment "pool: idle instance reset (idle TTL)"
                        disposeInBackground client

                    { fps with
                        Idle = fresh
                        CreatedCount = fps.CreatedCount - expired.Length }) }

    | Shutdown rc ->
        state.SweepTimer |> Option.iter (fun t -> t.Dispose())

        let report =
            sprintf
                "Fixtures: %d server processes started for %d sessions, peak %d alive at once; cap %d, %d CPUs (process reuse %s)\n%s"
                state.StartedCount
                state.SessionCount
                state.PeakProcessCount
                maxProcesses
                Environment.ProcessorCount
                (if processReuseEnabled then "on" else "off")
                (TestRunStats.report ())

        TestContext.Progress.WriteLine(report)

        // the console often drops output at assembly teardown; a file doesn't
        match Environment.GetEnvironmentVariable "CSHARP_LS_TESTS_STATS_FILE" with
        | null
        | "" -> ()
        | path -> File.WriteAllText(path, report)

        for proc, _ in state.Bare do
            proc.Kill()

        // kill first, so the resets in `Dispose` fail fast instead of tearing sessions down
        for KeyValue(_, fps) in state.Fixtures do
            for client, _ in fps.Idle do
                client.ServerProcess.Kill()
                (client :> IDisposable).Dispose()

        deleteRestoredFixtureTemplates ()

        rc.Reply(())
        emptyPoolState

/// Queues a boot for a server process able to serve `clientProfile`; `give` is called with
/// it (on `poolManager`'s thread — it must only start the boot), or `fail` if none could
/// be started.
and private requestProcess
    (clientProfile: LspClientProfile)
    (give: ServerProcess -> unit)
    (fail: exn -> unit)
    (state: PoolState)
    : PoolState =
    let startInfo, key = makeServerProcessStartInfo clientProfile

    { state with
        ProcessWaiters =
            state.ProcessWaiters
            @ [ { Key = key
                  StartInfo = startInfo
                  Enqueued = Diagnostics.Stopwatch.StartNew()
                  Give = give
                  Fail = fail } ] }
    |> drainProcessWaiters

and private releaseProcess (proc: ServerProcess) (reusable: bool) =
    poolManager.Post(ProcessReleased(proc, reusable))

and private poolManager: MailboxProcessor<PoolMessage> =
    let mp =
        MailboxProcessor<PoolMessage>.Start(fun inbox ->
            let rec loop (state: PoolState) = async {
                let! msg = inbox.Receive()

                let newState =
                    try
                        processMessage state msg
                    with ex ->
                        // Keep the actor alive even on an unexpected bug here: make sure a
                        // pending caller doesn't hang forever, then carry on with the
                        // pre-message state.
                        match msg with
                        | Rent(_, rc) -> rc.Reply(Error ex)
                        | BootCompleted(_, rc, _) -> rc.Reply(Error ex)
                        | AdHocBoot(_, _, _, _, rc) -> rc.Reply(Error ex)
                        | AdHocBootCompleted(rc, _) -> rc.Reply(Error ex)
                        | Shutdown rc -> rc.Reply(())
                        | Initialize
                        | CheckIn _
                        | ProcessReleased _
                        | EvictExpiredIdle -> ()

                        state

                return! loop newState
            }

            loop emptyPoolState)

    // Kicks off the idle-TTL sweep timer (see `PoolState`/`Initialize` above) once the
    // actor is up and processing messages.
    mp.Post Initialize
    mp

/// Asks for a process for a pooled boot of `fixtureName`, then boots on it off
/// `poolManager`'s thread and reports the outcome back via `BootCompleted` once it
/// finishes (success or failure), whenever that ends up being — see the module doc
/// comment for why this must never block the caller. Explicit type annotation:
/// `drainWaiters` (defined above, in the same `let rec ... and ...` group) calls this
/// before the compiler has otherwise inferred its type from its own definition here —
/// without the annotation that lookup is of indeterminate type (FS0072).
and private startPooledBoot (fixtureName: string) (rc: AsyncReplyChannel<RentReply>) (state: PoolState) : PoolState =
    let fixtureToBoot, clientProfile, patchFixtureDir =
        match fixtureVariants.TryGetValue fixtureName with
        | true, variant -> variant
        | false, _ -> fixtureName, defaultClientProfile, emptyFixturePatch

    requestProcess
        clientProfile
        (fun proc ->
            Async.StartWithContinuations(
                bootClientAsync true proc (releaseProcess proc) fixtureToBoot clientProfile patchFixtureDir id,
                (fun result -> poolManager.Post(BootCompleted(fixtureName, rc, result))),
                (fun ex -> poolManager.Post(BootCompleted(fixtureName, rc, Error ex))),
                (fun _ -> ())
            ))
        (fun ex -> poolManager.Post(BootCompleted(fixtureName, rc, Error ex)))
        state

/// Leases returned during a test, by test id, until `ReturnPooledLeasesAfterTest` knows
/// whether the test failed. A lease is disposed while the test's exception (if any) is still
/// propagating, so it can't tell by itself.
let private leasesAwaitingTestOutcome =
    System.Collections.Concurrent.ConcurrentDictionary<
        string,
        System.Collections.Concurrent.ConcurrentQueue<string * LspTestClient>
     >()

let private checkIn fixtureName (client: LspTestClient) =
    match TestContext.CurrentContext.Test.ID with
    | "" -> poolManager.Post(CheckIn(fixtureName, client, false))
    | testId ->
        leasesAwaitingTestOutcome
            .GetOrAdd(testId, fun _ -> System.Collections.Concurrent.ConcurrentQueue())
            .Enqueue((fixtureName, client))

/// Runs after every test (assembly-wide): checks the leases the test returned back in to
/// their pools, or, if the test failed, resets them instead — a failed test may have left a
/// request running, a document changed or the workspace in any other state.
[<AttributeUsage(AttributeTargets.Assembly)>]
type ReturnPooledLeasesAfterTestAttribute() =
    inherit Attribute()

    interface ITestAction with
        member __.BeforeTest(_test: Interfaces.ITest) = ()

        member __.AfterTest(test: Interfaces.ITest) =
            match leasesAwaitingTestOutcome.TryRemove test.Id with
            | true, leases ->
                let testFailed =
                    TestContext.CurrentContext.Result.Outcome.Status = Interfaces.TestStatus.Failed

                for fixtureName, client in leases do
                    poolManager.Post(CheckIn(fixtureName, client, testFailed))
            | false, _ -> ()

        member __.Targets = ActionTargets.Test

[<assembly: ReturnPooledLeasesAfterTest>]
do ()

/// Full control: custom profile, fixture dir patch callback, InitializeParams transform.
/// Routed through `poolManager` (`AdHocBoot`) exactly like a pooled boot is — see the
/// module doc comment for why ad-hoc, single-use activations need to share the pool's
/// processes rather than racing it independently for them. The returned instance is never
/// added to any fixture's `Idle` list; disposing it ends its session for good — it's a
/// "spoiled", single-use lease — and hands its process back to the pool for reuse.
let activateFixtureExt
    fixtureName
    clientProfile
    (patchFixtureDir: string -> unit)
    (initializeParamsUpdate: InitializeParams -> InitializeParams)
    : LspTestClient =
    match
        poolManager.PostAndReply(fun rc ->
            AdHocBoot(fixtureName, clientProfile, patchFixtureDir, initializeParamsUpdate, rc))
    with
    | Ok client -> client
    | Error ex -> raise ex

/// Simple: default profile, no fixture patching, no InitializeParams customization.
let activateFixture fixtureName =
    activateFixtureExt fixtureName defaultClientProfile emptyFixturePatch id

/// Shorthand for `activateFixtureExt` with `LoggingEnabled = true`, for debugging a
/// failing test — see AGENTS.md's "Debugging server-side data flow from tests" section.
let activateFixtureWithLoggingEnabled fixtureName =
    activateFixtureExt
        fixtureName
        { defaultClientProfile with
            LoggingEnabled = true }
        emptyFixturePatch
        id

/// A document handle leased from a `PooledLspTestClient`. Deliberately narrower than
/// `LspDocumentHandle` — no `Change`/`Save` — since pooled fixtures are shared by many
/// tests in sequence and must stay read-only.
type PooledLspDocumentHandle internal (inner: LspDocumentHandle, onDispose: unit -> unit) =
    let mutable disposed = false

    member __.FileName = inner.FileName
    member __.Uri = inner.Uri

    /// The document's in-memory content as last opened/changed on this handle. Plain
    /// read-only snapshot, not a mutation vector.
    member __.GetFileContents() = inner.GetFileContents()

    /// Applies `TextEdit`s to the in-memory content locally (a pure string transform, not
    /// a server call) — used to check a computed edit (e.g. from `textDocument/rename`)
    /// against an expected result without ever sending `Change`/`Save`.
    member __.GetFileContentsWithTextEditsApplied(tes: TextEdit[]) =
        inner.GetFileContentsWithTextEditsApplied(tes)

    interface IDisposable with
        member __.Dispose() =
            if not disposed then
                disposed <- true
                onDispose ()
                (inner :> IDisposable).Dispose()

/// A leased, read-only view onto a warm, pooled `LspTestClient`. Disposing returns the
/// underlying instance to the pool (or discards it if unhealthy) instead of tearing the
/// server down, and force-closes any documents the lease opened but didn't close itself.
///
/// A given lease is only ever used by the one test that rented it (that exclusivity is the
/// whole point of the pool), so tracking the handles it opens needs no locking here either
/// — it's plain, single-threaded, per-lease bookkeeping.
type PooledLspTestClient internal (fixtureName: string, client: LspTestClient) =
    let openHandles = ResizeArray<LspDocumentHandle>()
    let mutable disposed = false

    /// The temp directory the pooled fixture's solution was loaded from. Plain read-only
    /// string, safe to pass through as-is — unlike `GetState()` (not exposed here), it
    /// carries no mutable/live handles (e.g. the server `Process`) a test could abuse.
    member __.SolutionDir = client.SolutionDir

    /// The server's advertised capabilities, snapshotted at `initialize` time. A narrow
    /// slice of `GetState()` rather than the full record — deliberately doesn't expose the
    /// live server `Process` (or other mutable-ish fields) the way `GetState()` would.
    member __.ServerCapabilities = client.GetState().ServerCapabilities

    member __.Request<'Request, 'Response>(method: string, request: 'Request) : 'Response =
        if not (readOnlyRequestMethods.Contains method) then
            failwithf
                "PooledLspTestClient.Request: \"%s\" is not on the pooled read-only allow-list; pooled fixtures must never mutate server state. Allow-listed: %s"
                method
                (String.concat ", " readOnlyRequestMethods)

        client.Request<'Request, 'Response>(method, request)

    /// `$/progress` params the server sent for `token` during this lease (the RPC log is
    /// reset on every check-in). Plain read of what the server already sent, not a
    /// mutation vector; pass a fresh token per request so leases can't see each other's.
    member __.GetProgressParams(token: ProgressToken) = client.GetProgressParams token

    interface ILspRequestClient with
        member this.Request<'Request, 'Response>(method: string, request: 'Request) : 'Response =
            this.Request<'Request, 'Response>(method, request)

    member __.Open(filename: string) : PooledLspDocumentHandle =
        let handle = client.Open(filename)
        openHandles.Add handle
        new PooledLspDocumentHandle(handle, (fun () -> openHandles.Remove handle |> ignore))

    /// Opens `filename` with synthetic `text` instead of its on-disk contents — never
    /// written to disk (no `.Save`), so the shared fixture's on-disk state stays
    /// untouched; the server's in-memory view reverts to disk once this handle is closed
    /// (tracked/force-closed the same way `Open` is).
    member __.OpenWithText(filename: string, text: string) : PooledLspDocumentHandle =
        let handle = client.OpenWithText(filename, text)
        openHandles.Add handle
        new PooledLspDocumentHandle(handle, (fun () -> openHandles.Remove handle |> ignore))

    interface IDisposable with
        member __.Dispose() =
            if not disposed then
                disposed <- true

                try
                    for handle in List.ofSeq openHandles do
                        (handle :> IDisposable).Dispose()

                    openHandles.Clear()
                finally
                    checkIn fixtureName client

/// Leases a warm `LspTestClient` for `fixtureName` from its pool, booting one if needed
/// (bounded and staggered — see `drainWaiters` / `maxPoolSize`). Any fixture name that
/// `LoadSolution` accepts can be leased; mutation-safety is enforced structurally on the
/// returned `PooledLspTestClient` instead (see module doc comment), not by curating
/// fixture names here.
let rentFixture (fixtureName: string) : PooledLspTestClient =
    let rented =
        TestRunStats.time "pool: wait to rent a pooled instance" (fun () ->
            poolManager.PostAndReply(fun rc -> Rent(fixtureName, rc)))

    match rented with
    | Ok client -> new PooledLspTestClient(fixtureName, client)
    | Error ex -> raise ex

/// Like `rentFixture`, for a variant of the fixture: its copy patched by `patchFixtureDir`
/// before the server starts.  Instances are pooled per `variant`, so tests renting the same
/// variant share them; `patchFixtureDir` must be the same for every rent of a variant.
let rentFixtureVariant (fixtureName: string) (variant: string) (patchFixtureDir: string -> unit) : PooledLspTestClient =
    let poolKey = sprintf "%s@%s" fixtureName variant

    fixtureVariants.TryAdd(poolKey, (fixtureName, defaultClientProfile, patchFixtureDir))
    |> ignore

    rentFixture poolKey

/// Like `rentFixture`, for a server booted with `clientProfile` instead of the default one.
/// Instances are pooled per `profileName`, so tests renting the same one share them;
/// `clientProfile` must be the same for every rent of a `profileName`.
let rentFixtureWithProfile
    (fixtureName: string)
    (profileName: string)
    (clientProfile: LspClientProfile)
    : PooledLspTestClient =
    let poolKey = sprintf "%s#%s" fixtureName profileName

    fixtureVariants.TryAdd(poolKey, (fixtureName, clientProfile, emptyFixturePatch))
    |> ignore

    rentFixture poolKey

let private installedSdkVersions =
    lazy
        (let psi = Diagnostics.ProcessStartInfo("dotnet", "--list-sdks")
         psi.RedirectStandardOutput <- true
         psi.UseShellExecute <- false

         let output =
             match Diagnostics.Process.Start psi with
             | null -> ""
             | proc ->
                 use proc = proc
                 let output = proc.StandardOutput.ReadToEnd()
                 proc.WaitForExit()
                 output

         output.Split('\n', StringSplitOptions.RemoveEmptyEntries)
         |> Array.choose (fun line ->
             // "10.0.101 [/usr/local/share/dotnet/sdk]"; drop any prerelease suffix
             match Version.TryParse(line.Split(' ').[0].Split('-').[0]) with
             | true, v -> Option.ofObj v
             | _ -> None))

/// Whether global.json's `rollForward` would find an installed SDK for `sdkVersion`.
let private sdkInstalled (sdkVersion: string) (rollForward: string) =
    let wanted = Version.Parse sdkVersion

    installedSdkVersions.Value
    |> Array.exists (fun v ->
        v.Major = wanted.Major
        && v.Minor = wanted.Minor
        && v >= wanted
        && (rollForward = "latestFeature" || v.Build / 100 = wanted.Build / 100))

/// `rentFixture` with the fixture's global.json pinning `sdkVersion` and its projects
/// retargeted to `tfm`; marks the test ignored if no matching SDK is installed.
let rentFixtureWithSdk (fixtureName: string) (sdkVersion: string) (rollForward: string) (tfm: string) =
    if not (sdkInstalled sdkVersion rollForward) then
        Assert.Ignore(sprintf "no .NET SDK %s (%s) installed" sdkVersion rollForward)

    let patchFixtureDir (fixtureDir: string) =
        let globalJson =
            sprintf """{ "sdk": { "version": "%s", "rollForward": "%s" } }""" sdkVersion rollForward

        File.WriteAllText(Path.Combine(fixtureDir, "global.json"), globalJson)
        patchFixtureWithTfm tfm fixtureDir

    rentFixtureVariant fixtureName (sprintf "sdk-%s-%s" sdkVersion rollForward) patchFixtureDir

/// Disposes every idle pooled instance across all fixture pools, and the idle-TTL sweep
/// timer (`Shutdown`, see `PoolState`). Called once from `PoolTeardown.OneTimeTearDown`
/// after the whole assembly's tests have finished; by that point every
/// `PooledLspTestClient` lease has already been disposed and checked its instance back
/// in, so nothing should still be checked out.
let disposeAll () =
    poolManager.PostAndReply(fun rc -> Shutdown rc)

/// Namespace-scoped `SetUpFixture` — NUnit applies it to every test in the
/// `CSharpLanguageServer.Tests` namespace (i.e. every test module in this project, all of
/// which are declared as `module CSharpLanguageServer.Tests.<Name>`). Runs once after the
/// whole assembly's tests finish.
[<SetUpFixture>]
type PoolTeardown() =
    [<OneTimeTearDown>]
    member __.TearDown() = disposeAll ()
