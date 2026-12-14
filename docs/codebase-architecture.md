# Codebase Architecture — csharp-language-server

> This document provides a comprehensive overview of the project structure, LSP message
> handling, test infrastructure, and handler registration patterns. Use it as a reference
> when planning new feature implementations.

---

## 1. Overall Project Structure

```
csharp-language-server/
├── csharp-language-server.sln
├── Directory.Build.props            # Shared build properties
├── Directory.Build.targets          # Shared build targets
├── Directory.Packages.props         # Central package version management (all NuGet versions here)
├── global.json
├── nuget.config
├── docs/
│
├── src/JsonRpc/                     # ── JSON-RPC 2.0 transport library (no server deps) ──
│   ├── JsonRpc.fs                   # Custom JSON-RPC 2.0 over an input/output stream pair (MailboxProcessor)
│   └── README.md                    # Transport API documentation
│
├── src/CSharpLanguageServer/        # ── Main server project ──
│   ├── CSharpLanguageServer.fsproj  # Target: net11.0, OutputType: Exe, PackAsTool: csharp-ls
│   ├── Program.fs                   # [<EntryPoint>] — CLI parsing, server bootstrap
│   ├── Logging.fs                   # Logging setup + LspTraceLoggerProvider ($/logTrace bridge)
│   ├── Util.fs                      # General utilities
│   ├── Types.fs                     # CSharpConfiguration, ICSharpLspServer, document filters
│   ├── DocumentationUtil.fs         # XML-doc / symbol documentation helpers
│   ├── DiagnoseCommand.fs           # `--diagnose` command implementation
│   │
│   ├── Lsp/                         # ── LSP protocol layer ──
│   │   ├── Client.fs                # CSharpLspClient (server→client messages)
│   │   ├── ProgressReporter.fs      # $/progress token management
│   │   ├── Server.fs                # **Central wiring**: capabilities, registrations, handler maps
│   │   ├── Workspace.fs             # Workspace-level change handlers
│   │   └── WorkspaceFolder.fs       # Multi-root workspace folder management
│   │
│   ├── Runtime/                     # ── Request scheduling & server state ──
│   │   ├── RequestScheduling.fs     # RequestContext, RequestMode, RequestQueue + concurrent request scheduling (ReadOnly/ReadWrite/ReadOnlyBg)
│   │   ├── DiagnosticsLoop.fs       # Diagnostics loop: push, pulls, held polls (MailboxProcessor)
│   │   └── ServerStateLoop.fs       # Main state machine + ServerEvent DU (MailboxProcessor<ServerEvent>)
│   │
│   ├── Roslyn/                      # ── Roslyn/Microsoft.CodeAnalysis integration ──
│   │   ├── Conversions.fs           # LSP ↔ Roslyn type conversions
│   │   ├── Document.fs              # Roslyn Document helpers
│   │   ├── Solution.fs              # Solution loading/management
│   │   ├── Diagnostics.fs           # Diagnostics computation shared by push and pull, incl. analyzers
│   │   ├── Symbol.fs                # Symbol resolution
│   │   └── WorkspaceServices.fs     # Custom workspace services
│   │
│   └── Handlers/                    # ── LSP method handlers (one per feature, 35 files) ──
│       ├── LifeCycle.fs             # initialize, initialized, shutdown
│       └── (...)
│
├── tests/JsonRpc.Tests/               # ── Transport unit tests (reference only the JsonRpc project) ──
│
└── tests/CSharpLanguageServer.Tests/  # ── Test project ──
    ├── CSharpLanguageServer.Tests.fsproj  # NUnit, net11.0, references main project
    ├── Tooling.fs                         # Test harness (~1110 lines)
    ├── Fixtures.fs                        # activateFixture(Ext)/(WithLoggingEnabled) + FixturePool
    ├── AssemblyInfo.fs                    # [<Parallelizable(ParallelScope.All)>]
    ├── Fixtures/                          # Sample C# projects for integration tests
    │   ├── genericProject/
    │   ├── razorProject/
    │   ├── multiFolderWorkspace/
    │   └── ...
    └── *Tests.fs                          # test files (one per feature area)
```

---

## 2. Key Dependencies

| Category | Package | Version | Purpose |
|----------|---------|---------|---------|
| **LSP** | **Ionide.LanguageServerProtocol** | 0.7.0 | LSP protocol types & base `LspClient` class |
| **JSON** | System.Text.Json | — | JSON serialization (used by Ionide; Newtonsoft.Json is no longer shipped — see `plans/system-text-json-migration.md`) |
| **Roslyn** | Microsoft.CodeAnalysis | 5.3.0 | C# compiler & workspace APIs |
| **Roslyn** | Microsoft.CodeAnalysis.CSharp.Features | 5.3.0 | Code actions, completion, etc. |
| **Roslyn** | Microsoft.CodeAnalysis.Workspaces.MSBuild | 5.3.0 | .sln/.csproj loading |
| **MSBuild** | Microsoft.Build.Locator | 1.10.12 | Finds MSBuild at runtime |
| **CLI** | Argu | 6.2.5 | CLI argument parsing |
| **Decompiler** | ICSharpCode.Decompiler | 9.1.0.7988 | Go-to-definition into metadata |
| **Logging** | Microsoft.Extensions.Logging.Console | 9.0.9 | Console logger |
| **Async** | FSharp.Control.AsyncSeq | 3.2.1 | Async sequences |

> **Note:** The project does **not** use `StreamJsonRpc` or `OmniSharp`. It implements its
> own JSON-RPC 2.0 transport from scratch.

---

## 3. LSP Message Handling Architecture

### 3.1 Server Startup Flow

```
Program.fs  →  Server.startCore (Lsp/Server.fs)
                │
                ├─ Creates ServerStateLoop (MailboxProcessor<ServerEvent>)
                ├─ Calls startJsonRpcTransport with configureRpcTransport callback
                │    └─ configureRpcTransport creates CSharpLspClient + builds handler maps
                └─ JsonRpcTransport reads/writes JSON-RPC over stdin/stdout
```

### 3.2 JSON-RPC Transport (`src/JsonRpc/JsonRpc.fs`)

See [src/JsonRpc/README.md](../src/JsonRpc/README.md) for full API documentation.

A hand-rolled JSON-RPC 2.0 transport implemented as an **F# `MailboxProcessor<JsonRpcTransportEvent>`**:

- **Inbound:** Reads `Content-Length`-framed messages from stdin, deserializes JSON, dispatches by looking up `method` in the `callHandlers` or `notificationHandlers` maps.
- **Outbound:** Writes `Content-Length`-framed JSON to stdout.
- **Cancellation:** Handles `$/cancelRequest` natively via `CancellationTokenSource` keyed by request ID.
- **Server→Client calls:** Manages `PendingOutboundCalls` keyed by request ID for round-trip server→client requests.

### 3.3 Handler Registration (`Lsp/Server.fs` — the central wiring file)

The `configureRpcTransport` function takes the `stateActor` and `rpcTransport` mailbox
processors and returns a tuple of two maps: `JsonRpcCallHandlerMap` (request/response) and
`JsonRpcNotificationHandlerMap` (fire-and-forget). Each handler is mapped to its LSP method
name and assigned a `RequestMode` (`ReadOnly`, `ReadWrite`, or `ReadOnlyBackground`) that
controls concurrent scheduling.

### 3.4 Handler Wrapping

The `wrapHandler` function (nested inside `configureRpcTransport`) bridges raw JSON-RPC ↔ typed handlers:

1. Posts `EnterRequestContext` to the state actor → receives a `RequestContext`
2. Deserializes `JToken` params to the handler's typed parameter type
3. Calls the handler, which returns `(LspResult<'T>, LspWorkspaceUpdate)`
4. In the `finally` block, posts `LeaveRequestContext` with the `LspWorkspaceUpdate`

### 3.5 Request Scheduling (`Runtime/RequestScheduling.fs`)

Also defines `RequestContext` (a class), `RequestMode`, `RequestInfo`, `RequestQueue`, and
related types.

Sophisticated concurrent request queue:

- **`ReadOnly`** requests run concurrently with other ReadOnly requests
- **`ReadWrite`** requests run serially, blocking until all prior requests retire
- **`ReadOnlyBackground`** requests (e.g. diagnostics) never block other requests
- **Draining mode** — used before workspace reloads; only requests up to a certain ordinal activate, then signals `Drained`
- **Workspace updates** — handlers return an `LspWorkspaceUpdate` alongside the result; this is stored in the `RequestInfo` and applied to the state loop when the request retires in ordinal order (preserving serial mutation semantics)

`processRequestQueue` is the single entry point for advancing the queue each tick. Retirement is checked first on every
call: a finished request is always replayed before any new request is activated.

### 3.6 Server State Loop (`Runtime/ServerStateLoop.fs`)

Also defines the `ServerEvent` discriminated union.

A `MailboxProcessor<ServerEvent>` maintaining `ServerState` (config, workspace, client
capabilities, trace level, request queue, diagnostics loop, shutdown flag, and
solution-ready awaiters). Processes events including:

- `ServerStarted` / `ClientInitialize` / `ClientShutdown`
- `ClientCapabilityChange`
- `TraceLevelChange` / `SettingsChange`
- `WorkspaceReloadRequested`
- `WorkspaceFolderSolutionChange` / `WorkspaceFolderUpdates` / `WorkspaceConfigurationChanged`
- `EnterRequestContext` / `LeaveRequestContext` / `ProcessRequestQueue` / `RequestQueueDrained`
- `ApplyWorkspaceUpdate`
- `GetWorkspaceFolder` / `GetWorkspaceFolderUriList` / `ProcessSolutionAwaiters`
- `PeriodicTimerTick`

**`ServerState` record fields:** `Config`, `LspClient`, `ClientCapabilities`, `TraceLevel`,
`Workspace`, `RequestQueue`, `DiagnosticsLoop`, `PeriodicTickTimer`, `ShutdownReceived`,
`SolutionReadyAwaiters`.

### 3.7 Diagnostics Pipeline

Diagnostics reach the client in one of two ways. A client that advertises
`TextDocument.Diagnostic` pulls them; otherwise the server pushes them. Pull requests are
answered either way.

#### The diagnostics loop (`Runtime/DiagnosticsLoop.fs`)

A `MailboxProcessor` of its own, started by the server loop when the client connects. All
diagnostics are computed in its jobs, off its own loop, in two lanes:

- **Interactive:** document pulls, each a job of its own, and the push job.
- **Background:** workspace sweeps, one at a time. Before each project, a sweep waits until
  the interactive lane is idle, so a pull never competes with an analysis started after it.

After every server event, `serverEventLoop` sends it `InputsChanged` (workspace, config,
client capabilities, client) if any of them changed. Requests reach it through
`RequestContext` (`PullDocumentDiagnostics`, `SweepWorkspaceDiagnostics`,
`AwaitWorkspaceChange`), each with the request's cancellation and the folders the request saw.

#### Push

The loop keeps a queue of open documents, most recently touched first, worked by one job at a
time:

- On `InputsChanged`, a folder whose solution or open documents changed — an edit, a file changed on disk, a generator rerun, a reload — queues
  all its open documents; a config change queues all. A running job whose own document
  changed or closed is cancelled.
- The next job starts as soon as the previous one reports back. It computes the diagnostics
  (`.cs`, or a `.cshtml` via the Razor generator's output) off the loop, and they are
  published with the document version they were computed for.
- A job always reports back exactly once, even if it throws or is cancelled: that report is
  what frees the queue for the next document.

Tests read the pushed diagnostics, with their versions, via `client.GetState().PushDiagnostics`.

#### Pull (`Handlers/Diagnostic.fs`, computed by the loop)

- **`textDocument/diagnostic`**: one document's diagnostics, on the request's own folder, so it
  sees every edit scheduled before it. For a `.cshtml`, only those that
  map back to the file itself. The response carries a resultId so VS Code can send it back on
  its next workspace poll.
- **`workspace/diagnostic`**: all projects, **one at a time** on purpose: compiling and
  analyzing many projects at once starved interactive requests
  (`plans/interactive-request-latency-vs-analyzers.md`). One project failing doesn't stop
  the sweep.
  - The resultId is the project's dependent version plus `analyzersEnabled`. When the client
    already holds it for every file in the project, the project is reported `unchanged`.
  - Otherwise each file gets a full report. Clean files the client knew about get an empty
    one. Generated code, `obj/`, and diagnostics with no location are left out. A file in
    several projects is reported by the first one only.
  - Reports are either streamed via `$/progress` or returned together.
  - A sweep whose workspace changes before it is done stops, and the poll is answered with
    the reports made so far: the client polls again against the new solution.
  - A poll that sends `previousResultIds` is held open until the solution changes, like Roslyn
    does, so the client doesn't re-poll every 2 s. The loop parks it and answers it on the
    `InputsChanged` that makes its folders stale, on cancellation, or once there is no client.
    `debug.holdWorkspaceDiagnosticPolls = false` turns this off.

#### Computation (`Roslyn/Diagnostics.fs`)

Push and pull share one implementation: `diagnosticsForDocument` (push, document pull) and
`diagnosticsForProjectByUri` (workspace sweep), plus `diagnosticsProjectResultId`. They take
Roslyn values, not workspace folders. When `analyzersEnabled`, they get analyzer diagnostics
through `diagnosticsForDocumentWithAnalyzers` / `diagnosticsForCompilationWithAnalyzers`,
which fall back to compiler diagnostics for projects without analyzers.

- **One analysis per project and solution snapshot**, shared by push and both pulls
  (`AnalyzerDiagnosticsCache`, `wf.AnalyzerDiagnostics`). An edit makes a new snapshot and so
  a new analysis. A caller's cancellation only stops its own wait, not the shared run.
- A document's diagnostics are the project's, filtered to its file. `GetAnalyzerSemanticDiagnosticsAsync`
  is avoided because its span filter misses some IDE diagnostics (e.g. IDE0040).
- `concurrentAnalysis = true`: one project's analysis may use several cores. CPU use is
  bounded instead by the one-project-at-a-time sweep and the shared run.
- `.editorconfig` severities need no extra work: `project.AnalyzerOptions` from
  `MSBuildWorkspace` already carries them.

## 4. Handler Module Pattern

Every handler in `Handlers/` follows a consistent pattern with these exports:

```fsharp
[<RequireQualifiedAccess>]
module CSharpLanguageServer.Handlers.SomeFeature

// Static capability declaration (plugged into ServerCapabilities)
let provider (clientCapabilities: ClientCapabilities) : U2<bool, SomeOptions> option =
    Some (U2.C1 true)

// Dynamic registration (sent via client/registerCapability after initialized)
let registration (config: CSharpConfiguration) (clientCapabilities: ClientCapabilities)
    : Registration option =
    Some { Id = "...; Method = "..."; RegisterOptions = Some ... }

// The actual request handler — returns (result, workspace update) tuple
let handle (context: RequestContext) (p: SomeParams)
    : Async<LspResult<SomeResult option> * LspWorkspaceUpdate> =
    async {
        // Use context.ClientCapabilities, context.GetWorkspaceFolder, etc.
        return LspResult.success (Some result), LspWorkspaceUpdate.Nothing
    }

// Optional: resolve, prepare, etc. for multi-step protocols
let resolve (context: RequestContext) (p: ResolveParams)
    : Async<LspResult<ResolvedResult> * LspWorkspaceUpdate> = ...
```

**Key types:**
- `RequestContext` — a class providing access to `LspClient`, `Config` (`CSharpConfiguration`), `ClientCapabilities`, `ShutdownReceived`, `GetWorkspaceFolder`, `GetWorkspaceFolderReadySolution`, and `GetWorkspaceFolderList`
- `RequestMode` — `ReadOnly` | `ReadWrite` | `ReadOnlyBackground`; controls concurrent scheduling
- `LspWorkspaceUpdate` — returned alongside the `LspResult` from every handler; carries workspace mutations to apply when the request retires (e.g. document changes, reload requests, settings changes)
- `LspResult<'T>` — from Ionide; carries either `Ok` or a JSON-RPC error
- Handler return type: `Async<LspResult<'T> * LspWorkspaceUpdate>` — a tuple of the LSP result and any workspace side-effects

---

## 5. Client Communication (`Lsp/Client.fs`)

`CSharpLspClient` extends Ionide's `LspClient()` base class:

- Delegates outbound **notifications** to `sendServerNotification` (wraps the transport's `SendNotification`)
- Delegates outbound **requests** (server→client) to `sendServerRequest` (wraps the transport's `SendCall`)
- Used for: `textDocument/publishDiagnostics`, `window/logMessage`, `window/showMessage`, `$/progress`, `$/logTrace`, `client/registerCapability`, etc.

### 5.1 LSP Trace Logging Bridge (`Logging.fs`)

The server bridges `Microsoft.Extensions.Logging` output to LSP `$/logTrace` notifications
via a custom `LspTraceLoggerProvider` / `LspTraceLogger` registered alongside the console
logger. This means all existing `logger.LogInformation(...)`, `logger.LogDebug(...)` etc.
calls throughout the codebase are automatically forwarded to the client when tracing is
enabled — no per-call-site changes needed.

**Lifecycle wiring** (in `ServerStateLoop.processServerEvent`):
- `ServerStarted` → `Logging.setLspTraceClient(Some lspClient)`
- `TraceLevelChange` → `Logging.setLspTraceLevel(newLevel)`
- `ClientShutdown` → `Logging.setLspTraceClient(None)`

**LogLevel → TraceValues mapping:**
- `TraceValues.Off` → nothing sent
- `TraceValues.Messages` → `LogLevel.Information` and above
- `TraceValues.Verbose` → `LogLevel.Trace` and above; `verbose` field populated with
  category name, log level, and exception info

**Safety:** A `[<ThreadStatic>]` reentrant guard prevents infinite loops when the JSON-RPC
transport layer itself logs while sending a `$/logTrace` notification. Messages before the
client connects (or after shutdown) are silently dropped — the console logger to stderr
still captures them.

---

## 6. Capabilities Declaration (`Lsp/Server.fs`)

### Static Capabilities (`getServerCapabilities`)

Builds a `ServerCapabilities` record by calling each handler module's `provider` function.
Takes `CSharpConfiguration` and `InitializeParams`:

```fsharp
let getServerCapabilities (config: CSharpConfiguration) (p: InitializeParams) =
    let cc = p.Capabilities
    { ServerCapabilities.Default with
        HoverProvider = Hover.provider cc
        DefinitionProvider = Definition.provider cc
        CompletionProvider = Completion.provider cc
        // ... all handler providers ...
    }
```

### Dynamic Registrations (`getDynamicRegistrations`)

Takes `CSharpConfiguration` and `ClientCapabilities`. Collects `Registration` values from
every handler's `registration` function (each taking `config` and `clientCapabilities`).
These are sent to the client during `handleInitialized` via `client/registerCapability`.

---

## 7. Test Infrastructure

### 7.1 Test Framework

- **NUnit** with `[<Parallelizable(ParallelScope.All)>]` — all tests run in parallel
- **net11.0** target, references main server project directly
- `Tooling.fs` is the test harness, compiled before all test files

### 7.2 Integration Test Architecture: Out-of-Process via stdio

Tests do **not** use in-process hosting. Instead:

1. **Spawns a real server process** — `makeServerProcessInfo` locates the built
   `CSharpLanguageServer` executable relative to the test assembly, creates a
   `ProcessStartInfo` with `RedirectStandardInput/Output/Error = true`

2. **Communicates via stdin/stdout using `JsonRpc.fs`** — `LoadSolution` calls
   `startJsonRpcTransport` on the server's stdio streams, registering handlers for all
   server→client calls and notifications. A thin `MailboxProcessor<LspClientEvent>` (the
   "state actor") holds observable state (`RpcLog`, `PushDiagnostics`, etc.); the transport
   feeds it via `rpcLogCallback` and `UpdateState` posts from notification handlers.

3. **Concurrency control** — `activeClientsSemaphore` (`SemaphoreSlim` initialized to
   `Environment.ProcessorCount`), owned by `Fixtures.fs`, throttles simultaneous server
   processes; analyzers are disabled by default in tests so per-server CPU cost is low
   enough to run one process per logical core safely. `LspTestClient` itself (`Tooling.fs`)
   doesn't know about the semaphore — its constructor takes a `releaseSlot: unit -> unit`
   callback, invoked once from `Dispose`, so `Fixtures.fs` can gate/track admission for
   both pooled and ad-hoc boots the same way (see 7.4)

### 7.3 Key Test Classes

#### `LspTestClient` (primary test API)

Test files never construct this directly — always go through `activateFixture(Ext)` or
`rentFixture` (`Fixtures.fs`, see 7.4), which own admission (`activeClientsSemaphore`) and
supply the `releaseSlot` callback:

```fsharp
use client = activateFixture fixtureName
                        // copies fixture → temp dir, starts server, initialize + initialized,
                        // waits for "Finished loading workspace" progress event

let result: HoverResult = client.Request("textDocument/hover", hoverParams)
let state = client.GetState()  // ServerCapabilities, PushDiagnostics, etc.

client.ServerDidRespondTo("textDocument/hover")     // RPC log assertion
client.ServerMessageLogContains(fun m -> ...)       // message log assertion
client.WaitForProgressEnd(fun p -> ...)             // poll for $/progress end (20s timeout)
```

#### `LspDocumentHandle` (single-document management)

```fsharp
use file = client.Open "Project/Class.cs"    // sends textDocument/didOpen
file.Change(newText)                          // sends textDocument/didChange
file.Save()                                   // sends textDocument/didSave
// Dispose sends textDocument/didClose
```

### 7.4 Test Harness API (`Tooling.fs` + `Fixtures.fs`)

`Tooling.fs` defines the low-level harness (`LspTestClient`, `LspDocumentHandle`,
`LspClientProfile`, `defaultClientProfile`, etc.), compiled first — but deliberately does
*not* own concurrency admission: `LspTestClient`'s constructor takes a `releaseSlot: unit
-> unit` callback (called once, from `Dispose`) instead of touching a semaphore itself.

`Fixtures.fs` (compiled right after it) owns `activeClientsSemaphore` and is the *only*
place in the assembly that constructs an `LspTestClient` (`bootClientAsync`, the sole
caller of `new LspTestClient`). It defines the fixture-activation functions
(`activateFixture(Ext)`) on top of that harness, plus a pool of warm, reusable
`LspTestClient` instances that read-only tests can lease via `rentFixture` instead of each
paying for their own solution load. Crucially, `activateFixture(Ext)` — used by ordinary,
single-use (possibly mutating) tests — also routes through the pool's actor
(`poolManager`, an `AdHocBoot` message) rather than constructing directly: this gives the
pool visibility into *every* boot, pooled or not, which it needs to evict an idle pooled
instance on demand and guarantee a semaphore permit is available, rather than a caller
blocking forever behind pooled instances that would otherwise sit idle indefinitely. See
the doc comment at the top of `Fixtures.fs` for the full design (including idle-TTL and
saturation-triggered eviction). Both live in the same file because the pool's own boot
path needs `defaultClientProfile`/`emptyFixturePatch` from `Tooling.fs`, and F# requires
definition before use.

#### Client Activation Functions (`Fixtures.fs`)

```fsharp
// Simple: default profile, no fixture patching, no InitializeParams customization
let activateFixture (fixtureName: string) : LspTestClient

// Full control: custom profile, fixture dir patch callback, InitializeParams transform
let activateFixtureExt
    (fixtureName: string)
    (clientProfile: LspClientProfile)
    (patchFixtureDir: string -> unit)       // called after temp copy, before server start
    (initializeParamsUpdate: InitializeParams -> InitializeParams)
    : LspTestClient

let emptyFixturePatch: string -> unit       // no-op, for use when no patching needed
```

#### `LspClientProfile` type

Controls per-test server/client configuration:

```fsharp
type LspClientProfile =
    { LoggingEnabled: bool                  // echo RPC traffic to stderr
      ClientCapabilities: ClientCapabilities
      SolutionLoadDelay: int option         // injected via csharp.debug.solutionLoadDelay config
      AnalyzersEnabled: bool option         // injected via csharp.analyzersEnabled config; defaults to false
      ExtraEnv: Map<string, string>         // additional env vars for the server process
      ExtraArgs: string list }              // additional CLI args (appended to --features razor-support)
```

`defaultClientProfile` uses `defaultClientCapabilities` which sets:
- `TextDocument.Diagnostic = None` (pull diagnostics **not** advertised)
- `Workspace.Diagnostics = None` (workspace pull diagnostics **not** advertised)
- `Workspace.Configuration = Some true` (server pulls `workspace/configuration` on startup)
- `TextDocument.CodeAction.CodeActionLiteralSupport = Some { ... }` (empty `ValueSet`)
- `TextDocument.DocumentSymbol.HierarchicalDocumentSymbolSupport = Some true`
- `Window.WorkDoneProgress = Some true`
- `Experimental = Some {| csharp = {| metadataUris = true |} |}`

`defaultClientProfile` has `AnalyzersEnabled = None` (treated as `false`); only
`AnalyzerTests.fs` sets this to `Some true` via a custom profile.

To test pull diagnostics with analyzers enabled, create a custom profile that sets
`TextDocument.Diagnostic`, `Workspace.Diagnostics`, and `AnalyzersEnabled`:

```fsharp
let analyzerPullDiagProfile =
    { defaultClientProfile with
        AnalyzersEnabled = Some true
        ClientCapabilities =
            { defaultClientCapabilities with
                TextDocument =
                    Some { defaultClientCapabilities.TextDocument.Value with
                            Diagnostic = Some { DynamicRegistration = Some true
                                                 RelatedDocumentSupport = None } }
                Workspace =
                    Some { defaultClientCapabilities.Workspace.Value with
                            Diagnostics = Some { RefreshSupport = Some true } } } }
```

#### Other Test Utilities

- `patchFixtureWithTfm (newTfm: string)` (`Fixtures.fs`) — returns a `patchFixtureDir`
  callback that rewrites `<TargetFramework>` in all `.csproj` files under the fixture
- `activateFixtureWithLoggingEnabled` (`Fixtures.fs`) — shorthand for `activateFixtureExt`
  with `LoggingEnabled = true`
- `getWorkspaceDiagnosticsForUri` (`Tooling.fs`) — helper to extract diagnostics for a
  specific URI from a `WorkspaceDiagnosticReport`
- `waitUntilOrTimeout` (`Tooling.fs`) — polls a predicate with 50ms intervals, fails after
  timeout

### 7.5 Fixtures

#### Temp-dir Preparation

`prepareTempTestDirFrom` copies fixture project files to a temp directory, filtering out
`bin`/`obj`. On macOS, prepends `/private` to the temp path.

**File filter** — only these extensions are copied: `.cs`, `.csproj`, `.sln`, `.slnx`,
`.cshtml`, `.editorconfig`, `global.json`, `.txt`. All other files and `bin`/`obj`
directories are excluded.

#### Directory Conventions

- Directory name matches the `.sln` file name (e.g. `genericProject/genericProject.sln`)
- C# source files live in a `Project/` subdirectory alongside `Project.csproj`
- Multi-project fixtures may omit the `.sln` (e.g. `projectWithSourceGenerator/`)

#### Pre-Build Pattern

Since `bin`/`obj` are excluded from the temp copy, fixtures that need NuGet-restored assets
(e.g. `obj/project.assets.json` for `MSBuildWorkspace` to resolve `AnalyzerReferences` or
source generator DLLs) must be pre-built after the copy. This is done via the
`patchFixtureDir` callback in `activateFixtureExt`:

```fsharp
let private prebuildProject (solutionDir: string) =
    let projectDir = Path.Combine(solutionDir, "Project")
    let psi = ProcessStartInfo("dotnet", "build")
    psi.WorkingDirectory <- projectDir
    // ...
    let proc = Process.Start(psi)
    proc.WaitForExit()

use client =
    activateFixtureExt "someFixture" defaultClientProfile prebuildProject id
```

Fixtures using this pattern:
- `projectWithSourceGenerator` — builds the generator DLL so Roslyn can load it as an analyzer
- `projectWithEditorConfigAnalyzers` — restores the project so `MSBuildWorkspace` sees analyzer references

#### Available Fixtures

| Fixture | Purpose |
|---------|---------|
| `genericProject` | General-purpose C# project used by most tests |
| `razorProject` | ASP.NET MVC project with controllers, views, tag helpers and Razor files |
| `multiFolderWorkspace` | Two separate project folders for multi-root workspace tests |
| `multiTargetProject` | Project targeting multiple TFMs |
| `projectWithEditorConfig` | Project with an `.editorconfig` for formatting-only rules |
| `projectWithEditorConfigAnalyzers` | Project with `.editorconfig` diagnostic severity rules (IDE0040, IDE0051, IDE0032) for analyzer tests |
| `projectWithSlnx` | Project using a `.slnx` solution file |
| `projectWithSourceGenerator` | Project with an incremental source generator for generated-document tests |
| `testDiagnosticsWork` | Project with deliberate errors for diagnostic tests |

### 7.6 Test File Conventions

- **Module-level `[<Test>]` let bindings** — all test files use top-level module functions,
  not `[<TestFixture>]` class style:
  ```fsharp
  module CSharpLanguageServer.Tests.SomeFeatureTests
  // ...
  [<Test>]
  let testSomething () = ...
  ```
- **`.fsproj` compile order matters** — F# requires files in dependency order. New test
  files are added as `<Compile Include="SomeFeatureTests.fs" />` in the `<ItemGroup>`.
  Test files come after `Tooling.fs` and `Fixtures.fs` (which define the harness and
  fixture-activation/pooling functions). Place new entries near related existing test
  files.
- **Naming:** file name matches module suffix (e.g. `AnalyzerTests.fs` →
  `module CSharpLanguageServer.Tests.AnalyzerTests`)

### 7.7 Typical Test Pattern

```fsharp
[<Test>]
let testSomething () =
    use client = activateFixture "genericProject"
    use doc = client.Open "Project/Class.cs"

    let result: SomeType =
        client.Request("textDocument/someMethod", someParams)

    Assert.AreEqual(expected, result)
    // Dispose: didClose → shutdown → kill process → delete temp dir
```

### 7.8 Other Test Categories

| Category | File | How it works |
|----------|------|-------------|
| JSON-RPC transport unit tests | `tests/JsonRpc.Tests/JsonRpcTests.fs` | Calls `startJsonRpcTransport` with in-memory streams (no process) — see [src/JsonRpc/README.md](../src/JsonRpc/README.md) |
| Progress reporter unit tests | `ProgressReporterTests.fs` | Uses a `TrackingLspClientStub` mock |
| CLI diagnose command tests | `DiagnoseCommandTests.fs` | Spawns process with `--diagnose` flag |
| Request scheduling unit tests | `RequestSchedulingTests.fs` | Tests `RequestQueue` directly with no server process |
| CSharp metadata (go-to-decompiled) integration tests | `CSharpMetadataTests.fs` | Integration tests via `LspTestClient` |
| Call hierarchy integration tests | `CallHierarchyTests.fs` | Integration tests via `LspTestClient` |
| Source generator tests | `SourceGeneratorTests.fs` | Uses `prebuildGenerator` callback + `projectWithSourceGenerator` fixture |
| Analyzer / EditorConfig diagnostic tests | `AnalyzerTests.fs` | Uses `prebuildProject` callback + `projectWithEditorConfigAnalyzers` fixture; custom `LspClientProfile` with `AnalyzersEnabled = Some true` and pull diagnostics enabled |
| Internal / cross-cutting tests | `InternalTests.fs` | Tests for internal utilities and cross-cutting concerns |

---

## 8. Adding a New LSP Feature — Checklist

1. **Create handler file** `Handlers/NewFeature.fs` following the handler module pattern
   (export `provider`, `registration`, `handle`)
2. **Add to `.fsproj`** — insert `<Compile Include="Handlers/NewFeature.fs" />` in the
   Handlers section (order matters in F#)
3. **Register in `Lsp/Server.fs`**:
   - Add to `getServerCapabilities` (static capability)
   - Add to `getDynamicRegistrations` (if using dynamic registration)
   - Add to `configureRpcTransport` in the appropriate handler map (`callHandlers` or
     `notificationHandlers`) with the correct `RequestMode`
4. **Write tests** — create `tests/.../NewFeatureTests.fs`, add a fixture under
   `Fixtures/` if needed, use `LspTestClient` + `LspDocumentHandle` pattern
5. **Add test file to test `.fsproj`**
