# Effects: capability typeclasses instead of `IO`

Tracking issue: chrisflav/orchestra#88. This document has a survey of where orchestra's effects
happen, the design of the classes that replace `IO`, the rules for new code, and a phased
migration plan. It also records what the slices done so far showed: usage tracking (phase 1,
#253), the GitHub PR path (phase 2, #254), the queue store (phase 3, #255), the task, run-state
and listener stores with the listener's tick (phase 4, #256), the listener's polling (phase 4b,
#257), where a task pushes, with the entries a dispatch queues (phase 5, #258), kleis with
the secrets file (phase 5b, #262), who a task runs as: its identity, the API client that queued
it and the App installation its token comes from (phase 5c, #263), a task's preparation up to
the sandbox launch, with the entries an agent queues and a resident's Zulip token (phase 5d, #266),
the daemon's decisions around a run, from its claim to its outcome, with the restart resume
(phase 6a, #267), the interactive sessions' and the residents' stores, with the scheduler and the
start-up passes over the sessions (phase 6b, #268), the dashboard's reads of them (phase 6c,
#269), its writes, with an entry's log and the completions (phase 7a, #270), and the clean-up:
the test overrides of the configuration's records, the stores' `IO` instances as named functions,
and the closing summary (phase 7b, #271). Phase 8 then puts the process, git, workspace and sandbox
layer behind classes too, so that a task can be tested end to end: the classes, their `IO`
instances and the fake world first (phase 8a, #277), then the code that drives a run on top of them
(phase 8b, #281), then end-to-end tests of the daemon in the fake world, with a small language for
writing them (phase 8c, #283).
Verification and `Lawful` classes are out of scope here; §10 says where they would attach.

**Status.** Phases 1 to 7b are merged, and #88 was closed by 7b; §11 sums up what they left in
`IO`, and §6.13 gives their cost. Phase 8 (§5.16 to §5.18, §7) goes on from there: 8a added the
classes for processes, git, the workspace and the sandbox; 8b made the task runner, the
interactive sessions' agent and the daemon's per-slot step generic over them; 8c adds end-to-end
tests of the daemon in the fake world (`OrchestraTest.Scenario`, §5.18, which also says how to
write one). Phase 8 is done with 8c; §9 says what stays `IO` after it.

**Contents**

1. [Why](#1-why)
2. [Survey: where the effects are](#2-survey-where-the-effects-are)
3. [The design](#3-the-design)
4. [Interaction with what is already there](#4-interaction-with-what-is-already-there)
5. [The slices: usage tracking, the PR path, the queue, tasks and listeners, polling, forks, kleis, identities, task preparation, the daemon's decisions, sessions and residents, the dashboard's reads and writes, the clean-up, processes and the sandbox, the run loops, scenarios](#5-the-slices-usage-tracking-the-pr-path-the-queue-tasks-and-listeners-polling-forks-kleis-identities-task-preparation-the-daemons-decisions-sessions-and-residents-the-dashboards-reads-and-writes-the-clean-up-processes-and-the-sandbox-the-run-loops-scenarios)
6. [Cost: build time and specialisation](#6-cost-build-time-and-specialisation)
7. [Migration plan](#7-migration-plan)
8. [Rules for new code](#8-rules-for-new-code)
9. [What stays in `IO` on purpose](#9-what-stays-in-io-on-purpose)
10. [Later: `Lawful` classes](#10-later-lawful-classes)
11. [Closing summary](#11-closing-summary)

## 1. Why

Nearly every function in `Orchestra/` returns `IO α`. The type then says nothing about what the
function does. `Usage.markOk` reads a clock and writes one database row, but its type allows it
to spawn processes, delete the data directory, or create a pull request with the PAT. Two things
follow from that:

- **Tests can only use the real world.** A test of `Usage.refresh` would need a real OAuth token,
  a reachable `api.anthropic.com`, and minutes of real time for a backoff to pass, so no such test
  existed. About a hundred of the existing tests (`withTempData`) need a real PostgreSQL server for
  the same reason. The rest of the test seams are global `IO.Ref` overrides
  (`Dirs.dataBaseOverride`, `Store.setUrlOverride`, `skillsDirOverride`,
  `identitiesDirOverride`, `clientsDirOverride`, `secretsOverride`; phase 7b removed the last
  three) or function arguments added for one test (`GitHub.resolveForkWith`,
  `Queue.claimDecision`'s callbacks, `Exec.reclaim`'s `isLeftover`).
- **The type does not show authority.** "This function can use the GitHub PAT" is a fact a
  reviewer has to find by reading the body.

With a capability class per effect family, a function's constraints list what it may do:

```lean
def markOk [Monad m] [MonadClock m] [MonadUsageStore m] [MonadLogger m]
    (backend label : String) (model : Option String := none) : m Unit
```

At `m := IO` this behaves exactly as before. At `m := Fake.M` it runs against a world the test
controls.

## 2. Survey: where the effects are

`Orchestra/` is about 44k lines in 98 modules on master (`Main.lean` and `Orchestrad.lean` add another 2.7k).
The counts below come from grepping each module for the primitive of each family, and they are
approximate.

### Effect families

| Family | Primitive today | Where (main users) | Notes |
|---|---|---|---|
| **Wall clock** | `Std.Time.Timestamp.now` through `Usage.nowEpoch`; `TaskStore.currentIso8601` | ~60 call sites in Daemon, Interactive, Dashboard, Resident/*, Main | `Usage.nowEpoch` became the de facto clock of the whole code base |
| **Monotonic clock, sleep** | `IO.monoNanosNow`, `IO.monoMsNow`, `IO.sleep` | Daemon, Server, Interactive, Exec/Kubernetes, Repo, GitHub (retries), Sandbox | used to time and pace loops, not for decisions |
| **Logging / console** | `IO.eprintln` / `IO.println`, about 470 sites; a private `log` in Server | Daemon (~100), TaskRunner (~75), Server (~65), Kubernetes (~45) | two different things: operator diagnostics (stderr, the daemon log) and **user output** of CLI commands |
| **Config** | `loadAppConfig` (file plus env) | Main, Daemon (its own at start, and the file a queue entry names), Dashboard, Queue, Concert/Evaluation | after loading, `AppConfig` is passed **as a value** almost everywhere. That is already the right shape (§3.4) |
| **Record stores (PostgreSQL)** | `Store.run` / `Store.transaction` | Queue (21), TaskStore (12), Interactive/Store (11), Resident/Inbox (9), Resident/Schedule, Resident/Watch, Listener, RunState, Usage | one family per table group: queue, tasks, run state, listener state, interactive sessions, resident data, usage |
| **File stores** | `IO.FS.*` under `Dirs.dataBase` / `Dirs.configBase` | Identity, ApiClient, Skill, Queue (pid, interrupted, socket), Secret, Resident/EnvFile | small JSON or line files, each with a global override `IO.Ref` for tests |
| **GitHub: App** | `createJWT`, `getInstallationId`, `createInstallationToken`, `forkRepo`, `createRepoInOrg`, `probeWriteAccess` | TaskRunner, Interactive, Listener, Daemon, Server, Config | curl/`gh` subprocesses (`GitHub.lean`, 27 process sites) |
| **GitHub: PAT** | `createPullRequest`, `mergePullRequest`, comments, labels, reviews, `getPrReviewThreads` | Server (the MCP tools), Listener, Dashboard | the PAT was passed as a `String` argument; the MCP tools now hold it in `PatT` (phase 2) |
| **kleis** | `Kleis.mint`, revoke, spec handling (curl) | TaskRunner, Interactive, Listener, Identity, Resident/Zulip | mints a credential per task |
| **Model provider** | `Utils.Http.postBearerFull` | Usage (the poll), Oidc, Resident/Zulip, Client/ApiClient | each call carries a different credential |
| **Process spawning, sandbox** | `IO.Process.spawn` / `output` | Exec/{Local,Landrun,Kubernetes,Backend,Spec}, Sandbox, Repo (git), TaskRunner, Daemon, Secret, Utils/{Files,Tree} | the boundary to the outside world; classes since phase 8a (§5.16), see §9 |
| **Filesystem (general)** | `IO.FS.*` | Repo (28), Exec/Kubernetes (22), Store/Import, Agents/*, Migrate | worktrees, logs, agent config files |
| **Randomness, ids** | `/dev/urandom` (Interactive session UUIDs); `Config.uniqueToken` (monotonic clock plus counter) | Agents/Claude, TaskStore, Interactive | |
| **Environment variables** | `IO.getEnv` | Dirs, Config, Store/Connection, Kleis, Oidc, Client, Agents/*, TimeZone | mostly read once at startup |
| **Sockets, daemon IPC** | `Std.Internal.IO` TCP, `UnixSocket` FFI, `Signals` FFI | Server, Dashboard, Daemon, Sandbox, Utils/UnixSocket | event loops |
| **Concurrency** | `IO.asTask`, `Std.Mutex`/`BaseMutex`, `IO.Promise`, `IO.CancelToken`, global `IO.Ref`s | Daemon (19 task sites, 14 refs), Interactive (39 refs), Server, Sandbox, Exec/Backend, Repo, ConcertManager | the skeleton the logic runs inside |

### Hot spots

The big modules, with what they mix:

| Module | Lines | Effects |
|---|---:|---|
| `Dashboard` | 3348 | HTTP handlers. Reads every store, writes some; config; logging |
| `Exec/Kubernetes` | 2832 | `kubectl` processes, files, sleeps. A sandbox backend (§9) |
| `Interactive` | 2214 | sessions: store, processes, refs/mutexes, clock, kleis, usage |
| `Listener` | 2026 | GitHub polling, listener store, config, dispatch into the queue |
| `Queue` | 1943 | queue store, pid/socket files, cancel notes (global ref) |
| `Config` | 1900 | parsing (pure) plus `loadAppConfig`/`uniqueToken` |
| `Daemon` | 1745 | the worker pool: tasks, mutexes, sleeps; calls Queue, Usage, TaskRunner, Listener, Resident |
| `Usage` | 1690 | clock, usage store, provider probe, logging. **Converted in phase 1** |
| `TaskRunner` | 1650 | clone/checkout (Repo), kleis, GitHub App, sandbox launch, task store, usage marks |
| `Server` | 1451 | MCP JSON-RPC over TCP; tool handlers call GitHub (PAT/App), queue |
| `Repo` | 1392 | git processes and the filesystem |

Usually only a small part of each hot spot is decision logic that would profit from a fake world:
the claim decision, the put-back schedule, the PR-creation rules, a listener's dispatch rule. Much
of that is already factored out as pure functions (`Queue.claimDecision`, `Usage.chooseFrom`,
`Listener.rateLimitHit?`). What is untested is the thin layer that loads state, calls the pure
function, and writes the result back. Most of the value of this refactor is in that layer.

## 3. The design

### 3.1 One class per authority, not per transport

A class names **what may be touched**, not how it is reached:

- per table group for the stores: `MonadUsageStore`, later `MonadQueueStore`,
  `MonadTaskStore`, …;
- per credential for remote services: `MonadUsageProbe` (an agent source's OAuth token against
  the provider), later `MonadGitHubPat`, `MonadGitHubApp`, `MonadKleis`.

There is deliberately no `MonadHttp` and no `MonadDatabase`. If there were, a function allowed to
poll a subscription would also be allowed to merge a pull request, and the class would
document nothing. Transport-level helpers (`Utils.Http`, `Store.run`) remain, as the
implementation of the `IO` instances.

### 3.2 Granularity and naming

- A class has the **few operations one subsystem needs**, at the level where the subsystem's
  logic begins. For a store, that means **rows rather than domain records**: converting a row,
  and deciding what to do with one that does not convert, stays in the generic code, so the fake
  runs that logic instead of replacing it (`MonadUsageStore` has
  `usageSourceRow`/`saveUsageSourceRow`, not `loadState`/`saveState`).
- An operation is **one statement or one transaction** of the `IO` implementation. A class does
  not promise atomicity across two operations when the database version never had it. When a
  caller needs a multi-step write to be atomic, that write becomes a single operation
  (`writeUsageWindowRows drop change add`).
- **Read and write stay together by default.** Split them (`MonadQueueRead` ⊂ `MonadQueueStore`)
  only where a consumer really is read-only and that matters for review. The dashboard and the
  CLI listings against the queue and task stores are the expected cases.
- **Names.** `Monad<Thing>` for the class, with operations named after the thing
  (`usageSourceRow`, `postProbe`), exported so call sites read naturally. Avoid names Lean already
  uses in modules that `open Lean`: hence `MonadLogger`, not `MonadLog`, and a future
  `MonadEnvVars`, not `MonadEnv`.

### 3.3 Composition: explicit constraints, no bundles (yet)

Each declaration lists the classes it uses:

```lean
def refresh {m : Type → Type} [Monad m] [MonadExceptOf IO.Error m] [MonadClock m]
    [MonadUsageStore m] [MonadUsageProbe m] [MonadLogger m]
    (cfg : AppConfig) (backend label : String) (running : Option Nat := none)
    : m (Except String Bool)
```

The alternative is a bundled class per subsystem
(`class MonadUsage m extends MonadClock m, MonadUsageStore m, …` with a blanket instance). That
is shorter at each definition, but:

- the constraint no longer says what *this* function does, which defeats the point;
- typeclass resolution has to unfold the bundle at every call site, and diamonds between two
  bundles that share `MonadClock` make instance resolution and error messages worse;
- a `variable [MonadClock m] [MonadUsageStore m] …` section header gives most of the brevity
  without either cost. Instance-implicit section variables are included only in the declarations
  that use their type, though, so each declaration still carries the whole list.

Revisit this if a module's constraint lists grow past about six classes. That would also suggest
the module mixes too much.

### 3.4 Configuration is a value, not a class

The issue lists "read configuration" as an interface. The survey shows that `AppConfig` is
already loaded once at the edge (`loadAppConfig` in `Main`, the daemon's start) and **passed
as an argument** everywhere else (`refresh (cfg : AppConfig) …`). That is better than a class: it
is pure, a test builds one with a structure literal (`cfgWith` in `UsageEffectsTest`), and there
is no question of when it is re-read. So:

- keep passing `AppConfig` (or the narrower sub-structure a function needs) explicitly;
- a `MonadConfig` class is added only for code that **reads a configuration file other than its
  own**: the `config_path` a queue entry names, which the daemon reads when it decides on the entry
  (phase 6a, §5.11). The daemon does not reload its own configuration at all; a changed file takes
  effect at its next start. So there is no reload to give a class, and none is planned;
- a `ReaderT AppConfig` layer is allowed for deep call chains, and the lift instances
  (§4.1) make every capability class work through it.

### 3.5 `IO` instances

Each class's `IO` instance is in the class's own module. It is **moved, not rewritten**: the code
that used to sit inline at the call site becomes the instance body, unchanged, so behaviour is
preserved by construction. For the slice:

| Class | Module | `IO` instance = the former inline code |
|---|---|---|
| `MonadClock` | `Orchestra/Effects/Clock.lean` | `Std.Time.Timestamp.now` (seconds and nanoseconds), and `IO.sleep` |
| `MonadLogger` | `Orchestra/Effects/Logger.lean` | `IO.eprintln` |
| `MonadUsageStore` | `Orchestra/Effects/UsageStore.lean` | the `query%` / `HasModel` statements formerly in `Usage.lean` |
| `MonadUsageProbe` | `Orchestra/Effects/UsageProbe.lean` | `Utils.Http.postBearerFull` |
| `MonadGitHubPat` | `Orchestra/Effects/GitHubPat.lean` | the `GitHub` `gh` helpers, called with the PAT from `PatT`'s reader |
| `MonadGitHubApp` | `Orchestra/Effects/GitHubApp.lean` | `createJWT`, `createInstallationToken`, `createPullRequestOnRepo`, `createRepoInOrg`, `probeWriteAccessRetrying`, `forkRepo`, and `TaskRunner`'s installation lookup (`getInstallationId?`/`getInstallationId`), with the App id and key path from `AppT`'s reader; and the `forkResolutions` ref |
| `MonadQueueRead`, `MonadQueueStore` | `Orchestra/Effects/QueueStore.lean` | the `query%` / `HasModel` statements formerly in `Queue.lean`, one per `QueueEntryQuery` case, and the reads and writes of the interrupted list |
| `MonadTaskRead`, `MonadTaskStore` | `Orchestra/Effects/TaskStore.lean` | the statements formerly in `TaskStore.lean`, one per `TaskQuery` case, and the series pointers |
| `MonadRunStateStore` | `Orchestra/Effects/RunStateStore.lean` | the statements formerly in `RunState.lean`, with `TaskStore.currentIso8601` stamping a write |
| `MonadListenerStore` | `Orchestra/Effects/ListenerStore.lean` | the statements formerly in `Listener.lean`, and `listenerStateLock` around the read-modify-write |
| `MonadGitHubPoll` | `Orchestra/Effects/GitHubPoll.lean` | `Listener`'s `runGhApi` and `reactToComment`, with each repository's PAT from `PollT`'s reader |
| `MonadIdGen` | `Orchestra/Effects/IdGen.lean` | `uniqueToken`, which `TaskStore.generateId` is |
| `MonadKleis` | `Orchestra/Effects/Kleis.lean` | `Kleis`'s `postAdmin` and `getAsBearer` (`curl` straight to kleis, the issuer credential read each time; private to the module again), with the `KleisConfig` from `KleisT`'s reader, which also answers its grants and TTL (`kleisTerms`); and the sandbox's CA bundle (`bundleOf`, `caBundle`, with `caPem` and `systemBundle?`, moved there from `Kleis`) |
| `MonadSecrets` | `Orchestra/Effects/Secrets.lean` | `loadSecrets` |
| `MonadIdentityStore` | `Orchestra/Effects/IdentityStore.lean` | `Identity`'s reads of `<config>/identities` (the listing, a record with its secrets filled in, its `AGENTS.md`), with the directory layout they use; since phase 7b also on `IdentityDirT`, the same reads in a directory given as a value (`Identity.Dir`) |
| `MonadApiClientStore` | `Orchestra/Effects/ApiClientStore.lean` | `ApiClient`'s reads of `<config>/clients` (the listing, a file's text), with `clientsDir`; since phase 7b also on `ClientsDirT`, in a directory given as a value (`ApiClient.Dir`) |
| `MonadMemoryDirs` | `Orchestra/Effects/MemoryDirs.lean` | `TaskRunner.resolveMemoryDirs`'s `createDirAll` under `<data>/memory`, and `Identity.ensureMemoryDir`, with the layout they use |
| `MonadConfig` | `Orchestra/Effects/Config.lean` | `loadAppConfig (some path)`: the configuration file a queue entry names, read when the daemon decides on the entry; and `loadAppConfig none`, the process's own `config.json`, which the dashboard reads again per request (`loadDefaultConfig`) |
| `MonadInteractiveStore` | `Orchestra/Effects/InteractiveStore.lean` | the statements formerly in `Interactive/Store.lean`, one per `SessionQuery` case, the transcript's window and the session tokens, with `TaskStore.currentIso8601` stamping a token |
| `MonadResidentStore` | `Orchestra/Effects/ResidentStore.lean` | the statements and transactions formerly in `Resident/Inbox.lean`, `Resident/Schedule.lean` and `Resident/Watch.lean`, with `TaskStore.currentIso8601` stamping an item, a schedule and a watch |
| `MonadTimeZones` | `Orchestra/Effects/TimeZones.lean` | `TimeZone.loadZone`, the host's zone database |
| `MonadDaemonClient` | `Orchestra/Effects/DaemonClient.lean` | the dashboard's round trip to the queue daemon's control socket (`askDaemon`'s connect, send, read and close), with `Queue.socketFile` |
| `MonadProcess` | `Orchestra/Effects/Process.lean` | `runProcess` is `Repo.runGit`'s former spawn, drain and timeout (`Process.runProcessIO`), which `runGit` and `runGh` call; a spawned process is `IO.Process.spawn` with both streams drained into one channel |
| `MonadGit` | `Orchestra/Effects/Git.lean` | one `Repo.runGit` (or `runGitOutput`) per operation, hardened as every daemon-side git is |
| `MonadWorkspace` | `Orchestra/Effects/Workspace.lean` | the `Repo` entry points `TaskRunner` calls before the sandbox (`ensureCloned`, `ensureSlot`, `ensureTaskCheckout`, `prepareCheckout`, `prepareScripts`, …), called unchanged |
| `MonadSandbox` | `Orchestra/Effects/Sandbox.lean` | the fields of the `Exec.Backend` in `SandboxT`'s reader, of the `Exec.Session` it opens and of a run's `Exec.Handle` (wrapped by `Process.ofHandle`), called unchanged: the three backends are its implementations |

### 3.6 Test instances: a fake world

`OrchestraTest/Fake.lean` defines one `Fake.World` structure with a section per family, and
`Fake.M := EStateM IO.Error Fake.World` with an instance of every class:

- **clock**: a field (`epoch`), moved with `Fake.advance secs`;
- **logger**: lines appended to `log`;
- **stores**: arrays of rows, and ids assigned on insert as the database does. A read that selects
  rows (`QueueEntryQuery`) is a filter the fake implements from the case's documentation
  (`QueueEntryQuery.selects`), and answers newest first;
- **remote calls**: a **script** of answers consumed in order (`probeAnswers`), and a **record**
  of every request (`probeCalls`). This is the "PR stack" the issue asks for. Phase 2 added
  GitHub in the same way: `prsOpened`, `merges`, `comments`, `tokensMinted`, `reposCreated` record
  what was asked for, `prViews`, `repoLabels`, `issueLabels`, `reviewCommentPrs` are what GitHub
  answers with. Phase 4b added a listener's view: `gitHubPages` answers reads by endpoint,
  `gitHubGets` and `reactions` record them. Phase 5 added the App's say on forks: `pushAccess` answers,
  `pushProbes`, `forksMade` and `knownForks` record. Phase 5b added kleis: `kleisAnswers` is a
  script of answers in request order, `kleisCalls` records every request with its JSON body, and
  `secrets` is the secrets file. Phase 5c added the configuration directories: `identities` and
  `clients` hold the records as text, and the App answers `installationFor` from `installations`
  and records each lookup in `installationLookups`. Phase 5d added the rest of a task's preparation:
  `memoryDirs` records each memory directory made, `kleisBundles` each CA bundle written, and a wait
  (`sleepMs`) is recorded in `slept` and moves the clock on instead of waiting. Phase 6a added the
  configuration files a queue entry may name, `configFiles`, by path. Phase 6b added the sessions'
  tables (`sessions`, `sessionEvents`, `sessionTokens`), the residents' (`inbox`, `spend`,
  `residentRuntimes`, `schedules`, `watches`, with `residentIds` counting the ids handed out as a
  sequence does) and the zones the host knows besides UTC (`zones`, built with `Zone.ofPosix`).
  Phase 6c reads the process's own configuration as `configFiles`' `config.json`, and adds a
  schedule stored but not read back (`scheduleReadBackFails`). Phase 7a added the queue daemon's
  socket: `daemonAnswers` is a script of the lines it answers with, or why there is none, and
  `daemonRequests` records every request; with no answer left, nothing is listening. Phase 7b
  added the daemon's claims made while it handles a request (`daemonClaims`), the race a client's
  withdraw can lose. Phase 8a added processes scripted per command (`processRules`) and recorded
  as started (`processes`), a disk of directories that may be git repositories (`dirs`) with one
  store of commits (`gitCommits`), GitHub's repositories (`gitRemotes`) and the pushes they took
  (`gitPushes`), the workspace's calls and removals, and a sandbox whose sessions are recorded
  (`sandboxes`) and whose runs are scripted agents (`agentScripts`) that edit, commit and push on
  the fake disk (§5.16);
- **ids**: counted (`idsMinted`), so a test knows the id the next record gets;
- **callbacks the test writes**: where the generic code takes the part that stays `IO` as an
  argument (`Listener.runTick`'s poll and dispatch, §5.5), the test passes a `Fake.M` function
  that logs what it was handed;
- **fault injection**: a field per failure a test needs (`failWindowWrites`, `gitHubFailure`,
  `failInterruptedWrites`, `reactionFailure`, `forkFailure`, `bundleFailure`, `gitFailure`,
  `sandboxFailure`), or a count of the next writes that fail
  (`failListenerWrites`), for a store that comes back.

`EStateM` rather than `StateT World (Except IO.Error)`: in `EStateM` a thrown error keeps the
state it was thrown in. That matches `IO`, where a write made before a later failure stays made,
and a test can check that a caught failure was logged.

The fake is pure, so a test built on it needs no database, no network and no waiting, and it
cannot flake on timing. The fifteen new tests in `UsageEffectsTest` run in milliseconds in
total. A single `withTempData` test costs at least 0.3 s for schema creation and migrations.

The fake is meant to be simple: it implements what the class documents and nothing more. If a
test passes against the fake and the same scenario fails against PostgreSQL, the class's contract
has a gap, and the doc comment is what needs fixing. The `withTempData` tests that run the `IO`
instances against PostgreSQL stay. They test the instance, and the fake tests the logic.

## 4. Interaction with what is already there

### 4.1 Monad stacks and `ReaderT`

Orchestra has very few transformer stacks: `TestM := ReaderT AppConfig (StateT TestState IO)`,
`Workflow`'s `StateT … Concert`, and the database's `PostgreSQL.M`. Every class gets a
low-priority lifting instance, the same pattern Lean core uses for `MonadEnv` and `MonadLog`:

```lean
instance (priority := low) (m n) [MonadLift m n] [MonadClock m] : MonadClock n where
  epochSecs := liftM (epochSecs : m Int)
```

A generic function therefore runs in `IO`, in any `ReaderT`/`StateT`/`ExceptT` over `IO`, in
`TestM`, and in any stack over `Fake.M`, with no change at the call site. The direct `IO`
instance has normal priority and is found first. The lift is tried only when nothing more direct
exists.

### 4.2 Exceptions

- A generic function that only **propagates** failures needs no constraint. Whatever the
  operations throw passes through `m` unchanged.
- A function that **catches** or **throws** asks for `[MonadExceptOf IO.Error m]`, with the
  exception type `IO` already uses, and names that type where it catches or throws:
  `try … catch e : IO.Error => …` (which elaborates to `tryCatchThe IO.Error`) and
  `throwThe IO.Error …`. At `m := IO` that is exactly what `try … catch e => …` and `throw` were.
- Not `[MonadExcept IO.Error m]`. `MonadExcept` makes the error type an `outParam`, one per monad,
  so `ExceptT String IO` has `MonadExcept String` and no `MonadExcept IO.Error`: a generic function
  with that constraint cannot be used in such a stack at all. `MonadExceptOf` is indexed by the
  error type, and every layer passes `MonadExceptOf IO.Error` through from `IO` or `Fake.M`
  underneath. `GitHubEffectsTest` has `example`s that use `Usage.refresh` and `evalGitHubTool` in
  `ExceptT String IO`, and a test that catches a refused merge as an `IO.Error` inside
  `ExceptT String Fake.M`. (Phase 1 used `MonadExcept`; phase 2 switched it.)
- No new error types are introduced by this refactor. Where a function returns
  `Except String α` today it keeps doing so. Changing error types is a separate decision, and
  mixing it in would make "behaviour unchanged" impossible to review.
- `EIO ε`/`BaseIO` code (`toBaseIO` conversions, `IO.asTask` results) stays at the `IO` level.

### 4.3 Concurrency: what must stay `IO`

`IO.asTask`, `IO.wait`, `IO.Promise`, `IO.CancelToken`, `Std.Mutex`/`BaseMutex`, `IO.Ref`s and
`initialize`d globals belong to the **skeleton**: the daemon's worker pool, the server's accept
loop, the interactive session manager, the sandbox's stream readers. They stay in `IO`, for three
reasons:

1. there is no meaningful fake: a "fake mutex" in a single-threaded test monad tests nothing;
2. `IO.asTask` needs an `IO` (or `BaseIO`) action anyway; a generic action would be instantiated
   at `IO` before it is forked;
3. the decisions made inside the skeleton are what is worth testing, not the skeleton.

The rule is that **generic code is single-threaded logic**. The skeleton calls it at `m := IO`:
`Daemon` forks a fiber that runs `Usage.refreshAll appConfig backend` with `m := IO`, unchanged.
If a decision needs to know about concurrency, for example "how many agents are running on this
source", the skeleton computes it and passes it in as a value (`running : String → Nat`), as
the code already does. A cancellation token is likewise passed as a value only within the `IO`
layer.

### 4.4 Global `IO.Ref` overrides

The `*Override` refs existed only so that tests could redirect a store. A store that got a class no
longer needed its override for the tests that moved to the fake world, and removing the refs was
the last step of the plan. Phase 7b removed those of the configuration's records,
`identitiesDirOverride`, `clientsDirOverride` and `secretsOverride` (§5.15). Four stay, each for a
reason that is not a missing class:

- `Dirs.dataBaseOverride` and `Store.setUrlOverride` are what `withTempData` sets. Every test of a
  store's `IO` instance against PostgreSQL runs under them, and those tests stay (§3.6): they test
  the instance, and the fake tests the logic.
- `Listener.listenersConfigDirOverride` and `Skill.skillsDirOverride` redirect the listener and
  skill files, which stay `IO` (§9) and whose tests are about the files.

## 5. The slices: usage tracking, the PR path, the queue, tasks and listeners, polling, forks, kleis, identities, task preparation, the daemon's decisions, sessions and residents, the dashboard's reads and writes, the clean-up, processes and the sandbox, the run loops, scenarios

### 5.1 Why `Usage`

The candidates were (a) the queue store plus the GitHub PR-creation path, and (b) usage-limit
tracking (`Orchestra/Usage.lean`). The slice is (b):

- **Self-contained.** One module whose effects are exactly four narrow families: clock, two
  tables, one remote call, log lines. It has no mutexes, no tasks and no subprocesses. (a) means
  `Queue` (1.9k lines, claim mutex, transactions) plus `Server`'s MCP handlers
  plus both GitHub credentials, which is a far larger diff before the first test exists.
- **Covers every design question anyway.** A store at row level, a remote call with a
  credential, recording and scripting it, a clock, `try`/`catch` (`MonadExceptOf IO.Error`),
  logging, and about 60 call sites across Daemon, Interactive, Dashboard, Main and Resident that
  must keep compiling unchanged in `IO`.
- **Highest test value per line.** The pure core (`chooseFrom`, `availabilityOf`,
  `recordWindows`) was already well tested. The layer around it, `refresh`, the backoff gate in
  `ensureFresh`, `refreshAll`'s error isolation, `markLimited` borrowing a polled reset,
  `markUsed`'s tick, had no tests. That layer is where the incidents described in the module's
  own comments happened: the 2026-09-27 queue stall, and the 429 that blinded every caller for
  five minutes.

### 5.2 What changed in phase 1

- `Orchestra/Effects/{Clock,Logger,UsageStore,UsageProbe}.lean` define the classes, their `IO`
  instances and the lift instances. `Orchestra/Effects.lean` imports them all.
- `Orchestra/Usage.lean`: `nowEpoch`, `nowDispatchTick`, `loadState`, `saveState`, `loadHistory`,
  `saveHistory`, `recordPoll`, `selectSource`, `markUsed`, `markLimited`, `markOk`,
  `fetchUtilization`, `refresh`, `refreshAll`, `ensureFresh` and `resolveLabel` are generic. Their
  bodies are unchanged except that `IO.eprintln` became `logLine` and the inline SQL became class
  operations. `legacyUsageDir` stays `IO`: it belongs to the one-off file import.
- `Store.keepConvertible` is generic in its logger, because `loadHistory` uses it. Its other
  callers are in `IO` and unchanged.
- No caller changed. `Usage.nowEpoch` is now `[MonadClock m] → m Int`, and every existing
  `(← Usage.nowEpoch)` in `IO` elaborates with `m := IO`.
- `OrchestraTest/Fake.lean` is the fake world, and `OrchestraTest/UsageEffectsTest.lean` has
  fifteen new tests: the probe request's shape and token; a quiet poll retiring the account-wide
  block but not a model-scoped one; a 429 holding polls off for exactly `retry-after` and then
  polling again; the short backoff after a transport failure; a failed history write leaving the
  poll stored and logged; `refreshAll` isolating one source's failure from the next; no probe spent
  when polling is off or the source is an API key; `markLimited` borrowing the polled reset, or
  falling back to the default or the agent's hint; `markOk` through the store; an unreadable row
  reported and read as blank; `resolveLabel` failing over, refusing, and recovering when the
  blocks lift; polling a stale source first; and `distribute` round-robining through the real
  `markUsed` tick within one wall-clock second.

As a check that the new tests test something, removing the backoff gate from `ensureFresh` (polling a
stale source even while `pollAfter` is in the future) fails
`ensureFresh_a429HoldsOffForRetryAfterAndThenPollsAgain`. Every one of the other 1254 tests
still passes with that change.

### 5.3 Phase 2: the GitHub PR path

- **Classes.** `MonadGitHubPat` (open a pull request on the upstream, read its merge state,
  merge, read and write labels, read review threads, post comments, reviews and replies) and
  `MonadGitHubApp` (mint an installation token, open a pull request on the fork as the App, create
  a repository in the organisation). No operation takes a token: the credential is in the
  instance, on `PatT` and `AppT` (§7.1).
- **Operations are single requests.** `GitHub.mergePullRequest` read the pull request's state,
  decided with `mergeBlockedReason`, and then merged. `GitHub.setIssueLabels` read two label lists,
  planned with `planLabelChange`, and then wrote. Each became generic code in
  `Effects/GitHubPat.lean` over two to four class operations (`pullRequestMergeState`,
  `requestMerge`, `repoLabels`, …), so the fake runs the decision instead of replacing it (§3.2).
  The `IO` halves are the two `gh` commands, now `GitHub.pullRequestMergeState` and
  `GitHub.requestMerge`, unchanged. `GitHub.setIssueLabels`'s `IO` version had no other caller and
  is gone. Opening a pull request stays one operation: `ensureLabels` and `gh pr create` are what
  the `IO` helper does, and the fake creates missing labels the same way.
- **`Server`.** The seven GitHub tool arms of `evalToolCall` (`refresh_token`, `create_pr`,
  `merge_pr`, `label_issue`, `create_repository`, `get_pr_comments`, `comment`) moved verbatim into
  `evalGitHubTool`, generic over `MonadLogger`, `MonadGitHubPat`, `MonadGitHubApp` and
  `MonadExceptOf IO.Error`. Its arguments are a `GitHubToolScope` (repository, granted tools,
  installation id, issue number, PR labels, organisation), which holds no credential.
  `evalToolCall` keeps the kleis gate and the non-GitHub tools, and runs the GitHub ones with
  `withApp state.appId state.privateKeyPath <| withPat state.pat <| evalGitHubTool …` at
  `PatT (AppT IO)`. The `state.pat.isEmpty` checks became `hasPat`, which `PatT` answers from the
  same string. The existing `IO` tests of the refusals (`MergePrTest`, `LabelIssueTest`,
  `CreateRepositoryTest`, `KleisTest`, `InstallationFallbackTest`, …) still go through
  `evalToolCall` and are unchanged.
- **One difference in the log line, not in behaviour.** The server's private `log` wrote
  `[mcp] …` with `putStrLn` and then `flush`; `evalGitHubTool` writes the same line through
  `logLine`, which is `IO.eprintln` without the explicit `flush`. Standard error is unbuffered in
  C, and `Utils.Streams` makes it auto-flushing when it is redirected to a file, so the flush did
  nothing.
- **Tests.** `GitHubEffectsTest` has nineteen tests in `Fake.M`: an upstream PR opened with the
  PAT, headed at the fork's branch and carrying the configured labels (created first); a fork PR
  opened as the installation with no PAT at all; no PAT, no grant or no installation opening and
  minting nothing; a GitHub failure turned into the tool's error and logged; a clean merge with
  the method asked for; conflicting, behind, draft and already-merged PRs refused with their
  reason and not merged, and an `UNSTABLE` one left to GitHub; relabelling that writes only what
  changes, and an unknown label refused before anything is written; issue comments, reviews with
  inline comments and new inline comments posted where they belong; a reply to another PR's
  comment refused; `refresh_token` and `create_repository` minting from the right installation
  without logging the token; and the `MonadExceptOf` stacks of §4.2.
- **Left for later.** Fork resolution and the checkout's installation fallback
  (`GitHub.resolveFork`/`resolveForkWith`, `forkRepo`, `probeWriteAccess`,
  `InstallationFallbackTest`) use the App credential too, but they are `TaskRunner`'s preparation
  of a task, not the PR tools, and move with it in phase 5. So do `TaskRunner`'s own label writes
  and the listener's polling (phase 4b, §5.6).

As a check, removing the `mergeBlockedReason` refusal from the generic `GitHub.mergePullRequest`
fails `mergePr_aBlockedPrIsRefusedWithTheReasonAndNotMerged` and
`mergePullRequest_throwsIOErrorThroughAnExceptTOfItsOwn`, and nothing else.

### 5.4 Phase 3: the queue store

- **Classes.** `MonadQueueRead` (entry rows by query, counts, a page, an entry's status history,
  concert runs, the interrupted list) and `MonadQueueStore`, which extends it with the writes (an
  entry row with its status change, a concert run row, the interrupted list). One class pair for
  the three tables and the file, because they are one authority: the queue's records. The pid
  file and the socket stay `IO` (§9). `MonadQueueStore` extends `MonadQueueRead` rather than
  standing beside it, so that a writer lists one class; that is the read/write split of §3.2, not
  a bundle of unrelated authorities.
- **Queries as a value.** `Queue` made eleven different `SELECT`s on `queue_entry`. Rather than
  eleven operations, a read takes a `QueueEntryQuery`, with one case per statement, and the `IO`
  instance has the statements exactly as they were (`QueueEntryQuery.querySet`). Rows, counts and
  pages share that one definition, as the database statements did. Each case documents its order,
  including the three that have none (`pendingEntries` sorts its rows itself, by `claimOrder`), so
  no statement gained an `ORDER BY`. `countByStatus`'s six counts are still one connection
  (`countQueueEntries` takes an array).
- **The status-change decision stays generic.** `saveEntry` read the status on record and wrote
  the entry and, when the status changed, an event, on one connection. That is now one operation,
  `saveQueueEntryRow row change`, where `change` is the pure function from the previous status
  to the event to record. So the instance keeps the statement order and the connection, and the
  fake runs `Queue`'s rule (first write as the submitter, a change as its writer, no event for an
  unchanged status) instead of its own. The event's timestamp is the instance's: `IO` still runs
  `TaskStore.currentIso8601`, the fake uses its clock.
- **Record numbers are the store's.** A record's number (`orchestra#1234`, `docs/storage.md`) is
  given on its first write, so it is part of `saveQueueEntryRow` and `saveTaskRow` rather than an
  operation of its own: the `IO` instance reads the row on record and keeps its number, or takes
  the one `record_number` holds for it, allocating it if there is none, on the same connection
  (`Store.recordNumberFor`), and writes with an upsert that keeps a number already on the row
  (`Store.saveKeepingNumber`); the fake keeps a counter (`World.recordNumbers`) and the rows
  (`World.recordNumberRows`) by the same rule. Lookups by number are `byNumber` cases of
  `QueueEntryQuery` and `TaskQuery`.
- **Generic.** `saveEntry`, `entryHistory`, `loadEntry`, `loadAllEntries`, `clientEntriesPage`,
  `pendingEntries`, `activeEntries`, `runningEntries`, `runningPerAuthSource`, `entryForTask`,
  `carriedForContinuation`, `findEntry`, `countSpawnedBy`, `findByExternalId`, `continuationOf`,
  `countActiveOfClient`, `entriesOfConcert`, `countByStatus`, `entriesPage`,
  `hasActiveEntryForListener`, `cancelIfStillPending`, `cancelDependents`, the interrupted list,
  `markStaleRunningAsUnfinished`, `cancelStaleConcertEntries` and the concert-run functions. The
  bodies are unchanged except for the class operations, `IO.eprintln` → `logLine`, and
  `catch e : IO.Error` (§4.2). `queueDir` and `interruptedFile` moved to `Effects/QueueStore.lean`,
  still in `Orchestra.Queue`.
- **No caller changed.** About 200 call sites in `Daemon`, `Dashboard`, `Server`, `Listener`,
  `Interactive`, `Concert/*`, `Main` and the tests elaborate with `m := IO`, or
  through the lift instances in the CLI's and tests' stacks. The `withTempData` tests of the store
  (`QueryTest`, `QueueInspectTest`, `ReattachTest`, `StaleTaskTest`, …) still run the `IO`
  instance against PostgreSQL, unchanged.
- **Tests.** `QueueEffectsTest` has nine tests in `Fake.M`: which writes record a status change,
  as whom and when; an entry put back three times while its node is away being held for 20
  minutes *as read back from its row*, passed over until then and claimable in its age order
  after, and a busy put-back clearing the hold; pending entries in claim order whatever order the
  store answers in; the cancel cascade following a chain of continuations and leaving a running
  one alone; the startup sweep appending to the interrupted list before writing the entries,
  keeping adopted entries, and still sweeping (and logging why nothing will be resumed) when the
  list cannot be written; stale concert steps and runs cancelled on startup and nothing else; an
  unreadable row logged and left out; and `findEntry`, `countByStatus`, `entriesPage`'s window and
  total, `runningPerAuthSource`, `carriedForContinuation` against one small queue.
- **Left for later.** The functions that also read or write task records stay `IO` and move with
  `MonadTaskStore` in phase 4: `markTaskUnfinished`, `reconcileStaleTaskRecords`, `chainPrompts`,
  `sessionOwner`/`sessionFor` and `resumeInterrupted` (which also reloads a config and prints to
  standard output). They call the generic queue functions at `IO`. `claimDecision` keeps its
  `IO` callbacks (`ClaimContext.resolveAuth`, `predecessorOf`, `slotOccupant`); it is the daemon's
  claim, and moves with it in phase 6. The in-memory `cancelNotes` belong to the skeleton (§4.3).
- **The phase-2 tool list.** The seven GitHub tools were listed in three places in `Server`
  (`replacedByKleis`, the dispatch in `evalToolCall`, `evalGitHubTool`) and a fourth in
  `kleisReplacedTools`. `ToolCall.gitHubToolName?` is now the one list: the kleis gate and the
  dispatch use it, `evalGitHubTool` refuses anything it does not name, so a GitHub tool added
  later is gated or not served. `gitHubTools_theGateTheDispatchAndTheToolAgree` runs one call of
  every `ToolCall` kind (an exhaustive match makes a new kind fail to compile until it is added)
  through all three and checks `kleisReplacedTools` against the list.

As a check, removing the `try … catch` around the write of the interrupted list in
`markStaleRunningAsUnfinished` (so that a full disk stops the startup sweep) fails
`markStale_sweepsEvenWhenTheListCannotBeWritten`, and nothing else: no test before could make
that write fail.

### 5.5 Phase 4: task records, run state, listener state and the listener's tick

- **Classes.** `MonadTaskRead` ⊂ `MonadTaskStore` (the `task` and `series` tables; the read-only
  half is for the listings, as with the queue), `MonadRunStateStore` (`task_run_state`) and
  `MonadListenerStore` (`listener_state`). One authority each: what orchestra remembers of a run,
  where a running task has got to, what a listener has seen. Reads take a `TaskQuery`, one case
  per statement, as the queue's do (§5.4).
- **The listener lock is in the instance.** `modifyListenerState` took a process-wide
  `BaseMutex`, read the row, applied `f` and wrote it back. A lock is skeleton (§4.3), so it moved
  into the `IO` instance of the one operation that needs it, `modifyListenerStateRow name f`,
  where `f` is the pure step from the row read to the row written. The generic
  `modifyListenerState` decodes the row (a blank state for an unreadable one, as before) inside
  that `f`, and logs the unreadable row after the write rather than before it. The name check
  is `Utils.checkConfigName` and `throwThe IO.Error`, the same error `ensureConfigName` threw.
- **The listener's tick.** The daemon's poll fiber held the whole tick inline: load the state,
  skip a disabled listener, check the rate limits before polling, poll, hand each event to the
  dispatch unless a window filled part-way, count every dispatch at once, and finally write
  `lastChecked`, `processedIds` and the pruned stamps. Everything but the poll and the dispatch
  is now `Listener.runTick`, generic over the clock, the logger and the listener store. The two
  `IO.Ref`s of the tick (stamps so far, events held) became a `StateT TickState` that the
  dispatch runs in, and the dispatch calls `Listener.noteDispatch` where it used to call the
  local `noteDispatch`. `Daemon` passes `pollSource` and its dispatch, whose body is unchanged
  except that `continue` became `return`; the `IO.println` lines of the tick are its `say`
  argument, so they still go to standard output.
- **Two lines not moved verbatim.** `lastChecked` was `TaskStore.currentIso8601`, which runs
  `date -u +%Y-%m-%dT%H:%M:%SZ`; it is now `secsToIso8601` of the same clock reading the tick
  already makes for its stamps, which is the same string. And a dispatch inside the concert
  branch's `try` now runs in `StateT`, where a `catch` restores the state from before the
  `try`, so a throw from `noteDispatch`'s write-through was caught with its stamp dropped.
  Phase 4b moved the count out of the `try` (§5.6).
- **Generic.** `TaskStore`'s `saveTask`, `loadTask`, `loadAllTasks`, `count`, `recent`, `page`,
  `tasksForIssue`, `tasksInSeries`, `latestInSeries`, `updateSeriesPointer`, `allSeries`;
  `RunState.save`, `load`, `delete`, `allTaskIds`; `Listener.loadListenerState`,
  `saveListenerState`, `modifyListenerState`, `noteDispatch`, `runTick`; and `Queue`'s
  `markTaskUnfinished`, `reconcileStaleTaskRecords`, `chainPrompts`, `sessionOwner`,
  `sessionFor`. No caller changed: every one in `TaskRunner`, `Daemon`, `Dashboard`, `Main`,
  `Interactive`, `Resident/*` and the tests elaborates at `IO`. The `withTempData`
  tests of the stores (`TaskStoreTest`, `ConfigApiTest`, `ResidentFeedTest`, `RunStateTest`, …)
  run the `IO` instances against PostgreSQL, unchanged.
- **Tests.** `ListenerEffectsTest` has eight tests in `Fake.M`: an event dispatched once across a
  restart, with no stamps kept by an unpaced listener; a disabled listener not polled; a full
  window holding the rest of a tick (said once), skipping the poll while it is full, and offering
  the held events again once it moves; a source that pages by time keeping its cursor when it
  holds and only then; a tick that dies after one dispatch keeping that stamp and marking
  nothing processed; a disable made during the tick surviving the tick's own write; an
  unreadable state row read and modified as a blank one and reported once; a name no config file
  could have refused before anything is written. `TaskEffectsTest` has eight: `markTaskUnfinished`
  touching only a `running` record; `reconcileStaleTaskRecords` repairing exactly the records
  whose entry is not running; `sessionOwner` walking back through restart resumes and not past a
  hand-queued run or the limit; `chainPrompts` stopping at a loop, a missing record and the
  limit; an unreadable task row left out of a listing and logged; `page`'s window and total; the
  series pointers; and the run state's round trip, its stamp, an unreadable row and `delete`.
- **Left for later.** Polling itself (`pollSource`: the GitHub reads with a PAT per repository,
  the 🚀 reactions) needs a read-only GitHub class, and is phase 4b. `resumeInterrupted` stays `IO`: it
  loads the configuration an entry names (phase 6's `MonadConfig`), mints ids (phase 5's
  `MonadIdGen`) and prints to standard output. `TaskRunner`'s label writes move with it in phase 5.

As a check, making `runTick` advance `lastChecked` even when it held an event fails
`runTick_aTimePagedSourceKeepsItsCursorWhenItHolds`, and nothing else.

### 5.6 Phase 4b: the listener's polling

- **Classes.** `MonadGitHubPoll` (read a repository, react 🚀 to a comment).
- **A credential per repository, in the instance.** A listener's `repos` can span accounts, so the
  poll held `patFor : Repository → String` and looked up a token at the top of each loop. That
  function is now the reader of `PollT` (§7.1), every operation names the repository it is made
  on, and the `IO` instance reads it with that repository's PAT. The generic code says what it
  reads and cannot choose the token, and `withPats appConfig.patFor` is the daemon's one place
  that holds them. `MonadGitHubPat` did not grow the reads: it holds one PAT, for one server.
- **Generic.** `Listener.pollSource` (every source). The standard-output lines are its `say` argument, as in
  `runTick`, and a `shell` source's command is its `shell` argument: a class
  to spawn processes would be the "`MonadHttp`" of §3.1. `pollSourceIO` is the daemon's
  instantiation: `withPats`, `IO.println` and `runShellSource`, the spawn moved unchanged.
- **The concert dispatch is counted outside its `catch`.** Phase 4's review found the case §5.5
  describes: the daemon's concert branch called `noteDispatch` inside the `try` that reports a
  workflow that cannot be loaded. If the stamp's write-through threw, the `catch` restored the
  tick's state without the stamp, logged "failed to load workflow", and went on: the event was
  marked processed though its concert never started, and the rest of the tick ran on a count that
  disagreed with the store. `Listener.dispatchPrepared` now takes the preparation (read, parse,
  record the run) as an action whose failures it reports, counts the dispatch outside that
  `catch`, then runs the start the preparation answered. A failed write ends the tick, as it does
  after every other kind of dispatch, and the event is offered again. (No path started a concert
  over the limit: the start came after the count, so it was skipped too.)
- **Tests.** `ListenerPollTest` tests in `Fake.M`: who may trigger an issue event,
  pull requests and processed items skipped, and each repository read under its own name; a
  comment source that reads nothing on its first tick, then reacts 🚀 only to the comments it
  takes, an inline one on the pull request's endpoint; a refused reaction; a labels source
  forgetting an item whose label went and firing again when it is back; a label count with
  GitHub up and down; a `shell` source's trimmed output; and `dispatchPrepared` losing no event when a
  stamp cannot be written (where the old shape, kept in the test, lost one), and counting nothing
  for a workflow that cannot be loaded.

As a check, putting `noteDispatch` back inside the `try` of `dispatchPrepared` fails
`dispatchPrepared_aStampThatCannotBeWrittenLosesNoEvent`, and nothing else.

### 5.7 Phase 5: where a task pushes

The doc's phase 5 listed the credentials for a task (kleis, identities, API clients), `TaskRunner`'s
preparation and fork resolution. That is three subsystems, so it is split like phase 4: this
phase does fork resolution; phase 5b does the credentials
and `TaskRunner`'s preparation (§7).

- **Classes.** `MonadGitHubApp` grows `canPush` (`GitHub.probeWriteAccessRetrying`, retries and
  all, so the retry's sleeps stay in `IO`), `forkInto` (`GitHub.forkRepo`) and the process's
  memory of resolutions (`rememberedFork`, `rememberFork`, over the `forkResolutions` ref they
  already were). The memory is an operation, as the listener lock is in §5.5: it is process state
  that the decision reads and writes, and a test needs to see both. `MonadIdGen` mints a record's
  id (`uniqueToken`).
- **The App key reaches fork resolution through `AppT`.** `probeWriteAccess`,
  `probeWriteAccessRetrying` and `forkRepo` took the whole `AppConfig` and read the App id and key
  path out of it; they take those two now, as `orgInstallation` already did, so the `AppT`
  instance can call them. `GitHub.resolveForkWith` is the decision (memory, probe, fork into
  `default_organization`, every branch logged), generic over `MonadGitHubApp` and `MonadLogger`,
  where it took the probe and the fork step as `IO` callbacks before. `GitHub.resolveFork
  appConfig` keeps its type and is `withApp` around it, so its callers (`Daemon`'s request,
  `TaskRunner.enqueueTaskImpl`) did not change. It moved to a module of its own,
  `Orchestra.Fork`, because it sits above `Effects.GitHubApp`.
- **The concert run is recorded with the start.** Phase 4b's review found that the daemon's
  concert dispatch recorded its `ConcertRun` while preparing, before `dispatchPrepared` counted
  the dispatch. When the count's write failed, the tick ended with a run marked `running` that
  nothing would start or finish, and the event, offered again, recorded another each time.
  `Listener.dispatchConcert` takes the run and its launch from the preparation and records the run
  in the start, after the count. If the record itself fails, the dispatch is counted and the tick
  ends, as for a failed write of any other dispatch, and the event is offered again.
- **`PollT`'s PATs are tested.** `MonadGitHubPoll`'s instance on `PollT` is built by
  `GitHub.PollCommands.instPoll` from the three `gh` commands, each taking the token it runs
  with; the `IO` instance passes the commands it called before. A test passes commands that echo
  the token and sees each repository read with its own PAT, and one with none read with none.
- **Tests.** `ForkResolveTest`'s branch table runs against the fake App, where it ran against
  `IO` stubs before, and gains a test of the memory: a success is remembered and asks GitHub
  nothing the second time, a failure is asked again. `ListenerPollTest` has two more: a concert whose count fails leaves no run
  behind (the old shape, kept in the test, left one `running`), and `PollT`'s PAT per repository.
- **Left for later (5b, 5c).** Kleis minting (§5.8), identities, API clients, and `TaskRunner`'s
  preparation of a task: the installation fallback (`TaskGitHubAuth`'s inputs are read in
  `runIOTask`) and `enqueueTaskImpl`.

As a check, moving `Queue.saveConcertRun` back ahead of the count in `dispatchConcert` fails
`dispatchConcert_aStampThatCannotBeWrittenLeavesNoRunBehind`, and nothing else; and dropping
`rememberFork` from `resolveForkWith` fails `resolve_successIsRememberedAndFailureIsNot`, and
nothing else.

### 5.8 Phase 5b: kleis

The doc's phase 5b listed kleis, identities, API clients and `TaskRunner`'s preparation. Split once
more: this phase does kleis, the credential every task launch, interactive session and resident
token goes through; identities, API clients and the preparation are phase 5c (§7).

- **Classes.** `MonadKleis` has kleis's two kinds of request: `kleisPost path body`, to one of
  kleis's own endpoints with the issuer credential (`/tokens`, `/derive`, `/revoke`), and
  `kleisGet path token`, as the bearer of a token kleis issued (`/setup`, `/card`). Each answers
  the status and the body, so the refusals, the malformed answers and the revoke-on-failure stay in
  the generic code, as the probe's 429s did in phase 1 (§3.2). The credential is in the instance,
  as for the App (§7.1): `KleisT := ReaderT KleisConfig`, entered with `withKleis cfg`, and no
  `MonadKleis IO`. `MonadSecrets` reads `secrets.json`, where a task's `kleis_token` reference is
  looked up at launch.
- **Generic, with the old names as `IO` entries.** `Kleis.mintWith`, `deriveWith`, `revokeWith`,
  `revokeIdWith`, `fetchSetupWith`, `fetchCardWith` and `prepareWith` are generic over
  `MonadKleis`, and `resolve` over `MonadSecrets`. `mint cfg`, `derive cfg`, … keep their types
  and are `withKleis cfg` around them, as `resolveFork` is around `resolveForkWith` (§5.7), so
  none of the callers (`TaskRunner`, `Interactive`, `Daemon`, `Resident.Zulip`, `Main`, the live
  test) changed. The generic functions still take the `KleisConfig` where a request is shaped by
  it (the grants and the TTL): configuration is a value (§3.4), and `KleisT` holds it only as the
  credential.
- **`prepareFor`, split.** It decided between no kleis, the legacy mint and a derive, then resolved
  the source and prepared. The decision is now `planSource`, a pure function answering the kleis
  and the choice, and the rest is `prepareChosen`, generic. A launch without kleis has no
  `KleisConfig` to enter `KleisT` with, which is what forced the split. `prepareFor` is the two
  in a row, with the same messages.
- **The daemon's single-task dispatch counts first.** Phase 5's review found that a listener's
  single-task dispatch queued its entry before `noteDispatch` counted it, the shape
  `dispatchConcert` had for its run. When the count's write failed, the tick died with the event
  not marked processed, and the next tick queued the same event again. `Listener.dispatchEntry`
  counts, then queues; the daemon calls it.
- **Tests.** `KleisEffectsTest` (9): what a mint asks for and which tokens it refuses, a revoke
  kleis no longer knows, which card a prepared token carries and when `/card` is asked, the
  derived token revoked when its setup is refused or unreachable (with the setup's error, not the
  revoke's, thrown), a derive's body from a token, the task token's secret resolved at launch and
  nothing asked of kleis when it is missing, and `planSource`'s choices. Before, all of that needed
  a running kleis. `ListenerPollTest` gains `dispatchEntry_aStampThatCannotBeWrittenQueuesNothingTwice`;
  the old shape, kept in the test, queues the event twice.

As a check, swapping the two lines of `dispatchEntry` fails
`dispatchEntry_aStampThatCannotBeWrittenQueuesNothingTwice`, and removing the revoke from
`prepareWith`'s `catch` fails `prepare_revokesWhatItDerivedBeforeThrowing`.

Two things from the review of this phase were fixed in phase 5c. The generic functions took a
`KleisConfig` for the grants and the TTL *and* ran in a `KleisT` holding one, so a caller could
shape a request by one configuration and send it to another. They now take no configuration:
`MonadKleis` answers the grants and TTL of the kleis it talks to (`kleisTerms`, `KleisTerms`), and
`deriveBody` takes those. And `postAdmin` and `getAsBearer`, which phase 5b had made public when
it moved them, are private to `Effects.Kleis` again, so nothing outside it can reach kleis around
the class. `base`, the URL without its trailing slash, stays public: `Kleis` takes the proxy's
address and the CA from it, and it sends nothing.

### 5.9 Phase 5c: who a task runs as

The doc's phase 5c listed identities, API clients, the installation fallback, `TaskRunner`'s
preparation, `enqueueTaskImpl` and `Resident.Zulip`'s renewal. Split once more: this phase does the
three lookups that decide who a task runs as. The preparation that uses them, `enqueueTaskImpl` and
the renewal are phase 5d (§7).

- **Classes.** `MonadIdentityStore` reads `<config>/identities`: the names with a record
  (`identityNames`), a record (`identityRecord`), its `AGENTS.md` (`identityAgents`), and where the
  directory is, for the message that names it. `MonadApiClientStore` reads `<config>/clients`
  (`clientNames`, `clientRecord`). Both answer text, as the stores answer rows (§3.2): parsing,
  the check that a record is stored under its own name, and what a listing does with a file that
  does not parse are generic. The directory layout (`identitiesDir`, `identityFile`, `agentsFile`,
  `clientsDir` and their overrides) moved into the two modules with the `IO` instances.
- **Where the secrets are filled in.** An identity's `{{key}}` references are replaced before
  its JSON is parsed, and `loadIdentity` read `secrets.json` only when the record exists, before
  reading it. `identityRecord` keeps that order by answering the text with the secrets already
  filled in. A client's token is resolved after its JSON is parsed, so `loadClient` reads the
  secrets itself through `MonadSecrets`, after the parse, as before.
- **The installation, one operation.** `TaskRunner`'s `mint` signed one JWT, looked up the
  installation with it (the configured one, the fork owner's, or `default_organization`'s, or
  none) and minted a token from it with the same JWT. `MonadGitHubApp` grows `installationFor`,
  which does exactly that for an `InstallationLookup`; which lookup a task gets is the pure
  `TaskGitHubAuth.lookup`. A lookup of `.noLookup` still signs a JWT, as `mint` did, so a key that
  cannot sign still fails a task that would not use it. Splitting the operation into a lookup and
  `installationToken` would have signed twice. `TaskGitHubAuth.mint` is the rest of the closure,
  generic: the client file read only when there is no installation, and `decide`.
- **Generic, with no `IO` wrappers.** `Identity.loadIdentity`, `loadAllIdentities`,
  `requireIdentity`, `ApiClient.loadClient`, `loadAllClients`, `forResident` and `authenticate`
  are generic, and their callers (`TaskRunner`, `Interactive`, `Listener`, `Daemon`, `Dashboard`,
  `Resident.Zulip`) compiled unchanged at `m := IO`. Their stderr lines go through `MonadLogger`,
  whose `IO` instance is the `IO.eprintln` they called.
- **Tests.** `IdentityEffectsTest` (11): an identity's secret filled in and its instructions read,
  a record stored under another name or an unusable name refused, a listing that sorts and skips a
  broken record saying so, `requireIdentity`'s message naming the identities there are; clients
  whose token names no secret left out of a listing, a token two clients share naming neither,
  `forResident` taking the first of two; and the installation a task's token comes from: the fork
  owner's unless one is configured, the organisation's or none for a task without a repository,
  an organisation without one refused, a writing task refused and a read-only one run without a
  token, the queuing client's file vouching for the PAT and a broken one vouching for nothing.
  Before, the identity tests needed a directory per case and the installation could not be tested
  short of a real App (`InstallationFallbackTest` checks only the pure `decide`).

### 5.10 Phase 5d: a task's preparation

What `TaskRunner.runIOTask` does between recording a run and launching its agent mixes the
workspace and the execution backend, which stay `IO` (§9), with the steps that decide what the
sandbox gets: the GitHub token, the memory directories, the kleis token, the CA bundle, and what
is revoked when a step fails. Those steps are now generic, one function each, and `runIOTask`
calls them in the order it took them before, with the workspace and the session in between.
Moving `runIOTask` itself would have meant handing every `Repo` and `Exec` step to the generic code
as a callback, for no decision that is not already in one of the steps.

- **Classes.** `MonadClock` grows `sleepMs`: waiting is the clock's, and a fake that moves its
  clock instead of waiting is what lets a retry be tested in no time. `MonadMemoryDirs` creates a
  task's memory directories (`ensureMemoryDir`: the global one, an upstream's, an identity's).
  Not `MonadIdentityStore`, which the plan suggested for the identity's: that class reads
  `<config>/identities`, and this one writes under `<data>`, where the shared memories are too; it
  took `Identity.ensureMemoryDir` and its layout along. `MonadKleis` grows `kleisBundle`, the CA
  bundle a sandbox behind kleis trusts: kleis's own CA is read from `ca_file` or fetched from kleis
  with the issuer credential, so it is kleis's authority, and a setup's CA goes into the same file.
- **The steps.** `TaskGitHubAuth.mintRetrying` is a picked-up task's four tries at its token, 5, 10
  and 15 seconds apart. `resolveMemoryDirs` is generic. `openWithKleis` derives the token the task's
  source names, writes the bundle and opens the session (the session is a callback), and when a step
  fails it revokes the derived token and removes the checkout before it throws, as the two
  `try … catch` blocks around them did. `kleisAccess` is what the sandbox reaches kleis with once the
  session is open: the derived token's files installed in the session (a callback), or the token a
  picked-up task keeps, or a legacy token minted now. `KleisAccess.launch` turns that into the
  environment, as before, and the task's `kleisRef` is set from what the two answer. Without a
  `kleis` block there is no `KleisT` to run them in, so `runIOTask` opens the session itself, as it
  did, after `planSource` has refused a source with nowhere to go.
- **`enqueueTaskImpl`.** The `queue_task` tool's queueing is `enqueueTaskWith`, generic over the
  queue store, the App (for the fork), the id and the clock; `enqueueTaskImpl` keeps its type and is
  `withApp` around it, so `Server` and `Interactive` did not change. One line not moved verbatim, as
  in §5.5: the entry's `createdAt` was `TaskStore.currentIso8601`, which runs `date -u`; it is now
  `secsToIso8601` of the clock, the same string.
- **`Resident.Zulip`'s renewal.** `deriveTokenWith`, `revokeTokenWith` and `updateState` are generic,
  with `revokeToken` as their `IO` entry (the runner derives through `renewTokenWith`). A renewal is `renewTokenWith`: derive,
  hand the new token to the runner (a callback that sets its refs), then revoke the old one. The
  feed's bundle is cached by the runner and stays where it was.
- **Tests.** `TaskPrepTest` (20): the token tried again 5 and then 10 seconds later, and given up on
  after four tries with the last error; which memory directories each `memory` mode makes, and an
  identity's; a derived token's bundle trusting its setup's CA and the session opened with it; the
  derived token revoked and the checkout removed when the bundle or the session fails (a failed
  revoke logged, the step's error thrown), nothing to revoke when the derive fails or on the legacy
  path; a legacy token minted after the session opens, a picked-up task's kept without asking
  kleis. End to end, the steps in `runIOTask`'s order: a derived token's task launched with its
  GitHub token, its memories, the proxy carrying its kleis token and the setup's environment and
  files; a legacy task's token minted once the session is up; a task whose session fails leaving no
  token live; a task without an installation stopping before kleis or a memory directory. And an
  agent's queued entry on the resolved fork, refused over its ceiling or without a fork with nothing
  written; a feed's renewal installing the new token before revoking the old, keeping the old when
  the derive fails, keeping a revocation id kleis would not revoke, and refusing a resident without
  a source of its own before kleis is asked.

As a check, moving the revoke out of `openWithKleis`'s session `catch` fails
`openWithKleis_aSessionThatFailsRevokesTheDerivedTokenAndRemovesTheCheckout` and
`prepare_aTaskWhoseSessionFailsLeavesNoTokenLive`, and swapping `install` and the revoke in
`renewTokenWith` fails `renewToken_installsTheNewTokenBeforeRevokingTheOld`.

### 5.11 Phase 6a: the daemon's decisions

The plan's phase 6 listed the daemon's decisions, `resumeInterrupted`, the config reload, the
interactive store, the residents' stores and the dashboard's handlers. Split once more: this phase
does the daemon's decisions and `resumeInterrupted`, the two that share a class; the interactive
store and the residents' stores are phase 6b (§7), and the dashboard phase 6c (§5.13).

- **Classes.** `MonadConfig` reads a configuration file again (`loadConfigAt`): the `config_path`
  a queue entry names, read when the daemon resolves the entry's sources and when a start decides
  whether to resume it. Only that; the configuration a function works under is still a value
  (§3.4), and the daemon's own is read once at its start, as before. The other reads of an
  entry's file in `Daemon` (the socket handler's, the adoption check's, the one the run itself is
  launched with) feed code that stays `IO` and are unchanged.
- **The decisions, out of `Daemon.run`.** The claim, the outcome and the put-back were closures
  inside the 1000-line `run`, over its `IO.Ref`s and mutexes. They are now generic functions in
  `Orchestra/Daemon/Decisions.lean`: `resolveEntryAuth` (the entry's own config, the sources it may
  run on, the source stamped used, the wait said once per entry), `decideClaim` (the pending and
  running entries, the clock, `Queue.claimDecision`, the note for a continuation that lost its
  tree), `recordClaim`, `announceTask`, `finishEntry`, `recordOutcome` (the status written and what
  the concert step is told) and `putBack`. `run` keeps the skeleton (§4.3) and calls them at `IO`
  in the places and the order the inline code ran: the claim lock, the slot table and counts,
  the cancellation tokens and their table, the concert manager, the restart-resume lock. Their
  standard-output lines are a `say` argument, as in §5.5.
- **`claimDecision`'s callbacks.** It took `IO` functions for the predecessor lookup, the slot's
  occupant and, in `ClaimContext`, the source. It is generic in its monad now, `ClaimContext` is
  values only, and the source is an argument. The daemon passes `Queue.entryForTask` (the queue
  store), `resolveEntryAuth` and `Repo.poolOccupant`, which reads the slot directory and stays
  `IO` with the rest of the workspace (§9); no class for it, as there is none for `Repo`. The
  existing tests of the pure claim call it at `IO` with their stubs, unchanged.
- **What the claim keeps between claims.** The set of entries already said to be waiting was a
  ref of the closure. It is a `ClaimState` the generic code reads with `MonadStateOf`, and the
  daemon runs the claim in `StateRefT ClaimState IO` over the same ref, so a claim that throws
  keeps what it noted before the throw, as the ref did. A test runs it in `StateT`.
- **The cancel notes stay the skeleton's.** `finishEntry` takes the note as an action
  (`Queue.takeCancelNote entry.id`), run where the closure ran it: after the entry is read back,
  whatever the status.
- **`resumeInterrupted`** is generic over the queue and task stores, `MonadConfig`, `MonadIdGen`
  and the clock, with its standard-output lines as `say`. One line not moved verbatim, as in §5.5
  and §5.10: the resume's `createdAt` was `TaskStore.currentIso8601`, which runs `date -u`; it is
  now `secsToIso8601` of the clock, the same string.
- **5d's review.** Kleis's CA helpers (`caPem`, `bundleOf`, `caBundle`) and the issuer credential
  are private to `Effects.Kleis`, as `postAdmin` and `getAsBearer` are (§5.8): `Interactive`,
  `Resident.Zulip` and `Main` take a bundle as `withKleis kc (kleisBundle none)`, and
  `Kleis.setupBundle` is `kleisBundle` with the setup's CA. The pure part of reading the
  credential, `issuerCredentialOf`, is public for its test. `runIOTask`'s glue around the session
  (the `planSource` gate, the no-kleis branch, the kept token built from the run state, the
  `kleisRef` updates) is `TaskRunner.openTaskSession` and `taskKleisLaunch`, generic over the
  monad the kleis steps run in (`enter`, which is `withKleis` in `IO`). And `openWithKleis` says
  the derived token once it is guarded by the revoke, so a standard output that fails right after
  a derive can no longer leave the token live.
- **Tests.** `DaemonEffectsTest` (9): a claim writing the entry `running` on the source it
  resolved to, kept apart from the one it asked for, and stamping the source used; an entry's own
  config deciding its sources unless it cannot be read; an entry pinned to a limited source
  waiting, said once, and running when the block lifts; the scenarios "a source hits its limit
  mid-run: the entry ends unfinished, what continues it is cancelled, and the next entry runs on
  the other source" and "an entry put back because its node is away is held, and resumes on
  another source when its own ran out meanwhile"; a cancel recorded as whoever pulled the token,
  the note taken either way; `announceTask` closing the run an entry no longer points at; and
  `resumeInterrupted` deciding each recorded entry against its own config, with a fresh id and the
  clock's time, or only the entries it is given. `TaskPrepTest` gains three for the glue: no kleis,
  a source with nowhere to go, a kept token, a derived and a legacy token and when the task's
  `kleisRef` learns each. (A run that hits its limit is not put back: it ends `unfinished` and is
  retried or resumed; the put-back is for a run that found no room. The plan's example joined the
  two.)

As a check, dropping the line of `resolveEntryAuth` that notes a wait as said fails
`claim_anEntryPinnedToALimitedSourceWaitsSayingSoOnceAndRunsWhenItLifts`, and nothing else.

### 5.12 Phase 6b: sessions and residents

The plan's phase 6b listed the interactive store, the residents' schedules, inbox and watches, and
the dashboard's read-only handlers. Split once more: this phase does the stores and the code that
decides over them; the dashboard's handlers, which read every store and a configuration file, are
phase 6c (§7).

- **Classes.** `MonadInteractiveStore` is what a session is on record: its row, its transcript and
  the kleis tokens it holds, on rows with a `SessionQuery` per statement, as the task store has
  `TaskQuery`. `MonadResidentStore` is what a resident is beyond its session: its inbox, its spend
  per budget day, the daily budget and task limit an operator set, what the delivery loop keeps about it, its
  schedules and its watches. One class for the six tables, which are one group and are read together
  by the delivery loop, the scheduler and the dashboard. Its operations follow the transactions the
  code had: an item inserted and its id read back, a day's spend read and added to, a schedule
  counted against `max_schedules`, inserted and read back (`addScheduleRow`, answering
  `ScheduleAdd`), a watch added or its note replaced. `MonadTimeZones` reads a zone by name
  (`TimeZone.loadZone`): the host's zone database is nobody's credential, and a fake that builds
  Berlin from its POSIX rule (`Zone.ofPosix`) is what lets a schedule's daylight-saving arithmetic
  run on a host without one.
- **What is generic.** All of `Interactive.Store`'s reads and writes (`saveSession`, `loadSession`,
  `loadResidentSession(s)`, `loadAllSessions`, `sessionsPage`, `appendEvent`, `readEvents`, the
  session tokens), with `checkId` refusing an id that is not a name before the store is asked. The
  inbox, spend and runtime functions of `Resident.Inbox`; `Resident.Schedule`'s store functions,
  the scheduler `fireDue`, `describeNew` and the tools (`scheduleTool`); and `Resident.Watch`'s.
  Names and arguments are unchanged, so `Interactive`, `Daemon`, `Dashboard`, `QueueNotify`,
  `Resident.Zulip` and the existing tests call them at `IO` as before. The rows' timestamps
  (`TaskStore.currentIso8601`, which runs `date -u`) are taken in the `IO` instances, where the
  inline code took them, so every row is written as it was.
- **The start-up passes over the sessions.** `Interactive.reconcile`, which puts the sessions a
  dead daemon left live to sleep, is generic. One line not moved verbatim, as in §5.5, §5.10 and
  §5.11: the notice's time was `TaskStore.currentIso8601`; it is now `secsToIso8601` of the clock,
  the same string. `revokeLeftoverSessionTokensWith` revokes the tokens they held against
  `MonadKleis`, with its standard-output line as `say`; `revokeLeftoverSessionTokens` keeps its type
  and runs it under `withKleis`, which `Kleis.revokeId` did per token.
- **What stays `IO`.** The session manager: the live sessions, their locks and refs, the agent
  processes, and the resident runtime it caches in memory and writes through. `Resident.today`,
  which asks `date` for a zone's offset and caches it in a global ref, is read by the manager and
  the dashboard only; it is for 6c to decide whether the dashboard's read takes the offset from
  `MonadTimeZones` instead (it does not, §5.13).
- **6a's review.** `putBack` also does what the daemon did when the daemon is stopping: the entry is
  written back `pending` as it was, through `finishEntry` with the cancel note, rather than held.
  Whether the daemon is stopping (`Exec.stopRequested`) is the skeleton's to read and is passed in
  as a value (§4.3). One difference: the line said before that write is now inside the daemon's
  `try`, as `putBack`'s own lines were, so a standard output that fails there is swallowed instead
  of escaping the run's body; the write is skipped either way. `finishEntry` keeps its
  `[MonadLogger m]`: `Queue.loadEntry` reports a row it cannot read through it. §2 and §3.4 no
  longer describe `MonadConfig` as a reload: the daemon reads its own configuration once.
- **Tests.** `ResidentEffectsTest` (9): an interrupted turn's items carried again under the note,
  an event handed twice inserted once, another resident's inbox apart; the newest items and
  `clear`; a day's spend that ignores nothing, a refund and NaN; a runtime that a restart picks up,
  without stamps older than an hour or the in-memory waits; a cron at 09:00 in Berlin firing at 08:00
  and then 07:00 UTC across the change to summer time, with no zone database; an unknown zone refused
  with nothing written, and a zone the host lost read in UTC and said so; a fired one-shot listed as
  done for a week and purged after; the limit counting only schedules that are on, and per resident;
  a lapsed watch ignored at once and removed when listed. `InteractiveEffectsTest` (5): `reconcile`
  putting `starting`, `idle`, `running` and `warm` sessions to sleep with one notice each and leaving
  the rest and an unreadable record alone; the leftover tokens revoked and forgotten, and the ones
  kleis refused or never answered for kept and logged; an id that is not a name refused before the
  store; the transcript's window after a cursor, a seq written twice and a torn line; a resident's
  session and the page. `DaemonEffectsTest` gains two for the put-back: an entry whose node is only
  busy claimable at once, and the stopping daemon's `pending`.

### 5.13 Phase 6c: the dashboard's reads

The plan's phase 6c listed the dashboard's read-only handlers, on top of the stores phases 3 to 6b
made generic.

- **What is generic.** `Dashboard.renderStoreApi` answers every read of a store: the overview, the
  authentication sources and the usage history, the queue (the operator's and an API client's
  own), an entry with its history, its run and its continuation, concert runs, tasks with their
  log, sessions with their transcript, and residents with their inbox, watches, schedules and
  feeds. The builders it dispatches to are generic over the classes they read, with the paging,
  the `400`s and the `404`s where they were. `renderApi` keeps its type and its place in the
  server. It answers the listeners, the skills, an entry's log and the completions in `IO`, before
  the rest, so `queue/completions` and `queue/{id}/log` are still matched before `queue/{id}`. Every
  other kind goes to `renderStoreApi` at `IO`. `clientOwns`, which decides whether an API client
  may reach an entry, is generic too. The JSON, the status codes and who sees what are unchanged:
  the builders' bodies are as they were, and their store calls resolve to the classes' `IO`
  instances, which are the former code (§3.5).
- **Classes.** None new. `MonadConfig` grows `loadDefaultConfig`, `loadAppConfig none`. A dashboard
  started without `--config` reads the process's own `config.json` per request, so a source added
  to it shows without a restart. With `--config` it reads that path through `loadConfigAt`, as
  before (`loadConfigOrDefault`).
- **What the reads take from the host.** Some of what the reads show is not in a store: a run's
  log (files under the data directory), how many listener files there are, a resident's budget
  day, and a Zulip feed's connection (held in memory by the runner). These stay `IO` and are handed
  to the generic reads as a `HostReads` record, `hostReads` in the server, as `runTick` takes its
  poll and dispatch (§5.5). Listeners and skills are configuration read from files whole. The log
  and completion routes read the task log through `TaskLog`, with a cache of the configuration's
  secrets. None of these four is converted here: they have no store class to stand on, and the
  plan did not list them. The log and completion routes are phase 7's; listener and skill files
  stay `IO` (§9).
- **`Resident.today` stays.** 6b left open whether the dashboard's budget day should take the
  zone's offset from `MonadTimeZones`. It does not. The day the dashboard shows is the day the
  delivery loop charges a resident's spend against, and that is `Resident.today` (`date` with `TZ`
  set). A second computation from the zone database could disagree with it for a zone the two
  read differently, and the page would then show the spend of a day the budget is not held to.
  The day is one of the `HostReads`.
- **6b's review.** The fake's `zoneNamed` refuses a malformed zone name as `TimeZone.loadZone`
  does (`validZoneName`). The fake resident store can store a schedule that it cannot read back
  (`ScheduleAdd.unreadable`).
- **Tests.** `DashboardEffectsTest` (11):
  - the queue: the operator reads all of it and a client only its own entries, by status too; a
    resident's client reads what its resident queued;
  - refusals: a client's `since`, a bad status, a bad limit;
  - `clientOwns`, by an entry's id or its run's, for a client and for a resident's client;
  - continuations: a client is not pointed at an operator's continuation of its entry, and the
    operator is;
  - a task's page reached through its entry with the log from the host, an entry without a run,
    and an id that names nothing;
  - concert runs and their steps;
  - a session, its transcript after a cursor, and a session that does not exist;
  - a resident's state with its budget, spend, inbox and feeds for the operator, and without the
    inbox, the feeds and the last event for its own client;
  - an unreadable configuration or identity, which leaves a resident unconfigured;
  - the configuration's sources with one blocked, the overview's counts, and the error when the
    configuration cannot be read;
  - the configuration's kinds, an entry's log and the completions, left to `renderApi`.

  `ResidentEffectsTest` gains two for the review: a malformed zone name refused before the store,
  and a schedule that cannot be read back reported.

As a check, dropping the client filter on `continuedBy` in `queueEntryDetailApi` fails
`queueEntry_aClientIsPointedOnlyAtAContinuationItMayRead`, and nothing else.

### 5.14 Phase 7a: the dashboard's writes, an entry's log and the completions

The plan's phase 7 listed the dashboard's writes, its log and completion routes, and the clean-up.
Split: this phase does the handlers, 7b the clean-up (§7).

- **What is generic.** `Dashboard.renderStoreWrite` answers every write but the listener and skill
  files: the queue's (`queueForClient` with `queueLocked`, `cancelForClient`, `cancelEntry`), the
  sessions' (`startInteractive`, `sendInteractive`, `interruptInteractive`, `endInteractive`) and
  the residents' (`sendResident`, `controlResident`, `residentWatch`, `residentSchedule`,
  `residentUnschedule`). `renderWrite` keeps its type and its place in the server: it answers the
  listener and skill files in `IO` and hands every other write to `renderStoreWrite`, as `renderApi`
  does with `renderStoreApi`. `clientAdmits` is `clientGate` with the entry's ownership looked up
  (`clientOwns`), so the whole of an API client's gate is generic and `route` applies its answer.
  `renderStoreApi` now answers an entry's log (`queueEntryLogApi`) and the completions
  (`completionsApi`) too. The bodies are as they were, so the JSON, the status codes and who may
  do what are unchanged.
- **Classes.** `MonadDaemonClient` is the right to hand the queue daemon a request over its control
  socket: one operation, the round trip, answering the daemon's line or why there is none. What the
  line means, a refusal or something that is not JSON, stays in the generic `askDaemon`, so the
  fake answers with lines and the sentences a caller gets are the code's. `Queue.socketFile` moved
  into its module, as `queueDir` did into `Effects.QueueStore`. `MonadQueueRead` grows the event
  table's two reads that `QueueNotify` made inline, `queueEventRowsAfter` and
  `latestQueueEventRows`; `changesAfter` and `latestCursor` are generic over them.
- **What the writes take from the host.** A new entry's id and time come from `MonadIdGen` and
  `MonadClock` (`freshId`, `Time.secsToIso8601 epochSecs`, the format `date -u` wrote), a resident's
  feeds from `HostReads`, as for the reads. `clientQueueLock` stays in the server: `queueForClient`
  takes the lock as `underLock`, a function the server makes from the mutex and a test passes as
  `id` (§8, rule 8).
- **What the log and completions take from the host.** A run's log is files under the data
  directory (`TaskLog.load`) and a completion once built is kept in the process's memory
  (`completionCache`). Both stay `IO` and are handed to `QueueNotify`'s generic `completionOf`,
  `completionCached` and `feed` as a `CompletionHost`, which `HostReads` carries
  (`completions`), with the configuration's secrets (`secrets`, the server's `readSecrets` and its
  cache). The plan had the completion cache join `MonadQueueStore`. It does not: the cache is
  memory shared across requests, not a table, and a class in `Effects` cannot name `Completion`,
  which is `QueueNotify`'s. The residents' sweep (`QueueNotify.sweep`) stays `IO`, as the daemon's
  loop around it does, and calls the generic functions with the host.
- **Tests.** `DashboardWritesTest` (12), each through `clientAdmits` first, as the server does:
  - queueing: the entry is stamped with the client's own name, a fresh id and the clock, and a body
    naming another client is refused; `max_active` counts only the client's own entries, and a full
    client is refused before the daemon; an `external_id` already used is answered with its entry,
    and only for the client that used it; the operator is refused `POST /queue`; the daemon being
    unreachable, refusing, or answering what is not JSON;
  - cancelling: a client cannot cancel another client's entry or the operator's, and the daemon
    is asked nothing; a client's pending entry is withdrawn with who and why, and a refusal that is
    not "no longer pending" is reported; a running entry is cancelled, the operator's with its own
    actor, and one not running is not the daemon's to stop;
  - residents: a resident's client writes to its own resident's watches and schedules and to no
    other's, and a client of no resident to none; pausing and writing to it as a person are the
    operator's; a schedule says who created it, and one of another resident's ids is not found; a
    watch on a feed the resident does not have is refused before the daemon;
  - sessions: a budget out of bounds or not a number, an empty turn, a session that does not exist,
    and an ended one, all without the daemon; a backend that cannot host a session is a `400`.

  `DashboardEffectsTest` gains two: a client is told of its own ends only, and the operator of all,
  with `after=latest` and the cursor; and an entry's log, read from the host with the secrets.

As a check, dropping the ownership lookup from `clientAdmits` (answering `allow` for `ownEntry`)
fails `cancel_aClientCannotCancelAnothersEntry`, and dropping the client filter in `feed` fails
`completions_aClientIsToldOfItsOwnEndsOnly`.

### 5.15 Phase 7b: the clean-up

The plan's phase 7b listed the overrides of the configuration's records with their ten test files,
the instance bodies, `@[nospecialize]` on the dashboard's builders, and the closing summary.

- **The overrides.** `identitiesDirOverride`, `clientsDirOverride` and `secretsOverride` are gone.
  The `IO` instances of `MonadIdentityStore` and `MonadApiClientStore` take their directory as a
  value: their operations are named functions of an `Identity.Dir` or an `ApiClient.Dir`, whose
  default (`{}`) is the process's own directory, found again at each read through
  `Dirs.configBase` as before. The plain `IO` instance reads the default; `IdentityDirT` and
  `ClientsDirT` (a `ReaderT`, entered with `withIdentityDir` and `withClientsDir`) read one given as
  a value. The `MonadSecrets IO` instance is `loadSecrets` and nothing else.
- **Where `IO` code takes the directory.** The `IO` code a test runs with identities of its own
  takes an `Identity.Dir`, which defaults to the process's own, and reads through `IdentityDirT`:
  `Interactive.Manager.new` (kept on the manager, for its sessions' identity, the check before a
  start and the residents' refresh), `Listener.residentFeedListeners` and the three readers that
  merge its listeners in (`loadListenerConfig`, `loadAllListenerConfigs`,
  `validateListenerConfig`), and `Resident.Zulip`'s `feedsOf`, `runFeed` and `residentTool`. The
  dashboard's server takes the lookup of a bearer token's client as a value instead,
  `ServeConfig.clientFor`, by default `ApiClient.authenticate`. No production caller passes any of
  them, so each reads what it read before.
- **Where the tests went.** To the fake world: `IdentityTest`'s loads, refusals and listing,
  `RemovedProjectsTest`'s refused `taxis_token`, `ResidentTest`'s resident block, the feed's own-key
  refusal in `ResidentReviewTest` (now `deriveTokenWith`, which also checks that kleis was asked
  nothing), and the client lookup of the two tests over HTTP (`QueueLogTest`, `RecordNumberTest`),
  which hand the server `ApiClient.authenticate` run in `Fake.M`. `secretsOverride` existed for those
  two only. To a directory given as a value: a new test of the `IO` store in `IdentityTest` (a stray
  file and an unfinished directory passed over, `AGENTS.md` read beside the record),
  `ExamplesTest`, `IdentityEffectsTest`'s refusal by the real client store, the session manager's
  tests in `ResidentTokenTest` and `ResidentReviewTest`, and `ResidentFeedTest`'s feeds, end to end
  included.
- **The instance bodies.** The `IO` instances of `MonadQueueStore` (with `MonadQueueRead`),
  `MonadTaskStore`, `MonadUsageStore`, `MonadRunStateStore` and `MonadListenerStore` had their
  bodies written into the instance, so every `IO` specialisation of a generic caller inlined them
  and specialised each `HasModel` call again (§6.10). Each operation is now a named function
  (`saveQueueEntryRowIO`, …), moved verbatim. Measured one class at a time, each shrank the
  generated C (§6.13). `MonadMemoryDirs` was measured too and left as it is: 4 KB less C and no
  smaller binary. The instances of `MonadGitHubApp`, `MonadGitHubPat` and `MonadKleis` already call
  named helpers (`GitHub.createPullRequest`, …), and the rest are one line each.
- **`@[nospecialize]`, weighed.** Lean takes the attribute on a declaration or on a class, not on
  one instance binder. On `renderStoreApi` and `renderStoreWrite` it made things worse: `Dashboard.c`
  grew by 141 KB and `orchestrad` by 255 KB, because the generic copy calls every store operation
  through the instance dictionaries, and the copy specialised at `IO` that it replaced was smaller
  than that. Not adopted.
- **The phase 7a review.** `renderStoreWrite`'s doc names the test module that runs it,
  `DashboardWritesTest`, without claiming that it runs every write. `cancelForClient` checks that
  the entry is the client's itself: for a request through the route the gate has already answered
  from the same entry, so nothing changes there, and a caller that skipped the gate still cannot
  cancel another client's entry. §7's paragraph on what stays `IO` in `Dashboard` now matches §9.
- **Tests.** `DashboardWritesTest` gains four: a withdraw that lost to a claim becomes a cancel,
  with the client's own actor and reason (the fake daemon claims the entry first, `daemonClaims`);
  `renderStoreWrite` asked directly, past the gate, to cancel another client's entry or the
  operator's, answers `404` and asks the daemon nothing; a person's message to a resident, handed
  over and queued, with a resume and a reset; and a turn posted to a live session, with an
  interrupt.

As a check, dropping the new ownership check from `cancelForClient` fails
`cancel_aClientsCancelIsHeldToItsOwnEntriesWithoutTheGate` and nothing else.

### 5.16 Phase 8a: processes, git, the workspace and the sandbox

Phases 1 to 7b left the process and sandbox layer, the git workspace and the run loops in `IO`
(§9 as it stood): a fake of `kubectl` would only test the fake. That still holds for `kubectl`'s
behaviour, and no fake here imitates it. What changes is the aim: end-to-end tests of a task, from
its submission to its pull request's merge and the notification, need the code that drives a run
(`TaskRunner`, `Interactive`, the daemon's per-slot step) to be generic, and that code calls the
process, git and sandbox layer. So the layer gets classes, in three PRs: 8a the classes, their
`IO` instances and the fake world (this phase); 8b `TaskRunner`, `Interactive` and the daemon's
per-slot step generic over them; 8c the end-to-end tests, with a small language for scenarios.

- **Classes.** Four, each with what its callers need and no more (§3.2):
  - `MonadProcess` (`Effects/Process.lean`): start a program (command, arguments, environment
    changes, directory, standard input inherited, closed or piped, its own process group), read
    its two streams as one sequence of lines in the order they come (`nextOutput`), write and
    close its input, wait for it or ask whether it has exited, terminate it (`SIGTERM`) or kill it
    (`SIGKILL`, with its group). And `runProcess`, one program from start to end with its input,
    both streams whole and `runGit`'s timeout. A handle is the class's own type
    (`MonadProcess.Proc`), so the `IO` instance hands out a child process and the fake an index.
    Generic code is single-threaded (§4.3), so it cannot read two pipes at once: the `IO`
    instance drains both on threads of its own into one channel, which also means an unread
    stream can never fill its pipe and stall the program. A timeout of a spawned process is its
    caller's, polled with `tryWaitProcess` and `sleepMs`: a decision, made where a fake clock
    can watch it (the tests' `waitOrKill`).
  - `MonadGit` (`Effects/Git.lean`): clone, fetch, what a commit name resolves to, the current
    branch, check out, create a branch, read and set the repository's configuration (and so its
    remotes' URLs, `gitRemoteUrl`), status, the paths changed against a commit, commit everything,
    push. Each is one daemon-side git through `Repo.runGit`, hardened as every git the daemon runs
    is; the token a remote operation runs with is an argument, as it is in `Repo`
    (`Repo.tokenEnv`).
  - `MonadWorkspace` (`Effects/Workspace.lean`): the directories a task works in, at `Repo`'s
    level, one operation per entry point `TaskRunner` calls before the sandbox opens: the cache
    clone, a slot, a checkout of its own, a checkout at a commit, the configuration copy, the
    scratch directory, a workspace without a repository, a slot's occupant, and their removal.
  - `MonadSandbox` (`Effects/Sandbox.lean`): what `Exec.Session` and `Exec.Handle` give the task
    runner. Open a session (or reopen one from its snapshot), what it says about itself
    (`SandboxInfo`), the MCP endpoint, start the agent, run a script, carry files in, write a home
    file, bring memories back, close; and on a run, its lines, its input, its exit, terminate and
    kill. The backend is in the instance, as a credential is (§7.1): `SandboxT` is a `ReaderT`
    over the `Exec.Backend`, entered with `withSandbox`, and there is no `MonadSandbox IO`.
- **`MonadGit` beside `MonadWorkspace`, after §7 said no.** Phase 7b decided against a `MonadGit`
  at command level: the git calls in `Repo` are the workspace, their decisions are pure already, and
  their tests are about git's own behaviour. All of that is still true, and `Repo` is unchanged:
  `MonadWorkspace` stops at its entry points, and `RepoHardeningTest` and `CheckoutTest` still run
  the real git. `MonadGit` is for what is above `Repo`: code that asks a tree what it holds and
  where it stands, and the fake world's agent, which edits, commits and pushes in a fake tree so
  that a test can follow its branch to the pull request.
- **The `IO` instances.** Moved, not rewritten (§3.5), where there was code to move:
  `runProcess`'s is `runGit`'s former body (the spawn, both pipes drained at once, the timeout
  that kills under a lock so no recycled pid is hit), and `Repo.runGit` and `Repo.runGh` now call
  it (`Process.runProcessIO`) with the same arguments, so every git the daemon runs goes through
  the class's `IO` code. `runGit` became `runGitOutput` (the output as it is) and `runGit` (trimmed,
  as before), because `git status --porcelain` starts with a space that the trim took.
  `MonadWorkspace`'s are the `Repo` functions, called unchanged; `MonadSandbox`'s are the backend's
  fields, called unchanged, so the three backends are its implementations as they are, with a
  run's handle wrapped to drain its streams (`Process.ofHandle`). `MonadGit`'s and the rest of
  `MonadProcess`'s are new code over `runGit` and `IO.Process`: nothing did these as one operation
  before. No other caller changed: `Sandbox.launchAgent`, `TaskRunner` and `Interactive` still use
  `Exec.Session` and `Exec.Handle` directly; they move in 8b.
- **The fake world.** Deliberately dumb (§3.6). Processes are scripted per command
  (`ProcessRule`: a predicate on what is spawned, `ScriptedProcess`: its lines, its exit code,
  whether it hangs, what it answers on its input), and every process started is recorded with its
  spec, its input and the signal it was stopped with. A read or a wait that would block forever
  on a hung process throws instead. The disk is a map of directories (`dirs`), each maybe a
  repository: a working tree as a list of files, `HEAD`, the branch, the branches and the
  configuration; commits are one store shared by every repository, and GitHub is a list of
  remotes with their branches (`withRemote`, `urlOf`). Every push is recorded (`gitPushes`), and
  one that would not move a branch forward is refused unless forced. The workspace makes its trees
  by cloning the upstream with `origin` at the fork, under paths like `Repo`'s, and records each
  call (`workspaceCalls`) and removal. The sandbox runs a scripted agent per run (`agentScripts`,
  a list of `AgentStep`s): write or remove a file, branch, commit, push, say a line on either
  stream, hang, exit; `AgentStep.usageLimit` is Claude Code at its limit. The steps happen when
  the run starts, against the fake git, and the run is then a fake process with the lines they
  said. Sessions record what was carried in, the home files and the syncs; `sandboxFailure` is a
  cluster with no room.
- **Tests.** `ProcessEffectsTest` (9): what was started and with what, both streams in order, a
  rule used up, input and its replies, a closed input, a hung process killed past its caller's
  deadline on the fake clock and one that ends in time left alone, `runProcess` timing out a hung
  one; in `IO`, both streams and the exit code of `sh`, input through `cat`, `sleep` killed by the
  timeout, lines read while `cat` runs, and a process group killed past the deadline with its
  background child. `WorkspaceEffectsTest` (8): a clone, a commit, a branch and its push landing
  on the fork; a push that would not move forward refused unless forced; a checkout keeping
  untracked files; a remote that fails changing nothing; a task's checkout with its configuration
  copy and their removal; a slot kept only for its own continuation; a checkout at a commit, with
  and without its tree; and `MonadGit` in `IO` against a bare repository in a temporary
  directory. `SandboxEffectsTest` (6): an agent that edits, commits and pushes its branch, whose
  commit is then on the fork; one at its usage limit, which `AgentDef.stdUsageLimitError` reads as
  one; one that hangs until killed; no room opening nothing, and a closed session running nothing;
  scripts, carried paths, home files and syncs per session, and a session reopened from its
  snapshot; and the `local` backend in `IO`, running the agent and `validation.sh` as children of
  the test.

As a check, dropping the `timedOut.set true` from `runProcess`'s `IO` timeout fails
`io_runProcess_killsWhatOutlivesItsTimeout` and nothing else. `RepoHardeningTest`'s test of
`runGit`'s time limit still passes with it: the git killed there exits non-zero, and `runGit`
throws either way.

### 5.17 Phase 8b: the run loops

Phase 8a gave the process, git, workspace and sandbox layer classes and left their callers alone.
This phase moves the code that drives a run onto them, and leaves in `IO` the threads, locks and
files around it (§4.3, §9).

- **An agent's launch** (`Sandbox.runAgent`). The launch and its supervision: the MCP
  configuration written and carried into the session, the prompts capped, the arguments built, the
  run started, its output read one line at a time (`runOutput`, §8 rule 12) into the console, the
  logs, the session id and the result, and its end read for a usage limit. It used to read stdout
  and stderr on two threads of its own; it now reads the one sequence of lines the sandbox's `IO`
  instance drains both streams into. What is on orchestra's side of the sandbox — the agent
  backend's MCP files, standard output, the two log files — is a value, `Sandbox.AgentHost`
  (`AgentHost.io` in `IO`). `launchAgent` is `runAgent` at `IO`, with the same parameters.
- **Cancellation.** A run's kill on a cancel (`Exec.killOnCancel`) is the sandbox's now:
  `RunSpec.cancel` carries the task's token, as `ScriptSpec.cancel` already did, and `startRun`'s
  `IO` instance watches it until the run is waited for or released (`releaseRun`, new). Whether a
  run ended cancelled is a question the generic code asks (`cancelRequested`), answered from the
  token in `IO` and from `World.cancelled` in the fake, where `AgentStep.cancel` cancels the task
  mid-run and kills a run that watches it.
- **A streaming session** (`Sandbox.startStreaming`, `pumpEvents`, `shutdownRun`). The start, the
  loop that hands each event to the session and each stderr line to its tail, and the stop:
  `SIGTERM`, `shutdownGracePolls` polls of `tryWaitRun` 100 ms apart (`sleepMs`, so a fake clock
  watches it), then `SIGKILL`. `StreamingSession` keeps the lock around a turn's write, the thread
  `pumpEvents` runs on and the stderr tail; `Interactive` calls it as before.
- **The repository's hooks** (`RepoConfig`). `loadRepoConfig`, `runHook`, `runInitIfNeeded`,
  `hasValidationScript` and `runValidation` take the session as `MonadSandbox`'s and read the
  configuration copy through `MonadWorkspace`, which grows `readWorkspaceFile` and
  `writeWorkspaceFile` (the init marker) for it.
- **The task runner** (`TaskRunner.runPrepared`). From the workspace to the verdict: the workspace
  prepared (`MonadWorkspace`), the environment opened behind kleis (`openTaskSession`, in `n`), the
  MCP server, the init hook, the attempt loop (`attemptLoop`, generic in `m` with its `say`), the
  after hook, the close, the status, and however it ends the server stopped, the environment closed,
  the token revoked and the checkout removed. The `finally` with its three `IO.Ref`s (the token,
  the server's stop, whether the environment is closed) became `finish`, called with what is known
  where a step throws; the token a legacy launch mints comes back from `taskKleisAccess`, and the
  run's credentials for validation's output from the launch (`LaunchResult.secrets`). What stays
  `IO` is `TaskHooks` (`TaskHooks.io`): the server's socket, the reattach lock, the auth source
  weighed against the running queue, the prompt and log files. `runIOTask` decides the record, the
  identity, the GitHub token and the backend, and calls `runPrepared` in that backend's
  `SandboxT`.
- **The daemon's per-slot step** (`Daemon.runSlot`, `Orchestra/Daemon/Step.lean`). What one worker
  does with one claimed entry: its configuration read, its task run, its outcome written and its
  concert step told, and a throw answered (a cancel, no room, a picked-up task given up, a
  failure). `Daemon.run`'s `runEntryBody` is `runSlot` with `SlotHooks` from the skeleton: the
  task runner, the concert manager, the token and the cancel notes, the stop, the adoption's pod and
  the resume lock. The claim, the slot table and the release stay in `run`.
- **The process layer** (8a's review). `killProcess` sends nothing to a pid once it is reaped:
  `spawnProcess`'s child is reaped only under a lock its signals are sent under (its group is still
  killed afterwards, for what it left running); a read of either stream that fails is thrown by
  `nextOutput` once the lines before it are read; `runProcess` writes its input on a thread of its
  own once the timeout runs; `killChild` is `Exec.Handle`'s alone.
- **The fake world.** A run given orchestra's terminal (`.inherit`) has no streams; a stream run
  answers each turn written to it (`AgentStep.turn`); an agent can ignore `SIGTERM`
  (`AgentStep.ignoreTerm`) or cancel its task (`AgentStep.cancel`); `gitFetch` follows its refspecs
  and sets `FETCH_HEAD` to what it fetched first, the remote's `HEAD` for a URL with none.
- **Tests.** `RunLoopTest` (8): an agent that works, whose session id is announced, whose events are
  logged without its token and whose run is released; a usage limit on stderr and in an error
  result that exits 0; a cancel that kills the run it watches; a hung streaming agent killed after
  its whole grace and one that stops on `SIGTERM` left alone; an attempt loop that ends unfinished
  on a usage limit after a failed validation; a task end to end in its own checkout, closed once,
  validated, its server stopped, its checkout removed and its record completed; a session that
  cannot open taking the checkout with it; and the per-slot step's outcomes: done, put back, failed,
  cancelled.

### 5.18 Phase 8c: the daemon end to end

Phases 8a and 8b made the code that drives a run generic. This phase runs the daemon's own code on
it, from a submission to the notice that the work ended, in the fake world: no database, no
network, no waiting, and no copy of the daemon's logic in the tests.

- **What became generic for it.** A few pieces the scenarios need were still written in `IO`
  around their decisions, and are moved out unchanged (§3.5): a task's start, from its record to
  its GitHub token (`TaskRunner.startTask`, which `runIOTask` now calls in `AppT IO` before the
  triage and the backend, the parts that stay `IO`); the start-up sweep and the restart resume
  (`Daemon.sweepAtStart`, `Daemon.resumeAtStart`, out of `Daemon.run`; `Queue.failRemovedBackendEntries`
  is generic with them); the residents' completion sweep (`QueueNotify.sweepWith`, of which `sweep`
  is the `IO` wrapper keeping its cursor in a reference); a Zulip message handed to a resident's
  inbox (`Resident.Zulip.deliverWith`); and the GitHub tools with the kleis gate in front of them
  (`Server.evalGitHubToolCall`, which `evalToolCall` calls). Two of `IO`'s answers change shape:
  a task's id is `freshId` and its creation time is read from the clock, as `enqueueTaskWith`
  already did, rather than from `uniqueToken` and `date` directly; both are what the `IO`
  instances answer anyway.
- **The scheduler** (`OrchestraTest/Scenario.lean`). One worker: a step claims the next entry
  (`Daemon.decideClaim`, `Daemon.recordClaim`) and runs it to its end (`Daemon.runSlot`, whose
  task runner is `startTask` then `runPrepared` in the fake sandbox, given what `startTask`
  settled through `Started.prepared`, as `runIOTask` is) before the next step claims
  again, so there is no slot table and no interleaving. What the skeleton hands the generic code is
  answered from the world: `taskHooks` serves the task's MCP server as `World.mcpServer` with what
  `runPrepared` decided it gets (`Server.State.gitHubScope`, whether GitHub is behind kleis), keeps
  the run's events in `World.runLogs`, which is where the task's log (`TaskLog.collect`), the
  completions and the dashboard read them; `slotHooks` answers a cancel from `World.cancelled`. The
  daemon's in-memory state between steps (`Scenario.Daemon`: the claim's notes, the completions'
  cursor, whether it is dead) is the scenario's state, over `Fake.M`.
- **The language.** A scenario is a `Scenario.M` action: `submit` an entry (the socket's
  `add_task`), `step` or `runUntilIdle`, `world` to change anything the world holds (CI finishing
  is a `prViews` answer, a fork GitHub made is a remote), `advance` the clock, `retry` an entry as
  `orchestra queue retry` does, `restart` the daemon (its memory gone, then `sweepAtStart` and
  `resumeAtStart`), `notifyResidents`, `dashboard` to read what `renderStoreApi` answers, and
  `fake` for any generic function at `Fake.M` (`enqueueTaskWith` for a spawn, `deliverWith` for a
  Zulip message, `Resident.ready` for an inbox). `runOk` runs it on a world and a daemon, and the
  checks read the world afterwards: `statuses`, `statusOf`, `entryIn`, `taskIn`, `said`, `logged`,
  and the fake's own records (`prsOpened`, `merges`, `gitPushes`, `mcpCalls`, `processes`, …).
- **The fake world.** An agent can call its task's MCP tools (`AgentStep.mcp`, `AgentStep.tool`):
  the GitHub tools as the server serves them, and `submit_task_output`; each call and its answer is
  in `mcpCalls`. The daemon can die mid-run (`AgentStep.daemonDies`): once the run's output has
  been read to that point the world is kept as it was (`World.diedAt`) and the scheduler puts it
  back after the step, so nothing the daemon would have done afterwards — closing the
  environment, writing the outcome — happened, and its entry is left `running` for the next start
  to find. A script can answer differently each time it runs (`World.scriptQueue`).
- **Tests.** `ScenarioTest` (10): a task from its submission to its pull request (the agent's
  branch pushed to the fork, `create_pr` from it on the upstream, validation passed, the session
  on the record), the merge refused while CI runs and made once it passed, the resident whose
  client queued it told, untrusted, and the dashboard's entry and its log naming the pull request;
  a usage limit on source `a` that leaves the entry `unfinished` and its retry claimed on `b`, in
  the same conversation; a cancel mid-run that kills the agent and ends the entry `cancelled` with
  nothing pushed; the daemon dying mid-run, its entry `running` until the restart's sweep, and the
  continuation the restart queues resuming the agent's conversation; a pull request refused when
  `create_pr` is not among the task's tools, and when the task reaches GitHub through kleis (its
  token derived and revoked); a repository the App cannot push to, forked into the default
  organisation when the task is queued, and the task's push landing on the fork; a resident's
  inbox, where a `notify_senders` message and orchestra's own notice are untrusted and a stranger
  is dropped; a hung streaming agent that ignores `SIGTERM`, killed after its grace; a
  validation that fails once, its output shown and the second attempt asked to fix it; and a
  task whose scratch directory cannot be made, which fails and takes its checkout and
  configuration copy with it.
- **Not covered.** The hand-off of a task still running in its pod to the next daemon
  (`Daemon.findAdoptions`, `abandonAdoption`) stays `IO` and is `ReattachTest`'s, on the `local`
  backend; so are a concert's steps (`ConcertManager`), several workers interleaving (the claim's
  lock and slot table, §4.3), the cancel notes the socket leaves, and triage tasks, which are a
  GitHub call `runIOTask` makes in `IO`.
- **8b's review.** The daemon's `PATH` was hardened at its start only; `orchestra run` and
  `orchestra resume` now do the same. That hardening is for the configuration read at the start: a
  queue entry under a configuration file of its own whose `additional_sandbox_paths` reach a
  directory still on that `PATH` is refused (`Exec.pathWritableBy`, `writablePathEntries`), rather
  than the environment being changed while workers run. A run whose output cannot be read is
  killed before the error is thrown. The README says that a repository task on `landrun` has no
  `/tmp`, and why a Unix socket under its `TMPDIR` may not fit.

**How to write a scenario.** Start from `Scenario.gitHub` (the upstream and its fork, the App
installed on the fork's owner, the clock at `t0`) with the files the upstream holds, and give it
one `AgentStep` script per run the scenario will start, in order. Write the scenario as a
`Scenario.M` block: submit entries (`Scenario.entry` is one on that repository, with the tools you
name), run the daemon, change the world where something outside orchestra happens, and return
whatever you want to check that is not in the world. Run it with `runOk`, with a `Scenario.Daemon`
carrying the configuration (and `slotsHoldTrees := false` for a backend that keeps workspaces,
where a restart resumes). Check what an operator or a user would see: entry states, what GitHub
was asked, what the daemon said, the inbox, the dashboard. When a scenario needs something the
fake cannot express, add it to the fake in the same deliberately dumb way (a scripted answer, a
recorded call), not a branch in the scenario; when it needs code that is still `IO`, move the
decision out of it first, as this phase did, so the scenario runs the daemon's code and not a
copy.

## 6. Cost: build time and specialisation

Measured in the sandbox (16 cores, Lean v4.31.0) on master and on this branch. The wall-clock
numbers of whole builds move by ±20% from run to run on this machine, so the isolated per-module
compile times are the reliable comparison.

| | master | phase 1 |
|---|---:|---:|
| `lake build Orchestra` from an empty `.lake/build` (dependencies built), wall clock | 165 s | 139 s |
| `lean -c Orchestra/Usage.lean` alone (best of 3) | 4.3 s | 3.2 s |
| new `Effects.UsageStore` + `Effects.Clock` (the other two are under 1 s each) | — | 2.0 s + 1.0 s |
| `Orchestra/Daemon.lean` alone (best of 3) | 43.0 s | 41.3 s |
| `Orchestra/Dashboard.lean` alone (best of 3) | 6.3 s | 6.1 s |
| `Orchestra/Store/Convert.lean` alone (best of 3) | 1.8 s | 1.9 s |
| `orchestrad` binary | 136,529,904 B | 136,647,800 B (+0.09%) |
| `orchestra` binary | 131,693,984 B | 131,783,408 B (+0.07%) |
| generated C of Usage, Daemon, TaskRunner, Interactive, Dashboard, Main | 13.27 MB | 13.75 MB (+3.6%) |

**Elaboration cost is neutral.** The `query%` statements moved from `Usage` to
`Effects.UsageStore`, so `Usage` got faster and the total is about one second more, spread over
modules that build in parallel. The downstream modules (`Daemon`, `Dashboard`) are unchanged
within noise. Typeclass resolution for five small classes is not measurable next to the rest
of an orchestra module.

**Specialisation duplicates code.** Lean's compiler specialises a function on its
instance arguments by default (`SpecParamInfo.fixedInst` in LCNF). So a generic function is
not called through dictionaries at `IO`: each calling module gets its own copy specialised at
`IO`, for example `Usage.refreshAll___at___Orchestra.Daemon.run_spec…` in `Daemon.c`. The
runtime cost is nil, but the code is duplicated per calling module. Most of the 3.6% is
`TaskRunner.c` (1.45 MB → 1.91 MB, +32%), which now holds its own copy of the
`resolveLabel → ensureFresh → refresh → recordPoll` chain. `Usage.c` itself shrank from 1.26 MB to
1.11 MB. Its compile time did not move (10 s both), and the binaries grow by under 0.1%.

What this means for the large modules:

- converting the stores and services that big modules *call* costs little, as here;
- making the big modules themselves (`Daemon`, `Interactive`, `Dashboard`) polymorphic repeats the
  duplication once per caller. Those modules are mostly skeleton (§4.3) with few callers, and
  only their decision functions should become generic;
- if duplication matters later, the remedy is a monomorphic entry point (`def resolveLabelIO :=
  resolveLabel (m := IO)` in the defining module, called from the skeleton) or
  `@[nospecialize]` on the instance binder (which Lean does not take; phase 7b found it applies to
  a whole declaration or a class, and measured it, §5.15). Neither is worth it at +0.1%. Measure each phase again
  against these numbers.

### 6.1 Phase 2

Measured the same way on a different sandbox (6 cores, Lean v4.31.0), master and this branch
built side by side, so only the two columns of this table compare with each other.

| | master | phase 2 |
|---|---:|---:|
| `lake build Orchestra` from an empty `.lake/build` (dependencies built), wall clock | 225 s | 258 s |
| `lean -c Orchestra/Server.lean` alone (best of 3) | 7.0 s | 6.5 s |
| `Orchestra/GitHub.lean` alone (best of 3) | 4.5 s | 4.3 s |
| `Orchestra/Usage.lean` alone (best of 3) | 6.1 s | 6.2 s |
| new `Effects.GitHubPat` + `Effects.GitHubApp` | — | 2.3 s + 1.9 s |
| generated C of `Server` | 1.24 MB | 1.52 MB (+22%) |
| generated C of all of `Orchestra/` | 43.12 MB | 43.50 MB (+0.9%) |
| `orchestrad` binary | 136,720,048 B | 136,735,648 B (+0.01%) |
| `orchestra` binary | 131,860,456 B | 131,866,504 B (+0.005%) |

The pattern of phase 1 again. Elaboration is neutral: `Server` got slightly faster, and the new
modules add about four seconds spread over parallel jobs. The whole-build wall times differ by
15%, inside this machine's ±20% (§6). The C growth is in `Server.c`, which now holds
`evalGitHubTool` specialised at `PatT (AppT IO)` next to its generic version. `Usage.c` is
byte-identical: `MonadExceptOf IO.Error` at `IO` compiles to the same code as `MonadExcept
IO.Error` did. The binaries grow by 16 KB at most.

### 6.2 Phase 3

Measured the same way on another sandbox (16 cores, Lean v4.31.0), master and this branch side
by side.

| | master | phase 3 |
|---|---:|---:|
| `lake build Orchestra` from an empty `.lake/build` (dependencies built), wall clock | 103 s | 105 s |
| `lean -c Orchestra/Queue.lean` alone (best of 3) | 3.6 s | 3.5 s |
| `Orchestra/Daemon.lean` alone (best of 3) | 41.6 s | 41.4 s |
| `Orchestra/Dashboard.lean` alone (best of 3) | 5.1 s | 5.2 s |
| new `Effects.QueueStore` | — | 2.1 s |
| generated C of `Queue` | 1.71 MB | 1.50 MB (−12%) |
| generated C of `Daemon` / `Dashboard` / `Main` | 1.91 / 4.21 / 2.70 MB | 2.16 / 4.48 / 2.82 MB (+13% / +6% / +4%) |
| generated C of all of `Orchestra/` | 43.43 MB | 44.18 MB (+1.7%) |
| `orchestrad` binary | 136,723,224 B | 136,832,208 B (+0.08%) |
| `orchestra` binary | 131,855,112 B | 131,924,480 B (+0.05%) |

The same pattern again. Elaboration is neutral: the statements moved from `Queue` to
`Effects.QueueStore`, and no downstream module's compile time moved beyond noise. The C grows
where the callers are: `Daemon`, `Dashboard` and `Main` each hold their own `IO` specialisation of
the queue functions they call, and `Queue.c` shrinks by what moved out. The queue functions have
more callers than `Usage` or the PR tools did, so the growth is larger than in phases 1 and 2,
and the binaries still grow by about 0.1 MB. A monomorphic entry point (§6) is not worth it at
that size.

### 6.3 Phase 4

Measured the same way on another sandbox (16 cores, Lean v4.31.0), master and this branch side
by side.

| | master | phase 4 |
|---|---:|---:|
| `lake build Orchestra` from an empty `.lake/build` (dependencies built), wall clock | 109 s | 116 s |
| `lean -c Orchestra/Listener.lean` alone (best of 3) | 4.5 s | 4.7 s |
| `Orchestra/TaskStore.lean` / `RunState.lean` alone | 2.2 s / 1.9 s | 2.0 s / 1.9 s |
| `Orchestra/Queue.lean` alone | 3.3 s | 3.6 s |
| `Orchestra/Daemon.lean` alone | 45.3 s | 48.6 s |
| `Orchestra/Dashboard.lean` alone | 5.0 s | 5.5 s |
| new `Effects.TaskStore` + `Effects.RunStateStore` + `Effects.ListenerStore` | — | 1.9 s + 1.8 s + 1.9 s |
| generated C of `TaskStore` / `RunState` | 0.58 / 0.23 MB | 0.33 / 0.13 MB (−44%) |
| generated C of `Daemon` / `TaskRunner` / `Dashboard` / `Main` | 2.17 / 2.02 / 4.48 / 2.83 MB | 2.36 / 2.28 / 4.65 / 2.89 MB (+9% / +13% / +4% / +2%) |
| generated C of all of `Orchestra/` | 44.27 MB | 45.09 MB (+1.9%) |
| `orchestrad` binary | 136,938,512 B | 137,089,528 B (+0.11%) |
| `orchestra` binary | 132,027,112 B | 132,096,392 B (+0.05%) |

The pattern of phase 3. The statements moved out of `TaskStore` and `RunState`, whose C shrinks;
the callers that save and load task records (`TaskRunner`, `Daemon`, `Dashboard`, `Main`) each
hold their own `IO` specialisation, and `Daemon` also holds `runTick` specialised at `IO` and its
dispatch at `StateT TickState IO`. `Daemon`'s compile time is up 7% (3 s). That may be noise, but the
direction is plausible: the dispatch now elaborates in a `StateT`. The whole build is 7 s slower, within noise. The binaries grow by 0.15 MB at most; a
monomorphic entry point (§6) is still not worth it.

### 6.4 Phase 4b

Measured the same way on another sandbox (16 cores, Lean v4.31.0), master and this branch side
by side.

| | master | phase 4b |
|---|---:|---:|
| `lake build Orchestra` from an empty `.lake/build` (dependencies built), wall clock | 116 s | 111 s |
| `lean -c Orchestra/Listener.lean` alone (best of 3) | 4.7 s | 5.4 s |
| `Orchestra/Daemon.lean` alone (best of 3) | 48.9 s | 45.9 s |
| new `Effects.GitHubPoll` | — | 1.6 s |
| generated C of `Listener` | 2.11 MB | 2.84 MB (+35%) |
| generated C of `Daemon` / `Dashboard` | 2.36 / 4.65 MB | 2.36 / 4.65 MB (+0.2% / 0%) |
| generated C of all of `Orchestra/` | 44.40 MB | 45.21 MB (+1.8%) |
| `orchestrad` binary | 137,089,528 B | 137,128,160 B (+0.03%) |
| `orchestra` binary | 132,096,392 B | 132,100,360 B (+0.003%) |

This time the growth is in the defining module, not in its callers. `pollSource` has one caller,
`pollSourceIO` next to it, so `Listener.c` holds the generic `pollSource` and its specialisation
at `PollT IO`, and `Daemon.c` does not change. `Listener` compiles 0.7 s slower for the same
reason. `Daemon`'s 3 s is noise in the other direction (§6.3 saw it move 3 s up). The binaries
grow by 40 KB.

### 6.5 Phase 5

Measured the same way on another sandbox (16 cores, Lean v4.31.0), master and this branch side
by side.

| | master | phase 5 |
|---|---:|---:|
| `lake build Orchestra` from an empty `.lake/build` (dependencies built), wall clock | 103 s | 100 s |
| `lean -c Orchestra/Listener.lean` alone (best of 3) | 3.9 s | 3.7 s |
| `Orchestra/Daemon.lean` alone (best of 3) | 43.3 s | 43.5 s |
| `Orchestra/TaskRunner.lean` / `GitHub.lean` alone | 5.2 s / 1.2 s | 5.3 s / 1.2 s |
| new `Orchestra.Fork` | — | 0.5 s |
| generated C of `GitHub` / `Effects.GitHubApp` / new `Fork` | 0.63 / 0.02 / — MB | 0.60 / 0.06 / 0.06 MB |
| generated C of `Daemon` / `TaskRunner` / `Listener` | 2.36 / 2.28 / 2.84 MB | 2.43 / 2.36 / 2.85 MB (+3% / +4% / +0.3%) |
| generated C of all of `Orchestra/` | 45.89 MB | 46.13 MB (+0.5%) |
| `orchestrad` binary | 137,128,160 B | 137,156,712 B (+0.02%) |
| `orchestra` binary | 132,100,360 B | 132,117,480 B (+0.01%) |

The smallest phase so far. Compile times did not move beyond noise. `Daemon.c` and `TaskRunner.c`
each hold code specialised at `AppT IO`, and the fork decision moved
from `GitHub.c` to `Fork.c`. The binaries grow by under 30 KB.

### 6.6 Phase 5b

Measured the same way on another sandbox (Lean v4.31.0), master (after #261) and this branch side
by side.

| | master | phase 5b |
|---|---:|---:|
| `lake build Orchestra` from an empty `.lake/build` (dependencies built), wall clock | 199 s | 165 s |
| `lean -c Orchestra/Kleis.lean` alone (best of 3) | 2.4 s | 2.6 s |
| `Orchestra/Listener.lean` alone (best of 3) | 5.7 s | 5.1 s |
| new `Effects.Kleis` (`Effects.Secrets` is the same size) | — | 2.0 s |
| generated C of `Kleis` / `Resident.Zulip` | 0.56 / 0.67 MB | 0.64 / 0.68 MB (+15% / +1.5%) |
| generated C of `Daemon` / `TaskRunner` / `Interactive` / `Main` | 2.21 / 1.94 / 1.91 / 2.90 MB | unchanged within 0.1% |
| generated C of all of `Orchestra/` | 40.24 MB | 40.38 MB (+0.4%) |
| `orchestrad` binary | 135,013,560 B | 135,019,256 B (+0.004%) |
| `orchestra` binary | 130,256,464 B | 130,257,848 B (+0.001%) |

The pattern of phase 5 (§6.5), because the `IO` entries kept their names: the callers call
`Kleis.mint` and friends as before and hold no specialisation of their own, so their C did not
move. `Kleis.c` holds the generic functions and their specialisation at `KleisT IO` next to each
other. The whole-build difference is this machine's noise (master was built first, with colder
caches); the per-module times did not move beyond it. The binaries grow by under 6 KB.

### 6.7 Phase 5c

Not measured to completion. The sandbox was badly overloaded: `lake build Orchestra` from an empty
`.lake/build` took 2566 s on master (about 15 times §6.6's 165 s), and the branch's build did not
finish within the session. The master side for a later comparison: generated C of all of
`Orchestra/` 40.38 MB; `Identity` / `ApiClient` / `TaskRunner` / `Kleis` 0.31 / 0.34 / 1.94 /
0.64 MB; `orchestrad` 135,019,256 B, `orchestra` 130,257,848 B. The expected shape is that of
phases 3 and 4 (§6.2, §6.3): the identity and client functions are generic with no `IO` wrapper, so
their callers (`TaskRunner`, `Interactive`, `Dashboard`, `Daemon`, `Listener`, `Resident.Zulip`)
each hold an `IO` specialisation of the few functions they call.

### 6.8 Phase 5d

Measured the same way on another sandbox (16 cores, under load from other jobs, Lean v4.31.0),
master (after #263) and this branch side by side, each cold build twice, alternating.

| | master | phase 5d |
|---|---:|---:|
| `lake build Orchestra` from an empty `.lake/build` (dependencies built), wall clock | 87 s / 88 s | 92 s / 89 s |
| `lean -c Orchestra/TaskRunner.lean` alone (best of 3) | 5.2 s | 5.2 s |
| `Orchestra/Resident/Zulip.lean` alone (best of 3) | 2.9 s | 3.0 s |
| `Orchestra/Kleis.lean` / `Effects/Kleis.lean` alone (best of 3) | 1.7 s / 1.0 s | 1.5 s / 1.1 s |
| generated C of `TaskRunner` / `Resident.Zulip` | 2.06 / 0.68 MB | 2.17 / 0.80 MB (+5% / +18%) |
| generated C of `Kleis` / `Effects.Kleis` / new `Effects.MemoryDirs` | 0.64 / 0.06 / — MB | 0.59 / 0.12 / 0.04 MB |
| generated C of `Daemon` / `Interactive` / `Server` | 2.24 / 1.99 / 1.52 MB | unchanged within 0.1% |
| generated C of all of `Orchestra/` | 42.76 MB | 43.04 MB (+0.6%) |
| `orchestrad` binary | 135,531,032 B | 135,537,768 B (+0.005%) |
| `orchestra` binary | 130,582,936 B | 130,564,968 B (−0.01%) |

The pattern of phases 4b and 5b (§6.4, §6.6): the generic steps have one caller each, next to
them, so `TaskRunner.c` and `Zulip.c` hold the generic functions and their specialisations at `IO`
and `KleisT IO`, and no other module's C moves. The bundle code moved from `Kleis.c` to
`Effects/Kleis.c`. Compile times did not move beyond noise, and the binaries are within 20 KB of
master's.

### 6.9 Phase 6a

Measured on another sandbox (16 cores, Lean v4.31.0), master (after #266) and this branch side by
side. The machine was shared with other jobs at a load average of 35 to 45 throughout, so the
compile times below are noise of ±50% and show only that nothing grew by an order of magnitude;
the sizes are exact.

| | master | phase 6a |
|---|---:|---:|
| `lake build Orchestra` from an empty `.lake/build` (dependencies built), wall clock, twice alternating | 289 s / 229 s | 361 s / 132 s |
| `lean -c Orchestra/Daemon.lean` alone (best of 3) | 40 s | 45 s |
| `Orchestra/Queue.lean` / `TaskRunner.lean` alone (best of 3) | 26 s / 39 s | 13 s / 11 s |
| new `Daemon.Decisions` alone (best of 3) | — | 4 s |
| generated C of `Daemon` / `TaskRunner` / `Queue` | 2.29 / 2.23 / 1.60 MB | 2.60 / 2.37 / 1.56 MB (+14% / +6% / −2%) |
| generated C of new `Daemon.Decisions` / `Effects.Kleis` | — / 0.12 MB | 0.17 / 0.12 MB |
| generated C of all of `Orchestra/` | 43.74 MB | 44.38 MB (+1.5%) |
| `orchestrad` binary | 135,791,080 B | 135,853,392 B (+0.05%) |
| `orchestra` binary | 130,765,688 B | 130,781,288 B (+0.01%) |

The pattern of phases 3 and 4 (§6.2, §6.3): `Daemon.c` holds its own `IO` (and `StateRefT ClaimState
IO`) specialisation of the decisions and of the generic `claimDecision` and `resumeInterrupted`
they call, next to `Decisions.c`'s generic versions; `TaskRunner.c` holds `openTaskSession` and
`taskKleisLaunch` at `IO` and `KleisT IO`. The binaries grow by 62 KB at most.

### 6.10 Phase 6b

Measured on another sandbox (16 cores, Lean v4.31.0, a load average under 3 while timing), master
(after #267) and this branch side by side, each cold build twice, alternating.

| | master | phase 6b |
|---|---:|---:|
| `lake build Orchestra` from an empty `.lake/build` (dependencies built), wall clock | 81 s / 79 s | 79 s / 78 s |
| `lean -c Orchestra/Interactive/Store.lean` / `Resident/Inbox.lean` alone (best of 3) | 2.0 s / 2.2 s | 1.7 s / 2.0 s |
| `Orchestra/Resident/Schedule.lean` / `Resident/Watch.lean` alone (best of 3) | 2.0 s / 1.8 s | 2.0 s / 1.8 s |
| `Orchestra/Interactive.lean` / `Dashboard.lean` / `Daemon.lean` alone (best of 3) | 5.5 s / 4.7 s / 25.4 s | 5.6 s / 4.7 s / 25.3 s |
| new `Effects.InteractiveStore` / `Effects.ResidentStore` / `Effects.TimeZones` alone | — | 1.7 s / 2.0 s / 0.8 s |
| generated C of `Interactive.Store` / `Resident.Inbox` / `Resident.Schedule` / `Resident.Watch` | 0.76 / 0.59 / 0.51 / 0.25 MB | 0.38 / 0.28 / 0.42 / 0.16 MB |
| generated C of new `Effects.InteractiveStore` / `Effects.ResidentStore` | — | 0.45 / 0.66 MB |
| generated C of `Interactive` / `Dashboard` / `Daemon` / `Resident.Zulip` | 2.01 / 4.87 / 2.60 / 0.80 MB | 2.33 / 5.01 / 2.70 / 0.85 MB (+16% / +3% / +4% / +5%) |
| generated C of all of `Orchestra/` | 44.38 MB | 45.24 MB (+1.9%) |
| `orchestrad` binary | 135,853,392 B | 135,926,104 B (+0.05%) |
| `orchestra` binary | 130,781,288 B | 130,869,072 B (+0.07%) |

The pattern of phases 3 and 4 (§6.2, §6.3): the store functions keep their names and have no `IO`
wrapper, so their callers, `Interactive` most of all (some forty calls to the session and inbox
functions), hold their own `IO` specialisation of what they call, and the modules the statements
moved out of shrink. Compile times did not move.

One thing done differently from the earlier phases, because a first build showed it mattered here:
the `IO` instances' operations are named functions (`saveSessionRowIO`, …), not bodies written into
the instance. Written into the instance, a body is inlined into every specialisation of a generic
function at `IO`, and each `HasModel.save` and `fetch` in it is specialised again there: with the
bodies inline, `Interactive.c` grew by 1.0 MB (+51%), `Dashboard.c` by 0.45 MB and all of
`Orchestra/` by 3.7%, and `orchestrad` by 0.3 MB. As named functions they are compiled once, in the
class's module, and called. The earlier phases' instances, whose callers are fewer, were left as they
are; phase 7 can do the same to them if it is worth the diff.

### 6.11 Phase 6c

Measured on another sandbox (16 cores, Lean v4.31.0, a load average under 3 while timing), master
(after #268) and this branch side by side, each cold build twice, alternating.

| | master | phase 6c |
|---|---:|---:|
| `lake build Orchestra` from an empty `.lake/build` (dependencies built), wall clock | 80 s / 78 s | 78 s / 78 s |
| `lean -c Orchestra/Dashboard.lean` alone (best of 3) | 4.5 s | 5.4 s |
| `Orchestra/Effects/Config.lean` alone (best of 3) | 0.9 s | 0.9 s |
| generated C of `Dashboard` | 5.01 MB | 6.00 MB (+20%) |
| generated C of `Daemon` / `Interactive` | 2.70 / 2.33 MB | unchanged |
| generated C of all of `Orchestra/` | 45.24 MB | 46.24 MB (+2.2%) |
| `orchestrad` binary | 135,926,104 B | 136,003,592 B (+0.06%) |
| `orchestra` binary | 130,869,072 B | 130,869,072 B (unchanged) |

The pattern of phases 4b and 5b (§6.4, §6.6): the generic reads have one caller, `renderApi`, in
their own module, so `Dashboard.c` holds each builder twice, generic (for the tests) and
specialised at `IO`, and no other module's C moves. `Dashboard` elaborates 0.9 s slower, about
20%, from the instance arguments of the builders. The whole build does not move. `orchestrad`
grows by 77 KB; `orchestra`, which does not import the dashboard, not at all. If the
duplication matters, `@[nospecialize]` on the builders' instance binders would leave only the
generic copy, called through dictionaries at a cost a dashboard request cannot notice (§6). That
is phase 7's to weigh with the instance bodies (§6.10).

### 6.12 Phase 7a

Measured on another sandbox (16 cores, Lean v4.31.0) with a load average of 15 to 21 from other
work on the host while timing, so the wall clocks are less comparable than in §6.10 and §6.11.
Master (after #269) and this branch side by side, each cold build twice, alternating.

| | master | phase 7a |
|---|---:|---:|
| `lake build Orchestra` from an empty `.lake/build` (dependencies built), wall clock | 91 s / 88 s | 87 s / 89 s |
| `lean -c Orchestra/Dashboard.lean` alone (best of 3) | 6.0 s | 6.4 s |
| `Orchestra/QueueNotify.lean` / `Effects/QueueStore.lean` alone (best of 3) | 2.2 s / 1.9 s | 2.2 s / 2.0 s |
| generated C of `Dashboard` | 6.01 MB | 6.65 MB (+11%) |
| generated C of `QueueNotify` / `Effects.QueueStore` / new `Effects.DaemonClient` | 0.46 / 0.35 MB / — | 0.50 / 0.39 / 0.01 MB |
| generated C of `Daemon` / `Interactive` / `Queue` | 2.70 / 2.33 / 1.56 MB | unchanged |
| generated C of all of `Orchestra/` | 46.25 MB | 46.97 MB (+1.6%) |
| `orchestrad` binary | 136,005,312 B | 136,042,560 B (+0.03%) |
| `orchestra` binary | 130,869,072 B | 130,883,912 B (+0.01%) |

The pattern of 6c (§6.11): the writes have one caller, `renderWrite`, in their own module, so
`Dashboard.c` holds each twice, generic and at `IO`, and no other module's C moves. `QueueNotify.c`
grows by the generic copy of `feed` and its helpers beside the residents' sweep at `IO`. The new
class's `IO` instance is a named function (§6.10), compiled once. `Dashboard` elaborates 0.4 s
slower; the whole build does not move. `orchestrad` grows by 37 KB, and `orchestra`, which does not
import the dashboard, by 15 KB: the queue store's two new reads and the new class, which `Queue`
imports.

### 6.13 Phase 7b, and the total

Measured on another sandbox (16 cores, Lean v4.31.0). The host was loaded by other work when the
first cold build started (a load average of 12.8, falling to 3 by the last) and stayed near 2.5
for the per-module timings. Master (after #270) and this branch side by side, each cold build
twice, alternating.

| | master | phase 7b |
|---|---:|---:|
| `lake build Orchestra` from an empty `.lake/build` (dependencies built), wall clock | 81 s / 78 s | 79 s / 80 s |
| `lean -c Orchestra/Dashboard.lean` / `Interactive.lean` / `TaskRunner.lean` alone (best of 3) | 5.4 / 5.5 / 5.0 s | 5.4 / 5.5 / 4.5 s |
| `Orchestra/Effects/QueueStore.lean` / `TaskStore.lean` / `IdentityStore.lean` alone (best of 3) | 1.8 / 1.6 / 0.9 s | 1.9 / 1.8 / 1.0 s |
| generated C of `TaskRunner` / `Dashboard` / `Daemon` / `Queue` | 2.37 / 6.65 / 2.70 / 1.56 MB | 1.76 / 6.21 / 2.45 / 1.42 MB |
| generated C of `Effects.QueueStore` / `TaskStore` / `UsageStore` / `RunStateStore` / `ListenerStore` | 0.39 / 0.22 / 0.10 / 0.05 / 0.07 MB | 0.58 / 0.36 / 0.22 / 0.13 / 0.13 MB |
| generated C of all of `Orchestra/` | 46.97 MB | 46.01 MB (−2.0%) |
| `orchestrad` binary | 136,042,560 B | 135,653,464 B (−0.29%) |
| `orchestra` binary | 130,883,912 B | 130,662,904 B (−0.17%) |

The overrides' replacement is near neutral: 57 KB more C, most of it `Resident.Zulip`'s feed
runner specialised over `IdentityDirT`, and 4 KB less `orchestrad`. The rest is the instance
bodies (§6.10), measured one class at a time on top of each other:

| named `IO` operations of | generated C | `orchestrad` |
|---|---:|---:|
| `MonadQueueStore` | −403 KB | −168 KB |
| `MonadTaskStore` | −214 KB | −62 KB |
| `MonadUsageStore` | −283 KB | −94 KB |
| `MonadRunStateStore` | −42 KB | −24 KB |
| `MonadListenerStore` | −79 KB | −37 KB |
| `MonadMemoryDirs` (not kept) | −4 KB | +12 KB |

Each class's module grows by its operations compiled once, and its callers (`TaskRunner`,
`Dashboard`, `Daemon`, `Queue`, `Store.Import`, `Resident.Zulip`) shrink by more, because they no
longer hold the bodies inlined into every specialisation. Compile times do not move.

**The total.** Summing the phases' own measurements (§6 to §6.12, each against the master of its
day; phase 5c's was not taken), the plan added about 6.6 MB of generated C and 0.72 MB of
`orchestrad`, and 7b took back 1.0 MB and 0.39 MB. Net, about +6 MB of C (some 14%, nearly all of
it generic functions held twice, generic for the tests and specialised at `IO`) and about +0.3 MB
of `orchestrad` (+0.25%). Whole builds took the same time throughout, within the noise of the
machines they were measured on, and the runtime cost is nil: at `IO` every generic function is
specialised, as §6 explains, so nothing goes through a dictionary.

### 6.14 Phase 8a

Measured on another sandbox (16 cores, Lean v4.31.0), master (after #275) and this branch side by
side, each cold build twice, alternating. The host was shared with other work at a load average
of 25 to 41 throughout, so the times are only good for "nothing moved by much"; the sizes are
exact.

| | master | phase 8a |
|---|---:|---:|
| `lake build Orchestra` from an empty `.lake/build` (dependencies built), wall clock | 104 s / 103 s | 99 s / 101 s |
| `lean -c Orchestra/Repo.lean` alone (best of 3) | 2.3 s | 2.3 s |
| new `Effects.Process` / `Git` / `Workspace` / `Sandbox` alone (best of 3) | — | 1.4 / 1.2 / 1.2 / 1.2 s |
| generated C of `Repo` | 0.95 MB | 0.92 MB |
| generated C of `TaskRunner` / `Daemon` / `Interactive` | 1.76 / 2.45 / 2.33 MB | unchanged |
| generated C of new `Effects.Process` / `Git` / `Workspace` / `Sandbox` | — | 0.27 / 0.13 / 0.04 / 0.07 MB |
| generated C of all of `Orchestra/` | 46.04 MB | 46.52 MB (+1.0%) |
| `orchestrad` binary | 135,676,432 B | 135,687,168 B (+0.008%) |
| `orchestra` binary | 130,677,312 B | 130,688,528 B (+0.009%) |

The new classes have no generic caller yet, so nothing is specialised anywhere: the growth is the
four modules themselves, each class's operations and its lift instance compiled once, and `Repo.c`
shrinks by the spawn it now calls in `Effects.Process`. Compile times did not move. The binaries
grow by 11 KB. Phase 8b, which makes `TaskRunner`, `Interactive` and the daemon's per-slot step
generic, is where the pattern of §6.10 (callers holding their own `IO` specialisations) is to be
expected and measured; the run-driving code has one caller each, so the pattern of §6.4 (each
function held twice, in its own module) is the likelier one.

## 7. Migration plan

PR-sized phases, ordered by test value and then by risk. Each phase adds its classes, the `IO`
instances moved out of the code, the `Fake.World` sections and instances, and tests that use
them. Each phase must leave the full suite green with no behaviour change.

| Phase | Scope | New classes | Tests it enables |
|---|---|---|---|
| **1** (done, #253) | design; usage-limit tracking | `MonadClock`, `MonadLogger`, `MonadUsageStore`, `MonadUsageProbe` | polling, backoff, block recording and resolution end to end |
| **2** (done, #254) | the GitHub PR path: `Server`'s `create_pr`/`merge_pr`/comment/label/`refresh_token`/`create_repository` tools and the `GitHub` functions behind them | `MonadGitHubPat`, `MonadGitHubApp` | PR creation recorded on a stack: head/base/fork rules, label rules, the refusal paths, merge-blocked reasons (§5.3) |
| **3** (done, #255) | the queue store: `Queue`'s load/save/put-back/cancel cascade, the startup sweep, concert runs | `MonadQueueRead`, `MonadQueueStore` | put-back holds through the row, claim order, `cancelDependents`, the stale-running sweep and its interrupted list, status history, without PostgreSQL, against a fake clock (§5.4) |
| **4** (done, #256) | tasks, run state, listener state; the listener's tick around poll and dispatch; the queue functions that read task records (`markTaskUnfinished`, `reconcileStaleTaskRecords`, `chainPrompts`, `sessionOwner`) | `MonadTaskRead`, `MonadTaskStore`, `MonadRunStateStore`, `MonadListenerStore` | deduplication across restarts, rate limits holding and releasing events, the cursor of a time-paged source, a tick dying mid-way, the startup repair of task records, session lookup along a resume chain (§5.5) |
| **4b** (done, #257) | the listener's polling: `pollSource`'s GitHub reads and reactions | `MonadGitHubPoll` (a PAT per repository, in `PollT`) | a listener seeing scripted GitHub events: authorisation, triggers, labels, reactions (§5.6) |
| **5** (done, #258) | where a task pushes: fork resolution and its memory; the concert run recorded after the count | `MonadIdGen`; `MonadGitHubApp` grows `canPush`, `forkInto` and the fork memory | fork resolution against a fake App, without `resolveForkWith`'s `IO` callbacks (§5.7) |
| **5b** (done, #262) | kleis: minting, deriving, setup and card, revoking, the choice of source; the secrets file; the daemon's single-task dispatch counted first | `MonadKleis` (in `KleisT`), `MonadSecrets` | which token a task gets and what kleis is asked for it, refusals, the revoke when a preparation fails, without kleis (§5.8) |
| **5c** (done, #263) | who a task runs as: identities, API clients, the App installation a task's token comes from (`TaskRunner`'s installation fallback); the phase 5b review's two kleis fixes | `MonadIdentityStore`, `MonadApiClientStore`; `MonadGitHubApp` grows `installationFor`; `MonadKleis` grows `kleisTerms` | which identity and client a task runs as, without files; which installation a task's token comes from, and the fallback, without a real App (§5.9) |
| **5d** (done, #266) | `TaskRunner`'s preparation up to the sandbox launch on top of 5b and 5c (the token retries, the kleis launch, the memory directories), `enqueueTaskImpl`; `Resident.Zulip`'s token renewal | `MonadMemoryDirs`; `MonadClock` grows `sleepMs`, `MonadKleis` grows `kleisBundle` | a task's preparation end to end against fakes: what it is launched with, what is revoked when a step fails (§5.10) |
| **6a** (done, #267) | the daemon's decisions (the source an entry resolves to, the claim including `Queue.claimDecision`'s callbacks, the outcome, the put-back), `Queue.resumeInterrupted` and the entry's config they read; 5d's review: kleis's CA helpers private, `runIOTask`'s glue around the session | `MonadConfig` (reading an entry's config file only) | daemon scenarios as pure tests: a source that hits its limit mid-run, an entry put back that resumes on another source, the restart resume (§5.11) |
| **6b** (done, #268) | the interactive store, with `reconcile` and the leftover session tokens' revocation; the residents' inbox, spend, runtime, schedules (with the scheduler and the tools) and watches; 6a's review: the stopping daemon's put-back | `MonadInteractiveStore`, `MonadResidentStore`, `MonadTimeZones` | a session's record and transcript, a resident's inbox, schedules and watches without PostgreSQL or a zone database; the start-up passes over the sessions (§5.12) |
| **6c** (done, #269) | the dashboard's read-only handlers (the collections and details of tasks, queue entries, concert runs, sessions, residents, usage, the overview) and an API client's ownership check, on top of the stores 3 to 6b made generic; the configuration file they read through `MonadConfig`; 6b's review: the fake's zone names and a schedule not read back | none; `MonadConfig` grows `loadDefaultConfig` | the dashboard's answers, and who sees what, against a fake queue, task, session and resident store (§5.13) |
| **7a** (done, #270) | the dashboard's writes (queue, sessions, residents), with an API client's gate (`clientAdmits`); an entry's log and the completions, with `QueueNotify.feed` | `MonadDaemonClient`; `MonadQueueRead` grows the event table's reads | who may write what, the refusals made before the daemon is asked and what its answers become, against a fake daemon; which ends a client is told of (§5.14) |
| **7b** (done, #271) | the clean-up: the overrides of the configuration's records, the stores' `IO` instances as named functions, `@[nospecialize]` weighed, the closing summary; 7a's review: `cancelForClient`'s own ownership check | none; `MonadIdentityStore` and `MonadApiClientStore` gain instances on a directory given as a value (`IdentityDirT`, `ClientsDirT`) | the identities, clients and secrets of the tests that used the overrides, in the fake world or a directory of their own; a withdraw lost to a claim, a resident's message, resume and reset, a session's turn and interrupt (§5.15) |
| **8a** (#277) | processes, git, the workspace and the sandbox: classes, `IO` instances, the fake world; `Repo.runGit` and `runGh` through `MonadProcess` | `MonadProcess`, `MonadGit`, `MonadWorkspace`, `MonadSandbox` (in `SandboxT`) | the classes' contracts against scripted processes, a fake disk and GitHub, and a scripted agent; the `IO` instances on `sh`, a temporary repository and the `local` backend (§5.16) |
| **8b** (done, #281) | `TaskRunner` (the workspace, the session, the attempt loop, the agent's launch), `Interactive`'s streaming agent and the daemon's per-slot step generic over the 8a classes; the threads that remain stay the skeleton (§4.3); 8a's review: the process layer's pid guard, read errors and input under the timeout, the fake's streams and fetches | none; `MonadSandbox` grows `releaseRun`, `MonadWorkspace` `readWorkspaceFile` and `writeWorkspaceFile` | a run's steps against fakes: the order of the workspace, session and agent, what is cleaned up when one fails, validation retries, a usage limit mid-run, a cancel, a hung agent killed (§5.17) |
| **8c** (done, #283) | end-to-end tests in `Fake.M`, and a small language for writing their scenarios; a task's start, the start-up sweep and resume, the residents' notices, a Zulip delivery and the GitHub tools' gate moved out of `IO` for them; 8b's review: `PATH` for `orchestra run`, an entry's own configuration's grants | none | a task from its submission to its claim, preparation, the agent's run and push, the pull request, CI, the merge and the notification; a usage limit, a cancel, a restart, refusals, forks, a resident's inbox, a hung agent, a failed validation; without a database, a network or waiting (§5.18) |

Phase 8 came after #88 was closed: end-to-end tests of a task in the fake world need the code that
drives a run to be generic, and that code calls the process, git and sandbox layer §9 had kept in
`IO`. It is three PRs, so that the classes are reviewed before the code that moves onto them: 8a
(§5.16), 8b (§5.17) and 8c (§5.18).

Phase 7 was planned as one phase: the rest of the dashboard's handlers, then the clean-up. It is
two PRs, to keep each reviewable. 7a did the handlers (§5.14). In `Dashboard`, what is `IO` after
it is what §9 keeps there on purpose: the route itself and the gate's answer applied, the lock a
client's queueing runs under (`clientQueueLock`), the caches of the configuration's secrets
(`readSecrets`) and of the completions built (`QueueNotify.host`), the listener and skill files,
the server's loop, the SSE and transcript loops, and the login. 7b did the clean-up (§5.15), and
with it #88 closes:

- **The `*Override` refs.** `identitiesDirOverride`, `clientsDirOverride` and `secretsOverride` are
  gone; their tests run in the fake world or on a directory given as a value. The four that stay
  are kept for reasons §4.4 gives: `withTempData`'s two, and the listener and skill files' two
  (§9).
- **The `IO` instance bodies** of the five stores whose callers are many are named functions
  (§6.13); `@[nospecialize]` on the dashboard's builders was weighed and measured, and not adopted
  (§5.15).
- **The closing summary** is §11.
- **No `MonadGit` at command level.** `Repo`'s git calls are the workspace (§9): the clone, the
  slots, the checkout, the hardening configuration, the scripts' snapshot. The decisions in it are
  already pure (`credentialArgs`, `hardeningArgs`, `parseTree`). What decides around it takes its
  answer as a value or a callback (`Repo.poolOccupant` in the claim, §5.11). The tests that matter
  there (`RepoHardeningTest`, `CheckoutTest`) are about git's own behaviour: a hook that must not
  run, a symlink that must not be followed. They run the real `git` in a temporary directory. A
  fake at command level would answer what the test scripted and check an argv. That tests the
  fake, which is the reason §9 gave for the process layer. (Phase 8a added `MonadGit` after all,
  for what is above `Repo` rather than for `Repo` itself, which is unchanged; §5.16 says why.)

Ordering rationale (as of phase 1): phase 2 is next because the PR path is the main example in the issue
and its fakes, the "PR stack", are the most reusable. It also settles the credential-carrying design
(§7.1) before the bigger phases depend on it. The queue (3) comes before tasks and listeners (4)
because the listener writes into the queue. `TaskRunner` and `Daemon` come late (5, 6): they are
the most concurrent modules, and their decision logic should only move once the stores it calls
are already generic.

After phase 5d everything a task is launched with is decided against fakes: its push target, its
GitHub token, its identity and memories, its kleis token and what is revoked when it cannot be used,
and the entries an agent queues. What is left of `runIOTask` in `IO` is the workspace, the execution
backend and the attempt loop. After phase 6a so is what the daemon decides around it: which entry
runs next, on which source, and what its entry says once it has run or found no room. What is left
of `Daemon.run` is its skeleton. After phase 6b every store the daemon and the session manager
write has a class, and what decides over a session's record or a resident's inbox, schedules and
watches runs against fakes. After phase 6c so does what the dashboard answers from those stores,
and to whom, and after 7a what it lets each caller change. After 7b no test redirects a store
through a global but the database and the listener and skill files.

The "config reload" the plan's phase 6 once listed needs nothing more. The daemon reads its own
configuration once, at its start, and has no reload; the only configuration read after that is a
queue entry's own file, which `MonadConfig` covers since 6a (§3.4).

The projects subsystem that #261 removed (roles, the project and label dispatchers, the taxis issue
tools, `RoleConfig`, `TaxisRead`) is gone from this plan with it; #261 updated this document, and
nothing in the remaining phases depended on it.

### 7.1 Where the credential lives (decided in phase 2)

Today the PAT is a `String` parameter. There are two options:

1. **Operations take the token as an argument**
   (`createPullRequest (pat : String) …` → `class MonadGitHub` with
   `createPullRequest (pat) …`). This is testable, but it does not restrict authority: anything
   holding a `MonadGitHub` instance and a string can act.
2. **The credential is in the instance.** `class MonadGitHubPat m` has no token parameter. Its
   `IO`-side instance is on `ReaderT GitHubPat IO` (a `PatT` transformer), and code that has the
   PAT runs `withPat pat do …`. A function without `[MonadGitHubPat m]` provably cannot use the
   PAT. This is the split by credential that the issue asks for.

**Decision: (2).** `PatT := ReaderT GitHubPat` and `AppT := ReaderT GitHubApp` (App id and key
path), with `withPat`/`withApp` to enter them. The `IO` instances are on `PatT m` and `AppT m` for
any `m` that `IO` lifts into, so the server's `PatT (AppT IO)` finds both, and there is **no**
`MonadGitHubPat IO` instance: plain `IO` code cannot reach the PAT through the class.
`AppT` rather than an instance reading `AppConfig`, for the same reason: the MCP server has the
App id and key path as values, not a config, and reading `AppConfig` would hand the key to every
function that has the config.

What it costs and what it does not settle:

- "Is a PAT configured?" is a question for the credential's holder, so it is an operation,
  `hasPat`, rather than the generic code looking at the string. An empty PAT is the existing
  convention for "none", and `PatT` keeps it.
- Which App installation to mint from is an argument (`installationToken id`), not part of the
  credential: it is a choice the caller makes, and the server makes it per call.
- Tokens the App mints and hands on (`refresh_token`'s answer, `create_repository`'s push token)
  are plain strings once minted, as before. Using them is the agent's business, not orchestra's.
- `TaskRunner` called the `GitHub` helpers with a JWT argument in `IO` to find a task's
  installation. Phase 5c moved that into `MonadGitHubApp` (`installationFor`), and phase 5d the rest
  of the preparation that is not the workspace or the session (§5.10).

## 8. Rules for new code

1. **Don't add `IO` where a class exists.** A new function that touches a store or service that
   already has a class is written against the class. `IO` is for the skeleton (§4.3) and for
   families not yet migrated.
2. **Ask for what you use.** List exactly the classes the body needs. Don't add a constraint
   "for later".
3. **One class per authority** (table group, credential), never per transport (§3.1).
4. **Move, don't rewrite.** When code becomes an `IO` instance, its body moves verbatim. Behaviour
   changes go in a separate PR.
5. **Every class ships with a fake.** The same PR adds its `Fake.World` section, its `Fake.M`
   instance, and at least one test that the fake made possible.
6. **Every class gets a low-priority lift instance** (§4.1).
7. **Catching or throwing needs `[MonadExceptOf IO.Error m]`**, with `catch e : IO.Error` and
   `throwThe IO.Error`; propagating needs nothing (§4.2). Never `[MonadExcept IO.Error m]`.
8. **No concurrency primitives in generic code** (§4.3). Compute concurrent facts in the skeleton
   and pass them in as values.
9. **Keep configuration a value** (§3.4).
10. **Don't shadow Lean's names** (`MonadLog`, `MonadEnv`, `MonadOptions`, …).
11. **Processes, git, the workspace and the sandbox through their classes** (§5.16). A new program
    run from the daemon is `runProcess` or `spawnProcess` (`MonadProcess`), not `IO.Process`; a
    git the daemon runs in a tree is `MonadGit` (or `Repo.runGit`, which is its `IO`
    implementation, inside `Repo`); a task's directories are `MonadWorkspace`; anything that runs
    where the agent runs is `MonadSandbox`, in the `SandboxT` of the backend `Exec.resolve`
    chose, never a backend's `Exec.Session` called directly. A new backend is a new `Exec.Backend`,
    which `MonadSandbox`'s `IO` instance serves as it is.
12. **Generic code reads a process's or a run's output one line at a time** (`nextOutput`,
    `runOutput`) and waits with `tryWaitProcess` and `sleepMs`, never on a thread of its own (rule
    8). Draining both streams at once is the `IO` instance's job, and it does it.
13. **A change to what the daemon does with a task gets a scenario** (§5.18): what an operator or a
    user would see — the entry's state, what GitHub was asked, what was said, who was told — from
    a submission run through the daemon's own code in `OrchestraTest.Scenario`.

## 9. What stays in `IO` on purpose

Until phase 8 this section kept the whole process and sandbox layer in `IO`: "a fake of `kubectl`
would test the fake". That is still why no fake here imitates `kubectl`, `landrun` or git's own
behaviour. But the code that drives a run calls that layer, and an end-to-end test of a task needs
that code generic, so phase 8 gives the layer classes (§5.16) whose fakes are deliberately dumb:
a script per command, a map of files, an agent that is a list of steps. With phase 8 done, the
daemon's path from a submission to a notification runs generic code end to end, and the scenarios
of §5.18 run it in the fake world. What stays `IO` is what implements those classes, and what has
no decision in it to test:

- **Entry points**: `Main.lean`, `Orchestrad.lean`, `MigrateSqlite.lean`, `TestDriver.lean`. These
  choose `m := IO`, and enter `SandboxT` with the backend `Exec.resolve` chose.
- **FFI**: `Utils/UnixSocket`, `Utils/Signals`.
- **The instances' implementations**: `Exec/{Local,Landrun,Kubernetes,Runner}` (the three backends
  are `MonadSandbox`'s implementations, as `Exec.Backend` values), `Exec.Backend`'s handles,
  process groups and `hostRunScript`, `Repo` (the clone, the slots, the hardening, the scripts'
  snapshot: `MonadWorkspace`'s implementation, tested against the real git by `RepoHardeningTest`
  and `CheckoutTest`), and `Process.runProcessIO` and `spawnIO`, the spawn itself. Their job is
  to be the real thing. The decisions in them are pure functions already (`Landrun.argv`,
  `Kubernetes.imageFor`, `Repo.hardeningArgs`, `Runner.parseStatus`, …) and tested as such.
- **The process layer's own threads**: those that drain a run's two streams (inside the `IO`
  instances now), the cancel watcher (`Exec.killOnCancel`), `runProcess`'s timeout, and the lock a
  hand-off is decided under (`Exec.reattachableRef`). They hold state shared across threads, which
  generic code does not (§4.3, §8 rule 8). The code they serve is generic since phase 8b and is
  called at `IO`, with what they know handed in as values: the cancel token in `RunSpec.cancel`,
  `TaskHooks`, `SlotHooks`, `Sandbox.AgentHost` (§5.17).
- **What a run needs on the daemon's side**: the MCP server's socket and threads (`Server.start`,
  behind `TaskHooks.serveMcp`), the reattach lock, the prompt and log files, the agent backend's
  MCP configuration files (`AgentDef.setupMcp`), and the streaming session's lock and stderr tail.
  The decisions around them are `runPrepared`'s, `runAgent`'s and `runSlot`'s.
- **What is around a run's generic code, and only there**: in `runIOTask`, the refusal of an
  entry whose configuration grants agents a directory on the daemon's `PATH` (it reads the
  process's environment), the triage backend (one GitHub call with the PAT, no agent), and the
  execution backend's resolution (`Exec.resolve`, which checks for `landrun` or `kubectl`); in
  `Daemon.run`, `PATH`'s hardening (`Exec.hardenPath`, a `setenv` before any thread), the hand-off
  to and from the next daemon (`findAdoptions`, `abandonAdoption`, `Exec.reclaim`, the touch of the
  adopted checkouts), and the residents' sweep's cursor in a reference with its completions'
  cache (`QueueNotify.sweep`). Their decisions are generic or pure (`startTask`, `runPrepared`,
  `sweepWith`, `fallsBackToResume`, `writablePathEntries`); the hand-off is tested on the `local`
  backend (`ReattachTest`).
- **Socket and event loops**: `Server`'s accept loop, `Dashboard`'s HTTP server, the daemon's
  worker pool, its claim and slot table, and signal handling (the per-slot step is generic,
  `Daemon.runSlot`); the interactive session manager's table, locks and reaper (its agent's
  start, event loop and stop are generic, §5.17); a resident's Zulip feed's long poll
  (`Resident.Zulip.runFeed`; what a message becomes is `deliverWith`'s, §5.18); a concert's fibers
  (`ConcertManager`). Their **handlers** become generic: the dashboard's reads in
  phase 6c, its writes and its log and completion routes in phase 7a (§5.14). In the dashboard
  that leaves `IO` for the route itself (`route`, `clientAdmits`' answer applied), the lock a
  client's queueing runs under (`clientQueueLock`, handed to `renderStoreWrite` as `underLock`),
  the cache of the configuration's secrets (`readSecrets`) and of the completions built
  (`QueueNotify.host`), the SSE and transcript loops, which poll the generic reads, and the
  dashboard's login: the password, its sessions in
  an `IO.Ref` and the OIDC flow. The sessions are state shared across requests, which generic code
  does not hold (§8, rule 8), and what the gate decides is already pure (`clientRoute?`,
  `clientResidentRoute?`, `clientGate`, `publicPaths`, `staticCandidate`) and tested as such.
- **Listener and skill files**: `Listener`'s and `Skill`'s files and the dashboard's handlers that
  read and write them (`listenersApi`, `skillsApi`, their details, `writeListener`,
  `deleteListener`, `setListenerEnabled`, `writeSkill`, `deleteSkill`). They are configuration
  that an operator edits, read and written whole, with no store behind them. What decides there
  is pure already: the path's components (`kindSegments`, `safeSegment`), the name in a body
  (`nameFromBody`), a skill's content and a listener's parse. What is left is a file written,
  renamed or removed, and the tests that matter (`ConfigApiTest`) are about the files: that a
  write lands where it should and a bad name never reaches the disk. They run on a temporary
  directory through the two overrides. A fake directory would answer what the test put in it.
- **The transport helpers** that implement the `IO` instances: `Store.Connection`,
  `Utils.Http`, the `GitHub` curl wrappers.
- **One-off migrations**: `Store.Import`, `Migrate`, `MigrateSqlite`.

## 10. Later: `Lawful` classes

Out of scope for #88, but the design leaves room for them. Each store class has obvious laws, for
example:

```lean
saveUsageSourceRow r *> usageSourceRow r.backend r.label = saveUsageSourceRow r *> pure (some r)
```

A `LawfulMonadUsageStore` would state them. `Fake.M`'s instance should satisfy them by
construction, and proving that would be a useful first exercise. Properties of `Usage`, such as
"`markOk` never removes a block that does not apply to the model", can then be proved against any
lawful instance. That is why row-level operations (§3.2) are preferable: the laws stay small.

## 11. Closing summary

Phases 1 to 7b put every store and remote service that orchestra decides over behind a class: the
usage store and probes, GitHub through the PAT and the App, the queue, task, run-state and listener
stores, the listener's polling, kleis and the secrets file, the identities and API clients, the
memory directories, the configuration a queue entry names, the interactive and resident stores,
the time zones and the queue daemon's socket. What a function may touch is in its type (§3.1), and
the decisions made over those effects run against `Fake.M`, with no database, network or waiting:
which source a run uses and when a limit lifts, what a pull request may be, which entry runs next
and what it says afterwards, what a task is launched with and what is revoked when it cannot be,
what a listener dispatches, what a resident's inbox, schedules and watches hold, and what the
dashboard answers and lets each caller change.

What stays `IO` stays on purpose (§9, §4.3):

- **The real world itself**: the entry points, the FFI, the sandbox and process layer, and the
  git workspace. Their job is to be the real thing, and a fake of `kubectl` or `git` would test the
  fake. The decisions around them are pure functions or generic code. (Phase 8 gives this layer
  classes after all, with dumb fakes, so that the code that drives a run can be tested end to end;
  what is left in `IO` after it is the layer's implementation, §9.)
- **The concurrent skeleton**: the daemon's worker pool and signal handling, the servers' accept
  loops, the session manager, the SSE and transcript loops, and the dashboard's login sessions, its
  queueing lock and its caches. They hold state shared across threads, which generic code does not
  (§8, rule 8). They call the generic code at `m := IO` and hand it what they know as values.
- **Configuration edited by an operator**: the listener and skill files, read and written whole,
  whose tests are about the files (§9).
- **The transport helpers** behind the `IO` instances, and the one-off migrations.

Four test overrides remain, each for a reason other than a missing class (§4.4). What it cost is
in §6, phase by phase, and in total at the end of §6.13.
