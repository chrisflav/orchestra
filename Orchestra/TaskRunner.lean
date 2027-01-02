import Orchestra.Config
import Orchestra.AgentDef
import Orchestra.ApiClient
import Orchestra.Agents.Agy
import Orchestra.Agents.Claude
import Orchestra.Agents.Pi
import Orchestra.Agents.Vibe
import Orchestra.Exec
import Orchestra.GitHub
import Orchestra.Fork
import Orchestra.Identity
import Orchestra.Kleis
import Orchestra.Repo
import Orchestra.RepoConfig
import Orchestra.ResidentFolders
import Orchestra.Sandbox
import Orchestra.Queue
import Orchestra.Server
import Orchestra.StreamFormat
import Orchestra.TaskStore
import Orchestra.TaskLog
import Orchestra.RunState
import Orchestra.Usage
import Std.Sync

open Orchestra

namespace Orchestra.TaskRunner

/-- Put a spawn the policy has already approved (`SpawnPolicy.resolve`) on the queue. Used by the
    `queue_task` tool via the `enqueueTask` hook; `spawnerTaskId` is the task making the call,
    recorded on the entry as `spawned_by`.

    Everything here needs something the pure resolution cannot reach: the queue, to count what
    this task has already spawned; and GitHub, to resolve a fork for the repository. Answers the
    entry's id and how it is named to people (`QueueEntry.label`). -/
def enqueueTaskWith [Monad m] [MonadExceptOf IO.Error m] [MonadClock m] [MonadIdGen m]
    [MonadQueueStore m] [MonadGitHubApp m] [MonadLogger m] (appConfig : AppConfig)
    (resolved : ResolvedSpawn) (spawnerTaskId : String) : m (Except String (String × String)) := do
  -- Sources the agent named are chosen between in the backend's mode: it has no field for one.
  let resolved := resolved.withDefaultAuthMode appConfig
  try
    -- Refused when queued as well as when run, so the agent hears it in the same turn.
    if let some e := appConfig.execution.checkoutRefusal? resolved.checkout resolved.backend then
      return .error s!"no task was queued: {e}"
    -- Counted over the queue rather than kept in memory: entries outlive the daemon, and an
    -- allowance that reset on restart is not an allowance. Terminal entries count too — the
    -- ceiling is on how much work a task may create, not on how much of it is still running.
    -- The named repository by the name GitHub gives it now, checked against the policy again.
    let resolved ← match resolved.repo, resolved.repoPolicy with
      | some asked, some _ =>
        let canonical ← canonicalName asked
        if let .notVisible status := canonical then logLine (CanonicalName.fallbackLine asked status)
        match resolved.withCanonicalRepo canonical with
        | .ok r => pure r
        | .error e => return .error s!"no task was queued: {e}"
      | _, _ => pure resolved
    let spawned ← Queue.countSpawnedBy spawnerTaskId
    if spawned ≥ resolved.maxTasks then
      return .error s!"this task has already queued {spawned} task(s), which is all its \
spawn policy allows ({resolved.maxTasks})"
    -- Resolved even when the repository was inherited rather than named, so that one rule
    -- decides where a task pushes no matter how it got here (see `Orchestra.Spawn`).
    let repo? ← match resolved.repo with
      | none => pure none
      | some upstream =>
        match ← GitHub.resolveForkWith appConfig.defaultOrganization upstream with
        | none => return .error s!"no task was queued: the GitHub App cannot push to \
{upstream} and could not fork it (see [fork] logs)"
        | some fork => pure (some ({ upstream, fork } : RepoPair))
    let id ← freshId
    -- What `TaskStore.currentIso8601` answers, read from the clock rather than from `date`.
    let createdAt := Time.secsToIso8601 (← epochSecs)
    let entry : Queue.QueueEntry :=
      { id, createdAt
      , repo := repo?
      -- Cosmetic: `tools` is always set below, so nothing falls back to the deprecated `mode`.
      , mode := .pr
      , prompt := resolved.prompt
      , backend := resolved.backend
      , model := resolved.model
      -- Always `some`, never `none`: an absent list is what makes a task fall back to `mode` for
      -- its tools, and a task queued with none on purpose must get none.
      , tools := some resolved.tools
      , budget := resolved.budget
      , readOnly := resolved.readOnly
      , priority := resolved.priority
      -- Never a policy of its own: `queue_task` is one level deep, always (`Orchestra.Spawn`).
      , spawnPolicy := none
      -- The spawning task's identity, which `SpawnPolicy.resolve` took from the context rather
      -- than from anything the agent asked for.
      , identity := resolved.identity
      -- Likewise its kleis source, as a name or a reference, and its narrowings (B.3 of the
      -- design: the child derives a token of its own when it is dispatched).
      , kleisSpec := resolved.kleisSpec
      , kleisToken := resolved.kleisToken
      , kleisNarrow := resolved.kleisNarrow
      , spawnedBy := some spawnerTaskId
      -- The spawning task's image, or one the policy's `images` lists.
      , executionImage := resolved.executionImage
      -- What the agent asked for, already checked to name a commit (`parseCheckout?`); that it is
      -- one of the upstream's is checked when the task's checkout is made (`Repo.prepareCheckout`).
      , checkout := resolved.checkout
      -- A node and accounts the policy's `nodes` and `auth_sources` list, when the agent named
      -- them; never this task's own.
      , nodeSelector := resolved.nodeSelector
      , authSources := resolved.authSources
      -- Chosen between in the backend's `default_auth_mode` (`withDefaultAuthMode`, above).
      , authMode := resolved.authMode
      , notify := resolved.notify }
    try
      Queue.saveEntry entry
    catch e : IO.Error =>
      return .error s!"no task was queued: {e}"
    -- Read back for the number the store gave it, which is what the agent is to call it by.
    let label := ((← try Queue.loadEntry id catch _ : IO.Error => pure none).map (·.label)).getD id
    return .ok (id, label)
  catch e : IO.Error =>
    return .error (toString e)

/-- `enqueueTaskWith` as the App configured in `appConfig`: the `enqueueTask` hook. -/
def enqueueTaskImpl (appConfig : AppConfig) (resolved : ResolvedSpawn) (spawnerTaskId : String) :
    IO (Except String (String × String)) :=
  withApp appConfig.appId appConfig.privateKeyPath (forkPat := appConfig.patFor) <|
    enqueueTaskWith appConfig resolved spawnerTaskId

/-- Run a triage task: add and/or remove labels on a GitHub issue or pull request.
    Skips the entire agent / sandbox / MCP path.
    Used when `ioTask.backend = some "triage"`. -/
private def runTriage {i o : ResultType} (appConfig : AppConfig) (ioTask : IOTask i o)
    (initialRecord : TaskStore.TaskRecord) : IO Unit := do
  IO.println "  [triage] label backend"
  let some repo := ioTask.repo
    | throw (.userError "triage task has no repository; it labels an issue on the upstream one")
  -- Resolved here rather than passed in: the repository the labels land on is this task's, and
  -- it is not known until the line above.
  let pat := appConfig.patFor repo.upstream
  let some issueNumber := ioTask.issueNumber
    | throw (.userError "triage task missing issue_number")
  let addLabels    := ioTask.triageAddLabels
  let removeLabels := ioTask.triageRemoveLabels
  if !addLabels.isEmpty then
    IO.println s!"  [triage] adding labels {addLabels} to {repo.upstream}#{issueNumber}"
    GitHub.addIssueLabels pat repo.upstream issueNumber addLabels
  for label in removeLabels do
    IO.println s!"  [triage] removing label '{label}' from {repo.upstream}#{issueNumber}"
    try
      GitHub.removeIssueLabel pat repo.upstream issueNumber label
    catch e =>
      IO.eprintln s!"  [triage] failed to remove label '{label}': {e}"
  TaskStore.saveTask { initialRecord with status := .completed }
  IO.println s!"  [triage] done"

/-- Resolve a task's `backend` field to the agent that implements it.
    Unknown and absent names both fall back to claude, which is the default backend. -/
def agentDefOfBackend (backend : Option String) : AgentDef :=
  match backend with
  | some "pi"   => AgentDef.pi
  | some "vibe" => AgentDef.vibe
  | some "agy"  => AgentDef.agy
  | _           => AgentDef.claude

/-- Every directory an agent may be granted to write on this machine: each agent backend's writable
    paths and the configured extra ones (in `$HOME` or absolute), the shared scratch directories and
    orchestra's data directory, where the checkouts and memories are. What `Exec.hardenPath` keeps
    off the daemon's own `PATH`. -/
def agentWritableDirs (appConfig : AppConfig) : IO (List String) := do
  let home := (← IO.getEnv "HOME").getD "/"
  let inHome (p : String) : String := (System.FilePath.mk home / p).toString
  let of (paths : SandboxPaths) : List String :=
    paths.rw ++ (paths.homeRw ++ paths.homeRwx).map inHome
      ++ (paths.granted.filter fun g => g.access == .rw || g.access == .rwx).toList.map (·.path)
  let agents := [AgentDef.claude, AgentDef.pi, AgentDef.vibe, AgentDef.agy]
  return agents.flatMap (of ·.sandboxPaths) ++ of appConfig.additionalSandboxPaths
    ++ ["/tmp", "/var/tmp", "/dev/shm", (← Dirs.dataBase).toString]

/-- `agentWritableDirs`, and every folder a resident may write: what the daemon's own `PATH` is kept
    clear of when it starts. -/
def daemonWritableDirs (appConfig : AppConfig) : IO (List String) := do
  let folders ← ResidentFolders.allGrants
  agentWritableDirs { appConfig with additionalSandboxPaths :=
    { appConfig.additionalSandboxPaths with granted := folders } }

/-- Why a task under `appConfig` must not run, if it must not: it grants agents write access
    (`writable`, its `agentWritableDirs`) to an `agy` one of its `google_signin` sources runs with
    the sign-in, or to a directory above one (`AgyVault.writableAgyProblem?`). An `agy` that is not
    there is not checked: it is refused when it is to be run. The daemon's own sources' `agy` is
    kept from running by `AgyVault.recordWritable`, which `admitGrants` calls next. -/
def agyGrantProblem? (appConfig : AppConfig) (writable : List String) (realHome : Option String) :
    IO (Option String) := do
  let binaries := appConfig.agentAuthConfigs.toList.flatMap fun a =>
    a.authSources.toList.filterMap fun src => match src.kind with
      | .googleSignin _ agyBinary => some agyBinary
      | _ => none
  for agyBinary in binaries.eraseDups do
    let some (path, real) ← (try some <$> AgyVault.locateAgy agyBinary realHome catch _ => pure none)
      | continue
    if let some e ← AgyVault.writableAgyProblem? path real writable then
      return some s!"this task's configuration lets agents write where its agy runs with a \
Google sign-in: {e}"
  return none

/-- What `runIOTask` does first with a task's configuration, before anything about the task is
    recorded: refuse it when it grants agents write access to what the daemon runs with a secret,
    and otherwise keep its grants from being run with one from then on. -/
def admitGrants (appConfig : AppConfig) : IO Unit := do
  -- `appConfig` is the entry's own when it names a configuration file, read after the daemon
  -- hardened its `PATH` against the configuration it started with (`Exec.hardenPath`). A grant
  -- that reaches a directory still on that `PATH` would let this task's agent put a `git` there
  -- that the daemon then runs with its tokens; refused, before anything is recorded.
  let writable ← agentWritableDirs appConfig
  match ← Exec.pathWritableBy writable with
  | [] => pure ()
  | dirs => throw (IO.userError s!"this task's configuration lets agents write to \
{", ".intercalate dirs}, which the daemon's own PATH holds; add it to the daemon's own \
additional_sandbox_paths so that it is dropped from PATH when the daemon starts (one granted to a \
resident is dropped at a restart as it is)")
  -- Its grants are the daemon's from here on as far as agy is concerned: an `agy` there could be
  -- replaced, and is never run with a Google sign-in again (`AgyVault.ioOps`), by this process or
  -- any other, after a restart too (`AgyVault.recordWritable`). One its own `google_signin`
  -- sources run is refused now, before anything is recorded.
  if let some e ← agyGrantProblem? appConfig writable (← IO.getEnv "HOME") then
    throw (IO.userError e)
  AgyVault.recordWritable writable
  Exec.widenHardenedWritable writable

/-- Whether a queue entry's backend tolerates another task running beside it.
    The one non-agent backend, `triage`, never launches a sandbox at all, so it is
    unconditionally safe rather than falling through to claude's answer. -/
def backendIsParallelSafe (backend : Option String) : Bool :=
  match backend with
  | some "triage" => true
  | _              => (agentDefOfBackend backend).parallelSafe

/-- `plugin_dirs` from the config, with orchestra's own skills directory prepended when it
    exists (`Dirs.skillsDir`). The skills tell an agent to reach for the MCP tools rather than
    `gh` for anything touching pull requests, which it has no way to know
    otherwise. Silently skipped when not installed. -/
def defaultPluginDirs (appConfig : AppConfig) : IO (Array String) := do
  let skills ← Dirs.skillsDir
  if ← skills.pathExists then
    return #[skills.toString] ++ appConfig.pluginDirs
  return appConfig.pluginDirs

/-- Return the active memory directories for the given mode and upstream repo.
    Creates the directories if they do not yet exist.

    A repository-independent task has no upstream to name a per-project directory after, so it
    only ever gets the global one — `project` resolves to nothing for it and `both` to the global
    directory alone. Global memory is the right home for what such a task learns anyway: it is
    work that spans projects rather than belonging to one. -/
def resolveMemoryDirs [Monad m] [MonadMemoryDirs m] (mode : MemoryMode)
    (upstream : Option Repository) : m (Array String) := do
  let projectDir := upstream.map MemoryDir.project
  let dirs : Array MemoryDir :=
    match mode with
    | .none    => #[]
    | .global  => #[.global]
    | .project => projectDir.toArray
    | .both    => #[.global] ++ projectDir.toArray
  dirs.mapM fun dir => return (← ensureMemoryDir dir).toString

/-- Build a system-prompt addition describing the available memory directories.

    Memory directories are shared by every task on the same upstream, and the queue daemon
    can run several of those at once. The one-file-per-memory convention below is what keeps
    that safe: two agents appending to a single `MEMORY.md` have no way to see each other's
    write, so the second one to save silently discards the first one's memory. Distinct files
    make concurrent writes disjoint, and reading the directory still reconstructs everything. -/
def memorySystemPrompt (memoryDirs : Array String) : Option String :=
  if memoryDirs.isEmpty then none
  else
    let bullet := fun d => s!"- {d}"
    let list   := String.intercalate "\n" (memoryDirs.toList.map bullet)
    some s!"## Memory\n\nYou have access to a persistent memory system. \
The following director{if memoryDirs.size == 1 then "y is" else "ies are"} \
mounted read-write inside your sandbox:\n\n{list}\n\n\
Use these directories to store information that should persist across tasks: important \
context, decisions, and findings that will be valuable for future runs.\n\n\
Read the existing files at the start of a task to recover what previous runs learned.\n\n\
When you save something, write it as its **own new file** named after its subject \
(`build-cache-layout.md`, `flaky-integration-tests.md`), and never rewrite or append to a \
file another run created. Other tasks may be running against this same directory right now, \
and they cannot see your edits — appending to one shared file means whichever agent saves \
last silently erases what the others wrote. Correcting a memory you find to be wrong is \
fine; do it by adding a file that supersedes it rather than editing that file in place."

/-- The system-prompt section telling the agent who it is running as.

    Placed before the memory section rather than folded into it, because the two say different
    things: the memory section is about directories and how to write into them safely, this is
    about a persistent someone whose memory one of those directories is, and whose name goes on
    what the run leaves behind on the tracker. An agent told only "here is a directory" has no
    reason to treat what it finds there as its own past work. -/
def identitySystemPrompt (idn : Identity.Identity) (memoryDir : Option String) : String :=
  let who := match idn.description with
    | some d => s!"You are running as **{idn.name}**. {d}"
    | none   => s!"You are running as **{idn.name}**."
  let memory := match memoryDir with
    | none   => ""
    | some d => s!"\n\nThis identity outlives this run. Its memory is at `{d}` — listed among \
the memory directories below, and the one directory there that belongs to this identity alone. \
It is where the last run as this identity left what it learned, and the only memory that will \
still be here the next time you run as it. Read it before you start."
  s!"## Identity\n\n{who}{memory}"

/-- The identity's own `AGENTS.md`, as a system-prompt section, or `none` when it has none.

    Its own section rather than folded into `identitySystemPrompt`: that one is written by
    orchestra and says what running as somebody means, this one is written by the operator and
    says how this particular somebody works. Keeping them apart means the operator's file arrives
    verbatim, under a heading naming whose it is, instead of interleaved with orchestra's prose.

    It goes into the system prompt rather than into the checkout, where the agent's CLI would
    find an `AGENTS.md` on its own. A repository may have one of its own — overwriting it would
    be orchestra editing the project's instructions — and a file dropped into a working tree is
    one more thing in `git status` for the agent to not commit. -/
def identityInstructions (idn : Identity.Identity) : Option String :=
  match idn.agents with
  | none      => none
  | some body =>
    let body := body.trimAscii.toString
    if body.isEmpty then none
    else s!"## {idn.name}'s instructions\n\nThese are {idn.name}'s standing instructions, from \
its own AGENTS.md. They hold for every run under this identity, and the task below is what this \
particular run is for.\n\n{body}"

/-- Derive the list of allowed optional tools from a task's `tools` and `mode` fields.
    If `tools` is `some list`, use it directly.
    If `tools` is `none`, fall back to mode-based rules for backwards compatibility:
    - `pr`   → `["create_pr"]`
    - `fork` → `[]`
    Returns the resolved tool list and a flag indicating whether the legacy `mode` fallback was used. -/
private def resolveTools (mode : TaskMode) (tools : Option (List String)) :
    List String × Bool :=
  match tools with
  | some ts => (ts, false)
  | none    => match mode with
    | .pr   => (["create_pr"], true)
    | .fork => ([], true)

/-- Resolve the authentication environment variables for a given backend and optional auth source label.
    If the task specifies an auth source label (or a default is configured), looks it up in the
    per-agent auth configs and returns its env vars via the agent's `envVarsOfAuthSource`.
    Falls back to the legacy flat API key fields when no per-agent auth is configured,
    preserving backward compatibility with existing configs. -/
def resolveAuthEnv (appConfig : AppConfig) (agentDef : AgentDef)
    (backendName : String) (requestedLabel : Option String)
    : IO (Array (String × Option String)) := do
  match appConfig.agentAuthConfigs.find? (fun c => c.name == backendName) with
  | none =>
    -- No per-agent auth configured: use legacy flat fields for backward compatibility.
    -- `claude_token` here is the same kind of credential an `oauth_token` source holds — a
    -- `setup-token` — and carries the same gap: no profile, so no plan, so a Fable run refused
    -- for want of usage credits (see `AgentDef.claude.envVarsOfAuthSource`). It gets the same
    -- two variables, and only when there is a token for them to describe.
    let plan : Array (String × Option String) :=
      if appConfig.claudeToken.isSome then
        #[("CLAUDE_CODE_SUBSCRIPTION_TYPE", some "max"),
          ("CLAUDE_CODE_RATE_LIMIT_TIER",   some "default_claude_max_20x")]
      else #[]
    return #[("ANTHROPIC_API_KEY",       appConfig.anthropicApiKey),
             ("ANTHROPIC_BASE_URL",      appConfig.anthropicBaseUrl),
             ("ANTHROPIC_AUTH_TOKEN",    appConfig.anthropicAuthToken),
             ("CLAUDE_CODE_OAUTH_TOKEN", appConfig.claudeToken)] ++ plan
  | some agentAuth =>
    -- Determine which label to use
    let label ← match requestedLabel with
      | some l => pure l
      | none   =>
        match agentAuth.defaultAuthSources with
        | [d] => pure d
        | []  =>
          if agentAuth.authSources.size == 1 then
            pure agentAuth.authSources[0]!.label
          else
            throw (.userError
              s!"Multiple auth sources configured for backend '{backendName}'. \
                 Specify one via the 'auth_source' field.")
        -- A pool has to be chosen from against live usage, which is `Usage.resolveLabel`'s job
        -- and happens before this is called (`selectAuthSource`). Reaching here with one
        -- unresolved means a launch path skipped that; taking the head would silently pin every
        -- such task to one account, which is the bug the pool was added to fix.
        | _   =>
          throw (.userError
            s!"Backend '{backendName}' pools {agentAuth.defaultAuthSources.length} default auth \
               sources; one must be resolved (Usage.resolveLabel) before its environment is \
               built.")
    -- Validate label uniqueness (warn on duplicates)
    let dupeCount := agentAuth.authSources.filter (fun s => s.label == label) |>.size
    if dupeCount > 1 then
      IO.eprintln s!"  Warning: duplicate auth source label '{label}' for backend '{backendName}'"
    -- Find the source with the matching label
    match agentAuth.authSources.find? (fun s => s.label == label) with
    | none => throw (.userError
        s!"Auth source '{label}' not found for backend '{backendName}'. \
           Available: {", ".intercalate (agentAuth.authSources.toList.map (·.label))}")
    | some src =>
      let vars := agentDef.envVarsOfAuthSource src
      return vars.map fun (k, value) => (k, some value)

/-- The auth source a run on `backendName` uses, named or the default, the way `resolveAuthEnv`
    picks it; `none` when there is none, or no single one to pick. -/
def authSourceFor (appConfig : AppConfig) (backendName : String) (requestedLabel : Option String) :
    Option AuthSource := do
  let agentAuth ← appConfig.agentAuthConfigs.find? (·.name == backendName)
  let label ← match requestedLabel, agentAuth.defaultAuthSources with
    | some l, _ => some l
    | none, [d] => some d
    | none, [] => if agentAuth.authSources.size == 1 then some agentAuth.authSources[0]!.label else none
    | none, _ => none
  agentAuth.authSources.find? (·.label == label)

/-- Read back the status an agent-less backend (`triage`) wrote for itself.

    Those two save their own task record and return before the agent loop, so this is how their
    outcome reaches the caller — without it the queue would record every merge, successful or
    failed, as `done`. -/
private def finalStatusOf (taskId : String) : IO TaskStore.TaskStatus := do
  match ← TaskStore.loadTask taskId with
  | some r => return r.status
  | none   => return .completed

/-- Pick the authentication source a task will run on, and fail loudly when none can.

    Shared by every launch path so a usage limit is handled the same way whichever mode
    discovered it. The returned label is `none` only on the legacy flat-token config, where
    there are no named sources to choose between. -/
def selectAuthSource {i o : ResultType} (appConfig : AppConfig) (ioTask : IOTask i o)
    : IO (Option String) := do
  let backendName := ioTask.backend.getD "claude"
  -- The queue's running entries, so a source already carrying agents is weighed as such. A
  -- queue that cannot be read only makes every source look idle, which is no reason to refuse.
  let running ← try Queue.runningPerAuthSource catch _ => pure fun _ => 0
  match ← Usage.resolveLabel appConfig backendName ioTask.authSources ioTask.authSource
          ioTask.authMode ioTask.model (running := running) with
  | .ok label => return label
  | .error e  => throw (.userError s!"no usable authentication source for '{backendName}': {e}")

/-- A task a previous daemon left running, which this one is carrying on (`Daemon.run`): its record,
    and where it had got to (`RunState`).

    `started` is set once the task has its environment and its MCP server back, which is where it
    stops being "being picked up" and becomes a running task like any other. Anything that goes
    wrong before then — a token that cannot be minted, an identity no longer configured, a pod that
    went, a port that is taken — is the daemon's to answer by falling back to resuming the task
    (`Daemon.run`), never by failing it while its agent may still be working. -/
structure Reattach where
  record : TaskStore.TaskRecord
  state : RunState.RunState
  started : IO.Ref Bool

/-- The run id of each step of the task loop, as the execution backend keeps it (`RunSpec.runId`).
    Deterministic, which is the whole point: a daemon that picks the task up after a restart
    reaches the same step under the same id and finds the run the last one started — still going,
    or finished with its status and output on disk — rather than starting it a second time. -/
def stepRunId (step : String) (attempt : Option Nat := none) : String :=
  match attempt with
  | some k => s!"{step}-{k}"
  | none => step

/-- The attempt a picked-up task's loop resumes at: the one it had recorded, clamped into the range
    the repository's configuration allows now — a `max_retries` lowered across the restart ends the
    loop at its new last attempt rather than skipping it. -/
def resumeAttempt (recorded maxAttempts : Nat) : Nat :=
  min recorded (maxAttempts - 1)

/-- How a task reaches GitHub, as decided before its workspace is prepared
    (`TaskGitHubAuth.decide`).

    Three tokens rather than one, because there are three different consumers. `appToken` is what
    the run hands on: the agent's `GH_TOKEN` (without kleis) and — through
    `installationId` — the MCP server's `refresh_token` and `create_pr target=fork`. `fetchToken`
    is what orchestra's own git presents to the upstream while it prepares the workspace (the
    slot's fetch, a checkout's fetch of its commit and `fetch_ref`, the copy of `.orchestra/`), and
    `forkToken` what it presents to clone the fork. Both stay on the daemon's side and nowhere
    else: they go to each `git` through that process's environment (`Repo.tokenEnv`), never into a
    remote URL, a repository's configuration or a command line.

    With an App installation the run and the fork's clone get the installation token, as they
    always did, and so does the upstream's fetch unless the installation cannot be what reads it:
    the upstream belongs to another owner, the App is not installed there, and the PAT is vouched
    for it (`decide`). Without an installation, for a task that only reads, the run gets no token
    at all (`appToken = ""`) and the fetch and the clone are made with the PAT, or anonymously when
    there is none (`fetchToken = ""`, `Repo.credentialArgs`). -/
structure TaskGitHubAuth where
  installationId : Option Nat := none
  appToken : String := ""
  fetchToken : String := ""
  forkToken : String := ""
  /-- Whether `fetchToken` is the PAT: said in the log, and in the error of a fetch that fails. -/
  fetchesWithPat : Bool := false
  /-- What to log when the fallback was taken. Names the owner and which way the fetch goes, never
      the token. -/
  fallback : Option String := none
  deriving Inhabited

/-- Whether a task writes to GitHub through what it is given at the start: a task that is not
    `read_only`, or a backend that is nothing but a write — triage (labels). Such a task needs the App's installation and is refused without one. -/
def TaskGitHubAuth.writes (readOnly : Bool) (backend : Option String) : Bool :=
  !readOnly || backend == some "triage"

/-- Whether the operator named `upstream` as a repository the PAT may be spent reading — for a task
    with no App installation behind it, and for the upstream of one whose installation is on the
    fork's owner and may not see it: a `github.pats` entry covers it (`AppConfig.patSourceFor`;
    the catch-all `github.pat` does not count), or the task was queued by an API client whose file
    names it — in `queue_policy.repos`, or as the repository its requests default to.

    Without this, the repository a read-only task is checked out from would be anyone's choice who
    can queue one: an agent's `queue_task` can name a repository, and the
    daemon would read any private repository the PAT's owner can. Such a task is fetched
    anonymously instead, which still works for a public repository. -/
def TaskGitHubAuth.patVouchedFor (cfg : AppConfig) (upstream : Repository)
    (client : Option ApiClient.ApiClient) : Bool :=
  (cfg.patSourceFor upstream).isSome ||
    client.any fun c => RepoPattern.admits c.policy.repos upstream || c.defaults.repo == some upstream

/-- Whether an installed task's upstream, owned by `upstreamOwner`, may need the PAT rather than the
    installation on the fork's owner `repoOwner`: it belongs to someone else, there is a PAT, and it
    is vouched for. Whether the App is installed on `upstreamOwner` is asked only then
    (`mint`), and settles it (`decide`). -/
def TaskGitHubAuth.upstreamNeedsPat (repoOwner upstreamOwner : Option String) (pat : String)
    (patVouched : Bool) : Bool :=
  patVouched && !pat.isEmpty && (upstreamOwner.isSome && upstreamOwner != repoOwner)

/-- What the daemon's git fetches the upstream with when the fork, owned by `repoOwner`, has an App
    installation whose token is `appToken`: the PAT `pat` when the upstream needs it
    (`upstreamNeedsPat`) and the App is not installed on the upstream's owner (`upstreamInstalled`),
    and the installation token otherwise. The rule tasks (`decide`) and interactive sessions share. -/
def TaskGitHubAuth.upstreamToken (repoOwner upstreamOwner : Option String) (pat appToken : String)
    (patVouched upstreamInstalled : Bool) : String :=
  if TaskGitHubAuth.upstreamNeedsPat repoOwner upstreamOwner pat patVouched && !upstreamInstalled
  then pat else appToken

/-- `upstreamToken` for an interactive session on `fork` and `upstream`, whose installation token is
    `appToken`: vouched for by a `github.pats` entry alone (a session has no API client), and the
    App's installation on the upstream's owner looked up with `jwt` only when the answer matters. -/
def TaskGitHubAuth.sessionUpstreamToken (appConfig : AppConfig) (jwt : String)
    (fork upstream : Repository) (appToken : String) : IO String := do
  let pat := appConfig.patFor upstream
  let vouched := TaskGitHubAuth.patVouchedFor appConfig upstream none
  let installed ←
    if TaskGitHubAuth.upstreamNeedsPat (some fork.owner) (some upstream.owner) pat vouched then
      Option.isSome <$> GitHub.getInstallationId? jwt upstream.owner
    else pure false
  return TaskGitHubAuth.upstreamToken (some fork.owner) (some upstream.owner) pat appToken vouched
    installed

/-- Decide a task's GitHub credentials from what was found: `installation`, the App's installation
    for it with a token minted from it, if there is one; `repoOwner`, the owner the installation
    was looked up on, when the task has a repository; `pat`, the PAT configured for the repository
    (`AppConfig.patFor`), `""` when there is none; `patVouched`, whether the operator named the
    repository as one the PAT may read (`patVouchedFor`); `upstreamOwner`, the upstream's owner,
    and `upstreamInstalled`, whether the App is installed on it too.

    * An installation: its token for the run, for the fork's clone and for the upstream's fetch,
      exactly as before — with one exception. An upstream whose owner is not the fork's and has no
      installation of the App is out of the installation's reach if it is private, so it is fetched
      with the PAT when the PAT is vouched for it. The rule is decided from configuration and the
      installation lookup alone, never from whether a fetch failed: the same task always fetches
      with the same token. A vouched-for public upstream of such an owner is fetched with the PAT
      too; the operator vouched for it, and a PAT that cannot read it fails with an error saying
      the PAT was used.
    * No installation and no repository: no token, as before — a repository-independent task
      may run without GitHub.
    * No installation on a repository's owner, for a task that `writes`: the error it always got.
      It must not go on to act as the PAT's owner.
    * No installation on a repository's owner, for a read-only task: the run gets no token, and the
      daemon fetches the workspace with the PAT when the repository is vouched for, and anonymously
      otherwise — enough for a public repository. -/
def TaskGitHubAuth.decide (repoOwner : Option String) (writes : Bool) (pat : String)
    (installation : Option (Nat × String)) (patVouched : Bool := true)
    (upstreamOwner : Option String := none) (upstreamInstalled : Bool := false) :
    Except String TaskGitHubAuth :=
  match installation, repoOwner with
  | some (id, token), _ =>
    let fetchesWithPat := TaskGitHubAuth.upstreamNeedsPat repoOwner upstreamOwner pat patVouched
      && !upstreamInstalled
    .ok { installationId := some id, appToken := token, forkToken := token, fetchesWithPat
          fetchToken := if fetchesWithPat then pat else token }
  | none, none => .ok {}
  | none, some owner =>
    if writes then
      .error s!"no installation found for owner '{owner}'"
    else
      let fetchToken := if patVouched then pat else ""
      let how :=
        if pat.isEmpty then "anonymously (no github.pat is configured)"
        else if !patVouched then "anonymously (no github.pats entry or API client names the \
repository, so the PAT is not used for it)"
        else "with the PAT"
      .ok { fetchToken
            forkToken := fetchToken
            fetchesWithPat := !fetchToken.isEmpty
            fallback := some s!"the App is not installed on {owner}; this read-only task is \
checked out {how}, and runs with no GitHub token of its own" }

/-- `x`, with an error it throws saying that the upstream was fetched with the PAT when `auth` says
    it was (`fetchesWithPat`) — so an expired PAT, or a fine-grained one that does not cover the
    repository, is told apart from a missing branch. Names the PAT, never prints it. -/
def TaskGitHubAuth.notingPat [Monad m] [MonadExceptOf IO.Error m] (auth : TaskGitHubAuth)
    (upstream : Repository) (x : m α) : m α :=
  if !auth.fetchesWithPat then x
  else tryCatchThe IO.Error x fun e => throwThe IO.Error (.userError s!"{e} (the upstream \
{upstream} was fetched with the PAT configured for it, not the App's installation token: check that \
the PAT is still valid and can read {upstream})")

/-- Which installation a task's token comes from. One with a repository looks up the installation
    on its fork's owner; one without has no owner to look up, so it falls back to the configured
    `installation_id` and then to `default_organization` — the org orchestra already works in. A
    configured `installation_id` comes before either. -/
def TaskGitHubAuth.lookup (appConfig : AppConfig) (repo : Option RepoPair) : InstallationLookup :=
  match appConfig.installationId with
  | some id => .configured id
  | none =>
    match repo with
    | some repo => .owner repo.fork.owner
    | none =>
      match appConfig.defaultOrganization with
      | some org => .organisation org
      | none     => .noLookup

/-- What the token a task runs with is narrowed to: for one that writes nothing (`writes`) on a
    repository, reading its fork's contents (`TokenScope.readContents`); `none`, the installation's
    whole scope, for any other. The MCP server's `refresh_token` mints within the same scope. -/
def TaskGitHubAuth.runScope (writes : Bool) (repo : Option RepoPair) : Option TokenScope :=
  if writes then none else repo.map (TokenScope.readContents ·.fork)

/-- Find a task's GitHub credentials (`TaskGitHubAuth.decide`): the installation `lookup` names,
    with a token minted from it, and whether the PAT is vouched for the task's upstream, by the
    configuration or by the API client that queued it (`patVouchedFor`). -/
def TaskGitHubAuth.mint [Monad m] [MonadExceptOf IO.Error m] [MonadGitHubApp m]
    [MonadApiClientStore m] [MonadSecrets m] (appConfig : AppConfig) (repo : Option RepoPair)
    (readOnly : Bool) (backend apiClient : Option String) : m TaskGitHubAuth := do
  let installation ← installationFor (TaskGitHubAuth.lookup appConfig repo)
  let writes := TaskGitHubAuth.writes readOnly backend
  let pat := (repo.map fun r => appConfig.patFor r.upstream).getD ""
  -- What decides whether the PAT may be spent on this upstream: the fallback's whole fetch, or an
  -- installed task's fetch of an upstream of another owner. Not asked without a PAT. A client file
  -- that cannot be read vouches for nothing.
  let patVouched ← match repo with
    | some r => if pat.isEmpty then pure false else do
      let client ← match apiClient with
        | some name => (try ApiClient.loadClient name catch _ : IO.Error => pure none)
        | none => pure none
      pure (TaskGitHubAuth.patVouchedFor appConfig r.upstream client)
    | none => pure false
  let repoOwner := repo.map (·.fork.owner)
  let upstreamOwner := repo.map (·.upstream.owner)
  -- An installed task's upstream of another owner is fetched with the installation token when the
  -- App is installed on that owner too; asked only when the answer could change the token, and
  -- without minting a token of that installation (`isInstalledOn`).
  let upstreamInstalled ← match installation, upstreamOwner with
    | some _, some owner =>
      if TaskGitHubAuth.upstreamNeedsPat repoOwner upstreamOwner pat patVouched then
        isInstalledOn owner
      else pure false
    | _, _ => pure false
  match TaskGitHubAuth.decide repoOwner writes pat installation (patVouched := patVouched)
      (upstreamOwner := upstreamOwner) (upstreamInstalled := upstreamInstalled) with
  | .ok auth =>
    -- A task that writes nothing runs with a token that reads its fork's contents and nothing
    -- else (`TaskGitHubAuth.runScope`); the daemon's own git keeps the installation's token.
    match TaskGitHubAuth.runScope writes repo, auth.installationId with
    | some scope, some id => pure { auth with appToken := ← scopedInstallationToken id scope }
    | _, _ => pure auth
  | .error e => throwThe IO.Error (.userError e)

/-- `mint`, tried up to four times, 5, 10 and 15 seconds apart, each failure logged; the last one
    is thrown. For a picked-up task: its agent is already working in a pod, and a GitHub hiccup at
    this moment would otherwise send it back to be resumed from scratch. -/
def TaskGitHubAuth.mintRetrying [Monad m] [MonadExceptOf IO.Error m] [MonadClock m]
    [MonadLogger m] (mint : m TaskGitHubAuth) : m TaskGitHubAuth := do
  let mut result : Option TaskGitHubAuth := none
  let mut lastErr : Option IO.Error := none
  for attempt in [0:4] do
    if attempt > 0 then sleepMs (attempt * 5000)
    try
      result := some (← mint)
      break
    catch e : IO.Error =>
      lastErr := some e
      logLine s!"  Could not mint the task's GitHub token (attempt {attempt + 1}/4): {e}"
  match result, lastErr with
  | some r, _ => pure r
  | none, some e => throwThe IO.Error e
  | none, none => throwThe IO.Error (IO.userError "could not mint the task's GitHub token")

/-- The PAT the task's MCP server holds: the configured one, except in the fallback. A task checked
    out without an installation gets none, so every tool that would spend it — `comment`,
    `create_pr target=upstream`, `merge_pr`, `label_issue`, `get_pr_comments` — declines rather
    than acting as the PAT's owner on a repository nobody installed the App on. -/
def TaskGitHubAuth.serverPat (auth : TaskGitHubAuth) (configured : String) : String :=
  if auth.fallback.isSome then "" else configured

/-- Open a task's session behind kleis: derive the token `choice` names (`Kleis.prepareChosen`;
    none for the legacy path or a token a picked-up task keeps), then the CA bundle its sandbox
    trusts (`kleisBundle`, with the setup's CA when there is one), then the session, opened with
    that bundle. Answers the three.

    A step that fails takes what the steps before it made with it before the failure is thrown: the
    task's checkout (`removeCheckout`) always, and the derived token, revoked, once there is one. A
    revoke that fails is logged, and the step's own error is what is thrown. `say` is the daemon's
    standard output. -/
def openWithKleis [Monad m] [MonadExceptOf IO.Error m] [MonadKleis m] [MonadSecrets m]
    [MonadLogger m] {σ : Type} (choice : Option Kleis.Choice) (identityToken : Option String)
    (facts : Kleis.TaskFacts) (narrow : List String) (openSession : System.FilePath → m σ)
    (removeCheckout : m Unit) (say : String → m Unit) :
    m (Option Kleis.Prepared × System.FilePath × σ) := do
  let prepared ← try
      match choice with
        | none => pure none
        | some c => Kleis.prepareChosen c identityToken facts narrow
    catch e : IO.Error => do removeCheckout; throwThe IO.Error e
  let revoke : m Unit := do
    if let some p := prepared then
      try Kleis.revokeWith p.minted catch e : IO.Error =>
        logLine s!"  Warning: could not revoke the task's kleis token: {e}"
  -- Said once there is a token to revoke, so a standard output that fails here cannot leave it live.
  let bundle ← try
      if let some p := prepared then
        say s!"  kleis token derived from {p.choice.describe} \
(revocation id {p.minted.revocationId.take 16})"
      kleisBundle (prepared.bind (·.setup.caPem))
    catch e : IO.Error => do revoke; removeCheckout; throwThe IO.Error e
  let session ← try openSession bundle
    catch e : IO.Error => do revoke; removeCheckout; throwThe IO.Error e
  return (prepared, bundle, session)

/-- How a task's sandbox reaches kleis once its session is open (`kleisAccess`). -/
inductive KleisAccess where
  /-- With the token derived before the session opened, whose setup's files are now in the
      session's home, read through these grants. -/
  | derived (p : Kleis.Prepared) (fileGrants : Array Exec.PathGrant)
  /-- With a token of the legacy path: minted now, or the one a picked-up task keeps. -/
  | minted (m : Kleis.Minted)

/-- The environment and files a sandbox gets from `access`, behind the kleis `kc` with `bundle`. -/
def KleisAccess.launch (access : KleisAccess) (kc : KleisConfig) (bundle : System.FilePath) :
    Kleis.Launch :=
  match access with
  | .derived p fileGrants => Kleis.launchDerived kc p bundle fileGrants
  | .minted m => Kleis.launch kc m bundle

/-- How the sandbox of a task whose session `openWithKleis` opened reaches kleis: a derived
    token's setup files written into the session's home (`installFiles`), or else the token a
    picked-up task `kept`, or else one minted now for `facts` (`Kleis.mintWith`), said on the
    daemon's standard output (`say`). -/
def kleisAccess [Monad m] [MonadExceptOf IO.Error m] [MonadKleis m]
    (prepared : Option Kleis.Prepared) (kept : Option Kleis.Minted) (facts : Kleis.TaskFacts)
    (installFiles : Array Kleis.SetupFile → m (Array Exec.PathGrant))
    (say : String → m Unit) : m KleisAccess := do
  match prepared, kept with
  | some p, _ => return .derived p (← installFiles p.setup.files)
  | none, some k => return .minted k
  | none, none =>
    let minted ← Kleis.mintWith facts
    say s!"  kleis token minted (revocation id {minted.revocationId.take 16})"
    return .minted minted

/-- The token a picked-up task keeps: the one its run state recorded, which its agent's proxy
    settings already carry (derived or minted by the daemon before). -/
def keptToken (state : Option RunState.KleisToken) : Option Kleis.Minted :=
  state.map fun k => { token := k.token, revocationId := k.revocationId, expires := k.expires }

/-- How `runIOTask` opens a task's session: behind kleis with `openWithKleis`, run in the kleis
    `kleis` (`enter`, which is `withKleis` in `IO`), or without one, opened as it is
    (`openSession none`). Answers what `openWithKleis` does, with no token and no bundle without
    kleis; `setKleis` is told the derived token, which the task revokes when it ends.

    A task that `kept` a token asks for no new one. Any other's source is decided by
    `Kleis.planSource` first, with or without a kleis, so a source with nowhere to go is refused,
    with the checkout removed, before a session is opened. -/
def openTaskSession {m n : Type → Type} [Monad m] [MonadExceptOf IO.Error m] [Monad n]
    [MonadExceptOf IO.Error n] [MonadKleis n] [MonadSecrets n] [MonadLogger n] [MonadLiftT m n]
    {σ : Type} (enter : {α : Type} → KleisConfig → n α → m α) (kleis : Option KleisConfig)
    (kept : Option Kleis.Minted) (levels : Kleis.SourceLevels) (narrow : List String)
    (identityToken : Option String) (facts : Kleis.TaskFacts)
    (openSession : Option System.FilePath → m σ) (removeCheckout : m Unit)
    (say : String → m Unit) (setKleis : Option Kleis.Minted → m Unit) :
    m (Option Kleis.Prepared × Option System.FilePath × σ) := do
  let choice : Option Kleis.Choice ← if kept.isSome then pure none
    else try
        match Kleis.planSource kleis levels narrow with
        | .ok c => pure (c.map (·.2))
        | .error e => throwThe IO.Error (.userError e)
      catch e : IO.Error => do removeCheckout; throwThe IO.Error e
  let (prepared, bundle, session) ← match kleis with
    | some kc => do
      let (p, b, s) ← enter kc <| openWithKleis (σ := σ) choice identityToken facts narrow
        (fun b => liftM (openSession (some b))) (liftM removeCheckout) (fun line => liftM (say line))
      pure (p, some b, s)
    | none => do
      let s ← try openSession none
        catch e : IO.Error => do removeCheckout; throwThe IO.Error e
      pure (none, none, s)
  setKleis (prepared.map (·.minted))
  return (prepared, bundle, session)

/-- How a task's sandbox reaches kleis once `openTaskSession` has opened its session: nothing
    without a kleis, else `kleisAccess` in it (`enter`), with the kleis and the bundle it is
    reached with. -/
def taskKleisAccess {m n : Type → Type} [Monad m] [Monad n] [MonadExceptOf IO.Error n]
    [MonadKleis n] [MonadLiftT m n] (enter : {α : Type} → KleisConfig → n α → m α)
    (kleis : Option KleisConfig) (bundle : Option System.FilePath)
    (prepared : Option Kleis.Prepared) (kept : Option Kleis.Minted) (facts : Kleis.TaskFacts)
    (installFiles : Array Kleis.SetupFile → m (Array Exec.PathGrant)) (say : String → m Unit) :
    m (Option (KleisConfig × System.FilePath × KleisAccess)) := do
  match kleis, bundle with
  | some kc, some bundle =>
    let access ← enter kc <| kleisAccess prepared kept facts
      (fun files => liftM (installFiles files)) (fun line => liftM (say line))
    return some (kc, bundle, access)
  | _, _ => return none

/-- What a task's sandbox gets from kleis once `openTaskSession` has opened its session
    (`taskKleisAccess`), and `setKleis` told the token when it is one of the legacy path, minted now
    or `kept`. -/
def taskKleisLaunch {m n : Type → Type} [Monad m] [Monad n] [MonadExceptOf IO.Error n]
    [MonadKleis n] [MonadLiftT m n] (enter : {α : Type} → KleisConfig → n α → m α)
    (kleis : Option KleisConfig) (bundle : Option System.FilePath)
    (prepared : Option Kleis.Prepared) (kept : Option Kleis.Minted) (facts : Kleis.TaskFacts)
    (installFiles : Array Kleis.SetupFile → m (Array Exec.PathGrant)) (say : String → m Unit)
    (setKleis : Option Kleis.Minted → m Unit) : m (Option Kleis.Launch) := do
  let some (kc, bundle, access) ←
      taskKleisAccess enter kleis bundle prepared kept facts installFiles say
    | return none
  if let .minted minted := access then setKleis (some minted)
  return some (access.launch kc bundle)

/-- How a task's attempt loop ended (`attemptLoop`): all its verdict is made from. -/
structure LoopOutcome where
  /-- The agent's conversation, as the last attempt that named one left it. -/
  sessionId         : Option String
  /-- The last attempt that was started (or the one a picked-up task resumed at, if none was). -/
  lastAttempt       : Nat
  wasCancelled      : Bool := false
  usageLimitHit     : Bool := false
  lastResultSubtype : Option StreamFormat.ResultSubtype := none
  deriving Repr

/-- The status a task ends in, from how its loop ended.

    A usage limit is checked before the result subtype, not after: the CLI reports the limit
    *as* an error result, so consulting the subtype first would classify every limited run as
    `failed` — permanently, when the truth is "unfinished, retry after the reset". -/
def LoopOutcome.status (r : LoopOutcome) : TaskStore.TaskStatus :=
  if r.wasCancelled then .cancelled
  else if r.usageLimitHit then .unfinished
  else match r.lastResultSubtype with
    | some .success           => .completed
    | some .errorMaxBudgetUsd => .unfinished
    | some (.error _)         => .failed
    | _                       => .completed

/-- A task's validation loop: `before.sh` and an agent attempt (`runAttempt`), then `validation.sh`
    (`validate`, `none` when the repository has none), retried until validation passes or
    `maxAttempts` is spent.

    `runAttempt attempt lastValidationOutput sessionId` runs one attempt; `validationOutput` is what
    the attempt before a picked-up task's first one (`firstAttempt`) said. `validate attempt
    secrets` is handed every credential the attempts so far were given (`LaunchResult.secrets`),
    to scrub what it records with. `say` is the daemon's standard output.

    A cancel (`cancelRequested`) is a verdict only where it stops work: an attempt killed by it, a
    next attempt it keeps from starting, or a validation it cut short. A validation that passed ran
    to its end, so a cancel that lands after it — however soon — finds the task done, and the task
    is completed rather than cancelled. -/
def attemptLoop [Monad m] [MonadLogger m] (maxAttempts firstAttempt : Nat)
    (sessionId : Option String) (validationOutput : String) (cancelRequested : m Bool)
    (runAttempt : Nat → String → Option String → m Sandbox.LaunchResult)
    (validate : Nat → List String → m (Option (Bool × String)))
    (say : String → m Unit)
    (interactiveAgent : Bool := false)
    (onUsageLimit : Sandbox.LaunchResult → m Unit := fun _ => pure ()) : m LoopOutcome := do
  let mut out : LoopOutcome := { sessionId, lastAttempt := firstAttempt }
  let mut lastValidationOutput := validationOutput
  let mut secrets : List String := []
  for attempt in List.range maxAttempts do
    -- Attempts a picked-up task had already finished are not replayed: what they decided is
    -- that there was a next attempt, and the output that one needs is passed in.
    if attempt < firstAttempt then continue
    -- Between the steps nothing is running, so a cancel that lands there — between validation and
    -- the next attempt — has nothing to kill, and must still keep the next attempt from starting.
    if ← cancelRequested then
      say "  Task was cancelled; not starting another attempt."
      return { out with wasCancelled := true }
    out := { out with lastAttempt := attempt }
    let result ← runAttempt attempt lastValidationOutput out.sessionId
    secrets := (result.secrets ++ secrets).eraseDups
    say s!"  Agent exited with code {result.exitCode}"
    out := { out with
      sessionId := result.sessionId.orElse fun _ => out.sessionId
      lastResultSubtype := result.resultSubtype }
    if interactiveAgent then
      return out
    if result.wasCancelled then
      say "  Agent was cancelled."
      return { out with wasCancelled := true }
    if result.usageLimitHit then
      say "  Agent hit usage limit."
      onUsageLimit result
      return { out with usageLimitHit := true }
    let some (valid, validationOutput) ← validate attempt secrets
      | say "  No validation script found, skipping validation."
        return out
    -- Cancelled while it ran, the script was killed, and what it said is no verdict. One that
    -- passed is: it ran to the end, whenever the cancel came.
    if !valid && (← cancelRequested) then
      say "  Task was cancelled during validation."
      return { out with wasCancelled := true }
    lastValidationOutput := validationOutput
    if !validationOutput.isEmpty then
      say s!"  Validation output:\n{validationOutput}"
    if valid then
      say "  Validation passed."
      return out
    if attempt + 1 < maxAttempts then
      say s!"  Validation failed, retrying ({attempt + 1}/{maxAttempts - 1})..."
    else
      logLine s!"  Validation still failing after {maxAttempts - 1} retries"
  return out

/-- `Kleis.installFiles` in a session of `MonadSandbox`: each setup file written under the run's
    home, and the grant that reads it. -/
def installKleisFiles [Monad m] [MonadSandbox m] (session : MonadSandbox.Sandbox m)
    (files : Array Kleis.SetupFile) : m (Array Exec.PathGrant) :=
  files.mapM fun f => do
    putHomeFile session f.path f.mode f.content
    return { path := f.path, access := Kleis.installFiles.grantAccess f.mode, scope := .home }

/-- What a task's run needs that stays `IO` (`runPrepared`): the daemon's standard output, the
    MCP server (a listening socket and its threads), the prompt and log files, the reattach lock,
    the auth source picked against the running queue, the agent's credentials from the
    configuration and the files of a launch (`Sandbox.AgentHost`). `TaskHooks.io` is the daemon's;
    a test hands in functions of its own. -/
structure TaskHooks (m : Type → Type) where
  say : String → m Unit
  /-- `defaultPluginDirs`. -/
  pluginDirs : m (Array String)
  /-- Where the MCP server listens for this backend's agents (`Exec.mcpBinding`). -/
  mcpBinding : m (String × Option (UInt16 × UInt16) × Option String)
  /-- Start the task's MCP server for `state` (on `exactPort` when given, else in `portRange` on
      `bindHost`): its port, the action that stops it (safe to call more than once) and the output
      the agent submitted through it so far. -/
  serveMcp : (state : Server.State) → (bindHost : String) →
    (portRange : Option (UInt16 × UInt16)) → (exactPort : Option UInt16) →
    m (UInt16 × m Unit × m (Option Lean.Json))
  /-- `Exec.enterReattachable`, `Exec.leaveReattachable`. -/
  enterReattachable : String → m Unit
  leaveReattachable : String → m Unit
  /-- A picked-up task is a running task again (`Reattach.started`). -/
  markStarted : m Unit
  /-- `selectAuthSource`. -/
  selectAuthSource : m (Option String)
  /-- `resolveAuthEnv`, for the agent, its backend's name and the auth source. -/
  resolveAuthEnv : AgentDef → String → Option String → m (Array (String × Option String))
  loadSystemPrompt : Option String → m (Option String)
  loadPrependPrompt : Option String → m (Option String)
  /-- The debug log (only with `debug`) and the task log of attempt `n`. -/
  logFiles : (debug : Bool) → (attempt : Nat) → m (Option System.FilePath × Option System.FilePath)
  /-- What a launch writes on the daemon's side, to these logs. -/
  agentHost : AgentDef → (debugLogFile logFile : Option System.FilePath) → Sandbox.AgentHost m
  /-- The credential a run on the agent, its backend and the auth source is handed as a file
      (`AgentDef.runCredential`): agy's on a Google sign-in. -/
  runCredential : AgentDef → String → Option String → Option (Sandbox.CredentialHost m) :=
    fun _ _ _ => none
  /-- `TaskLog.writeValidation`. -/
  writeValidation : (attempt : Nat) → (passed : Bool) → (output : String) →
    (secrets : List String) → m Unit
  /-- Whether the task was cancelled (`.cancel` on its token). -/
  cancelRequested : m Bool

/-- What `runPrepared` is given: a task whose record is made, whose identity is resolved, whose
    GitHub credentials are minted and whose execution backend is chosen (`runIOTask`). -/
structure Prepared (i o : ResultType) where
  appConfig : AppConfig
  ioTask : IOTask i o
  input : i.Type
  idx : Nat
  debug : Bool
  taskId : String
  initialRecord : TaskStore.TaskRecord
  continuesFrom : Option String := none
  series : Option String := none
  cancelToken : Option Std.CancellationToken := none
  interactive : Bool := true
  interactiveAgent : Bool := false
  slotOverride : Option Repo.SlotAssignment := none
  preresolvedAuth : Option String := none
  /-- A task a previous daemon left running (`runIOTask`): its record and run state. -/
  reattach : Option (TaskStore.TaskRecord × RunState.RunState) := none
  handOverable : Bool := false
  identity : Option Identity.Identity := none
  auth : TaskGitHubAuth
  /-- The conversation the task resumes, the run it belongs to, and whether the continued run is
      over (`runIOTask`). -/
  initialResume : Option String := none
  sessionOwnerId : Option String := none
  predecessorOver : Bool := false
  /-- The execution backend's name, and whether it keeps each task's workspace itself
      (`Backend.persistentWorkspaces`). -/
  backendName : String
  persistent : Bool := false

/-- Record where task `taskId` is (`RunState`) before a step starts, for a daemon that has to carry
    it on after a restart, and enter it into the hand-off (`Exec.enterReattachable`). Only for an
    environment that can be reopened (`SandboxInfo.snapshot`) and a task that may be handed over
    (`canHandOver`); a record that cannot be written makes the task one that is not handed over —
    it drains, as every task used to. -/
def recordRunStep [Monad m] [MonadExceptOf IO.Error m] [MonadLogger m] [MonadRunStateStore m]
    (hooks : TaskHooks m) (info : SandboxInfo) (canHandOver : Bool) (taskId : String)
    (tok : Option Kleis.Minted) (phase : RunState.Phase) (attempt : Nat) (backend : String)
    (repoPath : System.FilePath) (port : UInt16) (mcpToken : Option String)
    (authLabel : Option String) : m Unit := do
  let some snap := info.snapshot | return
  unless canHandOver do return
  try
    RunState.save taskId {
      phase, attempt, backend, session := snap
      repoPath := repoPath.toString, mcpPort := port.toNat, mcpToken
      kleis := tok.map fun k =>
        { token := k.token, revocationId := k.revocationId, expires := k.expires }
      authLabel }
    hooks.enterReattachable taskId
  catch e : IO.Error =>
    logLine s!"  Warning: could not record where task {taskId} is ({e}); it will not be \
handed to the next daemon"
    hooks.leaveReattachable taskId

/-- A task's run, from its workspace to its verdict: the workspace prepared (`MonadWorkspace`), the
    environment opened behind kleis (`openTaskSession`, `MonadSandbox`), the MCP server started, the
    init hook, the attempt loop (`before.sh`, the agent through `Sandbox.runAgent`, `validation.sh`),
    `after.sh`, the environment closed and the status written; and however it ends, the server
    stopped, the environment closed, the kleis token revoked and the task's checkout removed.

    What stays `IO` is in `hooks`; kleis is reached in `n`, entered with `enterKleis` (`withKleis` in
    `IO`). `runIOTask` is this at `IO`, after the record, the identity, the GitHub token and the
    backend. -/
def runPrepared {i o : ResultType} {m n : Type → Type} [Monad m] [MonadExceptOf IO.Error m]
    [MonadFinally m] [MonadLogger m] [MonadClock m] [MonadTaskStore m] [MonadRunStateStore m]
    [MonadUsageStore m] [MonadMemoryDirs m] [MonadWorkspace m] [MonadSandbox m]
    [Monad n] [MonadExceptOf IO.Error n] [MonadKleis n] [MonadSecrets n] [MonadLogger n]
    [MonadLiftT m n]
    (enterKleis : {α : Type} → KleisConfig → n α → m α) (hooks : TaskHooks m) (p : Prepared i o) :
    m ((String × TaskStore.TaskStatus) × Option o.Type × Option Lean.Json) := do
  let appConfig := p.appConfig
  let ioTask := p.ioTask
  let taskId := p.taskId
  let initialRecord := p.initialRecord
  let continuesFrom := p.continuesFrom
  let reattach := p.reattach
  let say := hooks.say
  let fetchToken := p.auth.fetchToken
  let forkToken := p.auth.forkToken
  let token := p.auth.appToken
  -- Such a backend gets a checkout per task, made for this task and removed after it, and no slot
  -- is ever prepared.
  let taskCheckout := p.persistent
  let persistent := taskCheckout
  -- 2. Prepare the workspace: the task slot, or the shared repo clone when running outside the
  -- queue — and for a repository-independent task, an empty scratch directory in place of either.
  -- On a backend that keeps workspaces, a checkout of its own for this task instead.
  -- A checkout names a commit of the task's repository; with none there is nothing to name.
  if ioTask.checkout.isSome && ioTask.repo.isNone then
    throwThe IO.Error (.userError "the task asks for a checkout but works on no repository")
  let checkout := ioTask.checkout
  -- The same refusal a checkout met when it was queued (`ExecutionConfig.checkoutRefusal?`), for
  -- one queued some other way — a task file run directly, an entry written before the rule.
  if let some e := appConfig.execution.checkoutRefusal? checkout ioTask.backend then
    throwThe IO.Error (.userError s!"refusing to run: {e}")
  -- Allowed on a backend that runs the repository's scripts on this machine only because the
  -- operator said so; said again on every such task, because what it accepts is code from
  -- whoever named the commit running outside the sandbox.
  if checkout.isSome && appConfig.execution.scriptsRunOnHost then
    logLine s!"  WARNING: {taskId} is checked out at a commit someone named, and its hooks \
run in that commit's tree on this machine, outside any sandbox \
(execution.allow_checkout_hooks_on_host). Whatever the commit's lakefile, package scripts or \
toolchain file say runs as the daemon's user."
  -- Where every task's configuration and hooks are read from: the upstream default branch's
  -- `.orchestra/`, copied by the daemon before any agent runs (`Repo.prepareScripts`, or
  -- `Repo.prepareCheckout` for a checkout task), never the tree's — which is the agent's to write,
  -- or for a checkout task the named commit's. A task with no repository has none.
  let configRoot : Option System.FilePath ← ioTask.repo.mapM (checkoutConfigPath ·.fork taskId)
  let repoPath ← if let some (_, state) := reattach then do
      -- The checkout the task was opened on is still on this machine (a task keeps its per-task
      -- checkout until it ends, and the startup sweep leaves a day's worth alone); it is what the
      -- repository's configuration and scripts are read from. Gone is a task that cannot be
      -- carried on here.
      let path := System.FilePath.mk state.repoPath
      unless ← workspacePathExists path do
        throwThe IO.Error (Exec.reattachFailed s!"its checkout {path} is gone")
      -- Its hooks are read from the configuration copy, and there is nothing else to read them
      -- from: the tree is the agent's.
      if let some c := configRoot then
        unless ← workspacePathExists c do
          throwThe IO.Error (Exec.reattachFailed s!"its configuration copy {c} is gone")
      pure path
    else match ioTask.repo with
    | some repo => TaskGitHubAuth.notingPat p.auth repo.upstream do
      -- A task that names a commit is never prepared in a slot, nor in the cache clone outside the
      -- queue: a tree of its own, built from a repository only the daemon touches
      -- (`Repo.prepareCheckout` says why). The same for every backend and for `orchestra run`.
      if let some c := checkout then do
        -- A continuation on a backend that keeps workspaces gets its predecessor's workspace back
        -- (a task volume, or the task fails: tasks never set `continuationOptional`), tree and all;
        -- a tree built here would never be used. The source is still fetched — the commit checked
        -- and the configuration copied — since the hooks are read from that copy either way.
        let reused := persistent && continuesFrom.isSome
        let (tree, _) ← prepareCheckout repo.fork repo.upstream taskId c (some fetchToken) (!reused)
        pure tree
      else do
        let path ← if taskCheckout then
            ensureTaskCheckout repo.fork repo.upstream taskId (some fetchToken) (some forkToken)
          else match p.slotOverride with
            | some assign => do
              say s!"Preparing slot {assign.slot} for {repo.fork}..."
              let path ← ensureSlot repo.fork repo.upstream assign (some fetchToken)
                (some forkToken)
              say s!"  Slot at {path}"
              pure path
            | none => do
              say s!"Cloning/updating {repo.fork}..."
              let path ← ensureCloned repo.fork repo.upstream p.interactive (some fetchToken)
                (some forkToken)
              say s!"  Repo at {path}"
              pure path
        -- Now, while no agent is running in the tree: from here on it is the agent's.
        try discard <| prepareScripts repo.fork repo.upstream taskId path (some fetchToken)
        catch e : IO.Error => do
          if taskCheckout then removeTaskDir path
          throwThe IO.Error e
        pure path
    | none =>
      if taskCheckout then ensureTaskWorkspace taskId
      else match p.slotOverride with
        | some assign => do
          say s!"Preparing workspace slot {assign.slot} (no repository)..."
          let path ← ensureWorkspace assign
          say s!"  Workspace at {path}"
          pure path
        | none => do
          say "Preparing the scratch workspace (no repository)..."
          -- `continuesFrom` rather than nothing: outside the queue there is no slot record to look
          -- a predecessor's workspace up by, but there is only one workspace, and the task this run
          -- continues is exactly the occupant its files would be under. Without it every
          -- `orchestra continue` on a repository-independent task would restore the conversation
          -- onto a directory that had just been emptied.
          let path ← ensureAdhocWorkspace (some taskId) continuesFrom
          say s!"  Workspace at {path}"
          pure path
  -- No build output carried in or out of an isolated checkout (`seedDir` below): what a seed holds
  -- was built from later commits, and what this task built from its commit is no one else's.
  let isolated := (checkout.map (·.isolate)).getD false
  -- A task's agent gets a scratch directory of its own instead of `/tmp`, on a backend that runs
  -- it on this machine: `/tmp` is shared with every other task, every identity and what they leave
  -- in it. A pod's `/tmp` is the pod's own already.
  -- A per-task checkout is this task's alone, and goes when the task does — however it ends, and
  -- for a picked-up task too. A checkout task's tree, source and configuration copy likewise. A
  -- continuation of a checkout task gets a fresh tree at the same commit: the conversation is
  -- resumed, the tree is not (`README.md`, "checking out a commit").
  let removeTaskCheckoutWith (tmpDir : Option System.FilePath) : m Unit := do
    match checkout, ioTask.repo with
    | some _, some repo => removeCheckoutDirs repo.fork taskId
    | _, _ =>
      if let some c := configRoot then removeTaskDir c
      if let some t := tmpDir then removeTaskDir t
      if taskCheckout then removeTaskDir repoPath
  -- A scratch directory that cannot be made fails the task here, and takes the configuration copy
  -- and the checkout made above with it rather than leaving them for the startup sweep.
  let tmpDir : Option System.FilePath ← match ioTask.repo with
    | some repo =>
      if appConfig.execution.scriptsRunOnHost then
        try some <$> ensureCheckoutTmp repo.fork taskId
        catch e : IO.Error => do removeTaskCheckoutWith none; throwThe IO.Error e
      else pure none
    | none => pure none
  let removeTaskCheckout : m Unit := removeTaskCheckoutWith tmpDir
  -- Every step between here and the session that can throw goes through this, so a task that fails
  -- in setup takes its checkout with it rather than leaving it for the startup sweep.
  let guardCheckout : ∀ {α : Type}, m α → m α := fun act => do
    try act catch e : IO.Error => do removeTaskCheckout; throwThe IO.Error e
  -- 3. Open the environment this task runs in.
  --
  -- One session for the whole task, not one per agent launch, because a task is not one command:
  -- `init.sh`, `before.sh`, the agent, `validation.sh`, the agent again if that failed, and
  -- `after.sh` all have to happen in one place, on one copy of the workspace. For landrun that is
  -- this machine and opening it costs nothing; for a backend that runs the agent elsewhere it is
  -- what makes validation answer a question about the tree the agent actually worked on.
  --
  -- Where the MCP server has to listen for this backend's agents, on which ports, and the secret
  -- they present. Loopback, any port and no secret unless the agent runs off this machine.
  -- A picked-up task keeps the token its agent already holds: the agent's relay presents it on
  -- every reconnection (`McpEndpoint.relayScript`), and a fresh one would be refused.
  let (mcpBind, mcpPorts, mcpToken) ← do
    let (bind, ports, minted) ← guardCheckout hooks.mcpBinding
    pure (bind, ports, match reattach with
      | some (_, state) => state.mcpToken
      | none => minted)
  -- The repository's scripts are read from the daemon's copy, which a backend that runs them
  -- elsewhere has to carry there. Only where the hooks run somewhere else: on this machine they
  -- read it in place, and the agent has no business seeing it.
  let scriptGrants : Array Exec.PathGrant :=
    if appConfig.execution.scriptsRunOnHost then #[] else
      (configRoot.map fun path =>
        ({ path := path.toString, access := .rox, from_ := .orchestra } : Exec.PathGrant)).toArray
  -- What the session is opened with. The grants are the same ones the agent's own launch will be
  -- built from (`Sandbox.grantsFor`): a backend running the agent elsewhere reads them to know
  -- what to carry there — the workspace, the plugin directories, the memories — and one running
  -- it here ignores them and builds its ruleset per launch.
  let pluginDirs ← guardCheckout hooks.pluginDirs
  let sharedMemoryDirs ←
    guardCheckout (resolveMemoryDirs ioTask.memory (ioTask.repo.map (·.upstream)))
  -- The identity's own memory is not selected by `memory`: that field chooses among the *shared*
  -- memories, and an identity's is part of the identity rather than one of them (see
  -- `Orchestra.Identity`). It is appended to the same array so it is mounted, described and
  -- governed by the same one-file-per-memory convention as the rest.
  --
  -- Resolved here rather than beside the system prompt it is named in, because this array is also
  -- what the session's grants are built from below: a backend that runs the agent elsewhere
  -- carries these directories there, and one resolved after `openSession` would be a memory the
  -- agent is told about and cannot read.
  let identity := p.identity
  let identityMemoryDir : Option String ← match identity with
    | none     => pure none
    | some idn => pure (some (← guardCheckout (ensureMemoryDir (.identity idn.name))).toString)
  let memoryDirs := sharedMemoryDirs ++ identityMemoryDir.toArray
  -- Read before the environment is opened, because one of the things it says is which environment
  -- to open: what a task needs installed is a property of the repository, and the repository is
  -- where that is written down.
  let repoConfig ← guardCheckout (RepoConfig.loadRepoConfig configRoot)
  -- Where build output carried between task chains lives for this repository, on a backend that
  -- keeps workspaces. See `Exec.SessionSpec.seedDir`.
  let seedDir ← if persistent && !isolated then
      guardCheckout (ioTask.repo.mapM (seedPath ·.fork))
    else pure none
  -- The cache's object store a per-task checkout was cloned `--shared` to borrow (and only that
  -- checkout: a commit's checkout and a workspace without a repository borrow nothing). The
  -- backend copies this store into the task's environment, and refuses a checkout whose
  -- `alternates` names any other (`Exec.SessionSpec.borrowedObjects`).
  let borrowedObjects ← if taskCheckout && checkout.isNone then
      guardCheckout (ioTask.repo.mapM (cacheObjectsDir ·.fork))
    else pure none
  -- Resolve allowed tools: prefer explicit `tools` list, fall back to `mode` for backwards compat.
  -- Here rather than beside the MCP server that serves them, because they are part of what the
  -- task's kleis token says, and that token is derived before the session is opened (below).
  let (requestedTools, usingModeFallback) := resolveTools ioTask.mode ioTask.tools
  -- Only when the fallback actually granted something. `mode` is optional now, so every task
  -- that writes neither field lands on `fork` — and warning about a deprecated field the task
  -- never wrote, to say it was read as "grant nothing", is noise on every repository-independent
  -- run. `pr` is the case that carries meaning and is worth migrating.
  if usingModeFallback && !requestedTools.isEmpty then
    logLine s!"  Deprecation warning: the 'mode' field is deprecated. \
      Use 'tools' instead (e.g. {repr requestedTools}) and optionally 'read_only: true/false'."
  let allowedTools ← guardCheckout (Server.withoutRepoScopedTools ioTask.repo requestedTools)
  -- What the task's kleis token says about it: the task facts orchestra states, whichever path
  -- the token takes. kleis decides which grants read them; orchestra only says what it knows.
  let facts : Kleis.TaskFacts := {
    taskId, repo := ioTask.repo, issueNumber := ioTask.issueNumber
    tools := allowedTools, readOnly := ioTask.readOnly, prLabels := ioTask.prLabels
    identity := identity.map (·.name), pushPrefix := appConfig.kleis.bind (·.pushPrefix)
    org := appConfig.defaultOrganization }
  let kleisFacts : Option Kleis.TaskFacts := appConfig.kleis.map fun _ => facts
  -- Every level's narrowing, applied together: the task's own (which already carries its listener
  -- action's and the task that queued it), and its identity's.
  let kleisNarrow :=
    (ioTask.kleisNarrow ++ (identity.map (·.kleisNarrow)).getD []).eraseDups
  let kleisLevels : Kleis.SourceLevels := {
    taskToken := ioTask.kleisToken, taskSpec := ioTask.kleisSpec
    identitySpec := identity.bind (·.kleisSpec)
    identityToken := (identity.bind (·.kleisToken)).isSome
    roleSpec := ioTask.kleisRoleSpec }
  let cancelToken := p.cancelToken
  let sessionSpecFor (kleisBundle : Option System.FilePath) : Exec.SessionSpec := {
    workdir := repoPath
    taskId  := if persistent then some taskId else none
    continuesFrom := if persistent then continuesFrom else none
    -- Over is read from the predecessor's record (`TaskStore`): a run that landed, or one the
    -- startup sweep found killed and whose pods `Backend.reclaim` removed, will not start a pod
    -- now. True for the daemon's restart resumes and for any other continuation of such a run —
    -- a series follow-up queued before the restart included.
    predecessorDead := persistent && p.predecessorOver
    -- When the conversation comes from further back than the predecessor, the workspace may be
    -- labelled only with that earlier run's id (`SessionSpec.workspaceFallback`).
    workspaceFallback := if persistent && p.predecessorOver && p.sessionOwnerId != continuesFrom
      then p.sessionOwnerId else none
    seedDir
    borrowedObjects
    cancelled := match cancelToken with
      | some t => t.isCancelled
      | none   => pure false
    grants  := Sandbox.grantsFor (agentDefOfBackend ioTask.backend).sandboxPaths
                 appConfig.additionalSandboxPaths repoPath ioTask.readOnly pluginDirs memoryDirs
                 ((tmpDir.map (·.toString)).getD "/tmp")
                 ++ (kleisBundle.map Kleis.bundleGrant).toArray
                 ++ scriptGrants
    label   := taskId
    -- The upstream, not the fork: what a repository runs in is a property of the repository, and an
    -- operator writing `execution.options.images` writes down the name the repository is known by.
    -- The fork is per-bot and appears nowhere a person would think to configure. Keyed the same
    -- way as `resolveMemoryDirs` just above.
    repo    := ioTask.repo.map (·.upstream.toString)
    image   := repoConfig.image
    -- What kind of work this is, which beats what the repository asked for (`Kubernetes.imageFor`).
    taskImage := ioTask.executionImage
    -- And how much of the cluster it takes, in place of `execution.options.resources`.
    resources := ioTask.resources
    -- And where in it, in place of `execution.options.node_selector`.
    nodeSelector := ioTask.nodeSelector
    -- Past this point the pod is gone and the task cannot be handed to another daemon: see
    -- `Exec.enterReattachable` below.
    beforeRelease := Exec.leaveReattachable taskId }
  -- A picked-up task's environment is opened *again*, from what the last daemon recorded, with the
  -- same spec it was opened with — which is why the spec is built the same way either way.
  let openIt (kleisBundle : Option System.FilePath) : m (MonadSandbox.Sandbox m) := do
    let sessionSpec := sessionSpecFor kleisBundle
    match reattach with
    | none => openSandbox sessionSpec
    | some (_, state) =>
      try reopenSandbox state.session sessionSpec
      catch e : IO.Error => throwThe IO.Error (Exec.reattachFailed s!"{e}")
  -- With a source, the token is derived before the session is opened, and its setup fetched: the
  -- CA bundle the setup names is one of the paths the session opens with, which a backend running
  -- the agent elsewhere carries there itself (`Kleis.bundleGrant`). Without one — the legacy path —
  -- the bundle is kleis's own CA, and the token is minted once the session is up, as it always was.
  -- A task picked up from a previous daemon keeps the token its agent is already running with
  -- (`RunState`): a new one would not reach a process started before it.
  let kept := keptToken (reattach.bind (·.2.kleis))
  let (kleisPrepared, kleisBundle, session) ← openTaskSession (n := n) enterKleis appConfig.kleis
    kept kleisLevels kleisNarrow (identity.bind (·.kleisToken)) facts openIt removeTaskCheckout say
    (fun _ => pure ())
  let info := sandboxInfo session
  say s!"  Running in: {info.id}"
  -- However the task ends from here, including by exception: the MCP server stopped (`shutdown`;
  -- it holds a listening socket with the PAT's authority behind it and — off loopback — one port
  -- out of `mcp_ports`, a range sized to the queue's parallelism, and leaking it on a throw leaks
  -- both for the daemon's lifetime), the environment closed unless it already was (for a backend
  -- that holds a pod and a copy of the workspace, this is what brings the work back and stops
  -- paying for it), the kleis token `tok` revoked (a token left live after its task would go on
  -- being able to do what the task could), and the checkout removed.
  --
  -- The shutdown is guarded so that a listener that refuses to come down cannot also cost us the
  -- session close, which is the half that brings the agent's work back. The close comes before
  -- the token is revoked, not after: until the pod is gone the task may yet be handed to the next
  -- daemon (`SessionSpec.beforeRelease`), whose agent goes on using that token.
  let finish (tok : Option Kleis.Minted) (shutdown : m Unit) (closed : Bool) : m Unit := do
    try shutdown catch e : IO.Error =>
      logLine s!"  Warning: could not shut down the MCP server: {e}"
    try unless closed do closeSandbox session
    finally
      -- However the close went, the task is past the point another daemon could pick it up, and
      -- nothing is left on record for one to try.
      hooks.leaveReattachable taskId
      try RunState.delete taskId catch _ : IO.Error => pure ()
      if let (some kc, some minted) := (appConfig.kleis, tok) then
        try enterKleis kc (Kleis.revokeWith minted) catch e : IO.Error =>
          logLine s!"  Warning: could not revoke the task's kleis token: {e}"
      removeTaskCheckout
  -- `act`, and `finish` with what is known at this point if it throws.
  let guarded : ∀ {α : Type}, Option Kleis.Minted → m Unit → m α → m α := fun tok shutdown act => do
    try act catch e : IO.Error => do finish tok shutdown false; throwThe IO.Error e
  let token0 := kleisPrepared.map (·.minted)
  -- A task that continues another one is asking the agent to pick up a conversation it had
  -- before, and that conversation is a file the agent CLI wrote where it was running. An
  -- environment that is new each task and takes its home with it does not have it, and running
  -- anyway would answer a follow-up prompt — "now also handle the timeout case" — with a model
  -- that has never seen what came before. Better to stop and say which knob keeps it.
  guarded token0 (pure ()) do
    if p.initialResume.isSome && !info.carriesAgentState then
      let what := match p.series with
        | some name => s!"this task continues series '{name}' ({continuesFrom.getD "?"})"
        | none      => s!"this task continues {continuesFrom.getD "another task"}"
      TaskStore.saveTask { initialRecord with status := .failed }
      throwThe IO.Error (IO.userError s!"{what}, whose conversation the agent left in an environment that no \
longer exists ({info.id} is new for every task). Enable per-task workspaces for this \
execution backend — execution.options.task_volumes for kubernetes — or queue the work as a task \
of its own.")
  -- 4. Start MCP server (runs in this process, outside the sandbox)
  -- With kleis the agent reaches the world itself, through the proxy. A derived token's setup
  -- files go into the session's home now that there is one; the legacy token is minted here.
  -- A picked-up task goes on with the token it `kept`; it is revoked when the task ends.
  let (tok, kleisLaunch) ← guarded token0 (pure ()) do
    let access ← taskKleisAccess (n := n) enterKleis appConfig.kleis kleisBundle kleisPrepared kept
      facts (installKleisFiles session) say
    -- The legacy path's token, minted now or `kept`, is the task's to revoke as well.
    let tok := match access with
      | some (_, _, .minted minted) => some minted
      | _ => token0
    pure (tok, access.map fun (kc, bundle, a) => a.launch kc bundle)
  -- What a task this one queues carries as its own source: the same, by name or reference.
  let (inheritedSpec, inheritedToken) :=
    (kleisPrepared.map (·.choice.inherited)).getD (none, none)
  let inputJson := some (ResultType.valueToJson i p.input)
  let serverState : Server.State := {
    repo := ioTask.repo
    allowedTools
    appId := appConfig.appId
    privateKeyPath := appConfig.privateKeyPath
    installationId := p.auth.installationId
    tokenScope := TaskGitHubAuth.runScope (TaskGitHubAuth.writes ioTask.readOnly ioTask.backend)
      ioTask.repo
    -- Resolved once, here, because the server serves one task and the task one repository. A
    -- repository-independent task falls back to `github.pat`, which no tool it is granted can
    -- spend: `withoutRepoScopedTools` above has already withheld every one that takes a PAT.
    --
    -- And none at all for a task checked out without an App installation (`serverPat`).
    pat := p.auth.serverPat (ioTask.repo.map (fun r => appConfig.patFor r.upstream)
      |>.getD appConfig.pat)
    inputType := i
    outputType := o
    inputJson
    issueNumber := ioTask.issueNumber
    taskId := some taskId
    spawnPolicy  := ioTask.spawnPolicy
    -- What an omitted field in a `queue_task` call inherits. `allowedTools` rather than the
    -- task's raw `tools`: it is the list the server actually granted, after the repository-scoped
    -- ones were withheld from a repository-independent task, so a queued task cannot inherit a
    -- tool this one was refused.
    spawnContext := { backend := ioTask.backend
                    , model   := ioTask.model
                    , repo    := ioTask.repo.map (·.upstream)
                    , tools   := allowedTools
                    , readOnly := ioTask.readOnly
                    , identity := ioTask.identity
                    , kleisSpec := inheritedSpec, kleisToken := inheritedToken
                    , kleisNarrow
                    -- A follow-up of the same kind of work needs the same tools.
                    , executionImage := ioTask.executionImage }
    enqueueTask  := some (enqueueTaskImpl appConfig)
    prLabels  := ioTask.prLabels
    defaultOrganization := appConfig.defaultOrganization
    authToken := mcpToken
    kleis := appConfig.kleis
  }
  -- A picked-up task's server comes back on the port its agent's relay is dialling, which was set
  -- aside for it at startup (`Server.reservePorts`) so no new task could take it meanwhile.
  let exactPort := reattach.map fun (_, state) => UInt16.ofNat state.mcpPort
  let (port, shutdown, outputOf) ← guarded tok (pure ()) do
    try hooks.serveMcp serverState mcpBind mcpPorts exactPort
    catch e : IO.Error =>
      if reattach.isSome then throwThe IO.Error (Exec.reattachFailed s!"{e}") else throwThe IO.Error e
  -- From here to `after.sh`, and the server stopped: the work.
  let (outcome, authLabel) ← guarded tok shutdown do
    say s!"  MCP server on port {port}"
    -- From here a picked-up task is a running task like any other (`Reattach.started`).
    if reattach.isSome then hooks.markStarted
    -- Resolved once, before the first attempt, rather than per attempt: the retries below
    -- `--resume` the same conversation, and moving that conversation to a different account
    -- part-way through would hand the agent a session the new account has never seen.
    -- Marked at the point the choice is made, not here: a caller that resolved for us (the queue
    -- daemon, under its claim lock) already recorded it, and re-stamping would make two accounts
    -- look equally recently used when only one of them ran. A picked-up task keeps the account it
    -- was running on, for the same reason.
    let authLabel ← match reattach.bind (·.2.authLabel), p.preresolvedAuth with
      | some l, _ => pure (some l)
      | none, some l => pure (some l)
      | none, none => do
        let label ← hooks.selectAuthSource
        if let some l := label then Usage.markUsed (ioTask.backend.getD "claude") l
        pure label
    -- Where the task is, on record before each step starts (`Orchestra.RunState`), for a daemon
    -- that has to carry it on after a restart. Only for an environment that can be reopened
    -- (`Session.snapshot`) and only when the daemon is configured to; a record that cannot be
    -- written makes the task one that is not handed over — it drains, as every task used to.
    let canHandOver := info.snapshot.isSome && appConfig.queue.reattachAfterRestart && p.handOverable
    let recordStep (phase : RunState.Phase) (attempt : Nat) : m Unit :=
      recordRunStep hooks info canHandOver taskId tok phase attempt p.backendName repoPath port
        mcpToken authLabel
    let maxAttempts := repoConfig.validation.maxRetries + 1
    -- The attempt the loop starts at: the first, or the one a picked-up task had reached.
    let firstAttempt := match reattach with
      | some (_, state) => match state.phase with
        | .init => 0
        | _ => resumeAttempt state.attempt maxAttempts
      | none => 0
    -- 5. Run the init hook, in the session — that is where the agent will work, and where
    -- `init.sh` installs the toolchain `validation.sh` later needs. The repository's config was read
    -- before the session was opened, since it says which environment to open. A picked-up task
    -- that had got past it does not run it again.
    if reattach.all (·.2.phase == .init) then
      recordStep .init 0
      RepoConfig.runInitIfNeeded session repoPath configRoot (runId := some (stepRunId "init"))
    -- 6. Validation loop: before.sh → agent → validation.sh, retry on failure
    let baseSystemPrompt ← hooks.loadSystemPrompt ioTask.systemPrompt
    -- Ordered: what the operator wrote, then who the agent is, then the directories it may write
    -- to — the identity section says the memory is its own, and the memory section that follows is
    -- where that directory is actually listed.
    let promptSections : List String :=
      [ baseSystemPrompt
      , identity.map (identitySystemPrompt · identityMemoryDir)
      , identity.bind identityInstructions
      , memorySystemPrompt memoryDirs
      -- A derived token's card says what it reaches, in kleis's words; the legacy token gets
      -- orchestra's own GitHub section, as before.
      , match kleisPrepared with
        | some kp => some (Kleis.cardPrompt kp.card)
        | none   => kleisFacts.map Kleis.systemPrompt ].filterMap id
    let systemPrompt :=
      if promptSections.isEmpty then none else some (String.intercalate "\n\n" promptSections)
    -- 6b. Load prepend prompt and apply to task prompt
    let prependPrompt ← hooks.loadPrependPrompt ioTask.prependPrompt
    let baseTaskPrompt :=
      match prependPrompt with
      | none    => ioTask.prompt
      | some pp => pp ++ "\n\n" ++ ioTask.prompt
    -- A picked-up task's conversation is the one its record names: a retry that has not started
    -- yet resumes it.
    let initialSession : Option String := initialRecord.sessionId.filter fun _ => reattach.isSome
    -- A task picked up at a retry needs the validation output that retry's prompt quotes. It is in
    -- the pod, in the run of the attempt before (`validate-<k>`), which this replays.
    let mut replayedValidationOutput : String := ""
    if firstAttempt > 0 && (← RepoConfig.hasValidationScript configRoot) then
      let (_, out) ← RepoConfig.runValidation session repoPath configRoot
        (runId := some (stepRunId "validate" (some (firstAttempt - 1)))) (cancel := cancelToken)
      replayedValidationOutput := out
    let agentDef := agentDefOfBackend ioTask.backend
    let backendName := ioTask.backend.getD "claude"
    let backendConfig := appConfig.agentAuthConfigs.find? (fun c => c.name == backendName)
    -- The credentials the run was handed (`Redact.runSecrets`), for scrubbing its validation's
    -- output: the GitHub and MCP tokens and kleis's from the start, the agent's environment once a
    -- launch has said what it was (`LaunchResult.secrets`), and the configured ones throughout.
    let baseSecrets := Redact.runSecrets token mcpToken
      ((kleisLaunch.map (·.env)).getD #[]) ++ Redact.configSecrets appConfig
    let runAttempt (attempt : Nat) (lastValidationOutput : String) (sessionId : Option String) :
        m Sandbox.LaunchResult := do
      recordStep .attempt attempt
      RepoConfig.runHook session repoPath configRoot "before.sh"
        (runId := some (stepRunId "before" (some attempt)))
      let prompt :=
        if attempt == 0 then baseTaskPrompt
        else repoConfig.validation.retryPrompt.replace "{{validation_output}}" lastValidationOutput
      let resume := if attempt == 0 then p.initialResume else sessionId
      say s!"  Launching agent (attempt {attempt + 1}/{maxAttempts})..."
      let apiKeyEnv ← hooks.resolveAuthEnv agentDef backendName authLabel
      let extraPorts := backendConfig.map (·.extraPorts) |>.getD #[]
      let (debugLogFile, taskLogFile) ← hooks.logFiles p.debug attempt
      let host := hooks.agentHost agentDef debugLogFile taskLogFile
      let host := { host with credential := hooks.runCredential agentDef backendName authLabel }
      Sandbox.runAgent host session
        { agentDef, repoPath, prompt, serverPort := port, ghToken := token
          debug := p.debug, pluginDirs, memoryDirs
          subAgent := ioTask.agent, model := ioTask.model, systemPrompt
          resume, budget := ioTask.budget.getD defaultTaskBudgetUsd, cancelToken
          extraEnv := apiKeyEnv ++ (tmpDir.map fun t => ("TMPDIR", some t.toString)).toArray
          tmpDir := (tmpDir.map (·.toString)).getD "/tmp"
          readOnly := ioTask.readOnly, extraPorts
          additionalPaths := appConfig.additionalSandboxPaths
          interactiveAgent := p.interactiveAgent, goal := ioTask.goal
          mcpToken, kleis := kleisLaunch
          thinkingDisplay := backendConfig.bind (·.thinkingDisplay)
          attribution := appConfig.attribution.render backendName ioTask.model taskId
            initialRecord.label
          runId := some (stepRunId "agent" (some attempt)) }
        (cancelRequested := hooks.cancelRequested)
        -- Written while the run is still `running`, as soon as the agent names its conversation.
        -- The save after the loop is the one that normally lands it, but a task whose daemon is
        -- killed mid-run never reaches that save, and a record with no session id is one that
        -- `orchestra queue retry` and the daemon's restart resume (`Queue.resumeEntryFor`) can
        -- only start over from a clean checkout. Status stays `running`: only the end of the run
        -- knows the verdict, and the startup sweep turns a stranded `running` into `unfinished`.
        (onSessionId := fun sid =>
          TaskStore.saveTask { initialRecord with sessionId := some sid, status := .running })
    let validate (attempt : Nat) (launched : List String) : m (Option (Bool × String)) := do
      if !(← RepoConfig.hasValidationScript configRoot) then return none
      say "  Running validation script..."
      let (passed, output) ← RepoConfig.runValidation session repoPath configRoot
        (runId := some (stepRunId "validate" (some attempt))) (cancel := cancelToken)
      -- Next to the attempt's log, for whoever follows the run (`TaskLog`): what the validation
      -- said is otherwise only in the retry prompt and the daemon's console.
      try hooks.writeValidation attempt passed output (launched ++ baseSecrets).eraseDups
      catch e : IO.Error => logLine s!"  Warning: could not record the validation result: {e}"
      return some (passed, output)
    let outcome ← attemptLoop maxAttempts firstAttempt initialSession replayedValidationOutput
      hooks.cancelRequested runAttempt validate say (interactiveAgent := p.interactiveAgent)
      (onUsageLimit := fun result => do
        -- Record against the source that actually ran, before anything else can be dispatched to
        -- it. The reset time comes from the agent's own `rate_limit_event` when it emitted one;
        -- otherwise `markLimited` falls back to the last poll, then to a default backoff.
        if let some label := authLabel then
          Usage.markLimited backendName label ioTask.model "agent reported a usage limit"
            (resetHint := result.rateLimitReset))
    -- 7. Run after hook and shut down MCP server
    recordStep .after outcome.lastAttempt
    RepoConfig.runHook session repoPath configRoot "after.sh" (runId := some (stepRunId "after"))
    -- Here as well as in `finish`, so the agent's tool endpoint is gone before the task's
    -- bookkeeping runs rather than merely by the time the task is over. `shutdown` is safe to
    -- call twice.
    shutdown
    -- 7b. Close the environment before the verdict is written, not after: until the pod is gone
    -- the task can still be handed to the next daemon (which closes it again, and writes the
    -- verdict itself), and the verdict is what tells it the task is over.
    recordStep .closing outcome.lastAttempt
    pure (outcome, authLabel)
  -- A close that fails is logged and the task goes on to its verdict, as it did when the close
  -- was only in the `finally`: the status is written either way.
  let closed ← try closeSandbox session; pure true
    catch e : IO.Error =>
      logLine s!"  Warning: closing the task's environment failed: {e}"
      pure true
  try
    -- 8. Persist final task state. Decided by the loop alone: a cancel that arrives from here on,
    -- while `after.sh` runs or the environment closes, finds the work already done and changes
    -- nothing (`LoopOutcome.status`).
    let finalStatus := outcome.status
    -- A run that got all the way through is proof the source is usable *for the model it ran*,
    -- which retires the blocks that covered that model and leaves the rest standing.
    if finalStatus matches .completed then
      if let some label := authLabel then
        Usage.markOk (ioTask.backend.getD "claude") label ioTask.model
    TaskStore.saveTask { initialRecord with sessionId := outcome.sessionId, status := finalStatus }
    if let some seriesName := p.series then
      TaskStore.updateSeriesPointer seriesName taskId
    say s!"=== Task {p.idx} done ===\n"
    let outputJson ← outputOf
    let typedOutput : Option o.Type ← do
      match outputJson with
      | none => pure none
      | some j =>
        match ResultType.valueFromJson o j with
        | .ok v    => pure (some v)
        | .error e =>
          logLine s!"  Warning: failed to parse task output: {e}"
          pure none
    return ((taskId, finalStatus), typedOutput, outputJson)
  finally
    finish tok shutdown closed

/-- `TaskHooks` in `IO`, for task `taskId`: standard output, `Server.start`, the `Exec` reattach
    lock, the prompt files, the logs under the data directory and `cancelToken`. -/
def TaskHooks.io {i o : ResultType} [MonadLiftT IO m] (appConfig : AppConfig) (ioTask : IOTask i o)
    (taskId : String) (execBackend : Exec.Backend) (started : Option (IO.Ref Bool))
    (cancelToken : Option Std.CancellationToken) : TaskHooks m where
  say line := liftM (IO.println line)
  pluginDirs := liftM (defaultPluginDirs appConfig)
  mcpBinding := liftM (Exec.mcpBinding execBackend)
  serveMcp state bindHost portRange exactPort := liftM (show IO _ from do
    let outputRef ← IO.mkRef (none : Option Lean.Json)
    let (port, shutdown) ← try
        Server.start { state with outputRef := some outputRef } (bindHost := bindHost)
          (portRange := portRange) (exactPort := exactPort)
      finally
        if let some p := exactPort then Server.releasePort p
    -- Stopped once, however many times it is asked to: at the end of a task that got there, and
    -- again when the task is over.
    let pending ← IO.mkRef (some shutdown)
    let stop : IO Unit := do
      match ← pending.modifyGet fun s => (s, none) with
      | some s => s
      | none   => pure ()
    return (port, liftM stop, liftM (outputRef.get : IO (Option Lean.Json))))
  enterReattachable id := liftM (Exec.enterReattachable id)
  leaveReattachable id := liftM (Exec.leaveReattachable id)
  markStarted := liftM (show IO Unit from do if let some r := started then r.set true)
  selectAuthSource := liftM (TaskRunner.selectAuthSource appConfig ioTask)
  resolveAuthEnv agentDef backendName label := liftM (TaskRunner.resolveAuthEnv appConfig agentDef backendName label)
  loadSystemPrompt name := liftM (Orchestra.loadSystemPrompt name)
  loadPrependPrompt name := liftM (Orchestra.loadPrependPrompt name)
  logFiles debug attempt := liftM (show IO _ from do
    let suffix := if attempt == 0 then "" else s!".retry{attempt}"
    let debugLogFile : Option System.FilePath ←
      if debug then pure (some ((← TaskStore.tasksDir) / s!"{taskId}{suffix}.debug.jsonl"))
      else pure none
    let taskLogFile := some ((← Dirs.dataBase) / "logs" / repoLogDir ioTask.repo / s!"{taskId}{suffix}.log")
    return (debugLogFile, taskLogFile))
  agentHost agentDef debugLogFile logFile := Sandbox.AgentHost.io agentDef debugLogFile logFile
  runCredential agentDef backendName label :=
    (authSourceFor appConfig backendName label).bind (Sandbox.CredentialHost.io? agentDef)
  writeValidation attempt passed output secrets :=
    liftM (TaskLog.writeValidation ioTask.repo taskId attempt passed output secrets)
  cancelRequested := liftM (show IO Bool from match cancelToken with
    | some t => return (← t.getCancellationReason) == some .cancel
    | none   => pure false)

/-- What `startTask` settled for a run: its id and record, the conversation it resumes, who it
    runs as and its GitHub credentials. -/
structure Started where
  taskId : String
  initialRecord : TaskStore.TaskRecord
  /-- The conversation the task resumes, the run it belongs to, and whether the continued run is
      over. -/
  initialResume : Option String := none
  sessionOwnerId : Option String := none
  predecessorOver : Bool := false
  identity : Option Identity.Identity := none
  auth : TaskGitHubAuth

/-- What `runPrepared` is given for a task `startTask` started: everything `startTask` settled,
    taken from `s`, and the rest from the caller. `runIOTask` and the scenario tests both build
    their `Prepared` here, so what `startTask` settles reaches `runPrepared` the same way in both. -/
def Started.prepared {i o : ResultType} (s : Started) (appConfig : AppConfig) (ioTask : IOTask i o)
    (input : i.Type) (idx : Nat) (debug : Bool) (backendName : String) (persistent : Bool)
    (continuesFrom : Option String := none)
    (series : Option String := none)
    (cancelToken : Option Std.CancellationToken := none)
    (interactive : Bool := true)
    (interactiveAgent : Bool := false)
    (slotOverride : Option Repo.SlotAssignment := none)
    (preresolvedAuth : Option String := none)
    (reattach : Option (TaskStore.TaskRecord × RunState.RunState) := none)
    (handOverable : Bool := false) : Prepared i o :=
  { appConfig, ioTask, input, idx, debug, continuesFrom, series, cancelToken, interactive
    interactiveAgent, slotOverride, preresolvedAuth, reattach, handOverable, backendName, persistent
    taskId := s.taskId, initialRecord := s.initialRecord, identity := s.identity, auth := s.auth
    initialResume := s.initialResume, sessionOwnerId := s.sessionOwnerId
    predecessorOver := s.predecessorOver }

/-- A task's start, before anything is prepared for it: its record made (or, for a task a previous
    daemon left running, `reattach`, its record taken up again) and announced (`onStart`), the
    conversation it continues looked up, its identity resolved and its GitHub token minted from
    the App (`TaskGitHubAuth.mint`; tried four times for a picked-up task). What it says goes to
    `say`, the daemon's standard output.

    Generic: `runIOTask` runs it in `AppT IO`, and a test against a fake App and stores. -/
def startTask {i o : ResultType} [Monad m] [MonadExceptOf IO.Error m] [MonadClock m]
    [MonadIdGen m] [MonadLogger m] [MonadTaskStore m] [MonadIdentityStore m] [MonadGitHubApp m]
    [MonadApiClientStore m] [MonadSecrets m] (appConfig : AppConfig) (ioTask : IOTask i o)
    (continuesFrom series : Option String) (reattach : Option TaskStore.TaskRecord)
    (onStart : String → m Unit) (say : String → m Unit) : m Started := do
  -- Record this run in the task store
  -- TODO: unify queue entry IDs and task IDs. Currently the queue entry gets
  -- one ID at enqueue time and the task gets a second ID here at run time. The fix is to
  -- pre-assign the task ID on the queue entry and pass it in instead of
  -- generating a new one, making `entry.taskId : Option String` redundant.
  -- A picked-up task is the run it was: same id, same record, already `running` — and the session
  -- id its agent announced, which the retries below resume.
  let (taskId, initialRecord) ← match reattach with
    | some r => pure (r.id, { r with status := .running })
    | none => do
      let taskId ← freshId
      -- What `TaskStore.currentIso8601` answers, read from the clock rather than from `date`.
      let createdAt := Time.secsToIso8601 (← epochSecs)
      let initialRecord : TaskStore.TaskRecord := {
        id := taskId, createdAt
        repo := ioTask.repo, mode := ioTask.mode
        prompt := ioTask.prompt, goal := ioTask.goal, continuesFrom, series
        backend := ioTask.backend, model := ioTask.model, agent := ioTask.agent
        systemPrompt := ioTask.systemPrompt, budget := ioTask.budget
        priority := ioTask.priority
        identity  := ioTask.identity
        kleisToken    := ioTask.kleisToken
        kleisSpec     := ioTask.kleisSpec
        kleisRoleSpec := ioTask.kleisRoleSpec
        kleisNarrow   := ioTask.kleisNarrow
      }
      TaskStore.saveTask initialRecord
      -- Read back for the number the store gave it (`Orchestra.RecordNumber`), which is what the
      -- run is named by from here on: in the daemon's log and on the pull requests it opens.
      pure (taskId, (← TaskStore.loadTask taskId).getD initialRecord)
  if reattach.isSome then
    say s!"  Picking up task {initialRecord.label} where the previous daemon left it"
  onStart taskId
  -- Resolve initial resume session from the continued task: its own session, or — for a restart
  -- resume killed before its agent named one — the conversation that resume was itself picking up
  -- (`Queue.sessionOwner`), together with the run that conversation belongs to. And whether the
  -- continued run is over (its record no longer `running`), which lets the backend take its
  -- workspace without waiting out a grace meant for a run still starting (`predecessorDead`).
  let (initialResume, sessionOwnerId, predecessorOver) :
      Option String × Option String × Bool ← match continuesFrom with
    | none => pure (none, none, false)
    | some prevId =>
      match ← TaskStore.loadTask prevId with
      | none =>
        logLine s!"  Warning: task '{prevId}' not found, ignoring --continues"
        pure (none, none, false)
      | some prev =>
        let owner ← Queue.sessionOwner prevId
        pure (owner.map (·.2), owner.map (·.1), prev.status != .running)
  -- Diagnostic block: surface the context the agent is starting with so the
  -- daemon log shows series/resume info without having to grep
  -- the per-task .log file. Kept compact: prompt is dumped verbatim, but the
  -- prepend-prompt is shown by name only (its body is loaded later).
  say s!"  Task ID: {taskId}"
  match continuesFrom, initialResume with
  | some prevId, some sid =>
      say s!"  Resuming task {prevId} (session {sid})"
  | some prevId, none =>
      say s!"  Resuming task {prevId} (no session id recorded)"
  | none,        _    => pure ()
  match series with
  | some s => say s!"  Series:  {s}"
  | none   => pure ()
  match ioTask.prependPrompt with
  | some name => say s!"  Prepend prompt: {name}"
  | none      => pure ()
  match ioTask.goal with
  | some g => say s!"  Goal:    {g}"
  | none   => pure ()
  -- Resolved here, before a token is minted or a clone slot prepared, because a task naming an
  -- identity that is not configured has to fail rather than fall through to running as the
  -- instance — with none of the memory the run was for
  -- (`Orchestra.Identity`). Failing early also keeps a misconfigured task from spending a slot.
  let identity : Option Identity.Identity ← match ioTask.identity with
    | none      => pure none
    | some name => some <$> Identity.requireIdentity name
  if let some idn := identity then
    say s!"  Identity: {idn.name}"
  say "  Prompt:"
  for line in ioTask.prompt.splitOn "\n" do
    say s!"    {line}"
  -- 1. Create GitHub App token.
  --
  -- Which installation depends on what the task has to reach. One with a repository looks up the
  -- installation on its fork's owner; one without has no owner to look up, so it falls back to
  -- the configured `installation_id` and then to `default_organization` — the org orchestra
  -- already works in. A repository-independent task with neither runs with no GitHub credentials
  -- at all rather than refusing to start: its work may be entirely on the issue tracker, and
  -- failing over a token it would never use is the wrong trade.
  say "  Creating GitHub App token..."
  -- A picked-up task tries a few times: its agent is already working in a pod, and a GitHub
  -- hiccup at this moment would otherwise send it back to be resumed from scratch.
  --
  -- A task with a repository whose owner has no installation is refused, unless it only reads: then
  -- it is checked out with the PAT, or anonymously, and runs with no token (`TaskGitHubAuth`).
  let mint : m TaskGitHubAuth :=
    TaskGitHubAuth.mint appConfig ioTask.repo ioTask.readOnly ioTask.backend ioTask.apiClient
  let auth ← if reattach.isNone then mint else TaskGitHubAuth.mintRetrying mint
  -- What the run is given: the agent, the MCP server. Never the fallback's PAT, which
  -- is `fetchToken` and goes only to the daemon's own git while the workspace is prepared
  -- (`runPrepared`).
  let token := auth.appToken
  -- Deliberately no `GitHub.setupGhAuth` here. That writes the token to
  -- `~/.config/gh/hosts.yml`, which every concurrently running task shares, so under
  -- `--parallel > 1` the last task to authenticate supplies the credentials for all of them.
  -- The token is threaded explicitly instead: into `git`/`gh` through `Repo`, and into the
  -- sandbox through `Sandbox.launchAgent`'s `GH_TOKEN`.
  if let some note := auth.fallback then
    say s!"  {note}"
  else if token.isEmpty then
    say "  No GitHub App installation for this task; running without a token"
  else if auth.fetchesWithPat then
    say "  Token ready; the upstream is fetched with the PAT"
  else
    say "  Token ready"
  return { taskId, initialRecord, initialResume, sessionOwnerId, predecessorOver, identity, auth }

/-- The status a run's record is closed with when the run threw instead of writing one: cancelled
    when it was cancelled (a throw after a cancel was most likely brought down by it, as the queue
    daemon judges too), `unfinished` when its backend had no room for it yet — the queue entry
    goes back to be run again, as a new task — and failed otherwise. -/
def statusOnThrow (cancelled : Bool) (e : IO.Error) : TaskStore.TaskStatus :=
  if cancelled then .cancelled
  else if Exec.isNoRoom e then .unfinished
  else .failed

/-- Close the record of a run that threw before writing its own verdict, with `status`, and say
    why in the log.

    Every failure from the record's creation until the attempt loop — an identity that is not
    configured, a token that cannot be minted, a clone that cannot be made, an agent CLI that is
    not installed, a working directory that is gone — throws out of `runIOTask`. The queue daemon
    then marks the entry failed with the error; without this the task's own record stayed
    `running` until the next daemon start swept it to `unfinished`, and the dashboard showed it
    as still going. A record that is no longer `running` already says how the run ended, and is
    left alone. Best effort: a store that cannot be reached must not hide the error the run threw. -/
def closeStrandedRecord (taskId : String) (status : TaskStore.TaskStatus) (e : IO.Error) :
    IO Unit := do
  try
    let some r ← TaskStore.loadTask taskId | return
    unless r.status == .running do return
    TaskStore.saveTask { r with status }
    let name := (Lean.toJson status).getStr?.toOption.getD "closed"
    logLine s!"  Task {r.label} marked {name}: {e}"
  catch e2 : IO.Error =>
    logLine s!"  Warning: could not close the record of task {taskId}: {e2}"

/-- Run a single IOTask: clone repo, start MCP server, run validation loop.
    Returns the task ID, the status the run ended in, and the typed output.

    With `reattach`, the task is one a previous daemon started and left running in an environment
    that outlives it (`Exec.Backend.reattach`): no record is made, no workspace prepared and no
    environment opened. The environment is opened *again*, the task's MCP server is brought back
    on the port and with the token its agent already holds, and the loop resumes at the attempt
    the task had recorded — replaying each step, whose runs it finds already going or already over
    (`stepRunId`). Anything that stops that from happening before the loop starts is thrown as
    `Exec.reattachFailed`, which the daemon answers the way it answers any task a restart
    interrupted.

    The record, the identity, the GitHub token and the execution backend are decided here; the
    rest, from the workspace to the verdict, is `runPrepared` at `IO`, in the backend's
    `SandboxT`. -/
def runIOTask {i o : ResultType} (appConfig : AppConfig) (ioTask : IOTask i o)
    (idx : Nat) (debug : Bool) (input : i.Type)
    (continuesFrom : Option String := none)
    (series : Option String := none)
    (cancelToken : Option Std.CancellationToken := none)
    (interactive : Bool := true)
    (interactiveAgent : Bool := false)
    -- When set, run in the per-repo clone slot it names instead of the shared cache clone.
    -- The slot is prepared here rather than by the caller because preparing it (cloning,
    -- fetching upstream) needs the installation token, which is only minted below.
    (slotOverride : Option Repo.SlotAssignment := none)
    -- Already resolved by the caller through `Usage.resolveLabel` (the queue daemon does this at
    -- claim time). Passed through rather than re-derived so the source that was checked is the
    -- source that runs, and so a task is not re-judged against a limit that appeared in the
    -- milliseconds since — which would surface as a failed entry rather than a retryable one.
    (preresolvedAuth : Option String := none)
    -- Called with the generated task ID the moment the run is recorded, before any of the work
    -- starts. The ID is otherwise only returned when the run is over, which is too late for a
    -- caller that has to point at the run *while* it is happening — the queue daemon writes it
    -- onto the entry from here so the dashboard can find the log a running agent is filling.
    (onStart : String → IO Unit := fun _ => pure ())
    -- A task a previous daemon left running, to be carried on rather than started (see above).
    (reattach : Option Reattach := none)
    -- Whether this task may be handed to the next daemon at all: only the queue daemon's tasks,
    -- and of those not what the next daemon would refuse to pick up (`Queue.handOverable`) — a
    -- concert step, an entry under an execution configuration of its own. Off, nothing is recorded
    -- for the task and it drains on a stop, as every task always did.
    (handOverable : Bool := false)
    : IO ((String × TaskStore.TaskStatus) × Option o.Type × Option Lean.Json) := do
  -- Refused here as well as where the name is read: a backend name also comes back from stored
  -- records (a queue entry, a task a series continues), and whatever path carries it here, the
  -- run must not go ahead on claude, where an unknown name falls (`agentDefOfBackend`). Before
  -- anything is recorded, so a refused run leaves nothing behind.
  if let some e := ioTask.backend.bind removedBackendError? then
    throw (IO.userError e)
  -- The folders of the resident this task belongs to, as its spawn policy has them now. In the
  -- configuration the run is made from, so that whatever reads the extra paths has them too.
  let appConfig ← ResidentFolders.forTask appConfig
    ioTask.identity ioTask.apiClient ioTask.spawnedBy continuesFrom
  admitGrants appConfig
  IO.println s!"=== Task {idx}: {repoLabel ioTask.repo} ({repr ioTask.mode}) ==="
  -- The record this run made, once it has made one: what `closeStrandedRecord` closes if the run
  -- throws before writing its own verdict.
  let recorded ← IO.mkRef (none : Option String)
  try
    let started ← withApp appConfig.appId appConfig.privateKeyPath <|
        startTask appConfig ioTask continuesFrom series (reattach.map (·.record))
          (fun id => liftM (do recorded.set (some id); onStart id))
          (fun line => liftM (IO.println line))
    let { taskId, initialRecord, .. } := started
    -- Triage: add/remove labels on an issue or PR. Purely a GitHub API call, so it runs before
    -- any repository work — it needs no checkout, and provisioning a clone slot for it would
    -- mean a full `git clone` plus fetch to change a label.
    if ioTask.backend == some "triage" then
      runTriage appConfig ioTask initialRecord
      return ((taskId, ← finalStatusOf taskId), none, none)
    -- The execution backend, resolved before the workspace because it decides what kind of workspace
    -- to prepare: one that keeps each task's workspace itself (`Backend.persistentWorkspaces`) needs
    -- a fresh checkout per task to fill a new one from, not a pooled slot whose tree it would never
    -- use. Checked (`Backend.preflight`) while resolving, so a missing `landrun` or `kubectl` is one
    -- line naming the task rather than every attempt failing as a bare `no such file or directory`.
    let execBackend ← match ← Exec.resolve appConfig.execution with
      | .ok b => pure b
      | .error e =>
        -- Thrown, rather than returned as a failed status: this is a setup failure like a clone
        -- that cannot be created or a token that cannot be minted, and those all leave through the
        -- same door, which closes the record (`closeStrandedRecord`).
        throw (IO.userError s!"cannot run the agent: {e}")
    withSandbox execBackend <|
      runPrepared (m := SandboxT IO) (n := KleisT (SandboxT IO)) (fun kc x => withKleis kc x)
        (TaskHooks.io appConfig ioTask taskId execBackend (reattach.map (·.started)) cancelToken)
        (started.prepared appConfig ioTask input idx debug execBackend.name
          execBackend.persistentWorkspaces continuesFrom series cancelToken interactive
          interactiveAgent slotOverride preresolvedAuth (reattach.map fun r => (r.record, r.state))
          handOverable)
  catch e =>
    -- Not a picked-up task, which falls back to being resumed and must stay `running` until the
    -- daemon has decided that (`Daemon.run`).
    if reattach.isNone then
      if let some taskId ← recorded.get then
        let cancelled ← match cancelToken with
          | some t => t.isCancelled
          | none => pure false
        closeStrandedRecord taskId (statusOnThrow cancelled e) e
    throw e

/-- Run a single task: clone repo, start MCP server, run validation loop.

    Returns the task ID, the status the run ended in, and the raw output JSON. The status is the
    same value written to the task store, so callers that record their own state — the queue
    daemon, above all — can no longer disagree with it. -/
def runTask (appConfig : AppConfig) (task : Task) (idx : Nat) (debug : Bool)
    (continuesFrom : Option String := none)
    (series : Option String := none)
    (cancelToken : Option Std.CancellationToken := none)
    (interactive : Bool := true)
    (interactiveAgent : Bool := false)
    (slotOverride : Option Repo.SlotAssignment := none)
    (preresolvedAuth : Option String := none)
    (onStart : String → IO Unit := fun _ => pure ())
    (handOverable : Bool := false)
    (reattach : Option Reattach := none)
    : IO (String × TaskStore.TaskStatus × Option Lean.Json) := do
  let ((taskId, status), _, outputJson) ←
    runIOTask appConfig task.ioTask idx debug default
      continuesFrom series cancelToken interactive interactiveAgent slotOverride preresolvedAuth
      onStart reattach handOverable
  return (taskId, status, outputJson)

end Orchestra.TaskRunner
