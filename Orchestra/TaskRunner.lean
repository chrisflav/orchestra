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
import Orchestra.Sandbox
import Orchestra.Project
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

/-- Process-wide claim manager. The Std.BaseMutex inside it serialises
    intra-process claim acquisition; on-disk files survive restarts. -/
initialize globalClaimManager : Project.ClaimManager ← Project.ClaimManager.new

/-- Enqueue a merger task for `pr` so the queue daemon will merge it later.
    Used by `decide_issue approve` via the `enqueueMerger` hook. Returns the
    new queue entry's ID on success, or an error when the GitHub App has no
    write access to `pr.repo` and therefore could not merge it. Run as the App, which is asked
    whether it can push there; the hook runs it under `withApp`. -/
def enqueueMergerImpl [Monad m] [MonadExceptOf IO.Error m] [MonadGitHubApp m] [MonadIdGen m]
    [MonadClock m] [MonadQueueStore m] (pid : Taxis.IssueId) (iid : Taxis.IssueId)
    (pr : Project.PRRef) : m (Except String String) := do
  try
    -- The merger is the one role-based task that cannot be served by a fork. It merges with
    -- `gh pr merge --repo <pr.repo>` using the App's installation token, so it needs write access
    -- to the PR's own repository; a fork would only give it somewhere else to push. If the App
    -- cannot push to `pr.repo` the merger is disabled rather than dispatched at a merge it cannot
    -- perform. An inconclusive probe is treated the same way — retried, then refused.
    let writable ← canPush pr.repo
    if writable != some true then
      let why := if writable == some false then "cannot push to" else "could not determine \
        whether it can push to"
      return .error s!"no merger was queued: the GitHub App {why} {pr.repo}, and merging requires \
        write access to the pull request's own repository (forking does not help). Merge \
        {pr.repo}#{pr.number} manually or grant the App write access."
    let id ← freshId
    -- `TaskStore.currentIso8601` was `date -u` in this format, of the same clock.
    let createdAt := Usage.secsToIso8601 (← Usage.nowEpoch)
    let entry : Queue.QueueEntry :=
      { id, createdAt
      -- Both sides are the PR's repo: the merger works directly in it, never in a fork.
      , repo := some { upstream := pr.repo, fork := pr.repo }
      , mode := .pr
      , prompt := s!"merge {pr.repo}#{pr.number}"
      , backend := some "merger"
      , projectId := some pid
      , issueId := some iid
      , priority := 100 }
    Queue.saveEntry entry
      { actor := "daemon", reason := some s!"merge of {pr.repo}#{pr.number}, approved on issue {iid.toString}" }
    return .ok id
  catch e : IO.Error =>
    return .error (toString e)

/-- Render the reviewer prompt template with the PR / issue context. -/
private def renderReviewerPrompt (tmpl : String) (pr : Project.PRRef) (iid : Taxis.IssueId)
    : String :=
  tmpl.replace "{{repo}}"      pr.repo.toString
    |>.replace "{{pr_number}}" (toString pr.number)
    |>.replace "{{branch}}"    pr.branch
    |>.replace "{{issue_id}}"  iid.toString

/-- Enqueue a reviewer task for `pr` against `tmpl`. Used by `attach_pr` via
    the `enqueueReviewer` hook when a project has a `reviewer` template. -/
def enqueueReviewerImpl [Monad m] [MonadExceptOf IO.Error m] [MonadIdGen m] [MonadClock m]
    [MonadQueueStore m] (project : Project.Project) (iid : Taxis.IssueId)
    (pr : Project.PRRef) (tmpl : Project.ReviewerTemplate) : m (Except String String) := do
  try
    let id ← freshId
    let createdAt := Usage.secsToIso8601 (← Usage.nowEpoch)
    let entry : Queue.QueueEntry :=
      { id, createdAt
      -- Both sides are the PR's repo, and no fork is resolved: the reviewer is `readOnly` with
      -- `review_issues`/`comment`/`get_pr_comments` below and no `create_pr`, so it never pushes
      -- anything. It needs a readable checkout, which the PR's own repo already is. Forking to
      -- give it one would create a repository per reviewed upstream for nothing.
      , repo := some { upstream := pr.repo, fork := pr.repo }
      , mode := .pr
      , prompt := renderReviewerPrompt tmpl.promptTemplate pr iid
      , backend := tmpl.backend
      , projectId := some project.id
      , issueId := some iid
      -- The reviewer needs review tools but should also be able to comment / read PRs.
      , tools := some ["review_issues", "comment", "get_pr_comments"]
      , readOnly := true
      , issueNumber := some pr.number
      , priority := 50 }
    Queue.saveEntry entry
      { actor := "daemon", reason := some s!"review of {pr.repo}#{pr.number}, attached to issue {iid.toString}" }
    return .ok id
  catch e : IO.Error =>
    return .error (toString e)

/-- Put a spawn the policy has already approved (`SpawnPolicy.resolve`) on the queue. Used by the
    `queue_task` tool via the `enqueueTask` hook; `spawnerTaskId` is the task making the call,
    recorded on the entry as `spawned_by`.

    Everything here needs something the pure resolution cannot reach: the queue, to count what
    this task has already spawned; GitHub, to resolve a fork for the repository; and taxis, to
    find the bound issue's project and to claim it. -/
def enqueueTaskImpl (appConfig : AppConfig) (resolved : ResolvedSpawn) (spawnerTaskId : String) :
    IO (Except String String) := do
  -- Sources the agent named are chosen between in the backend's mode: it has no field for one.
  let resolved := resolved.withDefaultAuthMode appConfig
  try
    -- Refused when queued as well as when run, so the agent hears it in the same turn.
    if let some e := appConfig.execution.checkoutRefusal? resolved.checkout resolved.backend then
      return .error s!"no task was queued: {e}"
    -- Counted over the queue rather than kept in memory: entries outlive the daemon, and an
    -- allowance that reset on restart is not an allowance. Terminal entries count too — the
    -- ceiling is on how much work a task may create, not on how much of it is still running.
    let spawned ← Queue.countSpawnedBy spawnerTaskId
    if spawned ≥ resolved.maxTasks then
      return .error s!"this task has already queued {spawned} task(s), which is all its \
spawn policy allows ({resolved.maxTasks})"
    -- Resolved even when the repository was inherited rather than named, so that one rule
    -- decides where a task pushes no matter how it got here (see `Orchestra.Spawn`).
    let repo? ← match resolved.repo with
      | none => pure none
      | some upstream =>
        match ← GitHub.resolveFork appConfig upstream with
        | none => return .error s!"no task was queued: the GitHub App cannot push to \
{upstream} and could not fork it (see [fork] logs)"
        | some fork => pure (some ({ upstream, fork } : RepoPair))
    -- The bound issue's own project, not the spawning task's: an issue below this task's subtree
    -- can still sit under a different project anchor, and the claim is taken against the anchor
    -- taxis knows about.
    let (projectId, issue?) ← match resolved.issueId with
      | none => pure (resolved.projectId, none)
      | some iid =>
        match ← Project.findIssue iid with
        | none => return .error s!"no task was queued: issue {iid.toString} was not found"
        | some (project, issue) =>
          -- Refused whether or not the spawn asked to claim it, and whoever holds it — this task
          -- included. A queued task's id is written over the claim on the issue it is bound to
          -- when it starts (`updateClaimTaskId` below) and the claim is released when it ends,
          -- neither of which checks who held it: binding a claimed issue therefore takes the
          -- claim off its holder and hands the issue back to the open pool underneath an agent
          -- still working it. `tryClaim` refuses the same case under the mutex a moment later;
          -- this is what makes the unclaimed path refuse it too.
          match ← Project.loadClaim issue.id with
          | some held =>
            return .error s!"no task was queued: issue {issue.id.toString} is claimed by task \
{held.taskId}, and binding it to another task would take the claim off it. Release it first if \
it is yours to release."
          | none => pure (some project.id, some issue)
    let id ← TaskStore.generateId
    let createdAt ← TaskStore.currentIso8601
    -- Claimed before the entry is saved, and nothing is queued if the claim fails: an entry
    -- queued against an issue somebody else holds is a second agent walking into occupied work.
    let mut claimed : Option (Taxis.IssueId × Taxis.IssueId) := none
    if resolved.preClaim then
      match projectId, issue? with
      | some pid, some issue =>
        let now ← TaskStore.currentIso8601
        let agent := resolved.backend.getD "claude"
        match ← Project.tryClaim globalClaimManager pid issue.id id agent now with
        | .acquired _ => claimed := some (pid, issue.id)
        | .alreadyClaimed e =>
          return .error s!"no task was queued: issue {issue.id.toString} is already claimed \
by task {e.taskId}"
        | .invalid r => return .error s!"no task was queued: {r}"
      | _, _ => return .error "no task was queued: pre_claim needs a bound issue"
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
      , projectId
      , issueId := resolved.issueId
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
      -- The queueing task's scope, not one derived from the bound issue (`Tools.writeScopeRoot`).
      , scopeRoot := resolved.scopeRoot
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

    -- A claim taken for an entry that then failed to be written is held by an id no entry has,
    -- and nothing downstream would ever release it: the daemon releases on behalf of the entry
    -- it is running, and there would be none.
    try
      Queue.saveEntry entry
    catch e =>
      if let some (pid, iid) := claimed then
        let now ← TaskStore.currentIso8601
        let _ ← Project.release globalClaimManager pid iid .open now
      return .error s!"no task was queued: {e}"
    return .ok id
  catch e =>
    return .error (toString e)

/-- Run a merger task: checkout the PR branch, run the validation script, then shell out to
    `gh pr merge`. If validation fails the PR is not merged and the reason is recorded as a
    request-changes review on the issue, which returns to the open pool. Skips the entire agent /
    sandbox / MCP path. Used when `ioTask.backend = some "merger"`. -/
private def runMerger {i o : ResultType} (execBackend : Exec.Backend) (token : String)
    (ioTask : IOTask i o)
    (repoPath : System.FilePath) (initialRecord : TaskStore.TaskRecord)
    (identity : Option Identity.Identity) (configRoot : Option System.FilePath)
    (scriptGrants : Array Exec.PathGrant) : IO Unit := do
  IO.println "  [merger] merge backend"
  -- Bound only to be validated: the merger reaches the issue through `findIssue` below, but a
  -- task arriving here without a project is malformed and should say so rather than fail later
  -- on something less obvious.
  let some _pid := ioTask.projectId
    | throw (.userError "merger task missing project_id")
  let some iid := ioTask.issueId
    | throw (.userError "merger task missing issue_id")
  let some (_, issue) ← Project.findIssue iid
    | throw (.userError s!"merger: issue {iid.toString} not found")
  let some pr := issue.attachedPRs.toList.reverse.head?
    | throw (.userError s!"merger: issue {iid.toString} has no attached PRs")
  let prRef := s!"{pr.repo}#{pr.number}"
  -- Checkout the PR branch in the shared repo clone.
  IO.println s!"  [merger] gh pr checkout {pr.number}"
  let coChild ← IO.Process.spawn
    { cmd := "gh"
      args := #["pr", "checkout", toString pr.number, "--repo", pr.repo.toString]
      cwd  := repoPath
      -- This task's own token, not whatever `gh` last had logged in globally; and the git it
      -- runs in a clone an agent has had is pinned like the daemon's own (`Repo.hardeningEnv`).
      env  := (← Repo.hardeningEnv (some repoPath)) ++
        #[("GH_TOKEN", some token), ("GITHUB_TOKEN", some token)]
      stdout := .piped
      stderr := .piped }
  let _ ← coChild.stdout.readToEnd
  let coStderr ← coChild.stderr.readToEnd
  let coExit ← coChild.wait
  if coExit != 0 then
    IO.eprintln s!"  [merger] pr checkout failed:\n{coStderr}"
    throw (.userError "pr checkout failed")
  -- Run the validation script before merging.
  IO.println "  [merger] running validation script"
  -- The environment is opened *after* the checkout, not before it: a backend that runs things
  -- elsewhere copies the tree at that moment, and a copy taken before `gh pr checkout` would be
  -- of the branch the merger is not merging.
  -- The default branch's `validation.sh` and configuration (`Repo.prepareScripts`), copied before
  -- the checkout: the pull request being merged does not get to decide how it is validated.
  let repoConfig ← RepoConfig.loadRepoConfig configRoot
  let session ← execBackend.openSession {
    workdir := repoPath
    grants  := #[{ path := repoPath.toString, access := .rwx, required := true
                 , from_ := .orchestra }] ++ scriptGrants
    label   := initialRecord.id
    repo    := some pr.repo.toString
    image   := repoConfig.image
    taskImage := ioTask.executionImage
    resources := ioTask.resources
    nodeSelector := ioTask.nodeSelector }
  let (valid, validOutput) ← try
      RepoConfig.runValidation session repoPath configRoot
    finally
      session.close
  if !validOutput.isEmpty then
    IO.println s!"  [merger] validation output:\n{validOutput}"
  if !valid then
    IO.eprintln s!"  [merger] validation failed for {prRef}, requesting changes"
    -- Recorded as a request-changes review rather than a status. The issue goes back to the open
    -- pool carrying the reason, so the next worker sees what failed instead of finding an issue
    -- parked in a state nothing dispatches. Failing to record must not swallow the failure
    -- itself, hence the catch.
    try
      -- Under the merger's own identity when it was given one. A merger dispatched by
      -- `enqueueMergerImpl` never has one — orchestra queues that task itself, and the verdict is
      -- orchestra's — but a merger a task file or a role names an identity for is that identity's
      -- verdict, and it should be signed as such.
      Project.addComment iid
        s!"Validation failed for {prRef}, so it was not merged.\n\n```\n{validOutput}\n```"
        (review := some .requestChanges) (asToken := identity.bind (·.taxisToken))
    catch e => IO.eprintln s!"  [merger] could not record the validation failure: {e}"
    let _ ← Project.forceRelease globalClaimManager iid
    TaskStore.saveTask { initialRecord with status := .failed }
    throw (.userError s!"validation failed for {prRef}")
  -- Validation passed: merge the PR.
  IO.println s!"  [merger] gh pr merge {prRef}"
  let mergeChild ← IO.Process.spawn
    { cmd := "gh"
      args := #["pr", "merge", toString pr.number, "--repo", pr.repo.toString, "--squash", "--delete-branch"]
      env  := (← Repo.hardeningEnv) ++ #[("GH_TOKEN", some token), ("GITHUB_TOKEN", some token)]
      stdout := .piped
      stderr := .piped }
  let mergeOut ← mergeChild.stdout.readToEnd
  let mergeErr ← mergeChild.stderr.readToEnd
  let mergeExit ← mergeChild.wait
  if mergeExit != 0 then
    IO.eprintln s!"  [merger] gh pr merge failed (exit {mergeExit}):\n{mergeErr}"
    -- Leave the issue in .inReview so the reviewer can rerun the merger or re-decide.
    TaskStore.saveTask { initialRecord with status := .failed }
    throw (.userError s!"gh pr merge {prRef} failed")
  IO.println s!"  [merger] merged {prRef}\n{mergeOut}"
  -- Merging a pull request does not finish the issue. An issue can carry several PRs, and
  -- approving one says "this should land", not "the work is done" — completing is a separate
  -- decision a reviewer makes with `decide_issue complete`. The issue stays open, and since its
  -- PR is now merged the dispatcher stops queueing reviewers for it.
  let _ ← Project.forceRelease globalClaimManager iid
  TaskStore.saveTask { initialRecord with status := .completed }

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

/-- Whether a queue entry's backend tolerates another task running beside it.
    The non-agent backends (`merger`, `triage`) never launch a sandbox at all, so they are
    unconditionally safe rather than falling through to claude's answer. -/
def backendIsParallelSafe (backend : Option String) : Bool :=
  match backend with
  | some "merger" | some "triage" => true
  | _                             => (agentDefOfBackend backend).parallelSafe

/-- `plugin_dirs` from the config, with orchestra's own skills directory prepended when it
    exists (`Dirs.skillsDir`). The skills tell an agent to reach for the MCP tools rather than
    `gh` for anything touching pull requests or taxis issues, which it has no way to know
    otherwise. Silently skipped when not installed. -/
def defaultPluginDirs (appConfig : AppConfig) : IO (Array String) := do
  let skills ← Dirs.skillsDir
  if ← skills.pathExists then
    return #[skills.toString] ++ appConfig.pluginDirs
  return appConfig.pluginDirs

private def sanitizeProjectName (upstream : Repository) : String :=
  s!"{upstream.owner}-{upstream.name}"

/-- Return the active memory directories for the given mode and upstream repo.
    Creates the directories if they do not yet exist.

    A repository-independent task has no upstream to name a per-project directory after, so it
    only ever gets the global one — `project` resolves to nothing for it and `both` to the global
    directory alone. Global memory is the right home for what such a task learns anyway: it is
    work that spans projects rather than belonging to one. -/
private def resolveMemoryDirs (mode : MemoryMode) (upstream : Option Repository)
    : IO (Array String) := do
  let memBase    := (← Dirs.dataBase) / "memory"
  let globalDir  := memBase
  let projectDir := upstream.map (memBase / sanitizeProjectName ·)
  let dirs : Array System.FilePath :=
    match mode with
    | .none    => #[]
    | .global  => #[globalDir]
    | .project => projectDir.toArray
    | .both    => #[globalDir] ++ projectDir.toArray
  for dir in dirs do
    IO.FS.createDirAll dir
  return dirs.map (·.toString)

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
  -- Only when the identity has a token of its own. Without one the writes go out on orchestra's
  -- token like any other task's, and telling the agent its name is on them would not be true.
  let remote := if idn.taxisToken.isSome then
      s!"\n\nWhat you write on the taxis tracker — comments, reviews, issues and context notes \
— is recorded as coming from {idn.name}, not from orchestra. Write as somebody who will be \
answering for it the next time this identity picks the work up."
    else ""
  s!"## Identity\n\n{who}{memory}{remote}"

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

/-- Read back the status an agent-less backend (`merger`, `triage`) wrote for itself.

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

    Two tokens rather than one, because there are two different consumers. `appToken` is what the
    run hands on: the agent's `GH_TOKEN` (without kleis), the merger's `gh`, and — through
    `installationId` — the MCP server's `refresh_token` and `create_pr target=fork`. `fetchToken`
    is what orchestra's own git presents while it prepares the workspace (the clone, the slot's
    fetch, a checkout's fetch of its commit and `fetch_ref`), on the daemon's side and nowhere else:
    it goes to each `git` through that process's environment (`Repo.tokenEnv`), never into a remote
    URL, a repository's configuration or a command line.

    With an App installation the two are the same installation token, as they always were. Without
    one, for a task that only reads, the run gets no token at all (`appToken = ""`) and the fetch
    is made with the PAT, or anonymously when there is none (`fetchToken = ""`,
    `Repo.credentialArgs`). -/
structure TaskGitHubAuth where
  installationId : Option Nat := none
  appToken : String := ""
  fetchToken : String := ""
  /-- What to log when the fallback was taken. Names the owner and which way the fetch goes, never
      the token. -/
  fallback : Option String := none
  deriving Inhabited

/-- Whether a task writes to GitHub through what it is given at the start: a task that is not
    `read_only`, or a backend that is nothing but a write — the merger (`gh pr merge`) and triage
    (labels). Such a task needs the App's installation and is refused without one. -/
def TaskGitHubAuth.writes (readOnly : Bool) (backend : Option String) : Bool :=
  !readOnly || backend == some "merger" || backend == some "triage"

/-- Whether the operator named `upstream` as a repository the PAT may be spent reading for a task
    with no App installation behind it: a `github.pats` entry covers it (`AppConfig.patSourceFor`;
    the catch-all `github.pat` does not count), or the task was queued by an API client whose file
    names it — in `queue_policy.repos`, or as the repository its requests default to.

    Without this, the repository a read-only task is checked out from would be anyone's choice who
    can queue one: an agent's `attach_pr` queues a reviewer on whatever repository it names, and the
    daemon would read any private repository the PAT's owner can. Such a task is fetched
    anonymously instead, which still works for a public repository. -/
def TaskGitHubAuth.patVouchedFor (cfg : AppConfig) (upstream : Repository)
    (client : Option ApiClient.ApiClient) : Bool :=
  (cfg.patSourceFor upstream).isSome ||
    client.any fun c => c.policy.repos.any (·.covers upstream) || c.defaults.repo == some upstream

/-- Decide a task's GitHub credentials from what was found: `installation`, the App's installation
    for it with a token minted from it, if there is one; `repoOwner`, the owner the installation
    was looked up on, when the task has a repository; `pat`, the PAT configured for the repository
    (`AppConfig.patFor`), `""` when there is none; `patVouched`, whether the operator named the
    repository as one the PAT may read for such a task (`patVouchedFor`).

    * An installation: its token for everything, exactly as before.
    * No installation and no repository: no token, as before — a repository-independent task
      may run without GitHub.
    * No installation on a repository's owner, for a task that `writes`: the error it always got.
      It must not go on to act as the PAT's owner.
    * No installation on a repository's owner, for a read-only task: the run gets no token, and the
      daemon fetches the workspace with the PAT when the repository is vouched for, and anonymously
      otherwise — enough for a public repository. -/
def TaskGitHubAuth.decide (repoOwner : Option String) (writes : Bool) (pat : String)
    (installation : Option (Nat × String)) (patVouched : Bool := true) :
    Except String TaskGitHubAuth :=
  match installation, repoOwner with
  | some (id, token), _ =>
    .ok { installationId := some id, appToken := token, fetchToken := token }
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
            fallback := some s!"the App is not installed on {owner}; this read-only task is \
checked out {how}, and runs with no GitHub token of its own" }

/-- The PAT the task's MCP server holds: the configured one, except in the fallback. A task checked
    out without an installation gets none, so every tool that would spend it — `comment`,
    `create_pr target=upstream`, `merge_pr`, `label_issue`, `get_pr_comments` — declines rather
    than acting as the PAT's owner on a repository nobody installed the App on. -/
def TaskGitHubAuth.serverPat (auth : TaskGitHubAuth) (configured : String) : String :=
  if auth.fallback.isSome then "" else configured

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
    the attempt before a picked-up task's first one (`firstAttempt`) said.

    A cancel (`cancelRequested`) is a verdict only where it stops work: an attempt killed by it, a
    next attempt it keeps from starting, or a validation it cut short. A validation that passed ran
    to its end, so a cancel that lands after it — however soon — finds the task done, and the task
    is completed rather than cancelled. -/
def attemptLoop (maxAttempts firstAttempt : Nat) (sessionId : Option String)
    (validationOutput : String) (cancelRequested : IO Bool)
    (runAttempt : Nat → String → Option String → IO Sandbox.LaunchResult)
    (validate : Nat → IO (Option (Bool × String)))
    (interactiveAgent : Bool := false)
    (onUsageLimit : Sandbox.LaunchResult → IO Unit := fun _ => pure ()) : IO LoopOutcome := do
  let mut out : LoopOutcome := { sessionId, lastAttempt := firstAttempt }
  let mut lastValidationOutput := validationOutput
  for attempt in List.range maxAttempts do
    -- Attempts a picked-up task had already finished are not replayed: what they decided is
    -- that there was a next attempt, and the output that one needs is passed in.
    if attempt < firstAttempt then continue
    -- Between the steps nothing is running, so a cancel that lands there — between validation and
    -- the next attempt — has nothing to kill, and must still keep the next attempt from starting.
    if ← cancelRequested then
      IO.println "  Task was cancelled; not starting another attempt."
      return { out with wasCancelled := true }
    out := { out with lastAttempt := attempt }
    let result ← runAttempt attempt lastValidationOutput out.sessionId
    IO.println s!"  Agent exited with code {result.exitCode}"
    out := { out with
      sessionId := result.sessionId.orElse fun _ => out.sessionId
      lastResultSubtype := result.resultSubtype }
    if interactiveAgent then
      return out
    if result.wasCancelled then
      IO.println "  Agent was cancelled."
      return { out with wasCancelled := true }
    if result.usageLimitHit then
      IO.println "  Agent hit usage limit."
      onUsageLimit result
      return { out with usageLimitHit := true }
    let some (valid, validationOutput) ← validate attempt
      | IO.println "  No validation script found, skipping validation."
        return out
    -- Cancelled while it ran, the script was killed, and what it said is no verdict. One that
    -- passed is: it ran to the end, whenever the cancel came.
    if !valid && (← cancelRequested) then
      IO.println "  Task was cancelled during validation."
      return { out with wasCancelled := true }
    lastValidationOutput := validationOutput
    if !validationOutput.isEmpty then
      IO.println s!"  Validation output:\n{validationOutput}"
    if valid then
      IO.println "  Validation passed."
      return out
    if attempt + 1 < maxAttempts then
      IO.println s!"  Validation failed, retrying ({attempt + 1}/{maxAttempts - 1})..."
    else
      IO.eprintln s!"  Validation still failing after {maxAttempts - 1} retries"
  return out

/-- Run a single IOTask: clone repo, start MCP server, run validation loop.
    Returns the task ID, the status the run ended in, and the typed output.

    With `reattach`, the task is one a previous daemon started and left running in an environment
    that outlives it (`Exec.Backend.reattach`): no record is made, no workspace prepared and no
    environment opened. The environment is opened *again*, the task's MCP server is brought back
    on the port and with the token its agent already holds, and the loop resumes at the attempt
    the task had recorded — replaying each step, whose runs it finds already going or already over
    (`stepRunId`). Anything that stops that from happening before the loop starts is thrown as
    `Exec.reattachFailed`, which the daemon answers the way it answers any task a restart
    interrupted. -/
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
  IO.println s!"=== Task {idx}: {repoLabel ioTask.repo} ({repr ioTask.mode}) ==="
  -- Record this run in the task store
  -- TODO: unify queue entry IDs and task IDs. Currently the queue entry gets
  -- one ID at enqueue time and the task gets a second ID here at run time,
  -- requiring the pre-claim retag in `updateClaimTaskId`. The fix is to
  -- pre-assign the task ID on the queue entry and pass it in instead of
  -- generating a new one, making `entry.taskId : Option String` redundant.
  -- A picked-up task is the run it was: same id, same record, already `running` — and the session
  -- id its agent announced, which the retries below resume.
  let (taskId, initialRecord) ← match reattach with
    | some r => pure (r.record.id, { r.record with status := .running })
    | none => do
      let taskId ← TaskStore.generateId
      let createdAt ← TaskStore.currentIso8601
      let initialRecord : TaskStore.TaskRecord := {
        id := taskId, createdAt
        repo := ioTask.repo, mode := ioTask.mode
        prompt := ioTask.prompt, goal := ioTask.goal, continuesFrom, series
        backend := ioTask.backend, model := ioTask.model, agent := ioTask.agent
        systemPrompt := ioTask.systemPrompt, budget := ioTask.budget
        priority := ioTask.priority
        projectId := ioTask.projectId
        issueId   := ioTask.issueId
        role      := ioTask.role
        identity  := ioTask.identity
        kleisToken    := ioTask.kleisToken
        kleisSpec     := ioTask.kleisSpec
        kleisRoleSpec := ioTask.kleisRoleSpec
        kleisNarrow   := ioTask.kleisNarrow
      }
      TaskStore.saveTask initialRecord
      pure (taskId, initialRecord)
  if reattach.isSome then
    IO.println s!"  Picking up task {taskId} where the previous daemon left it"
  onStart taskId
  -- If this task was pre-claimed (daemon wrote the claim with the queue-entry
  -- ID before we ran), retag the claim with the real generated taskId so that
  -- ownership checks in attach_pr / split_issue pass.
  if let some iid := ioTask.issueId then
    Project.updateClaimTaskId globalClaimManager iid taskId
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
        IO.eprintln s!"  Warning: task '{prevId}' not found, ignoring --continues"
        pure (none, none, false)
      | some prev =>
        let owner ← Queue.sessionOwner prevId
        pure (owner.map (·.2), owner.map (·.1), prev.status != .running)
  -- Diagnostic block: surface the context the agent is starting with so the
  -- daemon log shows project/issue/series/resume info without having to grep
  -- the per-task .log file. Kept compact: prompt is dumped verbatim, but the
  -- prepend-prompt is shown by name only (its body is loaded later).
  IO.println s!"  Task ID: {taskId}"
  match ioTask.projectId with
  | none     => pure ()
  | some pid =>
    match ← Project.loadProject pid with
    | some pr => IO.println s!"  Project: {pid.toString} ({pr.name})"
    | none    => IO.println s!"  Project: {pid.toString} (not found)"
  match ioTask.issueId, ioTask.projectId with
  | some iid, some pid =>
    match ← Project.loadIssue pid iid with
    | some i => IO.println s!"  Issue:   {iid.toString} ({i.title})"
    | none   => IO.println s!"  Issue:   {iid.toString} (not found)"
  | some iid, none => IO.println s!"  Issue:   {iid.toString}"
  | none,     _    => pure ()
  match continuesFrom, initialResume with
  | some prevId, some sid =>
      IO.println s!"  Resuming task {prevId} (session {sid})"
  | some prevId, none =>
      IO.println s!"  Resuming task {prevId} (no session id recorded)"
  | none,        _    => pure ()
  match series with
  | some s => IO.println s!"  Series:  {s}"
  | none   => pure ()
  match ioTask.prependPrompt with
  | some name => IO.println s!"  Prepend prompt: {name}"
  | none      => pure ()
  match ioTask.goal with
  | some g => IO.println s!"  Goal:    {g}"
  | none   => pure ()
  -- Resolved here, before a token is minted or a clone slot prepared, because a task naming an
  -- identity that is not configured has to fail rather than fall through to running as the
  -- instance — with orchestra's own tracker token and none of the memory the run was for
  -- (`Orchestra.Identity`). Failing early also keeps a misconfigured role from spending a slot.
  let identity : Option Identity.Identity ← match ioTask.identity with
    | none      => pure none
    | some name => some <$> Identity.requireIdentity name
  if let some idn := identity then
    IO.println s!"  Identity: {idn.name}"
  IO.println "  Prompt:"
  for line in ioTask.prompt.splitOn "\n" do
    IO.println s!"    {line}"
  -- 1. Create GitHub App token.
  --
  -- Which installation depends on what the task has to reach. One with a repository looks up the
  -- installation on its fork's owner; one without has no owner to look up, so it falls back to
  -- the configured `installation_id` and then to `default_organization` — the org orchestra
  -- already works in. A repository-independent task with neither runs with no GitHub credentials
  -- at all rather than refusing to start: its work may be entirely on the issue tracker, and
  -- failing over a token it would never use is the wrong trade.
  IO.println "  Creating GitHub App token..."
  -- A picked-up task tries a few times: its agent is already working in a pod, and a GitHub
  -- hiccup at this moment would otherwise send it back to be resumed from scratch.
  --
  -- A task with a repository whose owner has no installation is refused, unless it only reads: then
  -- it is checked out with the PAT, or anonymously, and runs with no token (`TaskGitHubAuth`).
  let mint : IO TaskGitHubAuth := do
    let jwt ← GitHub.createJWT appConfig.appId appConfig.privateKeyPath
    let installationId : Option Nat ← match appConfig.installationId with
      | some id => pure (some id)
      | none    =>
        match ioTask.repo with
        -- "Not installed" is an answer here, not an error: `TaskGitHubAuth.decide` says what it
        -- means for this task. A lookup that fails for any other reason still throws.
        | some repo => GitHub.getInstallationId? jwt repo.fork.owner
        | none      =>
          match appConfig.defaultOrganization with
          | some org => some <$> GitHub.getInstallationId jwt org
          | none     => pure none
    let installation ← match installationId with
      | some id => pure (some (id, ← GitHub.createInstallationToken jwt id))
      | none    => pure none
    let writes := TaskGitHubAuth.writes ioTask.readOnly ioTask.backend
    let pat := (ioTask.repo.map fun r => appConfig.patFor r.upstream).getD ""
    -- Asked only when there is no installation: it is what decides whether the fallback may spend
    -- the PAT on this repository. A client file that cannot be read vouches for nothing.
    let patVouched ← match installation, ioTask.repo with
      | none, some r => do
        let client ← match ioTask.apiClient with
          | some name => (try ApiClient.loadClient name catch _ => pure none)
          | none => pure none
        pure (TaskGitHubAuth.patVouchedFor appConfig r.upstream client)
      | _, _ => pure false
    match TaskGitHubAuth.decide (ioTask.repo.map (·.fork.owner)) writes pat installation
        (patVouched := patVouched) with
    | .ok auth => pure auth
    | .error e => throw (.userError e)
  let auth ← if reattach.isNone then mint else do
    let mut result : Option TaskGitHubAuth := none
    let mut lastErr : Option IO.Error := none
    for attempt in [0:4] do
      if attempt > 0 then IO.sleep (UInt32.ofNat (attempt * 5000))
      try
        result := some (← mint)
        break
      catch e =>
        lastErr := some e
        IO.eprintln s!"  Could not mint the task's GitHub token (attempt {attempt + 1}/4): {e}"
    match result, lastErr with
    | some r, _ => pure r
    | none, some e => throw e
    | none, none => throw (IO.userError "could not mint the task's GitHub token")
  let installationId := auth.installationId
  -- What the run is given: the agent, the merger, the MCP server. Never the fallback's PAT, which
  -- is `fetchToken` and goes only to the daemon's own git while the workspace is prepared below.
  let token := auth.appToken
  let fetchToken := auth.fetchToken
  -- Deliberately no `GitHub.setupGhAuth` here. That writes the token to
  -- `~/.config/gh/hosts.yml`, which every concurrently running task shares, so under
  -- `--parallel > 1` the last task to authenticate supplies the credentials for all of them.
  -- The token is threaded explicitly instead: into `git`/`gh` through `Repo`, and into the
  -- sandbox through `Sandbox.launchAgent`'s `GH_TOKEN`.
  if let some note := auth.fallback then
    IO.println s!"  {note}"
  else if token.isEmpty then
    IO.println "  No GitHub App installation for this task; running without a token"
  else
    IO.println "  Token ready"
  -- Triage: add/remove labels on an issue or PR. Purely a GitHub API call, so it runs before
  -- any repository work — it needs no checkout, and provisioning a clone slot for it would
  -- mean a full `git clone` plus fetch to change a label.
  if ioTask.backend == some "triage" then
    runTriage appConfig ioTask initialRecord
    return ((taskId, ← finalStatusOf taskId), none, none)
  -- Checked before anything is provisioned: the merger needs a checkout of the pull request's
  -- own repository, so a repository-independent one cannot be served by the scratch workspace
  -- below and should say so rather than have one created for it.
  if ioTask.backend == some "merger" && ioTask.repo.isNone then
    throw (.userError "merger task has no repository; it merges a pull request on one")
  -- The execution backend, resolved before the workspace because it decides what kind of workspace
  -- to prepare: one that keeps each task's workspace itself (`Backend.persistentWorkspaces`) needs
  -- a fresh checkout per task to fill a new one from, not a pooled slot whose tree it would never
  -- use. Checked (`Backend.preflight`) while resolving, so a missing `landrun` or `kubectl` is one
  -- line naming the task rather than every attempt failing as `could not execute external process`.
  let execBackend ← match ← Exec.resolve appConfig.execution with
    | .ok b => pure b
    | .error e =>
      -- Recorded and then thrown, rather than returned as a failed status: this is a setup
      -- failure like a clone that cannot be created or a token that cannot be minted, and those
      -- all leave through the same door. The queue daemon's handler is what releases the issue
      -- claim this task is holding, and a task that returned normally would keep it.
      -- Not for a picked-up task, which falls back to being resumed and must stay `running` until
      -- the daemon has decided that (`Daemon.run`).
      if reattach.isNone then TaskStore.saveTask { initialRecord with status := .failed }
      throw (IO.userError s!"cannot run the agent: {e}")
  -- Such a backend gets a checkout per task, made for this task and removed after it, and no slot
  -- is ever prepared. The merger is the one task on it that keeps nothing: it validates a pull
  -- request on that checkout and is done, so its session gets no volume (`persistent`).
  let taskCheckout := execBackend.persistentWorkspaces
  let persistent := taskCheckout && ioTask.backend != some "merger"
  -- 2. Prepare the workspace: the task slot, or the shared repo clone when running outside the
  -- queue — and for a repository-independent task, an empty scratch directory in place of either.
  -- On a backend that keeps workspaces, a checkout of its own for this task instead.
  -- A checkout names a commit of the task's repository; with none there is nothing to name.
  if ioTask.checkout.isSome && ioTask.repo.isNone then
    throw (.userError "the task asks for a checkout but works on no repository")
  let checkout := ioTask.checkout
  -- The same refusal a checkout met when it was queued (`ExecutionConfig.checkoutRefusal?`), for
  -- one queued some other way — a task file run directly, an entry written before the rule.
  if let some e := appConfig.execution.checkoutRefusal? checkout ioTask.backend then
    throw (.userError s!"refusing to run: {e}")
  -- Allowed on a backend that runs the repository's scripts on this machine only because the
  -- operator said so; said again on every such task, because what it accepts is code from
  -- whoever named the commit running outside the sandbox.
  if checkout.isSome && appConfig.execution.scriptsRunOnHost then
    IO.eprintln s!"  WARNING: {taskId} is checked out at a commit someone named, and its hooks \
run in that commit's tree on this machine, outside any sandbox \
(execution.allow_checkout_hooks_on_host). Whatever the commit's lakefile, package scripts or \
toolchain file say runs as the daemon's user."
  -- Where every task's configuration and hooks are read from: the upstream default branch's
  -- `.orchestra/`, copied by the daemon before any agent runs (`Repo.prepareScripts`, or
  -- `Repo.prepareCheckout` for a checkout task), never the tree's — which is the agent's to write,
  -- or for a checkout task the named commit's. A task with no repository has none.
  let configRoot : Option System.FilePath ← ioTask.repo.mapM (Repo.checkoutConfigPath ·.fork taskId)
  let repoPath ← if let some r := reattach then do
      -- The checkout the task was opened on is still on this machine (a task keeps its per-task
      -- checkout until it ends, and the startup sweep leaves a day's worth alone); it is what the
      -- repository's configuration and scripts are read from. Gone is a task that cannot be
      -- carried on here.
      let p := System.FilePath.mk r.state.repoPath
      unless ← p.pathExists do
        throw (Exec.reattachFailed s!"its checkout {p} is gone")
      -- Its hooks are read from the configuration copy, and there is nothing else to read them
      -- from: the tree is the agent's.
      if let some c := configRoot then
        unless ← c.pathExists do
          throw (Exec.reattachFailed s!"its configuration copy {c} is gone")
      pure p
    else match ioTask.repo with
    | some repo =>
      -- A task that names a commit is never prepared in a slot, nor in the cache clone outside the
      -- queue: a tree of its own, built from a repository only the daemon touches
      -- (`Repo.prepareCheckout` says why). The same for every backend and for `orchestra run`.
      if let some c := checkout then do
        -- A continuation on a backend that keeps workspaces gets its predecessor's workspace back
        -- (a task volume, or the task fails: tasks never set `continuationOptional`), tree and all;
        -- a tree built here would never be used. The source is still fetched — the commit checked
        -- and the configuration copied — since the hooks are read from that copy either way.
        let reused := persistent && continuesFrom.isSome
        let (tree, _) ← Repo.prepareCheckout repo.fork repo.upstream taskId c
          (token := some fetchToken)
          (buildTree := !reused)
        pure tree
      else do
        let p ← if taskCheckout then
            Repo.ensureTaskCheckout repo.fork repo.upstream taskId (token := some fetchToken)
          else match slotOverride with
            | some assign => do
              IO.println s!"Preparing slot {assign.slot} for {repo.fork}..."
              let p ← Repo.ensureSlot repo.fork repo.upstream assign (token := some fetchToken)
              IO.println s!"  Slot at {p}"
              pure p
            | none => do
              IO.println s!"Cloning/updating {repo.fork}..."
              let p ← Repo.ensureCloned repo.fork repo.upstream interactive
                (token := some fetchToken)
              IO.println s!"  Repo at {p}"
              pure p
        -- Now, while no agent is running in the tree: from here on it is the agent's.
        try discard <| Repo.prepareScripts repo.fork repo.upstream taskId p
              (token := some fetchToken)
        catch e => do
          if taskCheckout then Repo.removeTaskDir p
          throw e
        pure p
    | none =>
      if taskCheckout then Repo.ensureTaskWorkspace taskId
      else match slotOverride with
        | some assign => do
          IO.println s!"Preparing workspace slot {assign.slot} (no repository)..."
          let p ← Repo.ensureWorkspace assign
          IO.println s!"  Workspace at {p}"
          pure p
        | none => do
          IO.println "Preparing the scratch workspace (no repository)..."
          -- `continuesFrom` rather than nothing: outside the queue there is no slot record to look
          -- a predecessor's workspace up by, but there is only one workspace, and the task this run
          -- continues is exactly the occupant its files would be under. Without it every
          -- `orchestra continue` on a repository-independent task would restore the conversation
          -- onto a directory that had just been emptied.
          let p ← Repo.ensureAdhocWorkspace (occupant := some taskId) (resumeFrom := continuesFrom)
          IO.println s!"  Workspace at {p}"
          pure p
  -- No build output carried in or out of an isolated checkout (`seedDir` below): what a seed holds
  -- was built from later commits, and what this task built from its commit is no one else's.
  let isolated := (checkout.map (·.isolate)).getD false
  -- An isolated task's agent gets a scratch directory of its own instead of `/tmp`, on a backend
  -- that runs it on this machine: `/tmp` is shared with every other task and what they leave in
  -- it. A pod's `/tmp` is the pod's own already.
  let tmpDir : Option System.FilePath ← match isolated, ioTask.repo with
    | true, some repo =>
      if appConfig.execution.scriptsRunOnHost then do
        let p ← Repo.checkoutTmpPath repo.fork taskId
        IO.FS.createDirAll p
        pure (some p)
      else pure none
    | _, _ => pure none
  -- A per-task checkout is this task's alone, and goes when the task does — however it ends, and
  -- for a picked-up task too. A checkout task's tree, source and configuration copy likewise. A
  -- continuation of a checkout task gets a fresh tree at the same commit: the conversation is
  -- resumed, the tree is not (`README.md`, "checking out a commit").
  let removeTaskCheckout : IO Unit := do
    match checkout, ioTask.repo with
    | some _, some repo => Repo.removeCheckoutDirs repo.fork taskId
    | _, _ =>
      if let some c := configRoot then Repo.removeTaskDir c
      if taskCheckout then Repo.removeTaskDir repoPath
  -- Every step between here and the session that can throw goes through this, so a task that fails
  -- in setup takes its checkout with it rather than leaving it for the startup sweep.
  let guardCheckout : ∀ {α : Type}, IO α → IO α := fun act => do
    try act catch e => do removeTaskCheckout; throw e
  -- 3. Open the environment this task runs in.
  --
  -- One session for the whole task, not one per agent launch, because a task is not one command:
  -- `init.sh`, `before.sh`, the agent, `validation.sh`, the agent again if that failed, and
  -- `after.sh` all have to happen in one place, on one copy of the workspace. For landrun that is
  -- this machine and opening it costs nothing; for a backend that runs the agent elsewhere it is
  -- what makes validation answer a question about the tree the agent actually worked on.
  --
  -- The backend was resolved before the workspace (see there); the session is opened on it here,
  -- before the merger, which validates a pull request and so needs the same environment for the
  -- same reason.
  -- Where the MCP server has to listen for this backend's agents, on which ports, and the secret
  -- they present. Loopback, any port and no secret unless the agent runs off this machine.
  -- A picked-up task keeps the token its agent already holds: the agent's relay presents it on
  -- every reconnection (`McpEndpoint.relayScript`), and a fresh one would be refused.
  let (mcpBind, mcpPorts, mcpToken) ← do
    let (bind, ports, minted) ← guardCheckout (Exec.mcpBinding execBackend)
    pure (bind, ports, match reattach with
      | some r => r.state.mcpToken
      | none => minted)
  -- Merger: checkout the PR branch, run validation, then merge. Shares auth + workspace setup
  -- with all other backends but skips the MCP server and the agent — and opens its own
  -- environment for the validation script, once the branch it is merging is checked out.
  -- The repository's scripts are read from the daemon's copy, which a backend that runs them
  -- elsewhere has to carry there. Only where the hooks run somewhere else: on this machine they
  -- read it in place, and the agent has no business seeing it.
  let scriptGrants : Array Exec.PathGrant :=
    if appConfig.execution.scriptsRunOnHost then #[] else
      (configRoot.map fun p =>
        ({ path := p.toString, access := .rox, from_ := .orchestra } : Exec.PathGrant)).toArray
  if ioTask.backend == some "merger" then
    try runMerger execBackend token ioTask repoPath initialRecord identity configRoot scriptGrants
    finally removeTaskCheckout
    return ((taskId, ← finalStatusOf taskId), none, none)
  -- What the session is opened with. The grants are the same ones the agent's own launch will be
  -- built from (`Sandbox.grantsFor`): a backend running the agent elsewhere reads them to know
  -- what to carry there — the workspace, the plugin directories, the memories — and one running
  -- it here ignores them and builds its ruleset per launch.
  let pluginDirs ← guardCheckout (defaultPluginDirs appConfig)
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
  let identityMemoryDir : Option String ← match identity with
    | none     => pure none
    | some idn => pure (some (← guardCheckout (Identity.ensureMemoryDir idn.name)).toString)
  let memoryDirs := sharedMemoryDirs ++ identityMemoryDir.toArray
  -- Read before the environment is opened, because one of the things it says is which environment
  -- to open: what a task needs installed is a property of the repository, and the repository is
  -- where that is written down.
  let repoConfig ← guardCheckout (RepoConfig.loadRepoConfig configRoot)
  -- Where build output carried between task chains lives for this repository, on a backend that
  -- keeps workspaces. See `Exec.SessionSpec.seedDir`.
  let seedDir ← if persistent && !isolated then
      guardCheckout (ioTask.repo.mapM (Repo.seedPath ·.fork))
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
    IO.eprintln s!"  Deprecation warning: the 'mode' field is deprecated. \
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
  -- Every level's narrowing, applied together: the task's own (which already carries its role's,
  -- its listener action's and the task that queued it), and its identity's.
  let kleisNarrow :=
    (ioTask.kleisNarrow ++ (identity.map (·.kleisNarrow)).getD []).eraseDups
  let kleisLevels : Kleis.SourceLevels := {
    taskToken := ioTask.kleisToken, taskSpec := ioTask.kleisSpec
    identitySpec := identity.bind (·.kleisSpec)
    identityToken := (identity.bind (·.kleisToken)).isSome
    roleSpec := ioTask.kleisRoleSpec }
  -- The task's kleis token, once it has one, so every way out below can revoke it however the
  -- task ends. A token left live after its task would go on being able to do what the task could.
  let kleisRef ← IO.mkRef (none : Option Kleis.Minted)
  let revokeKleis : IO Unit := do
    if let (some kc, some minted) := (appConfig.kleis, ← kleisRef.modifyGet fun m => (m, none)) then
      try Kleis.revoke kc minted catch e =>
        IO.eprintln s!"  Warning: could not revoke the task's kleis token: {e}"
  -- With a source, the token is derived before the session is opened, and its setup fetched: the
  -- CA bundle the setup names is one of the paths the session opens with, which a backend running
  -- the agent elsewhere carries there itself (`Kleis.bundleGrant`). Without one — the legacy path —
  -- the bundle is kleis's own CA, and the token is minted once the session is up, as it always was.
  let kleisPrepared : Option Kleis.Prepared ← (try
      -- A task picked up from a previous daemon keeps the token its agent is already running
      -- with (`RunState`): a new one would not reach a process started before it.
      let p? ← if (reattach.bind (·.state.kleis)).isSome then pure none
        else (Kleis.prepareFor appConfig.kleis kleisLevels (identity.bind (·.kleisToken)) facts
          kleisNarrow)
      if let some p := p? then
        kleisRef.set (some p.minted)
        IO.println s!"  kleis token derived from {p.choice.describe} \
(revocation id {p.minted.revocationId.take 16})"
      pure p?
    catch e => do removeTaskCheckout; throw e)
  let kleisBundle ← (try
      match appConfig.kleis, kleisPrepared with
      | some kc, some p => some <$> Kleis.setupBundle kc p.setup
      | some kc, none   => some <$> Kleis.caBundle kc
      | none, _         => pure none
    catch e => do revokeKleis; removeTaskCheckout; throw e)
  let sessionSpec : Exec.SessionSpec := {
    workdir := repoPath
    taskId  := if persistent then some taskId else none
    continuesFrom := if persistent then continuesFrom else none
    -- Over is read from the predecessor's record (`TaskStore`): a run that landed, or one the
    -- startup sweep found killed and whose pods `Backend.reclaim` removed, will not start a pod
    -- now. True for the daemon's restart resumes and for any other continuation of such a run —
    -- a series follow-up queued before the restart included.
    predecessorDead := persistent && predecessorOver
    -- When the conversation comes from further back than the predecessor, the workspace may be
    -- labelled only with that earlier run's id (`SessionSpec.workspaceFallback`).
    workspaceFallback := if persistent && predecessorOver && sessionOwnerId != continuesFrom
      then sessionOwnerId else none
    seedDir
    cancelled := match cancelToken with
      | some t => t.isCancelled
      | none   => pure false
    grants  := Sandbox.grantsFor (agentDefOfBackend ioTask.backend).sandboxPaths
                 appConfig.additionalSandboxPaths repoPath ioTask.readOnly pluginDirs memoryDirs
                 ((tmpDir.map (·.toString)).getD "/tmp")
                 ++ (kleisBundle.map Kleis.bundleGrant).toArray
                 ++ scriptGrants
    label   := taskId
    -- The upstream, not the fork: what a repository runs in is a property of the project, and an
    -- operator writing `execution.options.images` writes down the name the project is known by.
    -- The fork is per-bot and appears nowhere a person would think to configure. Keyed the same
    -- way as `resolveMemoryDirs` just above, and as `runMerger`.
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
  let openIt : IO Exec.Session := do
    match reattach with
    | none => execBackend.openSession sessionSpec
    | some r =>
      let some reopen := execBackend.reattach
        | throw (Exec.reattachFailed s!"the '{execBackend.name}' backend cannot reopen an \
environment")
      try reopen r.state.session sessionSpec
      catch e => throw (Exec.reattachFailed s!"{e}")
  let session ← (try openIt catch e => do revokeKleis; removeTaskCheckout; throw e)
  IO.println s!"  Running in: {session.id}"
  -- The MCP server has to come down however the task ends, not only when it ends well. It holds a
  -- listening socket with the PAT's authority behind it and — off loopback — one port out of
  -- `mcp_ports`, a range sized to the queue's parallelism. Leaking it on a throw leaks both for
  -- the daemon's lifetime, and enough failed tasks would leave no port for any later one.
  let shutdownRef ← IO.mkRef (none : Option (IO Unit))
  let shutdownOnce : IO Unit := do
    match ← shutdownRef.modifyGet fun s => (s, none) with
    | some stop => stop
    | none      => pure ()
  -- The environment, closed once: at the end of a task that got there (7b, below), or by the
  -- `finally` for one that did not.
  let closedRef ← IO.mkRef false
  let closeOnce : IO Unit := do
    unless ← closedRef.modifyGet fun c => (c, true) do session.close
  try
    -- A task that continues another one is asking the agent to pick up a conversation it had
    -- before, and that conversation is a file the agent CLI wrote where it was running. An
    -- environment that is new each task and takes its home with it does not have it, and running
    -- anyway would answer a follow-up prompt — "now also handle the timeout case" — with a model
    -- that has never seen what came before. Better to stop and say which knob keeps it.
    if initialResume.isSome && !session.carriesAgentState then
      let what := match series with
        | some name => s!"this task continues series '{name}' ({continuesFrom.getD "?"})"
        | none      => s!"this task continues {continuesFrom.getD "another task"}"
      TaskStore.saveTask { initialRecord with status := .failed }
      throw (IO.userError s!"{what}, whose conversation the agent left in an environment that no \
longer exists ({session.id} is new for every task). Enable per-task workspaces for this \
execution backend — execution.options.task_volumes for kubernetes — or queue the work as a task \
of its own.")
    -- 4. Start MCP server (runs in this process, outside the sandbox)
    -- With kleis the agent reaches the world itself, through the proxy. A derived token's setup
    -- files go into the session's home now that there is one; the legacy token is minted here.
    let kleisLaunch : Option Kleis.Launch ← match appConfig.kleis, kleisPrepared, kleisBundle with
      | some kc, some p, some bundle => do
        let fileGrants ← Kleis.installFiles session p.setup.files
        pure (some (Kleis.launchDerived kc p bundle fileGrants))
      | some kc, none, some bundle => do
        -- A picked-up task goes on with the token its agent's proxy settings already carry
        -- (derived or minted by the daemon before); it is revoked when the task ends.
        let minted ← match reattach.bind (·.state.kleis) with
          | some k => pure { token := k.token, revocationId := k.revocationId
                             expires := k.expires : Kleis.Minted }
          | none => do
            let m ← Kleis.mint kc facts
            IO.println s!"  kleis token minted (revocation id {m.revocationId.take 16})"
            pure m
        kleisRef.set (some minted)
        pure (some (Kleis.launch kc minted bundle))
      | _, _, _ => pure none
    -- What a task this one queues carries as its own source: the same, by name or reference.
    let (inheritedSpec, inheritedToken) :=
      (kleisPrepared.map (·.choice.inherited)).getD (none, none)
    let inputJson := some (ResultType.valueToJson i input)
    let outputRef ← IO.mkRef (none : Option Lean.Json)
    let serverState : Server.State := {
      repo := ioTask.repo
      allowedTools
      appId := appConfig.appId
      privateKeyPath := appConfig.privateKeyPath
      installationId
      -- Resolved once, here, because the server serves one task and the task one repository. A
      -- repository-independent task falls back to `github.pat`, which no tool it is granted can
      -- spend: `withoutRepoScopedTools` above has already withheld every one that takes a PAT.
      --
      -- And none at all for a task checked out without an App installation (`serverPat`).
      pat := auth.serverPat (ioTask.repo.map (fun r => appConfig.patFor r.upstream)
        |>.getD appConfig.pat)
      inputType := i
      outputType := o
      inputJson
      outputRef := some outputRef
      issueNumber := ioTask.issueNumber
      claimManager := some globalClaimManager
      taskId := some taskId
      agentBackend := ioTask.backend.getD "claude"
      series
      projectId := ioTask.projectId
      issueId   := ioTask.issueId
      enqueueMerger   := some fun pid iid pr =>
        withApp appConfig.appId appConfig.privateKeyPath (enqueueMergerImpl pid iid pr)
      enqueueReviewer := some enqueueReviewerImpl
      spawnPolicy  := ioTask.spawnPolicy
      -- What makes the issue tools write as this identity rather than as the instance. Resolved
      -- above; the server holds the record so every tool call it serves reaches taxis the same way.
      identity
      -- What an omitted field in a `queue_task` call inherits. `allowedTools` rather than the
      -- task's raw `tools`: it is the list the server actually granted, after the repository-scoped
      -- ones were withheld from a repository-independent task, so a queued task cannot inherit a
      -- tool this one was refused.
      spawnContext := { backend := ioTask.backend
                      , model   := ioTask.model
                      , repo    := ioTask.repo.map (·.upstream)
                      , tools   := allowedTools
                      , readOnly := ioTask.readOnly
                      , projectId := ioTask.projectId
                      , identity := ioTask.identity
                      , kleisSpec := inheritedSpec, kleisToken := inheritedToken
                      , kleisNarrow
                      -- A follow-up of the same kind of work needs the same tools.
                      , executionImage := ioTask.executionImage }
      enqueueTask  := some (enqueueTaskImpl appConfig)
      scopeRoot    := ioTask.scopeRoot
      prLabels  := ioTask.prLabels
      defaultOrganization := appConfig.defaultOrganization
      authToken := mcpToken
      kleis := appConfig.kleis
    }
    -- A picked-up task's server comes back on the port its agent's relay is dialling, which was set
    -- aside for it at startup (`Server.reservePorts`) so no new task could take it meanwhile.
    let exactPort := reattach.map fun r => UInt16.ofNat r.state.mcpPort
    let (port, shutdown) ← try
        Server.start serverState (bindHost := mcpBind) (portRange := mcpPorts) (exactPort := exactPort)
      catch e =>
        if reattach.isSome then throw (Exec.reattachFailed s!"{e}") else throw e
      finally
        if let some p := exactPort then Server.releasePort p
    shutdownRef.set (some shutdown)
    IO.println s!"  MCP server on port {port}"
    -- From here a picked-up task is a running task like any other (`Reattach.started`).
    if let some r := reattach then r.started.set true
    -- Resolved once, before the first attempt, rather than per attempt: the retries below
    -- `--resume` the same conversation, and moving that conversation to a different account
    -- part-way through would hand the agent a session the new account has never seen.
    -- Marked at the point the choice is made, not here: a caller that resolved for us (the queue
    -- daemon, under its claim lock) already recorded it, and re-stamping would make two accounts
    -- look equally recently used when only one of them ran. A picked-up task keeps the account it
    -- was running on, for the same reason.
    let authLabel ← match reattach.bind (·.state.authLabel), preresolvedAuth with
      | some l, _ => pure (some l)
      | none, some l => pure (some l)
      | none, none => do
        let label ← selectAuthSource appConfig ioTask
        if let some l := label then Usage.markUsed (ioTask.backend.getD "claude") l
        pure label
    -- Where the task is, on record before each step starts (`Orchestra.RunState`), for a daemon
    -- that has to carry it on after a restart. Only for an environment that can be reopened
    -- (`Session.snapshot`) and only when the daemon is configured to; a record that cannot be
    -- written makes the task one that is not handed over — it drains, as every task used to.
    let canHandOver := session.snapshot.isSome && appConfig.queue.reattachAfterRestart && handOverable
    let recordStep (phase : RunState.Phase) (attempt : Nat) : IO Unit := do
      let some snap := session.snapshot | return
      unless canHandOver do return
      try
        RunState.save taskId {
          phase, attempt, backend := execBackend.name, session := snap
          repoPath := repoPath.toString, mcpPort := port.toNat, mcpToken
          kleis := (← kleisRef.get).map fun m =>
            { token := m.token, revocationId := m.revocationId, expires := m.expires }
          authLabel }
        Exec.enterReattachable taskId
      catch e =>
        IO.eprintln s!"  Warning: could not record where task {taskId} is ({e}); it will not be \
handed to the next daemon"
        Exec.leaveReattachable taskId
    let maxAttempts := repoConfig.validation.maxRetries + 1
    -- The attempt the loop starts at: the first, or the one a picked-up task had reached.
    let firstAttempt := match reattach with
      | some r => match r.state.phase with
        | .init => 0
        | _ => resumeAttempt r.state.attempt maxAttempts
      | none => 0
    -- 5. Run the init hook, in the session — that is where the agent will work, and where
    -- `init.sh` installs the toolchain `validation.sh` later needs. The repository's config was read
    -- before the session was opened, since it says which environment to open. A picked-up task
    -- that had got past it does not run it again.
    if reattach.all (·.state.phase == .init) then
      recordStep .init 0
      RepoConfig.runInitIfNeeded session repoPath configRoot (runId := some (stepRunId "init"))
    -- 6. Validation loop: before.sh → agent → validation.sh, retry on failure
    let baseSystemPrompt ← loadSystemPrompt ioTask.systemPrompt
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
        | some p => some (Kleis.cardPrompt p.card)
        | none   => kleisFacts.map Kleis.systemPrompt ].filterMap id
    let systemPrompt :=
      if promptSections.isEmpty then none else some (String.intercalate "\n\n" promptSections)
    -- 6b. Load prepend prompt and apply to task prompt
    let prependPrompt ← loadPrependPrompt ioTask.prependPrompt
    let baseTaskPrompt :=
      match prependPrompt with
      | none    => ioTask.prompt
      | some pp => pp ++ "\n\n" ++ ioTask.prompt
    -- A picked-up task's conversation is the one its record names: a retry that has not started
    -- yet resumes it.
    let initialSession : Option String := initialRecord.sessionId.filter fun _ => reattach.isSome
    -- Asked between the steps of the loop, as well as by the runs themselves (`attemptLoop`).
    let cancelRequested : IO Bool := match cancelToken with
      | some t => return (← t.getCancellationReason) == some .cancel
      | none   => pure false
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
    -- launch has said what it was (`onSecrets`), and the configured ones throughout.
    let runSecrets ← IO.mkRef (Redact.runSecrets token mcpToken
      ((kleisLaunch.map (·.env)).getD #[]) ++ Redact.configSecrets appConfig)
    let runAttempt (attempt : Nat) (lastValidationOutput : String) (sessionId : Option String) :
        IO Sandbox.LaunchResult := do
      recordStep .attempt attempt
      RepoConfig.runHook session repoPath configRoot "before.sh"
        (runId := some (stepRunId "before" (some attempt)))
      let prompt :=
        if attempt == 0 then baseTaskPrompt
        else repoConfig.validation.retryPrompt.replace "{{validation_output}}" lastValidationOutput
      let resume := if attempt == 0 then initialResume else sessionId
      IO.println s!"  Launching agent (attempt {attempt + 1}/{maxAttempts})..."
      let apiKeyEnv ← resolveAuthEnv appConfig agentDef backendName authLabel
      let extraPorts := backendConfig.map (·.extraPorts) |>.getD #[]
      let debugLogFile : Option System.FilePath ←
        if debug then
          let suffix := if attempt == 0 then "" else s!".retry{attempt}"
          pure (some ((← TaskStore.tasksDir) / s!"{taskId}{suffix}.debug.jsonl"))
        else pure none
      let taskLogFile : Option System.FilePath ← do
        let suffix := if attempt == 0 then "" else s!".retry{attempt}"
        pure (some ((← Dirs.dataBase) / "logs" / repoLogDir ioTask.repo / s!"{taskId}{suffix}.log"))
      Sandbox.launchAgent agentDef repoPath prompt port token
        (debug := debug) (pluginDirs := pluginDirs) (memoryDirs := memoryDirs)
        (subAgent := ioTask.agent) (model := ioTask.model) (systemPrompt := systemPrompt)
        (resume := resume) (budget := ioTask.budget.getD 4.0) (cancelToken := cancelToken)
        (extraEnv := apiKeyEnv ++ (tmpDir.map fun p => ("TMPDIR", some p.toString)).toArray)
        (tmpDir := (tmpDir.map (·.toString)).getD "/tmp")
        (debugLogFile := debugLogFile) (logFile := taskLogFile)
        (readOnly := ioTask.readOnly) (extraPorts := extraPorts)
        (additionalPaths := appConfig.additionalSandboxPaths)
        (interactiveAgent := interactiveAgent) (goal := ioTask.goal) (session := session)
        (mcpToken := mcpToken) (kleis := kleisLaunch)
        (thinkingDisplay := backendConfig.bind (·.thinkingDisplay))
        (attribution := appConfig.attribution.render backendName ioTask.model taskId)
        (runId := some (stepRunId "agent" (some attempt)))
        (onSecrets := fun ss => runSecrets.modify fun old => (ss ++ old).eraseDups)
        -- Written while the run is still `running`, as soon as the agent names its conversation.
        -- The save after the loop is the one that normally lands it, but a task whose daemon is
        -- killed mid-run never reaches that save, and a record with no session id is one that
        -- `orchestra queue retry` and the daemon's restart resume (`Queue.resumeEntryFor`) can
        -- only start over from a clean checkout. Status stays `running`: only the end of the run
        -- knows the verdict, and the startup sweep turns a stranded `running` into `unfinished`.
        (onSessionId := fun sid =>
          TaskStore.saveTask { initialRecord with sessionId := some sid, status := .running })
    let validate (attempt : Nat) : IO (Option (Bool × String)) := do
      if !(← RepoConfig.hasValidationScript configRoot) then return none
      IO.println "  Running validation script..."
      let (passed, output) ← RepoConfig.runValidation session repoPath configRoot
        (runId := some (stepRunId "validate" (some attempt))) (cancel := cancelToken)
      -- Next to the attempt's log, for whoever follows the run (`TaskLog`): what the validation
      -- said is otherwise only in the retry prompt and the daemon's console.
      try TaskLog.writeValidation ioTask.repo taskId attempt passed output (← runSecrets.get)
      catch e => IO.eprintln s!"  Warning: could not record the validation result: {e}"
      return some (passed, output)

    let outcome ← attemptLoop maxAttempts firstAttempt initialSession replayedValidationOutput
      cancelRequested runAttempt validate (interactiveAgent := interactiveAgent)
      (onUsageLimit := fun result => do
        -- Record against the source that actually ran, before anything else can be dispatched to
        -- it. The reset time comes from the agent's own `rate_limit_event` when it emitted one;
        -- otherwise `markLimited` falls back to the last poll, then to a default backoff.
        if let some label := authLabel then
          Usage.markLimited backendName label ioTask.model "agent reported a usage limit"
            (resetHint := result.rateLimitReset))
    let sessionId := outcome.sessionId
    let lastAttempt := outcome.lastAttempt
    -- 7. Run after hook and shut down MCP server
    recordStep .after lastAttempt
    RepoConfig.runHook session repoPath configRoot "after.sh" (runId := some (stepRunId "after"))
    -- Here as well as in the `finally`, so the agent's tool endpoint is gone before the task's
    -- bookkeeping runs rather than merely by the time the task is over. `shutdownOnce` is what
    -- makes saying it twice safe.
    shutdownOnce
    -- 7b. Close the environment before the verdict is written, not after: until the pod is gone
    -- the task can still be handed to the next daemon (which closes it again, and writes the
    -- verdict itself), and the verdict is what tells it the task is over. `closeOnce` is the same
    -- close the `finally` would make.
    recordStep .closing lastAttempt
    -- A close that fails is logged and the task goes on to its verdict, as it did when the close
    -- was only in the `finally`: the claim on the issue is released and the status written either
    -- way.
    try closeOnce catch e =>
      IO.eprintln s!"  Warning: closing the task's environment failed: {e}"
    -- 8. Persist final task state. Decided by the loop alone: a cancel that arrives from here on,
    -- while `after.sh` runs or the environment closes, finds the work already done and changes
    -- nothing (`LoopOutcome.status`).
    let finalStatus := outcome.status
    -- A run that got all the way through is proof the source is usable *for the model it ran*,
    -- which retires the blocks that covered that model and leaves the rest standing.
    if finalStatus matches .completed then
      if let some label := authLabel then
        Usage.markOk (ioTask.backend.getD "claude") label ioTask.model
    TaskStore.saveTask { initialRecord with sessionId, status := finalStatus }
    -- Release the orchestra-issue claim on terminal status. A worker that succeeded and attached a
    -- PR leaves the issue awaiting review, so only drop the lock (forceRelease) and leave its
    -- status alone; anything else hands the issue back to the open pool for another worker.
    let releaseIssue (iid : Taxis.IssueId) : IO Unit := do
      match ← Project.findIssue iid with
      | none => pure ()
      | some (project, issue) =>
        let now ← TaskStore.currentIso8601
        let succeeded := finalStatus matches .completed
        if succeeded && !issue.attachedPRs.isEmpty then
          let _ ← Project.forceRelease globalClaimManager iid
        else
          let _ ← Project.release globalClaimManager project.id iid .open now
    match ioTask.projectId, ioTask.issueId with
    | some _pid, some iid => releaseIssue iid
    | some pid, none =>
      -- An unbound role (`always` trigger) was handed no issue to release, but it may have claimed
      -- any number of them itself via `claim_issue`. Those claims carry this task's id, and the
      -- branch above — the only thing that normally releases a claim at task end — never fires for
      -- them, so without this sweep they would stay `.claimed` for good. One `GET /issues/:id` per
      -- issue in the project (`loadClaims`), paid once at teardown of an unbound task only.
      for (iid, claim) in ← Project.loadClaims pid do
        if claim.taskId == taskId then releaseIssue iid
    | none, _ => pure ()
    if let some seriesName := series then
      TaskStore.updateSeriesPointer seriesName taskId
    IO.println s!"=== Task {idx} done ===\n"
    let outputJson ← outputRef.get
    let typedOutput : Option o.Type ← do
      match outputJson with
      | none => pure none
      | some j =>
        match ResultType.valueFromJson o j with
        | .ok v    => pure (some v)
        | .error e =>
          IO.eprintln s!"  Warning: failed to parse task output: {e}"
          pure none
    return ((taskId, finalStatus), typedOutput, outputJson)
  finally
    -- Both released however the task ended, including by exception. The shutdown is guarded so
    -- that a listener that refuses to come down cannot also cost us the session close, which is
    -- the half that brings the agent's work back.
    try shutdownOnce catch e =>
      IO.eprintln s!"  Warning: could not shut down the MCP server: {e}"
    -- Closed however the task ended, including by exception: for a backend that holds a pod and a
    -- copy of the workspace, this is what brings the work back and stops paying for it. Before the
    -- kleis token is revoked, not after: until the pod is gone the task may yet be handed to the
    -- next daemon (`SessionSpec.beforeRelease`), whose agent goes on using that token.
    try closeOnce finally
      -- However the close went, the task is past the point another daemon could pick it up, and
      -- nothing is left on record for one to try.
      Exec.leaveReattachable taskId
      try RunState.delete taskId catch _ => pure ()
      if let (some kc, some minted) := (appConfig.kleis, ← kleisRef.get) then
        try Kleis.revoke kc minted catch e =>
          IO.eprintln s!"  Warning: could not revoke the task's kleis token: {e}"
      removeTaskCheckout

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
