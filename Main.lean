import Orchestra.AgentDef
import Orchestra.Agents.Agy
import Orchestra.Agents.Claude
import Orchestra.Agents.Pi
import Orchestra.Agents.Vibe
import Orchestra.Client
import Orchestra.Concert
import Orchestra.ConcertManager
import Orchestra.Config
import Orchestra.DaemonRequest
import Orchestra.Dirs
import Orchestra.GitHub
import Orchestra.Listener
import Orchestra.MemoryLayout
import Orchestra.Migrate
import Orchestra.RemovedProjects
import Orchestra.Store.Import
import Orchestra.Queue
import Orchestra.Repo
import Orchestra.Resident.Cli
import Orchestra.Resident.TaskSpend
import Orchestra.RepoConfig
import Orchestra.Sandbox
import Orchestra.Secret
import Orchestra.Server
import Orchestra.Skill
import Orchestra.StreamFormat
import Orchestra.TaskRunner
import Orchestra.TaskStore
import Orchestra.Usage
import Orchestra.Utils.Format
import Orchestra.Utils.Http
import Orchestra.Utils.Streams
import Orchestra.Utils.UnixSocket
import Orchestra.Workflow
import Orchestra.WorkflowParser
import Cli
import Std.Sync

open Cli
open Orchestra

/-- Raw command-line args stored at startup so background re-exec can reconstruct them. -/
initialize gRawArgs : IO.Ref (List String) ← IO.mkRef []

-- Helpers

private def parseFloat? (s : String) : Option Float :=
  match Lean.Json.parse s with
  | .ok (.num n) => some n.toFloat
  | _ => none

private def stripExt (s ext : String) : String :=
  if s.endsWith ext then
    s.dropEnd ext.length |>.toString
  else s

/-- Single-quote a string for safe use in a POSIX shell command. -/
private def shellQuote (s : String) : String :=
  "'" ++ s.replace "'" "'\\''" ++ "'"

-- Helpers

/-- If `series` is already set, return it unchanged.
    Otherwise, if `continuesFrom` references a task that belongs to a series,
    inherit that series so the new task is automatically tagged. -/
private def inheritSeries (continuesFrom : Option String) (series : Option String) :
    IO (Option String) := do
  match series with
  | some _ => return series
  | none =>
    let some prevId := continuesFrom | return none
    let some prev ← TaskStore.loadTask prevId | return none
    return prev.series

/-- The task id a `--continues` names: a long id, or a number (`orchestra#1234`,
    `TaskStore.resolveTask`). A reference that names no task is passed on as given, for the run
    to report as it always has. -/
private def resolveTaskRef (ref : String) : IO String := do
  return ((← TaskStore.resolveTask ref).map (·.id)).getD ref

-- Handlers

private def isWorkflowFile (path : String) : Bool :=
  path.endsWith ".yaml" || path.endsWith ".yml"

private def parseVarsJson (s : String) : List (String × Lean.Json) :=
  match Lean.Json.parse s with
  | .error _ => []
  | .ok j    => (j.getObj? |>.toOption |>.getD {}).toList

private def runHandler (p : Parsed) : IO UInt32 := do
  let taskFile      := p.positionalArg! "task-file" |>.as! String
  let configPath    := p.flag? "config"    |>.map (·.as! String)
  let taskIdx       := p.flag? "task"      |>.map (·.as! Nat)
  let debug         := p.hasFlag "debug"
  let continuesFrom ← (p.flag? "continues" |>.map (·.as! String)).mapM resolveTaskRef
  let series        := p.flag? "series"    |>.map (·.as! String)
  let budgetFlag    := p.flag? "budget"    |>.bind (fun f => parseFloat? (f.as! String))
  let initVars      := p.flag? "vars"      |>.map (fun f => parseVarsJson (f.as! String)) |>.getD []
  let appConfig ← loadAppConfig (configPath.map System.FilePath.mk)
  -- As the daemon does at its start (`Daemon.run`): the `git`, `gh` and `landrun` this run starts
  -- with its tokens are found only where none of its agents can write.
  Exec.hardenPath (← TaskRunner.agentWritableDirs appConfig)
  if isWorkflowFile taskFile then
    let yaml ← IO.FS.readFile taskFile
    match Workflow.WorkflowProgram.parseYaml yaml with
    | .error e =>
      IO.eprintln s!"Failed to parse workflow: {e}"
      return 1
    | .ok prog =>
      let concert := Workflow.WorkflowProgram.toConcert prog initVars
      Concert.eval appConfig debug none concert
      return 0
  let taskFileData ← loadTaskFile taskFile
  if taskFileData.tasks.isEmpty then
    IO.eprintln "No tasks found in task file"
    return 1
  let tasks := match taskIdx with
    | some idx =>
      if h : idx < taskFileData.tasks.size then #[taskFileData.tasks[idx]]
      else #[]
    | none => taskFileData.tasks
  if tasks.isEmpty then
    IO.eprintln "Task index out of range"
    return (1 : UInt32)
  if continuesFrom.isSome && tasks.size > 1 then
    IO.eprintln "--continues requires --task when the task file has multiple tasks"
    return (1 : UInt32)
  let series ← inheritSeries continuesFrom series
  MemoryLayout.ensure
  for i in [:tasks.size] do
    try
      -- CLI flags override the task file values
      let task := match budgetFlag with
        | none   => tasks[i]!
        | some b =>
          let t := tasks[i]!
          { t with ioTask := { t.ioTask with budget := some b } }
      let (_, status, _) ← TaskRunner.runTask appConfig task i debug
        (continuesFrom := continuesFrom) (series := series)
      -- `unfinished` is what a usage limit looks like from here. Saying so is the difference
      -- between "that task is done" and "that task stopped early and can be resumed".
      if status matches .unfinished then
        IO.eprintln s!"Task {i} did not finish (usage limit or budget exhausted); \
resume it with 'orchestra continue'."
    catch e =>
      IO.eprintln s!"Task {i} failed: {e}"

  return (0 : UInt32)

private def mcpServerHandler (p : Parsed) : IO UInt32 := do
  let upstream ← IO.ofExcept (Repository.parse (p.positionalArg! "upstream" |>.as! String))
  let fork ← IO.ofExcept (Repository.parse (p.positionalArg! "fork" |>.as! String))
  let allowPR := p.hasFlag "allow_pr"
  let configPath := p.flag? "config" |>.map (·.as! String)
  let appConfig ← loadAppConfig (configPath.map System.FilePath.mk)
  let jwt ← GitHub.createJWT appConfig.appId appConfig.privateKeyPath
  let installationId ← match appConfig.installationId with
    | some id => pure id
    | none => GitHub.getInstallationId jwt fork.owner
  let token ← GitHub.createInstallationToken jwt installationId
  GitHub.setupGhAuth token
  let serverState : Server.State := {
    repo := some { upstream, fork }
    installationId := some installationId
    allowedTools := if allowPR then ["create_pr"] else []
    appId := appConfig.appId
    privateKeyPath := appConfig.privateKeyPath
    pat := appConfig.patFor upstream
    defaultOrganization := appConfig.defaultOrganization
  }
  let (port, _shutdown) ← Server.start serverState
  IO.println s!"MCP server listening on port {port}"
  repeat do
    IO.sleep 60000
  return (0 : UInt32)

private def prepareHandler (p : Parsed) : IO UInt32 := do
  let upstream ← IO.ofExcept (Repository.parse (p.positionalArg! "upstream" |>.as! String))
  let fork ← IO.ofExcept (Repository.parse (p.positionalArg! "fork" |>.as! String))
  let slots := max 1 (p.flag? "slots" |>.map (·.as! Nat) |>.getD 1)
  -- Queue tasks never run in the cache clone, they run in slots — so preparing only the
  -- cache clone would warm a directory the daemon never works in, and every slot would
  -- still pay a full cold build on its first task. `git clone --local` does not carry
  -- gitignored build output across either, so each slot has to be initialised on its own.
  let repoPath ← Repo.ensureCloned fork upstream
  IO.println repoPath.toString
  -- Only the part of the configuration that says where things run is read, and a machine that
  -- has no configuration at all still prepares its slots: `prepare` needs no credentials, and the
  -- landrun default is the right answer there.
  let execConfig : ExecutionConfig ←
    try pure (← loadAppConfig none).execution catch _ => pure {}
  let execBackend ← match ← Exec.resolve execConfig with
    | .ok b => pure b
    | .error e =>
      IO.eprintln s!"Cannot run the repository's init hook: {e}"
      return 1
  -- A backend that keeps each task's workspace itself never runs a task in a slot, so there is
  -- nothing here to warm: the cache clone above is all a task's checkout is made from, and the
  -- build a fresh task starts from is the seed the last one left (`task_volumes.seed_paths`).
  if execBackend.persistentWorkspaces then
    IO.println "The execution backend keeps task workspaces itself; no slots to prepare."
    return 0
  for slot in List.range slots do
    let slotPath ← Repo.ensureSlot fork upstream { slot }
    -- Run the repo's init hook now rather than inside the first task that lands here, so a
    -- toolchain install or a cold `lake exe cache get` is paid up front instead of counting
    -- against that task's budget and wall clock.
    --
    -- Through the configured execution backend, because that is where the hook has to run to be
    -- worth anything: on a daemon that dispatches into a cluster, this machine may have no
    -- toolchain to install and nothing that reads what it installed.
    --
    -- From the default branch, like a task's (`Repo.prepareScripts`): a slot is a tree agents have
    -- written.
    let label := s!"prepare-{slot}-{← Orchestra.Exec.randomHex 6}"
    let configRoot ← Repo.prepareScripts fork upstream label slotPath
    let repoConfig ← RepoConfig.loadRepoConfig (some configRoot)
    let session ← try
        execBackend.openSession {
          workdir := slotPath
          grants  := #[{ path := slotPath.toString, access := .rwx, required := true
                       , from_ := .orchestra }] ++
            (if execConfig.scriptsRunOnHost then #[] else
              #[{ path := configRoot.toString, access := .rox, from_ := .orchestra }])
          label   := s!"prepare-{slot}"
          repo    := some upstream.toString
          image   := repoConfig.image }
      catch e => do Repo.removeTaskDir configRoot; throw e
    try
      withSession session
        (RepoConfig.runInitIfNeeded (m := SandboxT IO) session slotPath (some configRoot))
    finally
      session.close
      Repo.removeTaskDir configRoot
    IO.println slotPath.toString
  return (0 : UInt32)

private def cleanupHandler (_ : Parsed) : IO UInt32 := do
  Repo.cleanup
  return (0 : UInt32)

private def cleanupListHandler (_ : Parsed) : IO UInt32 := do
  let clones ← Repo.listClones
  let workspaces ← Repo.listWorkspaces
  if clones.isEmpty && workspaces.isEmpty then
    IO.println "No repository clones or workspaces found."
    return (0 : UInt32)
  for (mainPath, slots) in clones do
    IO.println s!"  {mainPath}"
    for slot in slots do
      IO.println s!"    slot: {slot}"
  -- Listed alongside the clones because `cleanup` removes both, and a workspace holding a
  -- repository-independent task's scratch files is exactly as much disk as a slot.
  for workspace in workspaces do
    IO.println s!"  {workspace} (no repository)"
  return (0 : UInt32)

private def tasksHandler (p : Parsed) : IO UInt32 := do
  let atMost := p.flag? "limit" |>.map (·.as! Nat) |>.getD 20
  let records ← TaskStore.recent atMost
  if records.isEmpty then
    IO.println "No tasks found."
    return (0 : UInt32)
  IO.println s!"{padRight "ID" 16} {padRight "CREATED" 20} {padRight "FORK" 28} {padRight "STATUS" 11} {padRight "SERIES" 16} CONCERT"
  IO.println (String.ofList (List.replicate 117 '-'))
  for r in records do
    let status := match r.status with
      | .running => "running" | .completed => "completed" | .failed => "failed"
      | .unfinished => "unfinished" | .cancelled => "cancelled"
    -- One lookup for the row being printed, rather than the whole queue and the whole concert
    -- history read to label at most `atMost` of them.
    let concertLabel ← do
      let some cid := (← Queue.entryForTask r.id).bind (·.concertId) | pure ""
      pure (if (← Queue.loadConcertRun cid).isSome then cid else "")
    let seriesLabel := r.series.getD ""
    IO.println s!"{padRight r.label 16} {padRight r.createdAt 20} {padRight (repoLabel r.repo) 28} {padRight status 11} {padRight seriesLabel 16} {concertLabel}"
  return (0 : UInt32)

private def taskShowHandler (p : Parsed) : IO UInt32 := do
  let id := p.positionalArg! "id" |>.as! String
  match ← TaskStore.resolveTask id with
  | none =>
    IO.eprintln s!"Task '{id}' not found"
    return 1
  | some r =>
    let status := match r.status with
      | .running => "running" | .completed => "completed" | .failed => "failed"
      | .unfinished => "unfinished" | .cancelled => "cancelled"
    let mode := match r.mode with | .fork => "fork" | .pr => "pr"
    IO.println s!"Task:           {r.label}"
    IO.println s!"ID:             {r.id}"
    IO.println s!"Created:        {r.createdAt}"
    IO.println s!"Status:         {status}"
    match r.repo with
    | some repo =>
      IO.println s!"Fork:           {repo.fork}"
      IO.println s!"Upstream:       {repo.upstream}"
    | none => IO.println "Repository:     none (repository-independent)"
    IO.println s!"Mode:           {mode}"
    IO.println s!"Series:         {r.series.getD "-"}"
    IO.println s!"Continues from: {r.continuesFrom.getD "-"}"
    IO.println s!"Session ID:     {r.sessionId.getD "-"}"
    IO.println "Prompt:"
    for line in r.prompt.splitOn "\n" do
      IO.println s!"  {line}"
    return (0 : UInt32)

private def seriesHandler (_ : Parsed) : IO UInt32 := do
  let entries ← TaskStore.allSeries
  if entries.isEmpty then
    IO.println "No series found."
    return (0 : UInt32)
  IO.println s!"{padRight "SERIES" 24} LATEST TASK ID"
  IO.println (String.ofList (List.replicate 42 '-'))
  for (name, latestId) in entries do
    IO.println s!"{padRight name 24} {latestId}"
  return (0 : UInt32)

private def tagHandler (p : Parsed) : IO UInt32 := do
  let id         := p.positionalArg! "id"     |>.as! String
  let seriesName := p.positionalArg! "series" |>.as! String
  let some r ← TaskStore.resolveTask id
    | IO.eprintln s!"Task '{id}' not found"; return 1
  TaskStore.saveTask { r with series := some seriesName }
  TaskStore.updateSeriesPointer seriesName r.id
  IO.println s!"Task {r.label} added to series '{seriesName}'"
  return (0 : UInt32)


private def resumeHandler (p : Parsed) : IO UInt32 := do
  let seriesName := p.positionalArg! "series" |>.as! String
  let prompt     := p.flag? "prompt" |>.map (·.as! String) |>.getD ""
  if prompt.isEmpty then
    throw (.userError "missing required flag: --prompt")
  let configPath  := p.flag? "config"  |>.map (·.as! String)
  let debug       := p.hasFlag "debug"
  let budgetFlag  := p.flag? "budget"  |>.bind (fun f => parseFloat? (f.as! String))
  let appConfig ← loadAppConfig (configPath.map System.FilePath.mk)
  -- As `orchestra run` does (`runHandler`).
  Exec.hardenPath (← TaskRunner.agentWritableDirs appConfig)
  let some prevId ← TaskStore.latestInSeries seriesName
    | throw (.userError s!"series '{seriesName}' not found")
  let some prevRecord ← TaskStore.loadTask prevId
    | throw (.userError s!"task '{prevId}' not found in store")
  let backend ← IO.ofExcept (Queue.continuationBackend prevRecord)
  -- The record keeps none of the image, the checkout, the pod's resources and node selector and
  -- the accounts; the entry that ran it does.
  let carried ← Queue.carriedForContinuation prevId
  let task : Task := {
    i := .unit, o := .unit
    ioTask := {
      repo          := prevRecord.repo
      mode          := prevRecord.mode
      prompt
      goal          := prevRecord.goal
      backend
      model         := prevRecord.model
      agent         := prevRecord.agent
      systemPrompt  := prevRecord.systemPrompt
      prependPrompt := prevRecord.prependPrompt
      budget        := budgetFlag.orElse (fun _ => prevRecord.budget)
      priority      := prevRecord.priority
      executionImage := carried.executionImage
      checkout      := carried.checkout
      resources     := carried.resources
      nodeSelector  := carried.nodeSelector
      authSource    := carried.authSource
      authSources   := carried.authSources
      authMode      := carried.authMode
    }
  }
  MemoryLayout.ensure
  let _ ← TaskRunner.runTask appConfig task 0 debug
    (continuesFrom := some prevId) (series := some seriesName)
  return (0 : UInt32)

-- Queue helpers

/-- Send a JSON request to the daemon socket and return the parsed response.
    Throws if the daemon returns an "error" field. -/
private def daemonRequest (req : Lean.Json) : IO Lean.Json := do
  let socketPath ← Queue.socketFile
  let conn ← Utils.UnixSocket.Connection.connect socketPath
  conn.sendLine req.compress
  let line ← conn.recvLine
  conn.close
  let resp ← IO.ofExcept (Lean.Json.parse line |>.mapError IO.userError)
  if let .ok msg := resp.getObjValAs? String "error" then
    throw (IO.userError s!"Daemon error: {msg}")
  return resp

private def enqueueHandler (p : Parsed) : IO UInt32 := do
  if !(← Queue.daemonRunning) then
    IO.eprintln "Queue daemon is not running. Start it with 'orchestra queue start'."
    return 1
  let configPath    := p.flag? "config"    |>.map (·.as! String)
  let taskIdx       := p.flag? "task"      |>.map (·.as! Nat)
  let continuesFrom ← (p.flag? "continues" |>.map (·.as! String)).mapM resolveTaskRef
  let series        := p.flag? "series"    |>.map (·.as! String)
  let resumeSeries  := p.flag? "resume"    |>.map (·.as! String)
  let prompt        := p.flag? "prompt"    |>.map (·.as! String)
  let budgetFlag    := p.flag? "budget"    |>.bind (fun f => parseFloat? (f.as! String))
  let priorityFlag  := p.flag? "priority"  |>.map (·.as! Nat)
  -- The node the task(s) must run on, from the command line; replaces a task file's own
  -- `node_selector` as `--budget` replaces its budget (`Config.nodeSelectorFromFlags`).
  let nodeSelectorFlag ← match nodeSelectorFromFlags
      (p.flag? "node-selector" |>.map (·.as! String)) (p.flag? "node" |>.map (·.as! String)) with
    | .ok n => pure n
    | .error e =>
      IO.eprintln e
      return 1
  let taskFile?     := (p.variableArgsAs? String |>.getD #[])[0]?
  match resumeSeries, taskFile? with
  | some _, some _ =>
    IO.eprintln "Cannot use both a task file and --resume"
    return 1
  | none, none =>
    IO.eprintln "Provide a task file or --resume <series> --prompt <text>"
    return 1
  | some seriesName, none =>
    -- Series-continuation mode: inherit repo details from the latest task in the series
    let promptText ← match prompt with
      | some t => pure t
      | none   => throw (.userError "missing required flag: --prompt")
    let some prevId ← TaskStore.latestInSeries seriesName
      | throw (.userError s!"series '{seriesName}' not found")
    let some prevRecord ← TaskStore.loadTask prevId
      | throw (.userError s!"task '{prevId}' not found in store")
    let backend ← IO.ofExcept (Queue.continuationBackend prevRecord)
    let carried ← Queue.carriedForContinuation prevId
    let id ← TaskStore.generateId
    let createdAt ← TaskStore.currentIso8601
    let entry : Queue.QueueEntry := {
      id, createdAt
      repo          := prevRecord.repo
      mode          := prevRecord.mode
      prompt        := promptText
      goal          := prevRecord.goal
      continuesFrom := some prevId
      series        := some seriesName
      configPath
      backend
      model         := prevRecord.model
      agent         := prevRecord.agent
      systemPrompt  := prevRecord.systemPrompt
      prependPrompt := prevRecord.prependPrompt
      budget        := budgetFlag.orElse (fun _ => prevRecord.budget)
      priority      := priorityFlag.getD prevRecord.priority
      -- As for `orchestra resume`: from the entry that ran the task.
      executionImage := carried.executionImage
      checkout      := carried.checkout
      resources     := carried.resources
      -- The command line's node, if it named one; otherwise where the series ran.
      nodeSelector  := nodeSelectorFlag.orElse (fun _ => carried.nodeSelector)
      -- And on the accounts the series ran on, which belong with its node — kept even when
      -- `--node` moves it: that is the operator's explicit choice (docs/kubernetes.md).
      authSource    := carried.authSource
      authSources   := carried.authSources
      authMode      := carried.authMode
    }
    let req := Lean.Json.mkObj [("type", "add_task"), ("entry", Lean.ToJson.toJson entry)]
    let _ ← daemonRequest req
    -- Read back for the number the store gave it on its first write.
    IO.println ((← Queue.loadEntry entry.id).getD entry).label
    return (0 : UInt32)
  | none, some taskFile =>
    -- Workflow-file mode: validate the YAML locally then ask the daemon to start the concert.
    if isWorkflowFile taskFile then
      -- A concert's steps are queued by the daemon from the workflow, which has no field for a
      -- node, and there is nothing here to carry one to them. Refused rather than dropped: a
      -- workflow the caller believes pinned would run wherever the configuration puts it.
      if nodeSelectorFlag.isSome then
        IO.eprintln "--node and --node-selector apply to task files, not to workflow files: a \
workflow's steps run where execution.options.node_selector puts them"
        return 1
      let yaml ← IO.FS.readFile taskFile
      match Workflow.WorkflowProgram.parseYaml yaml with
      | .error e =>
        IO.eprintln s!"Failed to parse workflow: {e}"
        return 1
      | .ok _ =>
        let fp := System.FilePath.mk taskFile
        let absTaskFile ← if fp.isAbsolute then pure taskFile
          else pure ((← IO.currentDir) / taskFile |>.toString)
        let vars := p.flag? "vars" |>.map (fun f => parseVarsJson (f.as! String)) |>.getD []
        let varsJson := if vars.isEmpty then Lean.Json.mkObj [] else Lean.Json.mkObj vars
        let req := Lean.Json.mkObj
          [ ("type",          "add_concert")
          , ("workflow_file", absTaskFile)
          , ("vars",          varsJson)
          , ("config_path",   match configPath with
                               | some c => c
                               | none   => Lean.Json.null) ]
        let resp ← daemonRequest req
        match resp.getObjValAs? String "id" with
        | .ok id => IO.println id
        | .error _ => pure ()
        return 0
    -- Task-file mode: enqueue tasks from a JSON task file
    let taskFileData ← loadTaskFile taskFile
    if taskFileData.tasks.isEmpty then
      IO.eprintln "No tasks found in task file"
      return 1
    -- A checkout the execution backend would refuse is refused before anything is queued
    -- (`ExecutionConfig.checkoutRefusal?`), as it is again when the task runs.
    if taskFileData.tasks.any (·.ioTask.checkout.isSome) then
      let appConfig ← loadAppConfig (configPath.map System.FilePath.mk)
      for task in taskFileData.tasks do
        if let some e := appConfig.execution.checkoutRefusal? task.ioTask.checkout
            task.ioTask.backend then
          IO.eprintln s!"Not queued: {e}"
          return 1
    let tasks := match taskIdx with
      | some idx =>
        if h : idx < taskFileData.tasks.size then #[taskFileData.tasks[idx]]
        else #[]
      | none => taskFileData.tasks
    if tasks.isEmpty then
      IO.eprintln "Task index out of range"
      return 1
    if continuesFrom.isSome && tasks.size > 1 then
      IO.eprintln "--continues requires --task when the task file has multiple tasks"
      return 1
    let series ← inheritSeries continuesFrom series
    for task in tasks do
      let id ← TaskStore.generateId
      let createdAt ← TaskStore.currentIso8601
      let entry : Queue.QueueEntry := {
        id, createdAt
        repo          := task.ioTask.repo
        mode          := task.ioTask.mode
        prompt        := task.ioTask.prompt
        goal          := task.ioTask.goal
        agent         := task.ioTask.agent
        systemPrompt  := task.ioTask.systemPrompt
        prependPrompt := task.ioTask.prependPrompt
        backend       := task.ioTask.backend
        model         := task.ioTask.model
        continuesFrom, series
        configPath
        budget           := budgetFlag.orElse (fun _ => task.ioTask.budget)
        authSource       := task.ioTask.authSource
        authSources      := task.ioTask.authSources
        authMode         := task.ioTask.authMode
        tools            := task.ioTask.tools
        readOnly         := task.ioTask.readOnly
        priority         := priorityFlag.getD task.ioTask.priority
        issueNumber      := task.ioTask.issueNumber
        spawnPolicy      := task.ioTask.spawnPolicy
        -- Without this a task file naming an identity runs as it under `orchestra run` and as
        -- the instance under `orchestra queue add`: the same document, two different actors, and
        -- nothing on either path to say so. `requireIdentity` cannot catch it — the name never
        -- reaches the run to be checked.
        identity         := task.ioTask.identity
        -- For the same reason: the token the task file asked for is part of the task.
        kleisToken       := task.ioTask.kleisToken
        kleisSpec        := task.ioTask.kleisSpec
        kleisRoleSpec    := task.ioTask.kleisRoleSpec
        kleisNarrow      := task.ioTask.kleisNarrow
        -- And the image it runs in, which `orchestra run` would have used.
        executionImage   := task.ioTask.executionImage
        checkout         := task.ioTask.checkout
        -- And the resources its pod asks for (`Config.IOTask.resources`).
        resources        := task.ioTask.resources
        -- And the node it must run on: the command line's `--node`, else the task file's.
        nodeSelector     := nodeSelectorFlag.orElse (fun _ => task.ioTask.nodeSelector)
      }
      let req := Lean.Json.mkObj [("type", "add_task"), ("entry", Lean.ToJson.toJson entry)]
      let _ ← daemonRequest req
      IO.println ((← Queue.loadEntry entry.id).getD entry).label
    return (0 : UInt32)

/-! ## Starting the backend

`orchestra` is a client; it does not run a queue or serve an API. `queue start` and `dashboard`
are kept under their old names because they are what people, scripts, systemd units and the
Docker image already type — but what they now do is start `orchestrad`, which is the binary that
holds those jobs. Everything they accepted before, they still accept.
-/

/-- Names an `orchestrad` to run, for an install that does not put the two binaries together. -/
private def serverBinEnvVar : String := "ORCHESTRA_SERVER_BIN"

/-- Where the backend binary is.

    `$ORCHESTRA_SERVER_BIN` first, so an unusual layout can say so; then a sibling of this
    executable, which is what makes both a `lake build` checkout (`.lake/build/bin/`) and an
    ordinary install work with no configuration at all; then bare `orchestrad`, resolved through
    `PATH`. -/
private def serverBinary : IO String := do
  if let some p ← IO.getEnv serverBinEnvVar then
    if !p.trimAscii.isEmpty then return p.trimAscii.toString
  if let some parent := (← IO.appPath).parent then
    let sibling := parent / "orchestrad"
    if ← sibling.pathExists then return sibling.toString
  return "orchestrad"

private def serverMissingHelp (bin : String) (e : IO.Error) : IO Unit := do
  IO.eprintln s!"Could not start the orchestra backend ('{bin}'): {e}"
  IO.eprintln ""
  IO.eprintln "The daemon and the API live in a separate binary, 'orchestrad'. Build it with"
  IO.eprintln s!"'lake build orchestrad', put it on PATH, or point ${serverBinEnvVar} at it."

/-- Run `orchestrad` in the foreground, wired to this process's streams, and return its status. -/
private def execServer (args : Array String) (env : Array (String × Option String) := #[]) :
    IO UInt32 := do
  let bin ← serverBinary
  let child? ← try
      let child ← IO.Process.spawn { cmd := bin, args, env, stdin := .inherit, stdout := .inherit,
                                     stderr := .inherit }
      pure (some child)
    catch e =>
      serverMissingHelp bin e
      pure none
  let some child := child? | return 1
  child.wait

/-- Start `orchestrad` detached, with its output appended to the daemon log, and wait for it to
    announce itself by writing a PID file.

    The double fork is `sh`'s: `IO.Process.spawn` has no detach, and a child that shares this
    process's session would die with the terminal that started it. -/
private def spawnServerBackground (args : Array String) : IO UInt32 := do
  if ← Queue.daemonRunning then
    IO.eprintln "Queue daemon is already running."
    return 1
  let dir ← Queue.queueDir
  IO.FS.createDirAll dir
  let logFile ← Queue.daemonLogFile
  let bin ← serverBinary
  let quoted := String.intercalate " " ((#[bin] ++ args).toList.map shellQuote)
  let shellCmd := s!"exec {quoted} >> {shellQuote logFile.toString} 2>&1 & echo $!"
  let launcher ← IO.Process.spawn {
    cmd := "sh"
    args := #["-c", shellCmd]
    stdin := .null
    stdout := .piped
    stderr := .piped
  }
  let _ ← launcher.stdout.readToEnd
  -- The shell's own complaints, kept because they are the only account of a failure that happens
  -- before the redirect takes effect — an unwritable queue directory leaves no log to read, and an
  -- unwritable log file leaves a readable one whose contents are from some earlier run.
  let launcherErr ← launcher.stderr.readToEnd
  let _ ← launcher.wait
  -- Wait up to 3 seconds for the daemon to write its own PID file
  let rec waitForDaemon : Nat → IO Bool
    | 0 => return false
    | n + 1 => do
      IO.sleep 300
      if ← Queue.daemonRunning then return true
      waitForDaemon n
  if ← waitForDaemon 10 then
    let pid := (← Queue.readPid).getD 0
    IO.println s!"Queue daemon started in background (PID {pid}), log: {logFile}"
    return 0
  else
    IO.eprintln "Queue daemon failed to start. Log output:"
    let log ← try IO.FS.readFile logFile catch _ => pure s!"(no log at {logFile})"
    IO.eprintln log
    -- Unconditionally, not just when the log is missing: a log file that exists but cannot be
    -- appended to still reads back fine, so the redirect's failure would otherwise be reported as
    -- whatever some earlier run happened to leave there.
    unless launcherErr.trimAscii.isEmpty do IO.eprintln launcherErr.trimAscii
    return 1

/-- Re-emit a string flag as the pair `orchestrad` expects, or nothing when it was not given. -/
private def passFlag (p : Parsed) (name : String) : Array String :=
  match p.flag? name with
  | some f => #[s!"--{name}", f.as! String]
  | none   => #[]

private def passNatFlag (p : Parsed) (name : String) : Array String :=
  match p.flag? name with
  | some f => #[s!"--{name}", toString (f.as! Nat)]
  | none   => #[]

private def passSwitch (p : Parsed) (name : String) : Array String :=
  if p.hasFlag name then #[s!"--{name}"] else #[]

private def queueStartHandler (p : Parsed) : IO UInt32 := do
  let args := #["queue"]
    ++ passFlag p "config" ++ passSwitch p "debug"
    ++ passNatFlag p "parallel" ++ passNatFlag p "parallel-per-repo"
  if p.hasFlag "background" then spawnServerBackground args else execServer args

private def dashboardHandler (p : Parsed) : IO UInt32 := do
  let args := #["dashboard"]
    ++ passNatFlag p "port" ++ passFlag p "host"
    ++ passFlag p "site" ++ passFlag p "config" ++ passNatFlag p "session-ttl"
    ++ passSwitch p "secure-cookie" ++ passSwitch p "insecure-cookie" ++ passFlag p "trusted-proxy"
    ++ passSwitch p "no-password-login"
    ++ #["oidc-issuer", "oidc-client-id", "oidc-client-secret-file", "public-url", "oidc-scopes",
         "oidc-name", "oidc-allow", "oidc-groups-claim"].flatMap (passFlag p ·)
  -- The password goes to `orchestrad` in its environment, which only it can read, rather than on
  -- its command line, which every process on the host can.
  let env := match p.flag? "password" with
    | some f => #[(Secret.passwordEnvVar, some (f.as! String))]
    | none => #[]
  execServer args env

private def queueListHandler (p : Parsed) : IO UInt32 := do
  let atMost := p.flag? "limit" |>.map (·.as! Nat) |>.getD 20
  if ← Queue.daemonRunning then
    match ← Queue.readPid with
    | some pid => IO.println s!"Daemon running (PID {pid})"
    | none     => IO.println "Daemon running"
  else
    IO.println "Daemon not running"
  -- Concert run history
  let (concertRuns, _) ← Queue.concertRunsPage none 0 atMost
  if !concertRuns.isEmpty then
    IO.println ""
    IO.println s!"{padRight "CONCERT ID" 16} {padRight "STARTED" 20} {padRight "STATUS" 9} NAME"
    IO.println (String.ofList (List.replicate 80 '-'))
    for r in concertRuns do
      let status := match r.status with
        | .running => "running" | .done => "done" | .failed => "failed" | .cancelled => "cancelled"
      IO.println s!"{padRight r.id 16} {padRight r.startedAt 20} {padRight status 9} {r.name.getD (r.workflowFile.getD "")}"
  -- Queue entries
  let (entries, _) ← Queue.entriesPage none 0 atMost
  if entries.isEmpty then
    IO.println "No queue entries found."
    return (0 : UInt32)
  IO.println ""
  IO.println s!"{padRight "ID" 16} {padRight "CREATED" 20} {padRight "FORK" 28} {padRight "STATUS" 9} {padRight "PRI" 4} {padRight "SERIES" 16} CONCERT"
  IO.println (String.ofList (List.replicate 110 '-'))
  let now ← Usage.nowEpoch
  for e in entries do
    let status := match e.status with
      | .pending => "pending" | .running => "running" | .done => "done" | .failed => "failed"
      | .unfinished => "unfinished" | .cancelled => "cancelled"
    let concertLabel := e.concertId.getD ""
    let seriesLabel := e.series.getD ""
    IO.println s!"{padRight e.label 16} {padRight e.createdAt 20} {padRight (repoLabel e.repo) 28} {padRight status 10} {padRight (toString e.priority) 4} {padRight seriesLabel 16} {concertLabel}{Queue.heldMarker e now}"
  return (0 : UInt32)

/-! ## Configuration, over the API

Listeners and skills are configuration, and configuration is the backend's to hold: it is
what the daemon reads on every tick and what the dashboard shows. So these commands are HTTP
clients of `orchestrad` rather than second writers of the same files — which is the point of
having a separate server. Two writers of one directory is a race nobody can see and a validation rule that has
to be right in two places; one writer with a client in front of it is neither.

The resources answer the same four verbs, so they share one command with the resource as
its first argument: `orchestra config list listeners`, `orchestra config set skills my-skill x.md`.
That shape is the API's own — a kind and a name — which keeps the CLI a thin thing you can read
the server's behaviour out of.

`orchestra listener list|enable|disable` are kept as they were, because they are what is already
typed; they are the same requests with a table in front of them.
-/

/-- The writable configuration resources, as they are spelled in a URL. -/
private def configKinds : List String := ["listeners", "skills"]

/-- Resolve the API endpoint, or print why it could not be and stop. -/
private def withClient (p : Parsed) (act : Client.Config → IO UInt32) : IO UInt32 := do
  match ← Client.resolve (p.flag? "api-url" |>.map (·.as! String))
                         (p.flag? "api-token" |>.map (·.as! String)) with
  | .error e  => IO.eprintln e; return 1
  | .ok cfg   => act cfg

/-- Run a request, printing the server's sentence and failing on it. -/
private def apiCall (act : IO (Except String Lean.Json)) (onOk : Lean.Json → IO Unit) :
    IO UInt32 := do
  match ← act with
  | .error e => IO.eprintln e; return 1
  | .ok j    => onOk j; return 0

private def checkKind (kind : String) : IO Bool := do
  if configKinds.contains kind then return true
  IO.eprintln s!"Unknown configuration kind '{kind}'; \
expected one of {String.intercalate ", " configKinds}."
  return false

/-- Read the document a `set` is going to send: a file, or standard input for `-` and for no
    argument at all, so that a config can be piped in without a temporary file. -/
private def readDocument (path : Option String) : IO String := do
  match path with
  | none | some "-" => (← IO.getStdin).readToEnd
  | some f          => IO.FS.readFile f

private def configListHandler (p : Parsed) : IO UInt32 := do
  let kind := p.positionalArg! "kind" |>.as! String
  unless ← checkKind kind do return 1
  withClient p fun cfg => do
    apiCall (Client.get cfg s!"/api/v1/{kind}") fun j => do
      let (rows, total) := Client.items j
      if rows.isEmpty then
        IO.println s!"No {kind} configured."
      else
        match kind with
        | "listeners" =>
          IO.println s!"{padRight "LISTENER" 24} {padRight "ON" 4} {padRight "SOURCE" 20} \
{padRight "INTERVAL" 9} {padRight "LAST CHECKED" 22} EVENTS"
          IO.println (String.ofList (List.replicate 96 '-'))
          for r in rows do
            IO.println s!"{padRight (Client.str r "name") 24} \
{padRight (if Client.bool r "enabled" true then "yes" else "no") 4} \
{padRight (Client.str r "sourceType") 20} \
{padRight s!"{Client.nat r "intervalSeconds"}s" 9} \
{padRight (Client.str r "lastCheckedAt" "never") 22} {Client.nat r "eventCount"}"
        | _ =>
          IO.println s!"{padRight "SKILL" 32} DESCRIPTION"
          IO.println (String.ofList (List.replicate 96 '-'))
          for r in rows do
            let desc := Client.str r "description" "(no description)"
            IO.println s!"{padRight (Client.str r "name") 32} {desc}"
      if total > rows.size then
        IO.println s!"({rows.size} of {total}; the API pages at 50 by default)"

private def configShowHandler (p : Parsed) : IO UInt32 := do
  let kind := p.positionalArg! "kind" |>.as! String
  let name := p.positionalArg! "name" |>.as! String
  unless ← checkKind kind do return 1
  withClient p fun cfg => do
    apiCall (Client.get cfg s!"/api/v1/{kind}/{Client.encodeSegment name}") fun j => do
      -- A skill is prose and a config is a document; printing either as pretty JSON would be
      -- printing an escaped copy of the thing the user asked to see.
      if kind == "skills" then
        IO.println (Client.str j "content")
      else
        match j.getObjVal? "config" |>.toOption with
        | some c => IO.println c.pretty
        | none   => IO.println j.pretty

private def configSetHandler (p : Parsed) : IO UInt32 := do
  let kind := p.positionalArg! "kind" |>.as! String
  let name := p.positionalArg! "name" |>.as! String
  unless ← checkKind kind do return 1
  let doc ← readDocument ((p.variableArgsAs? String |>.getD #[])[0]?)
  -- Skills are Markdown, so they travel wrapped; the other two *are* JSON documents.
  let body := if kind == "skills"
    then Lean.Json.compress (Lean.Json.mkObj [("content", Lean.Json.str doc)])
    else doc
  withClient p fun cfg => do
    apiCall (Client.put cfg s!"/api/v1/{kind}/{Client.encodeSegment name}" body) fun _ => do
      IO.println s!"{kind}/{name}: saved"
      if kind == "listeners" then
        IO.println "The daemon re-reads listener configs each tick, and picks up new ones \
within 15 seconds; no restart is needed."

private def configRemoveHandler (p : Parsed) : IO UInt32 := do
  let kind := p.positionalArg! "kind" |>.as! String
  let name := p.positionalArg! "name" |>.as! String
  unless ← checkKind kind do return 1
  withClient p fun cfg => do
    apiCall (Client.delete cfg s!"/api/v1/{kind}/{Client.encodeSegment name}") fun _ => do
      IO.println s!"{kind}/{name}: removed"

/-! ### The listener commands, unchanged in spelling -/

private def listenerListHandler (p : Parsed) : IO UInt32 :=
  withClient p fun cfg => do
    apiCall (Client.get cfg "/api/v1/listeners") fun j => do
      let (rows, _) := Client.items j
      if rows.isEmpty then
        IO.println "No listeners configured"
      else
        IO.println s!"{padRight "LISTENER" 24} {padRight "ON" 4} {padRight "INTERVAL" 9} \
{padRight "LAST CHECKED" 22} PROCESSED"
        IO.println (String.ofList (List.replicate 80 '-'))
        for r in rows do
          IO.println s!"{padRight (Client.str r "name") 24} \
{padRight (if Client.bool r "enabled" true then "yes" else "no") 4} \
{padRight s!"{Client.nat r "intervalSeconds"}s" 9} \
{padRight (Client.str r "lastCheckedAt" "never") 22} {Client.nat r "eventCount"} events"

private def listenerShowHandler (p : Parsed) : IO UInt32 := do
  let name := p.positionalArg! "name" |>.as! String
  withClient p fun cfg => do
    apiCall (Client.get cfg s!"/api/v1/listeners/{Client.encodeSegment name}") fun j => do
      IO.println s!"Name:         {Client.str j "name"}"
      IO.println s!"Enabled:      {if Client.bool j "enabled" true then "yes" else "no"}"
      IO.println s!"Source:       {Client.str j "sourceType"} — {Client.str j "sourceDetail"}"
      IO.println s!"Interval:     {Client.nat j "intervalSeconds"}s"
      IO.println s!"Last checked: {Client.str j "lastCheckedAt" "never"}"
      IO.println s!"Events seen:  {Client.nat j "eventCount"}"
      -- Printed only when there are ceilings to print: a listener with none is not paced, and
      -- "Rate limits: none" is a line that says nothing on every other listener there is.
      let rateLimits := (j.getObjVal? "rateLimits" |>.toOption).bind (·.getArr?.toOption)
      if let some rls := rateLimits then
        if !rls.isEmpty then
          IO.println "Rate limits:"
          for r in rls do
            let nextAt := Client.str r "nextAllowedAt"
            let when_  := if nextAt.isEmpty then "" else s!", next at {nextAt}"
            IO.println s!"  {Client.str r "description"} \
({Client.nat r "used"} used{when_})"
      if let some c := j.getObjVal? "config" |>.toOption then
        IO.println "Config:"
        for line in c.pretty.splitOn "\n" do
          IO.println s!"  {line}"

private def setEnabled (p : Parsed) (enabled : Bool) : IO UInt32 := do
  let name := p.positionalArg! "name" |>.as! String
  let body := Lean.Json.compress (Lean.Json.mkObj [("enabled", Lean.Json.bool enabled)])
  withClient p fun cfg => do
    apiCall (Client.put cfg s!"/api/v1/listeners/{Client.encodeSegment name}/enabled" body)
      fun _ => do
        let word := if enabled then "enabled" else "disabled"
        IO.println s!"Listener '{name}': {word} (takes effect on next tick)"

private def listenerEnableHandler (p : Parsed) : IO UInt32 := setEnabled p true

private def listenerDisableHandler (p : Parsed) : IO UInt32 := setEnabled p false

private def queueStatusHandler (_ : Parsed) : IO UInt32 := do
  -- Daemon status
  if ← Queue.daemonRunning then
    match ← Queue.readPid with
    | some pid => IO.println s!"Daemon: running (PID {pid})"
    | none     => IO.println "Daemon: running"
  else
    IO.println "Daemon: not running"
  -- Running concerts
  let runningConcerts := (← Queue.loadAllConcertRuns).filter (·.status == .running)
  if !runningConcerts.isEmpty then
    IO.println ""
    IO.println s!"Concerts: {runningConcerts.size} running"
    IO.println ""
    IO.println s!"{padRight "ID" 16} {padRight "STARTED" 20} NAME"
    IO.println (String.ofList (List.replicate 60 '-'))
    for r in runningConcerts do
      IO.println s!"{padRight r.id 16} {padRight r.startedAt 20} {r.name.getD (r.workflowFile.getD "")}"
  -- Running and pending entries only
  let active ← Queue.activeEntries
  if active.isEmpty then
    IO.println "Queue: empty"
  else
    IO.println ""
    IO.println s!"Queue: {active.size} task(s)"
    IO.println ""
    IO.println s!"{padRight "ID" 16} {padRight "FORK" 28} {padRight "STATUS" 9} {padRight "PRIORITY" 8} {padRight "SERIES" 16} CONCERT"
    IO.println (String.ofList (List.replicate 102 '-'))
    -- Running first, then pending in the order the daemon ranks them: priority, then oldest.
    -- Which slots are free is the daemon's business and is not modelled here, so this is the
    -- relative order it will try them in, not a prediction of what starts next. An entry held
    -- after its node was away is passed over until its time, and marked so (`Queue.heldMarker`).
    let running := active.filter (fun e => e.status == .running)
    let pendingArr := active.filter (fun e => e.status == .pending)
    let now ← Usage.nowEpoch
    for e in running ++ Queue.claimOrder pendingArr do
      let status := if e.status == .running then "running" else "pending"
      let concertLabel := e.concertId.getD ""
      let seriesLabel := e.series.getD ""
      IO.println s!"{padRight e.label 16} {padRight (repoLabel e.repo) 28} {padRight status 9} {padRight (toString e.priority) 8} {padRight seriesLabel 16} {concertLabel}{Queue.heldMarker e now}"
  -- Listener status
  let listenerConfigs ← Listener.loadAllListenerConfigs
  if !listenerConfigs.isEmpty then
    IO.println ""
    IO.println s!"Listeners: {listenerConfigs.size}"
    IO.println ""
    IO.println s!"{padRight "LISTENER" 24} {padRight "ON" 4} {padRight "INTERVAL" 9} {padRight "LAST CHECKED" 22} QUEUED"
    IO.println (String.ofList (List.replicate 80 '-'))
    for (name, cfg) in listenerConfigs do
      let state       ← Listener.loadListenerState name
      let lastChecked := if state.lastChecked.isEmpty then "never" else state.lastChecked
      let queued      := toString state.processedIds.size ++ " events"
      let interval    := s!"{cfg.intervalSeconds}s"
      let enabled     := if state.enabled then "yes" else "no"
      IO.println s!"{padRight name 24} {padRight enabled 4} {padRight interval 9} {padRight lastChecked 22} {queued}"
  return 0

private def queueShutdownHandler (p : Parsed) : IO UInt32 := do
  let force := p.hasFlag "force"
  if !(← Queue.daemonRunning) then
    IO.eprintln "Queue daemon is not running."
    return 1
  let handOff := p.hasFlag "hand-off"
  let req := Lean.Json.mkObj [("type", "shutdown"), ("force", Lean.Json.bool force),
    ("hand_off", Lean.Json.bool handOff)]
  let resp ← daemonRequest req
  let mode := (resp.getObjValAs? String "id").toOption.getD ""
  if force then
    IO.println "Shutdown request sent. Daemon will stop after cancelling the current task."
  else if handOff && mode == "hand-off" then
    IO.println "Shutdown request sent. Daemon will hand its running tasks over once every one of them \
can be, and drain the rest."
  else if handOff then
    IO.println "Shutdown request sent. This daemon does not hand tasks over \
(queue.reattach_after_restart is off), so it will stop after the current tasks finish."
  else
    IO.println "Shutdown request sent. Daemon will stop after the current task finishes."
  return 0

private def queueCancelHandler (_ : Parsed) : IO UInt32 := do
  if !(← Queue.daemonRunning) then
    IO.eprintln "Queue daemon is not running."
    return 1
  let req := Lean.Json.mkObj [("type", "cancel"), ("actor", "operator"),
    ("reason", "orchestra queue cancel (every running task)")]
  let _ ← daemonRequest req
  IO.println "Cancel request sent. The current task will be stopped."
  return 0

-- CLI definitions

private def runCmd' : Cmd := `[Cli|
  run VIA runHandler; ["0.1.0"]
  "Run coding agent tasks from a task file."

  FLAGS:
    c, config : String; "Path to config file (default: ~/.config/orchestra/config.json)"
    t, task : Nat; "Run only the task at this index (0-based)"
    d, debug; "Print the landrun command before executing it"
    continues : String; "Continue from a previous task by number (orchestra#1234) or ID (requires --task with multi-task files)"
    series : String; "Assign this run to a named task series"
    budget : String; "Maximum spend in USD, overrides task file (default: 4.0)"
    vars : String; "Initial workflow variable bindings as a JSON object, e.g. '{\"key\":\"value\"}' (workflow files only)"

  ARGS:
    "task-file" : String; "Path to the JSON task file"
]

private def mcpServerCmd : Cmd := `[Cli|
  mcp VIA mcpServerHandler; ["0.1.0"]
  "Start the MCP server and print the port it is listening on."

  FLAGS:
    c, config : String; "Path to config file (default: ~/.config/orchestra/config.json)"
    allow_pr; "Allow the create_pr tool (disabled by default)"

  ARGS:
    "upstream" : String; "Upstream repository in 'owner/repo' format"
    "fork" : String; "Fork repository in 'owner/repo' format"
]

private def prepareCmd : Cmd := `[Cli|
  prepare VIA prepareHandler; ["0.1.0"]
  "Clone the fork, configure the upstream remote, and warm the task slots the queue runs in."

  FLAGS:
    slots : Nat; "Number of task slots to create and initialise, matching the \
--parallel-per-repo the daemon will use (default: 1)"

  ARGS:
    "upstream" : String; "Upstream repository in 'owner/repo' format"
    "fork" : String; "Fork repository in 'owner/repo' format"
]

private def cleanupListCmd : Cmd := `[Cli|
  list VIA cleanupListHandler; ["0.1.0"]
  "List all repository clones and their task slots, plus the scratch workspaces repository-independent tasks run in."
]

private def cleanupCmd : Cmd := `[Cli|
  cleanup VIA cleanupHandler; ["0.1.0"]
  "Manage cloned repositories. Without a subcommand, removes all clones, task slots and scratch workspaces."

  SUBCOMMANDS:
    cleanupListCmd
]

private def tasksCmd : Cmd := `[Cli|
  tasks VIA tasksHandler; ["0.1.0"]
  "List recent task runs."

  FLAGS:
    «limit» : Nat; "Maximum number of tasks to show (default: 20)"
]

private def taskCmd : Cmd := `[Cli|
  task VIA taskShowHandler; ["0.1.0"]
  "Show details of a task run."

  ARGS:
    "id" : String; "Task: its number (orchestra#1234 or 1234) or its ID"
]

private def seriesCmd : Cmd := `[Cli|
  series VIA seriesHandler; ["0.1.0"]
  "List all task series."
]

private def tagCmd : Cmd := `[Cli|
  tag VIA tagHandler; ["0.1.0"]
  "Add a completed task to a series, making it the latest entry."

  ARGS:
    "id" : String; "Task to tag: its number (orchestra#1234 or 1234) or its ID"
    "series" : String; "Series name"
]

private def resumeCmd : Cmd := `[Cli|
  resume VIA resumeHandler; ["0.1.0"]
  "Resume the latest run in a series with a new prompt."

  FLAGS:
    c, config : String; "Path to config file (default: ~/.config/orchestra/config.json)"
    p, prompt : String; "Prompt for the new agent run"
    d, debug; "Print the landrun command before executing it"
    budget : String; "Maximum spend in USD (default: inherited from previous task, or 4.0)"

  ARGS:
    "series" : String; "Series name to resume"
]

private def queueAddCmd : Cmd := `[Cli|
  add VIA enqueueHandler; ["0.1.0"]
  "Add tasks to the queue from a task file or workflow file, or continue a series with a new prompt."

  FLAGS:
    c, config : String; "Path to config file (default: ~/.config/orchestra/config.json)"
    t, task : Nat; "Enqueue only the task at this index (0-based, task-file mode only)"
    continues : String; "Continue from a previous task by number (orchestra#1234) or ID (task-file mode only)"
    series : String; "Assign queued task(s) to a named series (task-file mode only)"
    r, resume : String; "Continue the latest run in a named series (requires --prompt)"
    p, prompt : String; "Prompt for the new agent run (used with --resume)"
    budget : String; "Maximum spend in USD, overrides task file (default: 4.0)"
    priority : Nat; "Priority for the queued entry (default: 10)"
    vars : String; "Initial workflow variable bindings as a JSON object, e.g. '{\"key\":\"value\"}' (workflow files only)"
    node : String; "Run the task(s) on this Kubernetes node: shorthand for --node-selector '{\"kubernetes.io/hostname\":\"<name>\"}' (task files and --resume, not workflow files; with --resume the series keeps its accounts)"
    "node-selector" : String; "The pod's nodeSelector as a JSON object, replacing the task file's and execution.options.node_selector"

  ARGS:
    ..."task-file" : String; "Path to the JSON task or workflow file (omit when using --resume)"
]

private def queueStartCmd : Cmd := `[Cli|
  start VIA queueStartHandler; ["0.1.0"]
  "Start the queue daemon. Polls for pending tasks and runs them in parallel up to the configured limit."

  FLAGS:
    c, config : String; "Path to config file (default: ~/.config/orchestra/config.json)"
    d, debug; "Print the landrun command before executing it"
    b, background; "Run the daemon in the background, detached from the terminal"
    parallel : Nat; "Maximum number of tasks to run in parallel. Overrides queue.parallel in \
config.json (default: 1). A backend that keeps per-run state at a fixed global path (pi) \
always runs exclusively, so its tasks start only while the daemon is otherwise idle and \
may wait a long time under steady load"
    "parallel-per-repo" : Nat; "Maximum parallel tasks per repository; each runs in its own clone. \
Overrides queue.parallel_per_repo in config.json (default: 1). \
Run `orchestra prepare --slots N` first so the clones are warm"
]

private def queueStatusCmd : Cmd := `[Cli|
  status VIA queueStatusHandler; ["0.1.0"]
  "Show daemon status and currently queued tasks."
]

private def queueShutdownCmd : Cmd := `[Cli|
  shutdown VIA queueShutdownHandler; ["0.1.0"]
  "Stop the queue daemon gracefully after the current task finishes."

  FLAGS:
    f, force; "Cancel the current task immediately and shut down"
    "hand-off"; "Hand running tasks over to the next daemon instead of waiting for them \
(queue.reattach_after_restart; what SIGTERM does)"
]

private def queueCancelCmd : Cmd := `[Cli|
  cancel VIA queueCancelHandler; ["0.1.0"]
  "Cancel the currently running task (daemon continues with remaining queued tasks)."
]

private def queueRetryHandler (p : Parsed) : IO UInt32 := do
  let seriesFilter := p.flag? "series" |>.map (·.as! String)
  let all ← Queue.loadAllEntries
  -- Unfinished and cancelled entries, optionally in one series, oldest first; an unfinished one
  -- something already carries on is left out (`Queue.retryCandidates` says why).
  let retryable := Queue.retryCandidates all seriesFilter
  if retryable.isEmpty then
    IO.println "No unfinished or cancelled entries to retry."
    return (0 : UInt32)
  let mut refused := false
  for entry in retryable do
    if let some why := Queue.retryRefusal? entry then
      IO.eprintln why
      refused := true
      continue
    let id ← TaskStore.generateId
    let createdAt ← TaskStore.currentIso8601
    -- Unfinished tasks: continue from their partial session (taskId).
    -- Cancelled tasks: keep the original continuesFrom (they never ran).
    --
    -- Only from a run that recorded a session, though. A daemon killed mid-task leaves its
    -- entry `unfinished` with a task id but no session id — nothing was resumable, because
    -- nothing was written. Continuing from it anyway would still hand the retry its
    -- predecessor's workspace, since slot reuse keys off `continuesFrom` and not off the
    -- session: the agent would open a brand-new conversation on top of the dead run's
    -- uncommitted edits. With nothing to resume, a clean checkout is the honest start.
    let continuesFrom ← match entry.status with
      | .unfinished =>
        match entry.taskId with
        | none     => pure none
        | some tid =>
          match ← TaskStore.loadTask tid with
          | some _ => pure (if (← Queue.sessionFor tid).isSome then some tid else none)
          | none   => pure none
      | _           => pure entry.continuesFrom
    -- The same work under the same access and bounds, image included (`Queue.retryEntryFor`).
    let newEntry := Queue.retryEntryFor entry continuesFrom id createdAt
    Queue.saveEntry newEntry
      { actor := "operator", reason := some s!"orchestra queue retry of entry {entry.label}" }
    IO.println ((← Queue.loadEntry newEntry.id).getD newEntry).label
  return (if refused then 1 else 0 : UInt32)

private def queueRetryCmd : Cmd := `[Cli|
  retry VIA queueRetryHandler; ["0.1.0"]
  "Re-enqueue all unfinished and cancelled queue entries."

  FLAGS:
    series : String; "Only retry entries belonging to this series"
]

private def listenerSubDefault (_ : Parsed) : IO UInt32 := do
  IO.eprintln "Use a subcommand (list, show, enable, disable). Try '--help'."
  return 1

private def listenerListCmd : Cmd := `[Cli|
  list VIA listenerListHandler; ["0.1.0"]
  "List configured listeners and their state."

  FLAGS:
    "api-url" : String; "Backend to talk to (default: $ORCHESTRA_API_URL, or \
http://127.0.0.1:8080)"
    "api-token" : String; "Shared secret (default: $ORCHESTRA_DASHBOARD_PASSWORD, or the \
persisted one)"
]

private def listenerShowCmd : Cmd := `[Cli|
  "show" VIA listenerShowHandler; ["0.1.0"]
  "Show one listener: its state, what it watches, and the config file behind it."

  FLAGS:
    "api-url" : String; "Backend to talk to (default: $ORCHESTRA_API_URL, or \
http://127.0.0.1:8080)"
    "api-token" : String; "Shared secret (default: $ORCHESTRA_DASHBOARD_PASSWORD, or the \
persisted one)"

  ARGS:
    "name" : String; "Listener name"
]

private def listenerEnableCmd : Cmd := `[Cli|
  enable VIA listenerEnableHandler; ["0.1.0"]
  "Enable a listener by name (takes effect on next tick)."

  FLAGS:
    "api-url" : String; "Backend to talk to (default: $ORCHESTRA_API_URL, or \
http://127.0.0.1:8080)"
    "api-token" : String; "Shared secret (default: $ORCHESTRA_DASHBOARD_PASSWORD, or the \
persisted one)"

  ARGS:
    "name" : String; "Listener name"
]

private def listenerDisableCmd : Cmd := `[Cli|
  disable VIA listenerDisableHandler; ["0.1.0"]
  "Disable a listener by name (takes effect on next tick)."

  FLAGS:
    "api-url" : String; "Backend to talk to (default: $ORCHESTRA_API_URL, or \
http://127.0.0.1:8080)"
    "api-token" : String; "Shared secret (default: $ORCHESTRA_DASHBOARD_PASSWORD, or the \
persisted one)"

  ARGS:
    "name" : String; "Listener name"
]

private def listenerCmd : Cmd := `[Cli|
  listener VIA listenerSubDefault; ["0.1.0"]
  "Manage listeners (list, show, enable, disable). See 'orchestra config' to edit them."

  SUBCOMMANDS:
    listenerListCmd;
    listenerShowCmd;
    listenerEnableCmd;
    listenerDisableCmd
]

private def configSubDefault (_ : Parsed) : IO UInt32 := do
  IO.eprintln "Use a subcommand (list, show, set, remove). Try 'orchestra config --help'."
  return 1

private def configListCmd : Cmd := `[Cli|
  list VIA configListHandler; ["0.1.0"]
  "List configured listeners or skills."

  FLAGS:
    "api-url" : String; "Backend to talk to (default: $ORCHESTRA_API_URL, or \
http://127.0.0.1:8080)"
    "api-token" : String; "Shared secret (default: $ORCHESTRA_DASHBOARD_PASSWORD, or the \
persisted one)"

  ARGS:
    "kind" : String; "listeners or skills"
]

private def configShowCmd : Cmd := `[Cli|
  "show" VIA configShowHandler; ["0.1.0"]
  "Print one configuration record as stored: the JSON document, or a skill's Markdown."

  FLAGS:
    "api-url" : String; "Backend to talk to (default: $ORCHESTRA_API_URL, or \
http://127.0.0.1:8080)"
    "api-token" : String; "Shared secret (default: $ORCHESTRA_DASHBOARD_PASSWORD, or the \
persisted one)"

  ARGS:
    "kind" : String; "listeners or skills"
    "name" : String; "Name of the record"
]

private def configSetCmd : Cmd := `[Cli|
  set VIA configSetHandler; ["0.1.0"]
  "Create or replace a configuration record from a file, or from standard input when the file \
is omitted or given as '-'. The backend validates before storing, so a rejected document \
changes nothing."

  FLAGS:
    "api-url" : String; "Backend to talk to (default: $ORCHESTRA_API_URL, or \
http://127.0.0.1:8080)"
    "api-token" : String; "Shared secret (default: $ORCHESTRA_DASHBOARD_PASSWORD, or the \
persisted one)"

  ARGS:
    "kind" : String; "listeners or skills"
    "name" : String; "Name to store it under; it must match the name inside the document"
    ...file : String; "File to read (default: standard input)"
]

private def configRemoveCmd : Cmd := `[Cli|
  remove VIA configRemoveHandler; ["0.1.0"]
  "Delete a configuration record. Removing a listener removes its processed-event state too."

  FLAGS:
    "api-url" : String; "Backend to talk to (default: $ORCHESTRA_API_URL, or \
http://127.0.0.1:8080)"
    "api-token" : String; "Shared secret (default: $ORCHESTRA_DASHBOARD_PASSWORD, or the \
persisted one)"

  ARGS:
    "kind" : String; "listeners or skills"
    "name" : String; "Name of the record"
]

private def configCmd : Cmd := `[Cli|
  config VIA configSubDefault; ["0.1.0"]
  "Read and change orchestra's configuration — listeners and skills — through the \
backend's API, so a running daemon picks the change up without a restart."

  SUBCOMMANDS:
    configListCmd;
    configShowCmd;
    configSetCmd;
    configRemoveCmd
]

/-! ### Queueing over the API

`orchestra queue submit|entry|withdraw` are the HTTP half of the queue: what an API client
(`Orchestra.ApiClient`) does — a resident through its client, a system with a token of its own —
where `queue add` and `queue cancel` are the operator's, over the daemon's socket on this host.
Every request is held to the client file's `queue_policy`. -/

private def queueSubmitHandler (p : Parsed) : IO UInt32 := do
  let str (flag : String) : Option String := p.flag? flag |>.map (·.as! String)
  let inline := str "prompt"
  let file := str "prompt-file"
  if inline.isSome && file.isSome then
    IO.eprintln "Give --prompt or --prompt-file, not both."
    return 1
  let prompt ← match inline, file with
    | some t, _ => pure t
    | none, some f => if f == "-" then (← IO.getStdin).readToEnd else IO.FS.readFile f
    | none, none =>
      IO.eprintln "Give the prompt with --prompt TEXT or --prompt-file FILE (- for standard input)."
      return 1
  if prompt.trimAscii.isEmpty then
    IO.eprintln "The prompt is empty."
    return 1
  let budget ← match str "budget" with
    | none => pure none
    | some b => match Lean.Json.parse b with
      | .ok (.num n) => pure (some (Lean.Json.num n))
      | _ =>
        IO.eprintln s!"--budget must be a number of USD, not '{b}'"
        return 1
  let tools := (str "tools").map fun t =>
    (t.splitOn ",").map (·.trimAscii.toString) |>.filter (!·.isEmpty)
  if let some ts := tools then
    if let .error e := checkNoProjectTools "--tools" ts then
      IO.eprintln e
      return 1
  let authSources := (str "auth-source").map fun t =>
    (t.splitOn ",").map (·.trimAscii.toString) |>.filter (!·.isEmpty)
  let field (k : String) (v : Option Lean.Json) : List (String × Lean.Json) :=
    (v.map fun x => [(k, x)]).getD []
  let body := Lean.Json.mkObj <|
    [("prompt", Lean.Json.str prompt)]
    ++ field "upstream" ((str "upstream").map Lean.Json.str)
    ++ field "backend" ((str "backend").map Lean.Json.str)
    ++ field "model" ((str "model").map Lean.Json.str)
    ++ field "goal" ((str "goal").map Lean.Json.str)
    ++ field "budget" budget
    ++ field "tools" (tools.map fun ts => Lean.toJson ts)
    -- Both checked against the client's `queue_policy` (`nodes`, `auth_sources`) by the server.
    ++ field "node" ((str "node").map Lean.Json.str)
    ++ field "auth_sources" (authSources.map fun ls => Lean.toJson ls)
    -- Absent unless asked for: the server's default is to tell (`QueueEntry.notify`).
    ++ field "notify" (if p.hasFlag "no-notify" then some (Lean.Json.bool false)
        else if p.hasFlag "notify" then some (Lean.Json.bool true) else none)
  if p.hasFlag "notify" && p.hasFlag "no-notify" then
    IO.eprintln "Give --notify or --no-notify, not both."
    return 1
  withClient p fun cfg =>
    apiCall (Client.post cfg "/api/v1/queue" body.compress) fun j => do
      IO.println s!"Queued {Client.label j} ({Client.str j "status"})."

private def queueEntryHandler (p : Parsed) : IO UInt32 := do
  let id := p.positionalArg! "id" |>.as! String
  withClient p fun cfg =>
    apiCall (Client.get cfg s!"/api/v1/queue/{Client.encodeSegment id}") fun j => do
      if p.hasFlag "json" then IO.println j.pretty
      else if p.hasFlag "prompt" then IO.println (Client.str j "prompt")
      else for line in Client.entryDetailLines j do IO.println line

private def queueTaskHandler (p : Parsed) : IO UInt32 := do
  let id := p.positionalArg! "id" |>.as! String
  let tail := (p.flag? "tail" |>.map (·.as! Nat)).getD 20
  withClient p fun cfg => do
    let path := s!"/api/v1/queue/{Client.encodeSegment id}"
    match ← Client.get cfg path with
    | .error e => IO.eprintln e; return 1
    | .ok entry =>
      match ← Client.get cfg s!"{path}/log?logLimit={tail}" with
      | .error e => IO.eprintln e; return 1
      | .ok log =>
        if p.hasFlag "json" then
          IO.println (Lean.Json.mkObj [("entry", entry), ("log", log)]).pretty
          return 0
        match entry.getObjVal? "task" with
        | .ok t@(.obj _) =>
          IO.println s!"Task {Client.label t} of entry {Client.label entry} \
({Client.str entry "status"})"
          for line in (Client.entryDetailLines entry).filter
              (fun l => l.startsWith "Task" || l.startsWith "           ") do
            IO.println line
        | _ => IO.println s!"Entry {Client.label entry} has no task yet ({Client.str entry "status"})."
        let events := (log.getObjVal? "log" |>.toOption).bind (·.getArr?.toOption) |>.getD #[]
        unless events.isEmpty do
          IO.println s!"\nLast {events.size} of {Client.nat log "logTotal"} log events:"
          for ev in events do
            match (Lean.FromJson.fromJson? ev : Except String Orchestra.StreamFormat.Event) with
            | .ok e => IO.println (Orchestra.StreamFormat.format e)
            | .error _ => pure ()
        return 0

private def queueWithdrawHandler (p : Parsed) : IO UInt32 := do
  let id := p.positionalArg! "id" |>.as! String
  let body := match p.flag? "reason" |>.map (·.as! String) with
    | some r => (Lean.Json.mkObj [("reason", Lean.Json.str r)]).compress
    | none   => "{}"
  withClient p fun cfg =>
    apiCall (Client.post cfg s!"/api/v1/queue/{Client.encodeSegment id}/cancel" body) fun j =>
      IO.println s!"Cancelled {Client.str j "label" id}."

private def queueMineHandler (p : Parsed) : IO UInt32 := do
  let limit := (p.flag? "limit" |>.map (·.as! Nat)).getD 20
  let status := match p.flag? "status" |>.map (·.as! String) with
    | some st => s!"&status={Client.encodeSegment st}"
    | none    => ""
  withClient p fun cfg =>
    apiCall (Client.get cfg s!"/api/v1/queue?limit={limit}{status}") fun j => do
      if p.hasFlag "json" then IO.println j.pretty; return
      let (rows, total) := Client.items j
      if rows.isEmpty then IO.println "Nothing queued."
      else
        for r in rows do IO.println (Client.entryListLine r)
        if total > rows.size then IO.println s!"\n{rows.size} of {total}; --limit for more."

private def queueMineCmd : Cmd := `[Cli|
  mine VIA queueMineHandler; ["0.1.0"]
  "List the entries this API client queued, newest first -- for a resident's client, also those the resident queued with queue_task -- with their status, who queued them, their task and the first line of their prompt."

  FLAGS:
    "api-url" : String; "Backend to talk to (default: $ORCHESTRA_API_URL, or http://127.0.0.1:8080)"
    "api-token" : String; "API client token (default: $ORCHESTRA_API_TOKEN)"
    «limit» : Nat; "How many to show (default: 20)"
    status : String; "Only entries in this status: pending, running, done, failed, unfinished or cancelled"
    json; "Print the API's answer as JSON"
]

private def queueSubmitCmd : Cmd := `[Cli|
  submit VIA queueSubmitHandler; ["0.1.0"]
  "Queue a task over the API, as an API client, held to its client file's queue_policy."

  FLAGS:
    "api-url" : String; "Backend to talk to (default: $ORCHESTRA_API_URL, or http://127.0.0.1:8080)"
    "api-token" : String; "API client token (default: $ORCHESTRA_API_TOKEN)"
    p, prompt : String; "What the task is to do"
    "prompt-file" : String; "Read the prompt from a file (- for standard input)"
    upstream : String; "The repository to work on, owner/name"
    backend : String; "The agent backend (default: the client's)"
    model : String; "The model (default: the client's)"
    budget : String; "Budget in USD (default: the policy's max_budget)"
    tools : String; "Comma-separated permissions to grant, e.g. create_pr,comment"
    goal : String; "A short condition that says when the task is done"
    node : String; "The cluster node to run it on, by name (must be in the policy's nodes)"
    "auth-source" : String; "Comma-separated auth source labels to run it on (must be in the policy's auth_sources)"
    notify; "Be told when it ends (the default): a resident by an inbox item, any client through 'orchestra queue completions'"
    "no-notify"; "Do not be told when it ends"
]

private def queueEntryCmd : Cmd := `[Cli|
  entry VIA queueEntryHandler; ["0.1.0"]
  "Show one entry queued over the API, by its id or its task's: what it asks for and is granted, who queued it, every status it went through with who changed it and why, and its task."

  FLAGS:
    "api-url" : String; "Backend to talk to (default: $ORCHESTRA_API_URL, or http://127.0.0.1:8080)"
    "api-token" : String; "API client token (default: $ORCHESTRA_API_TOKEN)"
    prompt; "Print only the entry's whole prompt"
    json; "Print the API's answer as JSON"

  ARGS:
    id : String; "The entry: its number (orchestra#1234 or 1234) or its id"
]

private def queueTaskCmd : Cmd := `[Cli|
  task VIA queueTaskHandler; ["0.1.0"]
  "Show the task an entry queued over the API became -- its state, spend, end reason and pull requests -- and the tail of its log. Takes the entry's id or the task's."

  FLAGS:
    "api-url" : String; "Backend to talk to (default: $ORCHESTRA_API_URL, or http://127.0.0.1:8080)"
    "api-token" : String; "API client token (default: $ORCHESTRA_API_TOKEN)"
    tail : Nat; "How many log events to show (default: 20)"
    json; "Print the API's answers as JSON"

  ARGS:
    id : String; "The entry, or its task: a number (orchestra#1234 or 1234) or an id"
]

private def queueWithdrawCmd : Cmd := `[Cli|
  withdraw VIA queueWithdrawHandler; ["0.1.0"]
  "Cancel an entry queued over the API: withdrawn while pending, stopped while running. Recorded in its history as withdrawn by this client."

  FLAGS:
    "api-url" : String; "Backend to talk to (default: $ORCHESTRA_API_URL, or http://127.0.0.1:8080)"
    "api-token" : String; "API client token (default: $ORCHESTRA_API_TOKEN)"
    reason : String; "Why, for the entry's history"

  ARGS:
    id : String; "The entry: its number (orchestra#1234 or 1234) or its id"
]

/-! ### Following a queued task

`orchestra queue log` reads the log of an entry the client queued (`GET /api/v1/queue/{id}/log`),
compact by default so that an agent reading it does not flood its own context: the final answer
once the task has ended, the last few events while it runs. `--follow` stays on it over
`/sse/v1/queue/{id}/log` until it ends, reconnecting from where it got to. `orchestra queue
completions` is the other half: which of the client's entries have ended. -/

private def printLines (ls : List String) : IO Unit := do
  for l in ls do IO.println l

/-- The view the flags ask for: at most one of them. -/
private def logViewFlag (p : Parsed) : Except String String :=
  match [("final", p.hasFlag "final"), ("summary", p.hasFlag "summary"),
         ("full", p.hasFlag "full"), ("tail", p.hasFlag "tail")].filter (·.2) with
  | [] => .ok "auto"
  | [(v, _)] => .ok v
  | _ => .error "Give at most one of --final, --tail N, --summary and --full."

/-- Print what one frame of a followed log adds, and answer the new cursor, how many history
    events have been printed, and whether the stream is over. -/
private def followFrame (frame : Lean.Json) (full : Bool) (cursor printed : Nat) :
    IO (Nat × Nat × Bool) := do
  let ty := Client.str frame "type"
  let from_ := if ty == "update" then Client.nat frame "historyFrom" else 0
  let (hl, printed) := Client.newHistoryLines frame from_ printed
  printLines hl
  if ty == "end" then
    printLines (Client.endLines frame)
    return (cursor, printed, true)
  for ev in Client.arr frame "events" do
    if Client.nat ev "seq" > cursor then printLines (Client.logItemLines ev full)
  let next := if ty == "update" || Client.str frame "view" == "full" then Client.nat frame "nextSince"
    else Client.nat frame "lastSeq"
  return (max cursor next, printed, false)

private def queueLogHandler (p : Parsed) : IO UInt32 := do
  let id := p.positionalArg! "id" |>.as! String
  let view ← match logViewFlag p with
    | .ok v => pure v
    | .error e => IO.eprintln e; return 1
  let full := view == "full"
  let tailN := (p.flag? "tail" |>.map (·.as! Nat))
  let since := (p.flag? "since" |>.map (·.as! Nat)).getD 0
  let limit := p.flag? "limit" |>.map (·.as! Nat)
  let extra := (match tailN with | some n => s!"&tail={n}" | none => "") ++
    (match limit with | some n => s!"&limit={n}" | none => "")
  let path (since : Nat) := s!"/api/v1/queue/{Client.encodeSegment id}/log?view={view}&since={since}{extra}"
  withClient p fun cfg => do
    -- The first answer by a plain request, so a refusal (an entry that is not this client's, a
    -- bad flag) is the server's sentence rather than a stream that closes.
    let mut cursor := since
    let mut j : Lean.Json := .null
    match ← Client.get cfg (path since) with
    | .ok page => j := page
    | .error e => IO.eprintln e; return 1
    if p.hasFlag "json" then IO.println j.compress
    else if p.hasFlag "follow" && view == "final" && !Client.bool j "ended" then
      IO.println s!"Entry {Client.label j}: {Client.str j "status"}; waiting for it to end…"
    else printLines (Client.logViewLines j full)
    -- The full log a page at a time, to its end.
    while full && Client.bool j "more" do
      cursor := Client.nat j "nextSince"
      match ← Client.get cfg (path cursor) with
      | .ok page => j := page
      | .error e => IO.eprintln e; return 1
      if p.hasFlag "json" then IO.println j.compress
      else for ev in Client.arr j "events" do printLines (Client.logItemLines ev full)
    unless p.hasFlag "follow" do return 0
    if Client.bool j "ended" then return 0
    cursor := if full then Client.nat j "nextSince" else Client.nat j "lastSeq"
    let mut printed := (Client.arr j "history").size
    let mut failures := 0
    repeat
      let stream ← try some <$> Client.openQueueLog cfg id s!"view={view}&since={cursor}{extra}"
        catch _ => pure none
      let mut over := false
      if let some s := stream then
        failures := 0
        try
          repeat
            let some line ← s.nextLine | break
            let some data := Client.sseData line | continue
            let .ok frame := Lean.Json.parse data | continue
            if p.hasFlag "json" then IO.println frame.compress
            let (c, n, o) ← if p.hasFlag "json" then
                pure (max cursor (Client.nat frame "nextSince"), printed,
                  Client.str frame "type" == "end")
              else followFrame frame full cursor printed
            cursor := c; printed := n
            if o then over := true; break
        catch _ => pure ()
        s.close
      if over then return 0
      -- The server ends a stream only when the entry is gone or over; anything else is a dropped
      -- connection, picked up again from the cursor.
      failures := failures + 1
      if failures ≥ 5 then
        IO.eprintln s!"Lost the log stream of {id}; resume with --follow --since {cursor}."
        return 1
      IO.sleep (1000 * failures).toUInt32
    return 0

private def queueCompletionsHandler (p : Parsed) : IO UInt32 := do
  let after := (p.flag? "after" |>.map (·.as! String)).getD (if p.hasFlag "follow" then "latest" else "0")
  let limit := (p.flag? "limit" |>.map (·.as! Nat)).getD 20
  withClient p fun cfg => do
    let j ← match ← Client.get cfg s!"/api/v1/queue/completions?after={Client.encodeSegment after}&limit={limit}" with
      | .ok j => pure j
      | .error e => IO.eprintln e; return 1
    let display (j : Lean.Json) : IO Unit := do
      if p.hasFlag "json" then IO.println j.compress
      else for c in Client.arr j "items" do printLines (Client.completionLines c)
    display j
    let mut cursor := Client.nat j "cursor"
    unless p.hasFlag "follow" do
      unless p.hasFlag "json" do
        if (Client.arr j "items").isEmpty then IO.println "Nothing has ended."
        IO.println s!"(cursor {cursor}: --after {cursor} for what ends next)"
      return 0
    let mut failures := 0
    repeat
      match ← (try some <$> Client.openCompletions cfg cursor catch _ => pure none) with
      | some s =>
        failures := 0
        try
          repeat
            let some line ← s.nextLine | break
            let some data := Client.sseData line | continue
            let .ok frame := Lean.Json.parse data | continue
            display frame
            cursor := max cursor (Client.nat frame "cursor")
        catch _ => pure ()
        s.close
      | none => pure ()
      failures := failures + 1
      if failures ≥ 5 then
        IO.eprintln s!"Lost the completions stream; resume with --follow --after {cursor}."
        return 1
      IO.sleep (1000 * failures).toUInt32
    return 0

private def queueLogCmd : Cmd := `[Cli|
  log VIA queueLogHandler; ["0.1.0"]
  "Show the log of an entry this API client queued (its run's agent events, attempts, validation results and status changes, with credentials redacted). Compact by default: the final answer once it has ended, the last few events while it runs."

  FLAGS:
    "api-url" : String; "Backend to talk to (default: $ORCHESTRA_API_URL, or http://127.0.0.1:8080)"
    "api-token" : String; "API client token (default: $ORCHESTRA_API_TOKEN)"
    final; "Only the final answer and the status"
    tail : Nat; "Only the last N events"
    summary; "One line per attempt: how it ended, validation, pull requests"
    full; "The whole log, every event in full, a page at a time"
    follow; "Keep following it live until it ends, reconnecting if the stream drops"
    since : Nat; "Only items after this seq (to resume; with --full or --follow)"
    «limit» : Nat; "Items per page of --full (default: 200)"
    json; "Print the API's answers (and stream frames) as JSON, one per line"

  ARGS:
    id : String; "The entry, or its task: a number (orchestra#1234 or 1234) or an id"
]

private def queueCompletionsCmd : Cmd := `[Cli|
  completions VIA queueCompletionsHandler; ["0.1.0"]
  "List the entries this API client queued that have ended -- done, failed, unfinished or cancelled -- with their pull requests and the end of their answer, from a cursor; --follow waits for more."

  FLAGS:
    "api-url" : String; "Backend to talk to (default: $ORCHESTRA_API_URL, or http://127.0.0.1:8080)"
    "api-token" : String; "API client token (default: $ORCHESTRA_API_TOKEN)"
    after : String; "Only what ended after this cursor, or 'latest' (default: 0, or 'latest' with --follow)"
    «limit» : Nat; "How many at most (default: 20)"
    follow; "Keep following, printing each completion as it happens"
    json; "Print the API's answers as JSON, one per line"
]

private def queueCmd : Cmd := `[Cli|
  queue VIA queueListHandler; ["0.1.0"]
  "Manage the task queue."

  FLAGS:
    «limit» : Nat; "Maximum number of entries to show (default: 20)"

  SUBCOMMANDS:
    queueAddCmd;
    queueStartCmd;
    queueStatusCmd;
    queueShutdownCmd;
    queueCancelCmd;
    queueRetryCmd;
    queueSubmitCmd;
    queueEntryCmd;
    queueTaskCmd;
    queueWithdrawCmd;
    queueMineCmd;
    queueLogCmd;
    queueCompletionsCmd
]

/-- `orchestra usage` — what every configured authentication source has left.

    The thing to look at when the queue seems stalled: it names the limit that is binding, when
    it lifts, and which model families are affected. -/
private def usageHandler (p : Parsed) : IO UInt32 := do
  let configPath := p.flag? "config" |>.map (·.as! String)
  let appConfig ← loadAppConfig (configPath.map System.FilePath.mk)
  -- As `orchestra run` does (`runHandler`): `--refresh` runs agy with a vault as its home, and the
  -- programs this command starts are found only where no agent can write.
  Exec.hardenPath (← TaskRunner.agentWritableDirs appConfig)
  let backends : List String := match p.flag? "backend" |>.map (·.as! String) with
    | some b => [b]
    | none   => appConfig.agentAuthConfigs.toList.map (fun a => a.name)
  let model := p.flag? "model" |>.map (·.as! String)
  -- Default to a TTL-bounded poll rather than an unconditional one: the usage endpoint meters
  -- requests, and this command is the kind of thing that ends up in a status line or a watch
  -- loop. `--refresh` forces, `--cached` never polls.
  let pollMode := if p.hasFlag "cached" then 0 else if p.hasFlag "refresh" then 2 else 1
  let now ← Usage.nowEpoch
  if backends.isEmpty then
    IO.println "No agent auth sources configured (see the 'agents' block in config.json)."
    return 0
  for backend in backends do
    let labels := Usage.configuredLabels appConfig backend
    if labels.isEmpty then continue
    IO.println s!"{backend}:"
    -- `--refresh` (mode 2) forces a poll even when polling is disabled; the automatic modes honour
    -- the config, so say so rather than silently showing stale numbers.
    if pollMode != 2 && !Usage.pollingEnabled appConfig backend then
      IO.println "  usage polling disabled (poll_usage: false); showing cached data \
— run with --refresh to force one poll"
    for label in labels do
      if pollMode == 2 then
        match ← Usage.refresh appConfig backend label with
        | .error e => IO.println s!"  {label}: poll failed: {e}"
        | .ok _    => pure ()
      else if pollMode == 1 then
        Usage.ensureFresh appConfig backend label
      -- The way back from a block that should not be there.
      --
      -- An observed block outlives its evidence by design: a poll cannot see a model-scoped
      -- window or a billing failure, so neither can retire one, and a run that would prove it
      -- gone is exactly what the block prevents. That is right when the block is right and leaves
      -- no way out when it is not — a misread message can otherwise only be waited out. This is
      -- the way out, and it is deliberately manual: nothing infers that a block was wrong.
      if p.hasFlag "clear_blocks" then
        let st ← Usage.loadState backend label
        if !st.blocks.isEmpty then
          Usage.saveState { st with blocks := #[] }
          IO.println s!"  {label}: forgot {st.blocks.size} observed block(s)"
      let st ← Usage.loadState backend label
      let verdict := match Usage.availabilityOf st model now with
        | .available          => "available"
        | .blocked until' r =>
          match until' with
          | some u => s!"BLOCKED ({r}, resets {Usage.relativeToNow u now})"
          | none   => s!"BLOCKED ({r})"
      let vault := (TaskRunner.authSourceFor appConfig backend (some label)).bind fun src =>
        match src.kind with
        | .googleSignin v agyBinary => some (v, agyBinary)
        | _ => none
      let kind := if (Usage.oauthTokenOf appConfig backend label).isSome then "oauth"
        else if vault.isSome then "google-signin" else "api-key"
      IO.println s!"  {label} [{kind}]: {verdict}"
      -- A Google sign-in held in agy's vault: whether it is still good, as the daemon last found
      -- it (`AgyVault.check`), or as found now with `--refresh`, which has agy refresh it.
      if let some (v, agyBinary) := vault then
        if pollMode == 2 then
          try discard <| AgyVault.check (← AgyVault.ioOps agyBinary) label v
          catch e => IO.println s!"    sign-in check failed: {e}"
        match ← AgyVault.loadStatus label with
        | none => IO.println s!"    sign-in: not checked yet (vault {v})"
        | some st =>
          let state := if st.ok then "valid" else "NOT USABLE"
          let who := (st.email.map (s!" as {·}")).getD ""
          IO.println s!"    sign-in{who}: {state}, checked {Time.secsToIso8601 st.checkedAt}"
          if let some u := st.validUntil then
            IO.println s!"    access token good until {Time.secsToIso8601 u}"
          match st.refreshedAt with
          | some r => IO.println s!"    last refreshed by agy at {Time.secsToIso8601 r}"
          | none => IO.println "    not refreshed by this daemon yet"
          if let some e := st.error then IO.println s!"    error: {e}"
      if let some e := st.lastError then
        IO.println s!"    last poll error: {e}"
      if let some pa := st.pollAfter then
        if pa > now then
          IO.println s!"    not polling until {Usage.relativeToNow pa now} \
(the usage endpoint is rate-limiting requests)"
      -- Blocks before limits, because they are the ones nothing else here can show. The limit
      -- rows come from polls, and a poll reads the account's own windows only — so a limit
      -- observed by a run, on one model family, appears in neither the rows below nor the verdict
      -- above (which is judged for `model`, and defaults to naming none). Without a line of its
      -- own it appears nowhere, and this is the command an operator asks "why did Fable stop?"
      for b in st.blocks do
        if Usage.blockIsLive b now then
          let scope := match b.model with | some m => m | none => "whole account"
          let lifts := match b.untilEpoch with
            | some u => s!", lifts {Usage.relativeToNow u now}"
            | none   => ""
          IO.println s!"    observed ({scope}): {b.reason}{lifts}"
      for l in st.limits do
        let scope := match l.scopeModel with | some m => s!" ({m})" | none => ""
        let resets := match l.resetsAt.bind Usage.parseIso8601 with
          | some r => s!", resets {Usage.relativeToNow r now}"
          | none   => ""
        IO.println s!"    {l.kind.toString}{scope}: {l.percent}% [{l.severity}]{resets}"
      if st.limits.isEmpty && (Usage.oauthTokenOf appConfig backend label).isNone then
        IO.println "    no subscription limits to report (API-key sources are billed per token)"
    -- What a task queued right now would actually be dispatched to. Answers the operator
    -- question the per-source list only implies, and exercises the same resolver the daemon
    -- uses at claim time.
    if p.hasFlag "select" then
      -- Resolved the way a task that names no source is, so the answer is the config's rather
      -- than this command's: a configured pool decides both the candidates and the mode. Listing
      -- every source under a mode of its own would report a dispatch that cannot happen —
      -- `default_auth_source` may name a subset, and it carries its own `default_auth_mode`.
      -- `--auth_mode` still overrides, which is what makes it a simulation: it answers "and if I
      -- set distribute?" without having to edit the config to find out. Absent, the config's own
      -- mode is what gets reported.
      let flagMode := (p.flag? "auth_mode" |>.map (·.as! String)).bind AuthMode.ofString?
      let (pooled, mode) := Usage.resolutionFor appConfig backend [] none flagMode
      -- Empty means the config has nothing to choose between — the legacy flat-token install.
      -- Falling back to every known label keeps the line informative there.
      let candidates := if pooled.isEmpty then labels else pooled
      match ← Usage.selectSource backend candidates mode model with
      | .ok label => IO.println s!"  → would select: {label} ({mode.toString})"
      | .error e  => IO.println s!"  → would select: nothing ({e})"
  return 0

private def usageCmd : Cmd := `[Cli|
  usage VIA usageHandler; ["0.1.0"]
  "Show the usage limits of every configured authentication source."

  FLAGS:
    c, config : String; "Path to config file"
    backend   : String; "Only show this backend (default: all configured)"
    model     : String; "Judge availability for this model (affects model-scoped limits)"
    cached    ;         "Do not poll; report the last stored values"
    refresh   ;         "Force a poll even if the stored values are still fresh"
    «select»  ;         "Also show which source a task queued now would be dispatched to"
    clear_blocks;       "Forget limits observed by a run on the selected sources, then report"
    auth_mode : String; "Selection mode to simulate with --select: ordered (default) or distribute"
]

private def migrateHandler (_ : Parsed) : IO UInt32 := do
  try
    Migrate.run
    return 0
  catch e =>
    IO.eprintln s!"Migration failed: {e}"
    return 1

private def migrateCmd : Cmd := `[Cli|
  migrate VIA migrateHandler; ["0.1.0"]
  "Migrate configuration and state from ~/.agent/ to XDG directories (~/.config/orchestra/ and ~/.local/share/orchestra/)."
]

private def dashboardCmd : Cmd := `[Cli|
  dashboard VIA dashboardHandler; ["0.1.0"]
  "Serve the web dashboard: the JSON API, its SSE streams, and the built front-end."

  FLAGS:
    p, port : Nat; "Port to listen on (default: 8080)"
    host : String; "Address to bind (default: 127.0.0.1; use 0.0.0.0 in a container)"
    password : String; "Password to require (default: $ORCHESTRA_DASHBOARD_PASSWORD or a generated, persisted one). Prefer the environment variable: a command line is visible to every process on the host"
    s, site : String; "Serve the front-end built into this directory (web/dist)"
    c, config : String; "Path to config file (read for the auth-sources page)"
    "session-ttl" : Nat; "Session cookie lifetime in seconds (default: 43200)"
    "secure-cookie"; "Mark the session cookie Secure (the default; kept for compatibility)"
    "insecure-cookie"; "Leave Secure off the session cookie, for plain HTTP on an address other \
than localhost (local development only)"
    "trusted-proxy" : String; "Reverse proxies whose X-Forwarded-For/-Proto are believed: \
addresses or IPv4 networks (a.b.c.d/n), comma-separated (or $ORCHESTRA_TRUSTED_PROXIES)"
    "oidc-issuer" : String; "OpenID Connect issuer URL, to offer a provider login beside the \
password (or $ORCHESTRA_OIDC_ISSUER)"
    "oidc-client-id" : String; "OIDC client id (or $ORCHESTRA_OIDC_CLIENT_ID)"
    "oidc-client-secret-file" : String; "File holding the OIDC client secret (or \
$ORCHESTRA_OIDC_CLIENT_SECRET_FILE, or the secret itself in $ORCHESTRA_OIDC_CLIENT_SECRET)"
    "public-url" : String; "Where browsers reach the dashboard; the OIDC redirect URI is \
<public-url>/api/oidc/callback (or $ORCHESTRA_PUBLIC_URL)"
    "oidc-scopes" : String; "Scopes to request (default: 'openid email profile', plus \
'groups' when --oidc-allow has a group: entry; or $ORCHESTRA_OIDC_SCOPES)"
    "oidc-name" : String; "What the login button calls the provider (or $ORCHESTRA_OIDC_NAME)"
    "oidc-allow" : String; "Who may log in through OIDC: comma-separated sub:<id>, email:<address>, \
group:<name> (or $ORCHESTRA_OIDC_ALLOW)"
    "oidc-groups-claim" : String; "ID-token claim holding groups (default: groups; or \
$ORCHESTRA_OIDC_GROUPS_CLAIM)"
    "no-password-login"; "Refuse browser logins with the password, leaving the OIDC provider \
the only way in; the password stays the bearer token for scripts and the CLI (or \
$ORCHESTRA_DASHBOARD_PASSWORD_LOGIN=false)"
]

-- All optional tool permission tokens recognised by --tools.
private def allOptionalTools : List String :=
  ["create_pr", "merge_pr", "label_issue", "comment", "create_repository"]

/-! ## `orchestra chat` — a session on the backend, from a terminal

`orchestra interactive` is unchanged and still local: it drops you into the agent's own TUI on
the machine you are sitting at. This is the other thing — a conversation the *daemon* holds,
which the dashboard and a phone can be looking at too, and which survives closing this terminal.

Nothing here executes anything. It posts turns and renders the transcript stream, and every
event it prints goes through `StreamFormat.format`, the same renderer `orchestra run` prints
task output with. A chat therefore looks like a run that answers back.
-/

/-- Render one transcript envelope for a terminal.

    Agent events go through the shared formatter; the kinds the agent's own stream cannot carry
    are rendered here, because they are this client's news rather than the agent's. -/
private def renderTranscriptEvent (j : Lean.Json) (said : Option String) : Option String :=
  match Client.str j "kind" with
  | "user"        => some s!"\n> {Client.str j "text"}"
  | "agent"       =>
    match j.getObjVal? "event" |>.toOption with
    | some ev =>
      match (Lean.FromJson.fromJson? ev : Except String StreamFormat.Event) with
      | .ok e    =>
        if StreamFormat.isSystemNoise e then none
        else some (StreamFormat.format (StreamFormat.withoutEchoedResult said e))
      | .error _ => none
    | none => none
  -- Turn boundaries are structure, not content: the prompt below already shows when a turn is
  -- in flight, and printing both says the same thing twice.
  | "turnStarted" => none
  | "turnEnded"   =>
    let cost := match j.getObjValAs? Float "costUsd" |>.toOption with
      | some c => s!" | ${c}"
      | none   => ""
    some s!"[turn done]{cost}"
  | "notice"      => some s!"[{Client.str j "level"}] {Client.str j "message"}"
  | _             => none

/-- Exclusive use of the terminal for one burst of output.

    A chat has two writers — the follower thread printing the transcript, the input loop
    printing the prompt — and unsynchronised they interleave, putting a line of agent output
    through the middle of the prompt. It deliberately does not redraw the prompt afterwards:
    what has been typed so far is held by the terminal's line discipline rather than by this
    process, and a reprinted prompt would appear empty above characters that are still there. -/
private def withTerminal (lock : Std.BaseMutex) (act : IO.FS.Stream → IO Unit) : IO Unit := do
  let out ← IO.getStdout
  lock.lock
  try
    act out
    out.flush
  finally
    lock.unlock

/-- What the agent has said since it last did anything else (`StreamFormat.spokenAfter`), after
    one transcript envelope. A person's turn starts it over, like anything else that is not the
    agent talking. -/
private def saidAfter (said : Option String) (j : Lean.Json) : Option String :=
  match Client.str j "kind" with
  | "agent" =>
    match j.getObjVal? "event" |>.toOption |>.map
        (Lean.FromJson.fromJson? · : Lean.Json → Except String StreamFormat.Event) with
    | some (.ok e) => StreamFormat.spokenAfter said e
    | _            => said
  | "user"  => none
  | _       => said

/-- Print every event in one SSE payload, and answer the highest seq it carried.

    Rendered first and printed second, so one frame reaches the terminal as one burst rather
    than as lines the input loop can get between. -/
private def renderTranscriptPage (lock : Std.BaseMutex) (said : IO.Ref (Option String))
    (payload : Lean.Json) (after : Nat) : IO Nat := do
  let (items, _) := Client.items payload
  let mut last := after
  let mut lines : Array String := #[]
  for item in items do
    last := max last (Client.nat item "seq")
    if let some line := renderTranscriptEvent item (← said.get) then
      lines := lines.push line
    said.modify (saidAfter · item)
  unless lines.isEmpty do
    withTerminal lock fun out => for line in lines do out.putStrLn line
  return last

private def chatSessionPath (id : String) : String :=
  s!"/api/v1/interactive/{Client.encodeSegment id}"

/-- Read one transcript stream until it ends, printing as it goes. `said` is what the agent last
    said, kept across payloads and reconnects: the result that echoes a message can arrive in a
    later payload, or a later stream, than the message did. -/
private partial def drainTranscript (lock : Std.BaseMutex) (said : IO.Ref (Option String))
    (stream : Utils.Http.Stream) (cursor : IO.Ref Nat) : IO Unit := do
  repeat do
    let some line ← stream.nextLine | break
    if let some data := Client.sseData line then
      if let .ok payload := Lean.Json.parse data then
        cursor.set (← renderTranscriptPage lock said payload (← cursor.get))

/-- Follow a session's transcript for as long as someone is attached, reconnecting from the
    cursor whenever the stream drops.

    Run on its own thread while the main one reads the keyboard: a chat where you cannot type
    until the agent has finished talking is not a chat.

    A stream ends for three quite different reasons, and a client that cannot tell them apart is
    a client that goes quiet and says nothing about it. The conversation is over and the server
    closed it deliberately; the connection broke, which for a chat left open on a laptop is the
    common case rather than the exceptional one; or this client detached. Only the last is a
    reason to stop. Reconnecting from `cursor` is exact in both directions — the server replays
    what follows it and nothing else — so a reattach costs neither a missed event nor a repeated
    one.

    Detaching is what `stopped` and `current` are for. This thread spends almost all its time
    blocked inside `nextLine`, so a flag it polled between frames would be read once per event
    and never while it mattered; closing the stream from the other thread is what unblocks it,
    and the flag is what tells it afterwards not to open another. -/
private partial def followTranscript (cfg : Client.Config) (id : String) (lock : Std.BaseMutex)
    (cursor : IO.Ref Nat) (current : IO.Ref (Option Utils.Http.Stream))
    (stopped : IO.Ref Bool) (over : IO.Ref Bool) : IO Unit := do
  let said ← IO.mkRef none
  let mut live ← current.get
  let mut failures := 0
  repeat do
    if let some stream := live then
      try drainTranscript lock said stream cursor catch _ => pure ()
      stream.close
      live := none
      current.set none
    if ← stopped.get then break
    -- The server closes the stream once the session is terminal. Ask which it was rather than
    -- reconnecting forever to a conversation that will never say anything again.
    match ← Client.get cfg (chatSessionPath id) with
    | .ok j =>
      let status := Client.str j "status"
      if status == "ended" || status == "failed" then
        over.set true
        withTerminal lock fun out => out.putStrLn s!"\n[session {status}]"
        break
    | .error _ => pure ()
    IO.sleep (500 + 1000 * min failures 4).toUInt32
    if ← stopped.get then break
    match ← (try some <$> Client.openTranscript cfg id (← cursor.get) catch _ => pure none) with
    | none =>
      failures := failures + 1
      if failures ≥ 5 then
        withTerminal lock fun out => out.putStrLn "\n[lost the transcript stream; the session \
is still on the backend — /quit and reattach with `orchestra chat --session ...`]"
        break
    | some next =>
      -- A clean drop is routine — the server's own connection timeout ends a quiet stream every
      -- few seconds — and since the cursor makes the reattach exact, there is nothing to say
      -- about it. Only a reconnect that had to be retried is news.
      let recovered := failures > 0
      failures := 0
      live := some next
      current.set (some next)
      -- A detach that landed while this was being opened would otherwise leave a stream running
      -- with nobody left to close it.
      if ← stopped.get then
        next.close
        live := none
        current.set none
        break
      if recovered then
        withTerminal lock fun out => out.putStrLn "\n[reconnected]"
  current.set none

/-- Post turns from standard input until it ends.

    A blank line is not a turn — it is someone pressing enter — and `/quit` detaches without
    ending the session, because detaching and ending are different things and only one of them
    can be undone.

    A turn the backend refused becomes the `draft`: it is shown again above the next prompt and
    an empty line re-sends it. Losing what someone typed because a connection blinked is a poor
    trade for four lines of state. -/
private partial def chatInputLoop (cfg : Client.Config) (id : String) (lock : Std.BaseMutex)
    (draft : Option String) : IO Unit := do
  let stdin ← IO.getStdin
  match draft with
  | none   => withTerminal lock fun out => out.putStr "\nyou> "
  | some d => withTerminal lock fun out =>
      out.putStr s!"\n[not sent] {d}\nretry> (enter re-sends it) "
  let line ← stdin.getLine
  -- End of input: the terminal closed, or someone typed Ctrl-D. Detach, do not end.
  if line.isEmpty then return
  let typed := line.trimAscii.toString
  let text := if typed.isEmpty then draft.getD "" else typed
  if text.isEmpty then return ← chatInputLoop cfg id lock none
  if text == "/quit" || text == "/detach" then return
  let body := Lean.Json.compress (Lean.Json.mkObj [("text", Lean.Json.str text)])
  -- The same fifteen minutes the start route gets, and for the same reason: a turn posted to a
  -- session the daemon has put down wakes it first, which is a clone, a token, an MCP server and
  -- a sandbox before anything is answered. At the default thirty seconds the client reports a
  -- failure for a turn that is being delivered, and the retry prompt then sends it twice.
  match ← Client.post cfg s!"{chatSessionPath id}/messages" body (maxTime := 900) with
  | .error e =>
    withTerminal lock fun out => out.putStrLn s!"\nThe turn was not delivered: {e}"
    chatInputLoop cfg id lock (some text)
  | .ok _ => chatInputLoop cfg id lock none

private def chatAttach (cfg : Client.Config) (id : String) (after : Nat) : IO UInt32 := do
  IO.println s!"Attached to session {id}. Type a turn and press enter; /quit detaches without \
ending it."
  let lock ← Std.BaseMutex.new
  let cursor ← IO.mkRef after
  let stopped ← IO.mkRef false
  let over ← IO.mkRef false
  let current ← IO.mkRef (some (← Client.openTranscript cfg id after))
  let follower ← IO.asTask (prio := .dedicated)
    (followTranscript cfg id lock cursor current stopped over)
  try chatInputLoop cfg id lock none
  finally
    -- Closing is what stops the follower: it is blocked on a read that only ends when the
    -- connection does. The flag goes up first, so a reconnect cannot start between the two.
    -- Waited on afterwards so the last frames are printed before the line below, rather than
    -- racing it or being lost when the process exits.
    stopped.set true
    if let some stream ← current.get then stream.close
    let _ ← IO.wait follower
  if ← over.get then
    IO.println "\nThe conversation is over."
  else
    IO.println s!"\nDetached. The session is still running; `orchestra chat --session {id}` \
picks it up, and `orchestra chat --end {id}` ends it."
  return 0

private def chatHandler (p : Parsed) : IO UInt32 := do
  withClient p fun cfg => do
    -- Four different things to do, and exactly one of them per invocation. Silently preferring
    -- whichever was checked first is how a mistyped flag becomes "why did that do nothing" —
    -- `--session x --budget 3` looked like it set a budget and did not, and `--list --end x`
    -- listed and left the session up.
    let startFlags := ["upstream", "fork", "backend", "model", "budget", "tools", "resume-from",
                       "identity"]
      |>.filter (fun f => (p.flag? f).isSome)
      |>.map ("--" ++ ·)
    let modes := [("--list", p.hasFlag "list"),
                  ("--end", (p.flag? "end").isSome),
                  ("--session", (p.flag? "session").isSome),
                  ("--resident", (p.flag? "resident").isSome),
                  (", ".intercalate startFlags, !startFlags.isEmpty)]
      |>.filter (·.2) |>.map (·.1)
    if modes.length > 1 then
      IO.eprintln s!"{", ".intercalate modes} are different things; give one of them."
      return 1
    -- List
    if p.hasFlag "list" then
      return ← apiCall (Client.get cfg "/api/v1/interactive") fun j => do
        let (rows, total) := Client.items j
        if rows.isEmpty then
          IO.println "No sessions."
        else
          IO.println s!"{padRight "SESSION" 22} {padRight "STATUS" 9} {padRight "REPO" 28} \
{padRight "TURNS" 6} TITLE"
          IO.println (String.ofList (List.replicate 96 '-'))
          for r in rows do
            IO.println s!"{padRight (Client.str r "id") 22} \
{padRight (Client.str r "status") 9} {padRight (Client.str r "fork") 28} \
{padRight (toString (Client.nat r "turnCount")) 6} {Client.str r "title"}"
          if total > rows.size then
            IO.println s!"\n{rows.size} of {total}."
    -- End
    if let some idFlag := p.flag? "end" then
      let id := idFlag.as! String
      return ← apiCall (Client.delete cfg (chatSessionPath id)) fun _ => do
        IO.println s!"Session {id} ended."
    -- Attach to one that exists. The transcript is replayed from the beginning, because a
    -- person re-attaching wants to see what was said, not an empty screen above a live tail.
    if let some idFlag := p.flag? "session" then
      let id := idFlag.as! String
      match ← Client.get cfg (chatSessionPath id) with
      | .error e => IO.eprintln e; return 1
      | .ok _    => return ← chatAttach cfg id 0
    -- A resident, by name: its session is the one it always has. Its transcript is long, so the
    -- replay starts near its end rather than at the beginning of its life.
    if let some nameFlag := p.flag? "resident" then
      let name := nameFlag.as! String
      match ← Client.get cfg s!"/api/v1/residents/{Client.encodeSegment name}" with
      | .error e => IO.eprintln e; return 1
      | .ok j =>
        let seq := Client.nat j "lastEventSeq"
        return ← chatAttach cfg (Client.str j "sessionId") (if seq > 40 then seq - 40 else 0)
    -- Otherwise start one.
    let some upstream := p.flag? "upstream" |>.map (·.as! String)
      | do IO.eprintln "Give --upstream and --fork to start a session, --session to attach to \
one, --list to see them, or --end to end one."
           return 1
    let some fork := p.flag? "fork" |>.map (·.as! String)
      | do IO.eprintln "A session needs --fork as well as --upstream."
           return 1
    let mut fields : List (String × Lean.Json) :=
      [("upstream", Lean.Json.str upstream), ("fork", Lean.Json.str fork)]
    if let some b := p.flag? "backend" then
      fields := fields ++ [("backend", Lean.Json.str (b.as! String))]
    if let some m := p.flag? "model" then
      fields := fields ++ [("model", Lean.Json.str (m.as! String))]
    if let some bud := p.flag? "budget" then
      -- A budget that did not parse used to be dropped, and the session ran on the 20.0
      -- default: the one flag whose whole purpose is to bound spending, ignored in silence.
      let raw := bud.as! String
      let some amount := parseFloat? raw
        | do IO.eprintln s!"--budget takes an amount in dollars; '{raw}' is not one."
             return 1
      fields := fields ++ [("budget", Lean.toJson amount)]
    if let some t := p.flag? "tools" then
      let names := ((t.as! String).splitOn ",").map (·.trimAscii.toString)
                     |>.filter (!·.isEmpty)
      if let .error e := checkNoProjectTools "--tools" names then
        IO.eprintln e
        return 1
      unless names == ["all"] do
        fields := fields ++ [("tools", Lean.Json.arr (names.map Lean.Json.str).toArray)]
    if let some r := p.flag? "resume-from" then
      fields := fields ++ [("resumeFrom", Lean.Json.str (r.as! String))]
    if let some idn := p.flag? "identity" then
      fields := fields ++ [("identity", Lean.Json.str (idn.as! String))]
    IO.println "Starting a session; this clones the repository and launches the agent..."
    -- The default 30 s is a read-a-file-off-disk timeout. This route clones a repository, mints
    -- a token, starts an MCP server and launches an agent inside the sandbox before it answers,
    -- and a client that gives up at 30 s reports a failure for a session that is starting
    -- perfectly well — and then leaves it running with nobody attached.
    match ← Client.post cfg "/api/v1/interactive"
            (Lean.Json.compress (Lean.Json.mkObj fields)) (maxTime := 900) with
    | .error e => IO.eprintln e; return 1
    | .ok j    => chatAttach cfg (Client.str j "id") 0

private def chatCmd : Cmd := `[Cli|
  chat VIA chatHandler; ["0.1.0"]
  "Talk to an agent the backend holds open: a session the dashboard and a phone can see too."

  FLAGS:
    upstream     : String; "Upstream repository in 'owner/repo' format"
    fork         : String; "Fork repository in 'owner/repo' format"
    session      : String; "Attach to an existing session by id instead of starting one"
    resident     : String; "Talk to this resident (its one session, through its inbox)"
    list;                  "List sessions and exit"
    "end"        : String; "End the session with this id and exit"
    backend      : String; "Agent backend (default: claude; it is the only one that can host a session)"
    model        : String; "Model override passed to the agent"
    budget       : String; "Maximum spend in USD for the whole session (default: 20.0)"
    tools        : String; "Comma-separated optional tools to enable, or 'all' (default: all)"
    "resume-from" : String; "Start a session that picks up the conversation of this one"
    identity     : String; "Hold the session under this identity: its memory is mounted for the \
agent"
    "api-url" : String; "Backend to talk to (default: $ORCHESTRA_API_URL, or \
http://127.0.0.1:8080)"
    "api-token" : String; "Shared secret (default: $ORCHESTRA_DASHBOARD_PASSWORD, or the \
persisted one)"
]

/-! ## `orchestra resident` — the residents the daemon keeps

A resident is an identity with one session that never ends (`docs/design/resident-sessions.md`).
Everything here goes through the API, as `orchestra chat` does. -/

/-- Dollars to the cent. -/
private def usd (x : Float) : String := s!"${Resident.TaskSpend.usd x}"

private def residentLine (r : Lean.Json) : String :=
  let paused := match (r.getObjValAs? String "pausedReason").toOption with
    | some why => s!" ({why})"
    | none => ""
  let budget := match (r.getObjValAs? Float "budgetPerDay").toOption with
    | some b => s!"{usd ((r.getObjValAs? Float "spentToday").toOption.getD 0.0)} of {usd b}"
    | none   => "not configured"
  s!"{padRight (Client.str r "name") 20} {padRight (Client.str r "state" ++ paused) 22} \
{padRight (toString (Client.nat r "inboxReady")) 6} {budget}"

private def inboxLine (i : Lean.Json) : String :=
  let text := ((i.getObjVal? "payload").toOption.bind (·.getObjValAs? String "text" |>.toOption))
    |>.getD ""
  let first := (text.splitOn "\n").headD "" |>.trimAscii.toString
  let first := if first.length > 60 then (first.take 57).toString ++ "..." else first
  s!"{padRight (toString (Client.nat i "id")) 6} {padRight (Client.str i "state") 10} \
{padRight (Client.str i "source") 22} {padRight (Client.str i "receivedAt") 21} {first}"

/-- One scheduled wake-up, as `orchestra resident schedules` lists it. -/
private def scheduleLine (s : Lean.Json) : String :=
  let what := if Client.str s "kind" == "cron" then
      s!"cron \"{Client.str s "spec"}\" in {Client.str s "timezone"}"
    else s!"once at {Client.str s "spec"}"
  let next := match Client.str s "nextFire" with | "" => "" | t => s!", next {t}"
  let last := match Client.str s "lastFired" with | "" => "" | t => s!", last fired {t}"
  let state := match Client.str s "state" with | "scheduled" | "" => "" | st => s!" [{st}]"
  let missed := if Client.str s "missed" == "skip" then ", missed runs skipped" else ""
  let untrusted := if (s.getObjValAs? Bool "trusted").toOption == some false then ", untrusted"
    else ""
  let prompt := ((Client.str s "prompt").splitOn "\n").headD "" |>.trimAscii.toString
  let prompt := if prompt.length > 60 then (prompt.take 57).toString ++ "..." else prompt
  s!"{padRight (toString (Client.nat s "id")) 5} {what}{next}{last}{missed}{untrusted}{state} \
(by {Client.str s "createdBy"}) — {prompt}"

private def residentHandler (p : Parsed) : IO UInt32 := do
  let args := (p.variableArgsAs? String |>.getD #[]).toList
  let cmd ← match Resident.parseCommand args with
    | .ok c    => pure c
    | .error e => IO.eprintln e; return 1
  withClient p fun cfg => do
    let (path, write) := cmd.route
    let flagStr (flag : String) : Option String := p.flag? flag |>.map (·.as! String)
    if let .unschedule _ _ := cmd then
      return ← apiCall (Client.delete cfg path) fun j => IO.println (Client.str j "message")
    if let .scheduleTrust _ _ trusted := cmd then
      let body := Lean.Json.compress (Lean.Json.mkObj [("trusted", Lean.Json.bool trusted)])
      return ← apiCall (Client.put cfg path body) fun j => IO.println (Client.str j "message")
    if let .budget _ usd := cmd then
      let call := match usd with
        | some n => Client.put cfg path (Lean.Json.mkObj [("budgetPerDay", .num n)]).compress
        | none   => Client.delete cfg path
      return ← apiCall call fun j => IO.println (Client.str j "message")
    if let .maxTasks _ limit := cmd then
      let call := match limit with
        | some n => Client.put cfg path
            (Lean.Json.mkObj [("maxTasksPerDay", Lean.ToJson.toJson n)]).compress
        | none   => Client.delete cfg path
      return ← apiCall call fun j => IO.println (Client.str j "message")
    if let .schedule _ := cmd then
      let prompt ← match flagStr "prompt-file" with
        | some f =>
          match ← (IO.FS.readFile f).toBaseIO with
          | .ok text => pure (some text)
          | .error e => IO.eprintln s!"cannot read {f}: {e}"; return (1 : UInt32)
        | none => pure (flagStr "prompt")
      let body ← match Resident.scheduleBody (flagStr "at") (flagStr "cron") (flagStr "tz") prompt
          (flagStr "missed") with
        | .ok b => pure b
        | .error e => IO.eprintln e; return (1 : UInt32)
      return ← apiCall (Client.post cfg path body.compress) fun j =>
        IO.println (Client.str j "message")
    if write then
      let watchArgs (stream : String) (topic : Option String) (full : Bool) : String :=
        let key := Lean.Json.mkObj ([("stream", Lean.Json.str stream)] ++
          (topic.map fun t => [("topic", Lean.Json.str t)]).getD [])
        let opt (flag : String) : List (String × Lean.Json) :=
          match p.flag? flag |>.map (·.as! String) with
          | some v => [(flag, Lean.Json.str v)]
          | none => []
        Lean.Json.compress (Lean.Json.mkObj ([("key", key)] ++ opt "feed" ++
          (if full then opt "until" ++ opt "note" else [])))
      let body := match cmd with
        | .send _ text => Lean.Json.compress (Lean.Json.mkObj [("text", Lean.Json.str text)])
        | .watch _ s t   => watchArgs s t true
        | .unwatch _ s t => watchArgs s t false
        | _            => "{}"
      return ← apiCall (Client.post cfg path body (maxTime := 900)) fun j => do
        match cmd with
        | .send name _ =>
          if (j.getObjValAs? Bool "queued").toOption.getD false then
            IO.println s!"Queued in {name}'s inbox as item {Client.nat j "inboxItem"}: \
{Client.str j "why"}."
          else
            IO.println s!"Handed to {name}; follow it with `orchestra chat --resident {name}`."
        | .pause n  => IO.println s!"Resident {n} paused."
        | .resume n => IO.println s!"Resident {n} resumed."
        | .reset n  => IO.println s!"Resident {n}'s conversation was reset; the next turn starts a \
new one."
        | .watch _ _ _ | .unwatch _ _ _ => IO.println (Client.str j "message")
        | _ => pure ()
    apiCall (Client.get cfg path) fun j => do
      match cmd with
      | .list =>
        let (rows, _) := Client.items j
        if rows.isEmpty then IO.println "No residents."
        else
          IO.println s!"{padRight "RESIDENT" 20} {padRight "STATE" 22} {padRight "INBOX" 6} TODAY"
          IO.println (String.ofList (List.replicate 72 '-'))
          for r in rows do IO.println (residentLine r)
      | .show _ =>
        IO.println (residentLine j)
        IO.println s!"  session {Client.str j "sessionId"}, {Client.nat j "turnCount"} turns, \
last active {Client.str j "lastActivityAt"}, budget day {Client.str j "budgetDay"}"
        if let some line := Resident.TaskSpend.line? j then IO.println s!"  today: {line}"
        if let .ok at_ := j.getObjValAs? String "budgetSetAt" then
          let configured := match (j.getObjValAs? Float "configuredBudgetPerDay").toOption with
            | some c => s!" (configured: {usd c})"
            | none   => ""
          IO.println s!"  daily budget set by the operator at {at_}{configured}"
        if let .ok n := j.getObjValAs? Nat "maxTasksPerDay" then
          let set := match (j.getObjValAs? String "maxTasksSetAt").toOption with
            | some at_ => s!", set by the operator at {at_} \
(configured: {Client.nat j "configuredMaxTasksPerDay"})"
            | none     => ""
          IO.println s!"  tasks it may queue a day: {n}{set}"
        if let .ok e := j.getObjValAs? String "error" then IO.println s!"  last error: {e}"
        let inbox := (j.getObjVal? "inbox").toOption.getD Lean.Json.null
        let (items, total) := Client.items inbox
        unless items.isEmpty do
          IO.println s!"\n  Inbox ({total} item{if total == 1 then "" else "s"}, newest first):"
          for i in items do IO.println s!"  {inboxLine i}"
        let ss := (j.getObjVal? "schedules" |>.toOption).bind (·.getArr?.toOption) |>.getD #[]
        unless ss.isEmpty do
          IO.println s!"\n  Scheduled wake-ups ({ss.size}):"
          for sc in ss do IO.println s!"  {scheduleLine sc}"
      | .inbox _ =>
        let (items, total) := Client.items j
        if items.isEmpty then IO.println "The inbox is empty."
        else
          IO.println s!"{padRight "ITEM" 6} {padRight "STATE" 10} {padRight "SOURCE" 22} \
{padRight "RECEIVED" 21} TEXT"
          for i in items do IO.println (inboxLine i)
          if total > items.size then IO.println s!"\n{items.size} of {total}."
      | .watches _ =>
        let ws := (j.getObjVal? "watches" |>.toOption).bind (·.getArr?.toOption) |>.getD #[]
        if ws.isEmpty then IO.println "Nothing is being watched."
        else for w in ws do
          let topic := match Client.str w "topic" with | "" => " (every topic)" | t => s!" > {t}"
          let lapses := match Client.str w "until" with | "" => "" | t => s!", until {t}"
          let note := match Client.str w "note" with | "" => "" | n => s!" — {n}"
          IO.println s!"- {Client.str w "feed"}: #{Client.str w "stream"}{topic}{lapses}{note}"
      | .schedules _ =>
        let ss := (j.getObjVal? "schedules" |>.toOption).bind (·.getArr?.toOption) |>.getD #[]
        if ss.isEmpty then IO.println "Nothing is scheduled."
        else for sc in ss do IO.println (scheduleLine sc)
      | _ => pure ()

private def residentCmd : Cmd := `[Cli|
  resident VIA residentHandler; ["0.1.0"]
  "Residents: identities with one session that never ends. \
`list`, `show NAME`, `inbox NAME`, `pause NAME`, `resume NAME`, `reset NAME`, `send NAME TEXT…`, \
`watches NAME`, `watch NAME STREAM [TOPIC…]`, `unwatch NAME STREAM [TOPIC…]`, `schedules NAME`, \
`schedule NAME (--at TIME | --cron EXPR) [--tz ZONE] (--prompt TEXT | --prompt-file FILE)`, \
`unschedule NAME ID`, `schedule-trust NAME ID trusted|untrusted`, \
`budget NAME USD|configured`, `max-tasks NAME NUMBER|configured`."

  FLAGS:
    "api-url" : String; "Backend to talk to (default: $ORCHESTRA_API_URL, or \
http://127.0.0.1:8080)"
    "api-token" : String; "Shared secret or API client token (default: $ORCHESTRA_API_TOKEN, then \
$ORCHESTRA_DASHBOARD_PASSWORD, or the persisted one)"
    feed : String; "watch/unwatch: the feed, when the resident has more than one"
    «until» : String; "watch: when it lapses — an instant, or a span from now (90m, 12h, 3d)"
    note : String; "watch: why, for later"
    «at» : String; "schedule: once, at an instant (2026-12-10T09:00 in --tz, or …Z) or a span \
from now (90m, 2h)"
    cron : String; "schedule: recurring, on a cron expression (\"0 9 * * 1-5\")"
    tz : String; "schedule: the time zone --cron and --at are read in (default: the resident's)"
    prompt : String; "schedule: what the resident is handed when it fires"
    "prompt-file" : String; "schedule: read the prompt from this file"
    missed : String; "schedule: a run missed while nobody was there — once (default) or skip"

  ARGS:
    ...args : String; "The command and the resident's name"
]

private def interactiveHandler (p : Parsed) : IO UInt32 := do
  let upstreamStr := p.flag? "upstream" |>.map (·.as! String)
  let resumeId    := p.flag? "resume"   |>.map (·.as! String)
  let forkStr     := p.flag? "fork"     |>.map (·.as! String)
  let toolsStr    := p.flag? "tools"    |>.map (·.as! String)
  let backend     := p.flag? "backend"  |>.map (·.as! String)
  if let .error e := checkBackend? backend then
    IO.eprintln s!"--backend: {e}"
    return 1
  let model       := p.flag? "model"    |>.map (·.as! String)
  let budget      := p.flag? "budget"   |>.bind (fun f => parseFloat? (f.as! String)) |>.getD 4.0
  let debug       := p.hasFlag "debug"
  let configPath  := p.flag? "config"   |>.map (·.as! String)
  let authSource  := p.flag? "auth_source" |>.map (·.as! String)
  let authSources := (p.flag? "auth_sources" |>.map (·.as! String)).map
    (fun s => (s.splitOn ",").map (·.trimAscii.toString) |>.filter (!·.isEmpty)) |>.getD []
  -- Left as `none` when the flag is absent, so an interactive run takes the backend's
  -- `default_auth_mode` like every other path rather than forcing `ordered` onto a pool.
  let authMode    := (p.flag? "auth_mode" |>.map (·.as! String)).bind AuthMode.ofString?
  -- Both flags or neither, as everywhere else: with neither, this is a repository-independent
  -- session — a sandbox with an empty workspace, which is how you get a
  -- look at what a repository-independent task sees.
  let repo : Option RepoPair ← match upstreamStr, forkStr with
    | none, none => pure none
    | some u, some f =>
      pure (some { upstream := ← IO.ofExcept (Repository.parse u)
                 , fork     := ← IO.ofExcept (Repository.parse f) })
    | _, _ => throw (.userError "--upstream and --fork are given together or not at all")
  let requested : List String := match toolsStr with
    | none | some "all" => allOptionalTools
    | some s => s.splitOn ","
  if let .error e := checkNoProjectTools "--tools" requested then
    IO.eprintln e
    return 1
  -- The repository-scoped tools are not offered to a session that has no repository; the MCP
  -- server refuses them anyway, and `--tools all` should not read as a promise it cannot keep.
  -- Through the same helper a queued task goes through, so `--tools create_pr` typed at a session
  -- with no repository is reported rather than dropped in silence — but not `--tools all` or its
  -- absence, which named nothing in particular and would say this on every such session.
  let namedTools := match toolsStr with
    | some s => s != "all"
    | none   => false
  let allowedTools ← Server.withoutRepoScopedTools repo requested (warn := namedTools)
  let appConfig ← loadAppConfig (configPath.map System.FilePath.mk)
  let jwt ← GitHub.createJWT appConfig.appId appConfig.privateKeyPath
  let installationId : Option Nat ← match appConfig.installationId with
    | some id => pure (some id)
    | none    =>
      match repo, appConfig.defaultOrganization with
      | some r, _      => some <$> GitHub.getInstallationId jwt r.fork.owner
      | none,   some o => some <$> GitHub.getInstallationId jwt o
      | none,   none   => pure none
  let token ← match installationId with
    | some id => GitHub.createInstallationToken jwt id
    | none    => pure ""
  -- Not under kleis: `setupGhAuth` writes the installation token into `~/.config/gh/hosts.yml`,
  -- which the sandbox can read, and the point of kleis is that nothing there holds a token.
  unless token.isEmpty || appConfig.kleis.isSome do GitHub.setupGhAuth token
  let backendName := backend.getD "claude"
  let execBackend ← match ← Exec.resolve appConfig.execution with
    | .ok b => pure b
    | .error e =>
      IO.eprintln s!"Cannot launch the agent: {e}"
      return 1
  -- On a backend that keeps workspaces, an interactive session gets one too, under an id of its
  -- own: the person can leave and pick it up again later with `--resume`, and a queued task can be
  -- picked up the same way — its tree, its build and its conversation.
  let persistent := execBackend.persistentWorkspaces
  if resumeId.isSome && !persistent then
    IO.eprintln "--resume needs an execution backend that keeps workspaces (kubernetes with \
execution.options.task_volumes); this one starts every session afresh."
    return 1
  let sessionId := s!"interactive-{← Orchestra.Exec.randomHex 6}"
  -- The upstream with the PAT where a `github.pats` entry vouches for it and the App cannot reach
  -- it, as a task's (`TaskRunner.TaskGitHubAuth.upstreamToken`): for the checkout and for the
  -- default branch's configuration. The fork with the installation token.
  let upstreamToken ← match repo with
    | some r => if token.isEmpty then pure token else
      TaskRunner.TaskGitHubAuth.sessionUpstreamToken appConfig jwt r.fork r.upstream token
    | none => pure token
  let repoPath ← match repo with
    | some r =>
      if persistent then
        Repo.ensureTaskCheckout r.fork r.upstream sessionId (token := some upstreamToken)
          (forkToken := some token)
      else do
        IO.println s!"Cloning/updating {r.fork}..."
        -- With the token explicitly: under kleis there is no hosts.yml login to fall back on.
        let p ← Repo.ensureCloned r.fork r.upstream
          (token := if token.isEmpty then none else some upstreamToken)
          (forkToken := if token.isEmpty then none else some token)
        IO.println s!"  Repo at {p}"
        pure p
    | none =>
      if persistent then Repo.ensureTaskWorkspace sessionId
      else do
        IO.println "Preparing the scratch workspace (no repository)..."
        let p ← Repo.ensureAdhocWorkspace
        IO.println s!"  Workspace at {p}"
        pure p
  let (mcpBind, mcpPorts, mcpToken) ← Exec.mcpBinding execBackend
  let serverState : Server.State := {
    repo
    installationId
    allowedTools
    appId          := appConfig.appId
    privateKeyPath := appConfig.privateKeyPath
    -- As in `TaskRunner`: one session, one repository, so the token resolves once here. A
    -- repository-independent session takes `github.pat`, which none of the tools it is left
    -- holding can spend — `withoutRepoScopedTools` above has already withheld every one.
    pat            := repo.map (fun r => appConfig.patFor r.upstream) |>.getD appConfig.pat
    authToken           := mcpToken
    defaultOrganization := appConfig.defaultOrganization
    kleis               := appConfig.kleis
  }
  let (port, shutdown) ← Server.start serverState (bindHost := mcpBind)
    (portRange := mcpPorts)
  IO.println s!"  MCP server on port {port}"
  let agentDef := match backend with
    | some "pi"   => AgentDef.pi
    | some "vibe" => AgentDef.vibe
    | some "agy"  => AgentDef.agy
    | _           => AgentDef.claude
  let extraPorts := appConfig.agentAuthConfigs.find? (fun c => c.name == backendName)
    |>.map (·.extraPorts) |>.getD #[]
  -- Interactive sessions go through the same resolver as queued and one-shot runs, so an
  -- account the daemon has already found to be out of quota is not handed to a human either.
  let resolved ← match ← Usage.resolveLabel appConfig backendName authSources authSource
                          authMode model with
    | .ok label => pure label
    | .error e  =>
      IO.eprintln s!"No usable authentication source for '{backendName}': {e}"
      shutdown
      return 1
  let apiKeyEnv ← TaskRunner.resolveAuthEnv appConfig agentDef backendName resolved
  if let some label := resolved then
    IO.println s!"  Auth source: {label}"
    Usage.markUsed backendName label
  -- The same session a queued task gets, for the same reasons: it is what carries the checkout
  -- to wherever the agent runs, and what brings it back when the person is done with it.
  -- The default branch's, not the checkout's: a session that came back to a tree its agent wrote
  -- must not have that agent choose what it runs in (`Repo.prepareScripts`).
  let repoConfig ← match repo with
    | some r =>
      RepoConfig.loadDefaultBranchConfig r.fork r.upstream sessionId repoPath
        (if token.isEmpty then none else some upstreamToken)
    | none => pure {}
  -- The conversation to reopen, when picking up a queued task: the session id its run recorded. An
  -- earlier interactive session recorded none; its conversation is in the restored home all the
  -- same, and the agent's own `/resume` lists it.
  let agentResume : Option String ← match resumeId with
    | some rid => do pure ((← TaskStore.loadTask rid).bind (·.sessionId))
    | none     => pure none
  let seedDir ← if persistent then repo.mapM (Repo.seedPath ·.fork) else pure none
  let session ← (try execBackend.openSession {
    workdir := repoPath
    taskId  := if persistent then some sessionId else none
    continuesFrom := resumeId
    seedDir
    grants  := Sandbox.grantsFor agentDef.sandboxPaths appConfig.additionalSandboxPaths repoPath
                 false appConfig.pluginDirs #[]
    label   := if persistent then sessionId else "interactive"
    repo    := repo.map (·.upstream.toString)
    image   := repoConfig.image }
    catch e => do
      if persistent then Repo.removeTaskDir repoPath
      throw e)
  -- A token of its own, as a queued task gets, revoked however the session ends.
  let kleisFacts : Option Kleis.TaskFacts := appConfig.kleis.map fun kc => {
    taskId := s!"interactive-{session.id}", repo, tools := allowedTools, pushPrefix := kc.pushPrefix
    org := appConfig.defaultOrganization }
  -- Derived from `default_spec` when there is one — a session started here names no identity, so
  -- that is the only source it can have — and otherwise minted, as before.
  let kleisPrepared ← match appConfig.kleis, kleisFacts with
    | some kc, some facts =>
      try Kleis.prepareFor (some kc) {} none facts []
      catch e => do shutdown; session.close; throw e
    | _, _ => pure none
  let kleisMinted ← match appConfig.kleis, kleisFacts, kleisPrepared with
    | _, _, some p => pure (some p.minted)
    | some kc, some facts, none =>
      try some <$> Kleis.mint kc facts
      catch e => do shutdown; session.close; throw e
    | _, _, _ => pure none
  let revokeKleis : IO Unit := do
    if let (some kc, some m) := (appConfig.kleis, kleisMinted) then
      try Kleis.revoke kc m catch e => IO.eprintln s!"  Warning: could not revoke the kleis token: {e}"
  let kleisLaunch ← match appConfig.kleis, kleisMinted, kleisPrepared with
    | some kc, _, some p =>
      try
        let bundle ← Kleis.setupBundle kc p.setup
        let fileGrants ← Kleis.installFiles session p.setup.files
        pure (some (Kleis.launchDerived kc p bundle fileGrants))
      catch e => do revokeKleis; shutdown; session.close; throw e
    | some kc, some m, none =>
      try some <$> (Kleis.launch kc m <$> withKleis kc (kleisBundle none))
      catch e => do revokeKleis; shutdown; session.close; throw e
    | _, _, _ => pure none
  let kleisPrompt : Option String := match kleisPrepared with
    | some p => some (Kleis.cardPrompt p.card)
    | none   => kleisFacts.map Kleis.systemPrompt
  IO.println s!"  Running in: {session.id}"
  IO.println "  Launching agent..."
  let result ← try
      Sandbox.launchAgent agentDef repoPath "" port token
        (debug := debug) (pluginDirs := appConfig.pluginDirs)
        (model := model) (budget := budget)
        (extraEnv := apiKeyEnv) (extraPorts := extraPorts)
        (additionalPaths := appConfig.additionalSandboxPaths)
        (interactiveAgent := true) (session := session) (mcpToken := mcpToken)
        (resume := agentResume)
        (kleis := kleisLaunch) (systemPrompt := kleisPrompt)
    finally
      -- Revoked first: a close that throws must not leave the token live.
      revokeKleis
      try session.close finally
        if persistent then Repo.removeTaskDir repoPath
  IO.println s!"  Agent exited with code {result.exitCode}"
  if persistent then
    IO.println s!"  Workspace kept. Pick it up again with: orchestra interactive --resume {sessionId} \
(plus the same --upstream/--fork)"
  shutdown
  return if result.exitCode == 0 then 0 else 1

private def interactiveCmd : Cmd := `[Cli|
  interactive VIA interactiveHandler; ["0.1.0"]
  "Drop into the agent's interactive TUI inside a sandboxed environment."

  FLAGS:
    c, config   : String; "Path to config file (default: ~/.agent/config.json)"
    d, debug;             "Print the landrun command before executing it"
    upstream    : String; "Upstream repository in 'owner/repo' format (omit with --fork for a session with no repository)"
    fork        : String; "Fork repository in 'owner/repo' format (given together with --upstream, or not at all)"
    tools       : String; "Comma-separated optional tools to enable, or 'all' (default: all)"
    backend     : String; "Agent backend: claude (default), vibe, pi, agy"
    model       : String; "Model override passed to the agent"
    budget      : String; "Maximum spend in USD (default: 4.0)"
    auth_source : String; "Authentication source label to use (overrides default_auth_source)"
    auth_sources : String; "Comma-separated candidate auth source labels, tried per --auth_mode"
    auth_mode   : String; "How to pick among --auth_sources: ordered (default) or distribute"
    resume      : String; "Task or interactive-session id whose kept workspace to pick up (backends with per-task workspaces)"
]

private def defaultHandler (_ : Parsed) : IO UInt32 := do
  IO.eprintln "Use a subcommand. Try 'orchestra --help'."
  return 1

def orchestraCmd : Cmd := `[Cli|
  orchestra VIA defaultHandler; ["0.1.0"]
  "CLI tool for managing and sandboxing coding agents."

  SUBCOMMANDS:
    runCmd';
    interactiveCmd;
    chatCmd;
    residentCmd;
    mcpServerCmd;
    prepareCmd;
    cleanupCmd;
    tasksCmd;
    taskCmd;
    seriesCmd;
    tagCmd;
    resumeCmd;
    queueCmd;
    listenerCmd;
    configCmd;
    usageCmd;
    migrateCmd;
    dashboardCmd
]

def main (args : List String) : IO UInt32 := do
  Utils.unbufferIfPiped
  gRawArgs.set args
  -- The one-time carry-over of the JSON record directories. Before anything reads a record, and
  -- wrapped: a database that cannot be imported into is a reason to say so, not a reason for the
  -- binary to refuse to run — every command that does not touch a record still works.
  try
    Store.Import.run
  catch e =>
    IO.eprintln s!"[orchestra] legacy import failed: {e}"
  orchestraCmd.validate args
