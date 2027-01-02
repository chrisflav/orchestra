import Orchestra.Effects
import Orchestra.Server

/-!
# A fake world for code written against the capability classes

`Fake.M` is a pure monad — `EStateM` over a `Fake.World` — with an instance of every class in
`Orchestra.Effects`. A function generic in its monad runs here exactly as it runs in `IO`, except
that the clock is a field, the store is two arrays, the probe answers from a script and records
what it was sent, a wait moves the clock on, GitHub records the pull requests, merges, labels and
comments it was asked for instead of making them, the queue is three arrays and a list, the task
records, run states, listener states, sessions and a resident's tables are arrays too, the
configuration files and the zones besides UTC are lists, ids are counted, and a logged line is kept
rather than printed. Nothing here touches the
network, the database or the real time, so a test built on it needs no `withTempData`, cannot
flake on timing, and can reach states (a 429 with a given `retry-after`, a clock five minutes on,
a history write that fails) the `IO` instances give no handle on. See `docs/effects.md`.

`EStateM` rather than `StateT` over `Except`: a thrown error keeps the state it was thrown in, as a
write made in `IO` before a later failure stays made. A caught failure therefore still shows
in `log` and `probeCalls`.

The fake is deliberately dumb. It implements what the class documents and nothing it does not,
so a test that passes here and fails against PostgreSQL points at a gap in the class's contract,
which is the thing to fix.
-/

open Lean (Json)

namespace Orchestra.Fake

/-- What the fake probe answers to the next request. -/
inductive ProbeAnswer where
  /-- A response arrived, with this status, these headers and this body. -/
  | respond (status : Nat) (headers : Array (String × String) := #[]) (body : String := "")
  /-- No response arrived: the request throws, as `curl` failing to connect does. -/
  | fail (message : String)

/-- One request the fake probe was sent. -/
structure ProbeCall where
  url : String
  token : String
  body : String
  extraHeaders : Array String

/-- Which credential a fake GitHub request was made with. -/
inductive Credential where
  /-- The PAT (`MonadGitHubPat`). -/
  | pat
  /-- A token of this App installation (`MonadGitHubApp`). -/
  | installation (id : Nat)
deriving BEq, Repr

/-- One pull request the fake GitHub was asked to open. -/
structure PullRequest where
  repo : Repository
  head : String
  base : String
  title : String
  body : String
  labels : List String
  credential : Credential
deriving BEq, Repr

/-- One merge the fake GitHub was asked to perform. -/
structure Merge where
  repo : Repository
  number : Nat
  method : GitHub.MergeMethod
  deleteBranch : Bool
deriving BEq, Repr

/-- One comment or review the fake GitHub was asked to post, all with the PAT. -/
inductive Comment where
  | issue (repo : Repository) (number : Nat) (body : String)
  | review (repo : Repository) (number : Nat) (body : String)
      (inline : List (String × Nat × String × String))
  | reply (repo : Repository) (number commentId : Nat) (body : String)
  | inline (repo : Repository) (number : Nat) (body path : String) (line : Nat) (side : String)
deriving BEq, Repr

/-- One repository the fake GitHub was asked to create. -/
structure CreatedRepo where
  org : String
  name : String
  description : String
  isPrivate : Bool
  autoInit : Bool
deriving BEq, Repr

/-- One request the fake kleis was sent. -/
inductive KleisCall where
  /-- A POST to `path` with the issuer credential (`kleisPost`). -/
  | post (path : String) (body : Json)
  /-- A GET of `path` as the bearer of `token` (`kleisGet`). -/
  | get (path token : String)
deriving BEq

/-! ### Processes, git, the workspace and the sandbox: what the world holds -/

/-- What a scripted process does once started. -/
structure ScriptedProcess where
  /-- What it writes, in order, on which stream. -/
  output : Array (ProcessStream × String) := #[]
  exitCode : UInt32 := 0
  /-- It never exits on its own: waiting for it, or reading past its output, would block forever,
      so the fake throws there instead; it ends only when it is killed or terminated. -/
  hangs : Bool := false
  /-- What it writes in answer to each text written to its standard input. -/
  replies : String → Array (ProcessStream × String) := fun _ => #[]
  /-- It does not stop when it is asked to (`SIGTERM`); only a kill ends it. -/
  ignoresTerm : Bool := false

/-- Which spawns a script answers. -/
structure ProcessRule where
  accepts : ProcessSpec → Bool
  script : ScriptedProcess
  /-- Used up by the first spawn it answers. -/
  once : Bool := false

/-- A rule for `cmd` with arguments that start with `args`. -/
def ProcessRule.command (cmd : String) (script : ScriptedProcess) (args : Array String := #[])
    (once : Bool := false) : ProcessRule :=
  { accepts := fun s => s.cmd == cmd && s.args.extract 0 args.size == args, script, once }

/-- One process started, and where it stands. Runs in a sandbox are processes too. -/
structure FakeProcess where
  spec : ProcessSpec
  script : ScriptedProcess
  /-- What it has written that nobody has read yet. -/
  pending : List (ProcessStream × String)
  /-- Everything written to its standard input, oldest first. -/
  stdinWritten : Array String := #[]
  stdinClosed : Bool := false
  /-- The signal it was stopped with: 15 by `terminate`, 9 by `kill`. -/
  signal : Option Nat := none
  /-- What it says in answer to each of the next texts written to its input, in turn, before
      `script.replies` (a scripted agent's `.turn`s). -/
  turnReplies : List (Array (ProcessStream × String)) := []

namespace FakeProcess

/-- Whether it is still running. -/
def running (p : FakeProcess) : Bool := p.script.hangs && p.signal.isNone

/-- Its exit code, once it has one: `128 + signal` when it was stopped. -/
def exitCode (p : FakeProcess) : UInt32 :=
  match p.signal with
  | some s => UInt32.ofNat (128 + s)
  | none => p.script.exitCode

end FakeProcess

/-- One commit of the fake git, in any repository: they share one object store, as a fork and its
    upstream share commits. -/
structure GitCommit where
  id : String
  parent : Option String
  message : String
  /-- The whole tree it holds: path, content. -/
  files : List (String × String)
deriving BEq, Repr, Inhabited

/-- A directory on the fake disk, which may be a git repository. -/
structure FakeDir where
  /-- The files in it, by path relative to it: the working tree. -/
  files : List (String × String) := []
  /-- Whether it is a repository; the fields below are its state when it is. -/
  git : Bool := false
  head : Option String := none
  /-- The branch `HEAD` is on; `none` when detached. -/
  branch : Option String := none
  /-- Its branches, and the remote branches fetched as `<remote>/<branch>`. -/
  branches : List (String × String) := []
  config : List (String × String) := []
deriving BEq, Repr

/-- A repository on the fake GitHub. -/
structure GitRemote where
  url : String
  defaultBranch : String := "main"
  branches : List (String × String) := []
deriving BEq, Repr

/-- One push to a remote. -/
structure GitPush where
  dir : String
  url : String
  branch : String
  commit : String
  token : Option String
  force : Bool
deriving BEq, Repr

/-- One step of a scripted agent, done in its working directory when the run starts. -/
inductive AgentStep where
  /-- Write a file (relative to the working directory). -/
  | write (path content : String)
  /-- Delete a file. -/
  | remove (path : String)
  /-- Create a branch at `HEAD` and switch to it. -/
  | branch (name : String)
  /-- Commit everything. -/
  | commit (message : String)
  /-- Push a branch. A refused push is said on stderr, as git says it, and the agent goes on. -/
  | push (branch : String) (remote : String := "origin") (force : Bool := false)
  /-- A line on stdout. -/
  | say (line : String)
  /-- A line on stderr. -/
  | sayErr (line : String)
  /-- Stop doing anything, and never exit. -/
  | hang
  /-- Exit with this code; nothing after it happens. -/
  | exit (code : UInt32)
  /-- For a run talked to over its input (`.stream`): what it says on stdout in answer to the next
      turn written to its input. The steps after the first `turn` are all `turn`s; they are
      answered one per turn, in order. -/
  | turn (lines : List String)
  /-- From here on the agent does not stop when it is asked to (`SIGTERM`); only a kill ends it. -/
  | ignoreTerm
  /-- The task is cancelled while the agent works (`Fake.World.cancelled`): a run started with a
      cancel to watch (`RunSpec.cancel`) is killed there, and nothing after it happens. -/
  | cancel
  /-- Call a tool of the task's MCP server (`World.mcpServer`) with these arguments (a JSON
      object, as text): the GitHub tools as the server serves them (`Server.evalGitHubToolCall`),
      and `submit_task_output`. The call and its answer are recorded in `mcpCalls`. -/
  | mcp (tool : String) (args : String)
  /-- The daemon dies here. Once the run's output has been read up to this point, `World.diedAt`
      keeps the world as it is then — what the stores, the disk and GitHub hold — and reading on
      throws. Nothing the daemon would have done afterwards happened (`Fake.afterDeath`). -/
  | daemonDies
deriving BEq, Repr

/-- `AgentStep.mcp` with its arguments as JSON. -/
def AgentStep.tool (name : String) (args : Json) : AgentStep := .mcp name args.compress

/-- The line a run says where its daemon dies (`AgentStep.daemonDies`). -/
def daemonDiesLine : String := "(fake: the daemon dies here)"

/-- What the fake MCP server of the task running now serves: what the real one would be given
    (`Server.State.gitHubScope`, and whether GitHub is reached through kleis). -/
structure FakeMcp where
  scope : Server.GitHubToolScope
  throughKleis : Bool := false

/-- An agent that hits a subscription's usage limit: what Claude Code prints, and exit 1. -/
def AgentStep.usageLimit (reset : String := "1700000000") : Array AgentStep :=
  #[.sayErr s!"Claude AI usage limit reached|{reset}", .exit 1]

/-- One session the fake sandbox opened. -/
structure FakeSandbox where
  label : String
  workdir : String
  info : SandboxInfo
  /-- The paths carried into it, oldest first. -/
  provided : Array String := #[]
  /-- The files written under its home: path, mode, content. -/
  homeFiles : Array (String × String × String) := #[]
  syncs : Nat := 0
  closed : Bool := false
  /-- Opened again from a snapshot (`reopenSandbox`) rather than new. -/
  reopened : Bool := false

/-- A run in the fake sandbox: a fake process, and what it is called. -/
structure FakeRun where
  process : Nat
  label : String
  replayBytes : Nat := 0

/-- Everything the effects can see or change. -/
structure World where
  /-- The wall clock, in epoch seconds. -/
  epoch : Int := 0
  /-- How many times `epochNanos` has been read; added to it so successive reads are distinct
      even when `epoch` has not moved, as successive reads of a real nanosecond clock are. -/
  nanoReads : Nat := 0
  /-- Every line logged, oldest first. -/
  log : Array String := #[]
  /-- The `usage_source` table. -/
  usageSources : Array Store.UsageSourceRow := #[]
  /-- The `usage_window` table, in id order. -/
  usageWindows : Array Store.UsageWindowRow := #[]
  /-- The id the next inserted `usage_window` row takes. -/
  nextWindowId : Int := 1
  /-- When set, every `usage_window` write fails with this message and changes nothing. -/
  failWindowWrites : Option String := none
  /-- The probe's answers, consumed one per request. A request with none left throws. -/
  probeAnswers : List ProbeAnswer := []
  /-- Every probe request made, oldest first. -/
  probeCalls : Array ProbeCall := #[]
  /-- Whether a PAT is configured. The fake GitHub acts on its behalf either way, as `gh`
      would act on an empty token's; asking first is the caller's job. -/
  hasPat : Bool := true
  /-- When set, every GitHub request, PAT or App, fails with this message and records nothing. -/
  gitHubFailure : Option String := none
  /-- Every pull request opened, oldest first. One opened is number `prsOpened.size` (from 1). -/
  prsOpened : Array PullRequest := #[]
  /-- `gh pr view`'s JSON for a pull request number. Viewing one not listed throws, as `gh` does. -/
  prViews : List (Nat × String) := []
  /-- Every merge requested, oldest first. -/
  merges : Array Merge := #[]
  /-- The labels the repository defines. Opening a pull request with labels adds the missing
      ones, as `GitHub.ensureLabels` does. The fake has one repository's worth of labels. -/
  repoLabels : List String := []
  /-- The labels on each issue or pull request, by number. -/
  issueLabels : List (Nat × List String) := []
  /-- The GraphQL response `prReviewThreads` answers with. -/
  reviewThreads : Json := Json.null
  /-- The pull request each review comment id belongs to. Asking about another id throws. -/
  reviewCommentPrs : List (Nat × Nat) := []
  /-- Every comment and review posted, oldest first. -/
  comments : Array Comment := #[]
  /-- The installation of every token minted, oldest first; one per `installationToken`. -/
  tokensMinted : Array Nat := #[]
  /-- The scope of every narrowed token minted (`scopedInstallationToken`), oldest first; each is
      in `tokensMinted` as well. -/
  scopedTokens : Array (Nat × TokenScope) := #[]
  /-- Every repository created, oldest first. -/
  reposCreated : Array CreatedRepo := #[]
  /-- The `queue_entry` table, in insertion order. -/
  queueEntries : Array Store.QueueEntryRow := #[]
  /-- The `queue_entry_event` table, in id order. -/
  queueEvents : Array Store.QueueEntryEventRow := #[]
  /-- The `concert_run` table, in insertion order. -/
  concertRuns : Array Store.ConcertRunRow := #[]
  /-- The list of interrupted entries; `none` when there is no list. -/
  interrupted : Option (Array String) := none
  /-- When set, every write of the interrupted list fails with this message and changes nothing. -/
  failInterruptedWrites : Option String := none
  /-- The last number the `record_number` sequence handed out; 0 before the first. -/
  recordNumbers : Nat := 0
  /-- The `record_number` table: the number handed out to each `(kind, record_id)`, at most one
      each, as its unique index makes it. -/
  recordNumberRows : Array (String × String × Int) := #[]
  /-- The `task` table, in insertion order. -/
  tasks : Array Store.TaskRow := #[]
  /-- The `series` table, in insertion order. -/
  series : Array Store.SeriesRow := #[]
  /-- The `task_run_state` table, in insertion order. -/
  runStates : Array Store.TaskRunStateRow := #[]
  /-- The `listener_state` table, in insertion order. -/
  listenerStates : Array Store.ListenerStateRow := #[]
  /-- How many of the next `listener_state` writes fail; a failed write changes nothing. -/
  failListenerWrites : Nat := 0
  /-- What a listener's GitHub reads answer, by endpoint. An endpoint not listed answers `none`,
      as a failed `gh api` does; so does every read while `gitHubFailure` is set. -/
  gitHubPages : List (String × Json) := []
  /-- Every GitHub read made, oldest first: the repository whose PAT it was made with, and the
      endpoint. -/
  gitHubGets : Array (Repository × String) := #[]
  /-- Every 🚀 reaction made, oldest first: repository, comment id, and whether inline. -/
  reactions : Array (Repository × Nat × Bool) := #[]
  /-- When set, every reaction fails with this message and records nothing; reads still answer. -/
  reactionFailure : Option String := none
  /-- The login every repository's PAT belongs to; `none`, could not tell. -/
  patOwner : Option String := none
  /-- Whether the App can push to a repository. One not listed cannot (`some false`); every one
      answers `none`, could not tell, while `gitHubFailure` is set. -/
  pushAccess : List (Repository × Option Bool) := []
  /-- What GitHub calls a repository now (`MonadGitHubApp.canonicalName`): its name as asked
      unless listed here or in `invisibleRepos`, and `unknown` for every one while
      `gitHubFailure` is set. -/
  canonicalNames : List (Repository × Repository) := []
  /-- Repositories the PAT cannot see, with the status GitHub answers for them (`notVisible`). -/
  invisibleRepos : List (Repository × Nat) := []
  /-- Every repository the App was asked whether it can push to, oldest first. -/
  pushProbes : Array Repository := #[]
  /-- Every fork asked for, oldest first: the repository and the organisation. A fork is
      `org/{name}`. -/
  forksMade : Array (Repository × String) := #[]
  /-- When set, every fork fails with this message and records nothing. -/
  forkFailure : Option String := none
  /-- The process's memory of fork resolutions (`rememberFork`), oldest first. -/
  knownForks : Array (Repository × Repository) := #[]
  /-- How many ids have been minted; the next is `id-{100001 + idsMinted}`. -/
  idsMinted : Nat := 0
  /-- kleis's answers, consumed one per request, POST or GET. A request with none left throws,
      as one kleis never answered does. -/
  kleisAnswers : List ProbeAnswer := []
  /-- Every request kleis was sent, oldest first. -/
  kleisCalls : Array KleisCall := #[]
  /-- The grants and TTL of the kleis being talked to (`kleisTerms`). -/
  kleisTerms : KleisTerms := { grants := ["orchestra-github"], ttl := "12h" }
  /-- The identity records, by name: `identity.json`'s text, before its `{{key}}` references are
      replaced, and the `AGENTS.md`, if there is one. Listed in this order. -/
  identities : List (String × String × Option String) := []
  /-- The API client files, by name, as text. Listed in this order. -/
  clients : List (String × String) := []
  /-- The App's installations, by the account they are on. -/
  installations : List (String × Nat) := []
  /-- Every installation looked up for a task's token, oldest first. -/
  installationLookups : Array InstallationLookup := #[]
  /-- `secrets.json`'s pairs. -/
  secrets : List (String × String) := []
  /-- Every wait, in milliseconds, oldest first. A wait moves `epoch` on by its whole seconds. -/
  slept : Array Nat := #[]
  /-- Every memory directory asked for, oldest first. -/
  memoryDirs : Array MemoryDir := #[]
  /-- Every CA bundle asked of kleis, oldest first: the setup's CA it was asked with, if any. -/
  kleisBundles : Array (Option String) := #[]
  /-- When set, every CA bundle fails with this message and records nothing. -/
  bundleFailure : Option String := none
  /-- The configuration files `loadConfigAt` reads, by path, and `loadDefaultConfig` reads as
      `config.json`. Reading one not listed throws, as reading a missing file does. -/
  configFiles : List (String × AppConfig) := []
  /-- The `interactive_session` table, in insertion order. -/
  sessions : Array Store.InteractiveSessionRow := #[]
  /-- The `interactive_event` table, in insertion order. -/
  sessionEvents : Array Store.InteractiveEventRow := #[]
  /-- The `session_token` table, in insertion order. -/
  sessionTokens : Array Store.SessionTokenRow := #[]
  /-- The `resident_inbox` table, in insertion order. -/
  inbox : Array Store.ResidentInboxRow := #[]
  /-- The `resident_auto_reply` table, in insertion order. -/
  autoReplies : Array Store.ResidentAutoReplyRow := #[]
  /-- The `resident_spend` table, in insertion order. -/
  spend : Array Store.ResidentSpendRow := #[]
  /-- The `resident_budget` table, in insertion order. -/
  residentBudgets : Array Store.ResidentBudgetRow := #[]
  /-- The `resident_runtime` table, in insertion order. -/
  residentRuntimes : Array Store.ResidentRuntimeRow := #[]
  /-- The `resident_schedule` table, in insertion order. -/
  schedules : Array Store.ResidentScheduleRow := #[]
  /-- The `resident_watch` table, in insertion order. -/
  watches : Array Store.ResidentWatchRow := #[]
  /-- How many ids each of `resident_inbox`, `resident_schedule` and `resident_watch` has handed
      out; the next row takes one more, as a sequence does, whatever was deleted since. -/
  residentIds : Nat × Nat × Nat := (0, 0, 0)
  /-- Whether a schedule added is stored but cannot be read back (`ScheduleAdd.unreadable`). -/
  scheduleReadBackFails : Bool := false
  /-- The zones `zoneNamed` knows besides UTC, by name. -/
  zones : List TimeZone.Zone := []
  /-- The queue daemon's answers, consumed one per request: the line it answers with, or why
      there is none. A request with none left is answered as by a socket nothing listens on. -/
  daemonAnswers : List (Except String String) := []
  /-- Every request handed to the queue daemon, oldest first. -/
  daemonRequests : Array Json := #[]
  /-- Entries the queue daemon claims while it handles the next request, before it answers: a
      claim that took the daemon's lock first. Each is `running` in the queue store by the time the
      answer comes. -/
  daemonClaims : List String := []
  /-- Which spawns get which script; the first rule that matches. A spawn none matches throws, as
      a program that is not installed does. -/
  processRules : List ProcessRule := []
  /-- Every process started, oldest first, a sandbox's runs included; a process is its index. -/
  processes : Array FakeProcess := #[]
  /-- The directories on the fake disk, by path. -/
  dirs : List (String × FakeDir) := []
  /-- The repositories on the fake GitHub. -/
  gitRemotes : List GitRemote := []
  /-- Every commit made, oldest first. -/
  gitCommits : Array GitCommit := #[]
  /-- Every push a remote took, oldest first. -/
  gitPushes : Array GitPush := #[]
  /-- When set, every clone, fetch and push fails with this message and changes nothing. -/
  gitFailure : Option String := none
  /-- Who each pooled slot was last prepared for: `<fork>/<slot>`, or `workspace/<slot>`. -/
  slotOccupants : List (String × String) := []
  /-- Every workspace operation, oldest first, as a line: `ensureSlot owner/name 0`. -/
  workspaceCalls : Array String := #[]
  /-- Each `MonadWorkspace` operation that reaches GitHub, with the token it was given for the
      upstream and the one for the fork's clone (`none` where the operation takes none), in order. -/
  workspaceTokens : Array (String × Option String × Option String) := #[]
  /-- Every directory removed, oldest first. -/
  removedDirs : Array String := #[]
  /-- When set, making a task's scratch directory (`ensureCheckoutTmp`) fails with this message. -/
  checkoutTmpFailure : Option String := none
  /-- The backend's name. -/
  sandboxBackendName : String := "fake"
  /-- What the sessions it opens say about themselves; `id` is the session's label. -/
  sandboxTraits : SandboxInfo := { id := "" }
  /-- When set, opening a session fails with this message and opens nothing (an `Exec.noRoom`
      message for a full cluster). -/
  sandboxFailure : Option String := none
  /-- The task was cancelled (`.cancel`): what a task's cancel token says in `IO`. Set by a
      scripted agent's `AgentStep.cancel`, or by the test. -/
  cancelled : Bool := false
  /-- The runs `releaseRun` was called on, by index of their process. -/
  runsReleased : Array Nat := #[]
  /-- Every session opened, oldest first. -/
  sandboxes : Array FakeSandbox := #[]
  /-- The agents the sandbox runs, one per run started, in order. A run with none left throws. -/
  agentScripts : List (Array AgentStep) := []
  /-- Every run started, oldest first: the session and the spec's command and arguments. -/
  runsStarted : Array (Nat × String × Array String) := #[]
  /-- What a repository script answers, by its file name (`validation.sh`); exit 0 otherwise. -/
  scriptResults : List (String × Exec.ScriptResult) := []
  /-- Every script run, oldest first: the session, the script's path and its working directory. -/
  scriptsRun : Array (Nat × String × String) := #[]
  /-- What a repository script answers the next times it runs, by file name, used up in order
      before `scriptResults` is asked (a validation that fails once, then passes). -/
  scriptQueue : List (String × Exec.ScriptResult) := []
  /-- The MCP server of the task running now (`AgentStep.mcp`), set by the test's `serveMcp`. -/
  mcpServer : Option FakeMcp := none
  /-- Every tool an agent called, oldest first: its name, its arguments and the answer. -/
  mcpCalls : Array (String × Json × Json) := #[]
  /-- What an agent last submitted with `submit_task_output`. -/
  mcpOutput : Option Json := none
  /-- The lines each task's run wrote to its log (`TaskLog`), oldest first, by task id: what a
      test's `AgentHost` keeps. -/
  runLogs : Array (String × String) := #[]
  /-- Where the daemon died (`AgentStep.daemonDies`): the world at that moment. -/
  diedAt : Option World := none

/-- The fake monad. -/
abbrev M := EStateM IO.Error World

/-- Run `x` in `w`: its result, or the error it ended on, and the world it left. -/
def run (x : M α) (w : World) : Except IO.Error α × World :=
  match x.run w with
  | .ok a w'    => (.ok a, w')
  | .error e w' => (.error e, w')

/-- Move the clock on by `secs` seconds. -/
def advance (secs : Int) : M Unit :=
  modify fun w => { w with epoch := w.epoch + secs }

instance : MonadClock M where
  epochSecs  := return (← get).epoch
  epochNanos := modifyGet fun w =>
    (w.epoch * 1000000000 + w.nanoReads, { w with nanoReads := w.nanoReads + 1 })
  sleepMs ms := modify fun w =>
    { w with slept := w.slept.push ms, epoch := w.epoch + Int.ofNat (ms / 1000) }

instance : MonadLogger M where
  logLine line := modify fun w => { w with log := w.log.push line }

instance : MonadUsageProbe M where
  postProbe url token body extraHeaders := do
    modify fun w => { w with probeCalls := w.probeCalls.push { url, token, body, extraHeaders } }
    match (← get).probeAnswers with
    | [] => throw (IO.userError s!"fake probe: no answer scripted for {url}")
    | a :: rest =>
      modify fun w => { w with probeAnswers := rest }
      match a with
      | .respond status headers body => return (status, headers, body)
      | .fail msg                    => throw (IO.userError msg)

private def gitHubRequest : M Unit := do
  if let some msg := (← get).gitHubFailure then throw (IO.userError msg)

/-- The labels of `number` in `w`. -/
def labelsOf (w : World) (number : Nat) : List String :=
  (w.issueLabels.lookup number).getD []

private def setLabels (number : Nat) (labels : List String) : M Unit :=
  modify fun w =>
    { w with issueLabels := (number, labels) :: w.issueLabels.filter (·.1 != number) }

private def openPr (pr : PullRequest) : M String := do
  gitHubRequest
  modify fun w => { w with
    prsOpened := w.prsOpened.push pr
    repoLabels := w.repoLabels ++ pr.labels.filter (!w.repoLabels.contains ·) }
  return s!"https://github.com/{pr.repo}/pull/{(← get).prsOpened.size}"

private def post (c : Comment) : M String := do
  gitHubRequest
  modify fun w => { w with comments := w.comments.push c }
  return s!"\{\"id\":{(← get).comments.size}}"

instance : MonadGitHubPat M where
  hasPat := return (← get).hasPat
  openPullRequest repo head base title body labels :=
    openPr { repo, head, base, title, body, labels, credential := .pat }
  pullRequestMergeState repo number := do
    gitHubRequest
    match (← get).prViews.lookup number with
    | some view => return view
    | none => throw (IO.userError s!"fake gh: no pull request {repo}#{number}")
  requestMerge repo number method deleteBranch := do
    gitHubRequest
    modify fun w => { w with merges := w.merges.push { repo, number, method, deleteBranch } }
    return s!"merged {repo}#{number}"
  repoLabels _ := do gitHubRequest; return (← get).repoLabels
  issueLabels _ number := do gitHubRequest; return labelsOf (← get) number
  addIssueLabels _ number labels := do
    unless labels.isEmpty do
      gitHubRequest
      setLabels number (labelsOf (← get) number ++ labels)
  removeIssueLabel _ number label := do
    gitHubRequest
    setLabels number ((labelsOf (← get) number).filter (· != label))
  prReviewThreads _ _ := do gitHubRequest; return (← get).reviewThreads
  postIssueComment repo number body := post (.issue repo number body)
  postPrReview repo number body inline :=
    post (.review repo number body (inline.toList.map fun c => (c.path, c.line, c.body, c.side)))
  reviewCommentPr repo commentId := do
    gitHubRequest
    match (← get).reviewCommentPrs.lookup commentId with
    | some pr => return pr
    | none => throw (IO.userError s!"fake gh: no review comment {commentId} on {repo}")
  replyToReviewComment repo number commentId body := post (.reply repo number commentId body)
  postReviewComment repo number body path line side :=
    post (.inline repo number body path line side)

instance : MonadGitHubApp M where
  installationToken installationId := do
    gitHubRequest
    modify fun w => { w with tokensMinted := w.tokensMinted.push installationId }
    return s!"ghs-fake-{installationId}-{(← get).tokensMinted.size}"
  scopedInstallationToken installationId scope := do
    gitHubRequest
    modify fun w => { w with tokensMinted := w.tokensMinted.push installationId
                             scopedTokens := w.scopedTokens.push (installationId, scope) }
    return s!"ghs-scoped-{installationId}-{(← get).tokensMinted.size}"
  openPullRequestAsApp installationId repo head base title body labels := do
    gitHubRequest
    modify fun w => { w with tokensMinted := w.tokensMinted.push installationId }
    openPr { repo, head, base, title, body, labels, credential := .installation installationId }
  createRepository org name description isPrivate autoInit := do
    gitHubRequest
    modify fun w => { w with
      reposCreated := w.reposCreated.push { org, name, description, isPrivate, autoInit } }
    return ({ owner := org, name }, .ok s!"ghs-push-{name}")
  canPush target := do
    modify fun w => { w with pushProbes := w.pushProbes.push target }
    let w ← get
    if w.gitHubFailure.isSome then return none
    return (w.pushAccess.lookup target).getD (some false)
  forkInto target org := do
    gitHubRequest
    if let some msg := (← get).forkFailure then throw (IO.userError msg)
    modify fun w => { w with forksMade := w.forksMade.push (target, org) }
    return { owner := org, name := target.name }
  rememberedFork target := return (← get).knownForks.find? (·.1 == target) |>.map (·.2)
  rememberFork target fork := modify fun w => { w with knownForks := w.knownForks.push (target, fork) }
  isInstalledOn login := do
    gitHubRequest
    modify fun w => { w with installationLookups := w.installationLookups.push (.owner login) }
    return ((← get).installations.lookup login).isSome
  canonicalName target := do
    let w ← get
    if w.gitHubFailure.isSome then return .unknown
    if let some status := w.invisibleRepos.lookup target then return .notVisible status
    return .named ((w.canonicalNames.lookup target).getD target)
  installationFor lookup := do
    gitHubRequest
    modify fun w => { w with installationLookups := w.installationLookups.push lookup }
    let w ← get
    let installationId ← match lookup with
      | .configured id => pure (some id)
      | .owner login => pure (w.installations.lookup login)
      | .organisation org =>
        match w.installations.lookup org with
        | some id => pure (some id)
        | none => throw (IO.userError s!"no installation found for owner '{org}'")
      | .noLookup => pure none
    match installationId with
    | none => return none
    | some id =>
      modify fun w => { w with tokensMinted := w.tokensMinted.push id }
      return some (id, s!"ghs-fake-{id}-{(← get).tokensMinted.size}")

private def configFile (path : String) : M AppConfig := do
  match (← get).configFiles.lookup path with
  | some c => return c
  | none => throw (IO.userError s!"no such file: {path}")

instance : MonadConfig M where
  loadConfigAt path := configFile path.toString
  loadDefaultConfig := configFile "config.json"

instance : MonadIdGen M where
  freshId := modifyGet fun w => (s!"id-{100001 + w.idsMinted}", { w with idsMinted := w.idsMinted + 1 })

private def windowId (r : Store.UsageWindowRow) : Int := r.id

private def ofSource (backend label : String) (r : Store.UsageWindowRow) : Bool :=
  r.backend == backend && r.label == label

/-- Append `rows` to the window table, numbering them from `nextWindowId`. -/
private def insertWindows (rows : Array Store.UsageWindowRow) : M Unit :=
  modify fun w => Id.run do
    let mut w := w
    for r in rows do
      w := { w with usageWindows := w.usageWindows.push { r with id := w.nextWindowId }
                    nextWindowId := w.nextWindowId + 1 }
    return w

private def failIfAsked : M Unit := do
  if let some msg := (← get).failWindowWrites then throw (IO.userError msg)

instance : MonadUsageStore M where
  usageSourceRow backend label :=
    return (← get).usageSources.find? fun r => r.backend == backend && r.label == label
  saveUsageSourceRow row := modify fun w =>
    let others := w.usageSources.filter fun r => !(r.backend == row.backend && r.label == row.label)
    { w with usageSources := others.push row }
  usageWindowRows backend label :=
    return (← get).usageWindows.filter (ofSource backend label)
  writeUsageWindowRows drop change add := do
    failIfAsked
    modify fun w =>
      let kept := w.usageWindows.filter fun r => !drop.contains (windowId r)
      let updated := kept.map fun r =>
        match change.find? (windowId · == windowId r) with
        | none   => r
        | some c => { r with reset_epoch := c.reset_epoch, last_epoch := c.last_epoch
                             peak_percent := c.peak_percent, last_percent := c.last_percent
                             samples := c.samples }
      { w with usageWindows := updated }
    insertWindows add
  replaceUsageWindowRows backend label rows := do
    failIfAsked
    modify fun w => { w with usageWindows := w.usageWindows.filter (!ofSource backend label ·) }
    insertWindows rows

/-! ### The queue store -/

/-- Whether `q` selects `r`, as its statement's `WHERE` clause does. -/
def _root_.Orchestra.QueueEntryQuery.selects : QueueEntryQuery → Store.QueueEntryRow → Bool
  | .all, _ => true
  | .byId i, r => r.id == i
  | .status s _, r => r.status == s
  | .statusEither a b, r => r.status == a || r.status == b
  | .task t, r => r.task_id == some t
  | .idOrTask i, r => r.id == i || r.task_id == some i
  | .spawnedBy t, r => r.spawned_by == some t
  | .external c x, r => r.api_client == some c && r.external_id == some x
  | .continuing t, r => r.continues_from == some t
  | .clientStatusEither c a b, r => r.api_client == some c && (r.status == a || r.status == b)
  | .concert c, r => r.concert_id == some c
  | .since bound s?, r => decide (bound ≤ r.created_at) && s?.all (r.status == ·)
  | .byNumber n, r => r.number == some (Int.ofNat n)

/-- Newest first: `created_at`, then `id`, descending. Every query answers in this order, which
    is also one of the orders a query "in no particular order" may answer in. -/
private def newestFirst (key : ρ → String × String) (rows : Array ρ) : Array ρ :=
  rows.qsort fun a b =>
    let (ca, ia) := key a
    let (cb, ib) := key b
    cb < ca || (ca == cb && ib < ia)

private def entriesSelected (q : QueueEntryQuery) (w : World) : Array Store.QueueEntryRow :=
  newestFirst (fun r => (r.created_at, r.id)) (w.queueEntries.filter q.selects)

private def runsNewestFirst (rows : Array Store.ConcertRunRow) : Array Store.ConcertRunRow :=
  newestFirst (fun r => (r.started_at, r.id)) rows

/-- The row a write stores, numbered as the store numbers it (`Store.recordNumberFor`): the number
    on record, else the one the row carries, else the one `recordNumberRows` has for `recordId` as
    a `kind`, handing out the next of `recordNumbers` when it has none. The real store's upsert
    keeps a number already on the row (`Store.saveKeepingNumber`); here the row is read and written
    in one step, so the number on record is that number. -/
private def numbered (w : World) (kind recordId : String) (recorded carried : Option Int)
    (withNumber : Option Int → ρ) : ρ × World :=
  match recorded <|> carried with
  | some n => (withNumber (some n), w)
  | none =>
    match w.recordNumberRows.find? fun (k, i, _) => k == kind && i == recordId with
    | some (_, _, n) => (withNumber (some n), w)
    | none =>
      let n := w.recordNumbers + 1
      (withNumber (some (Int.ofNat n)),
       { w with recordNumbers := n
                recordNumberRows := w.recordNumberRows.push (kind, recordId, Int.ofNat n) })

private def failInterruptedIfAsked : M Unit := do
  if let some msg := (← get).failInterruptedWrites then throw (IO.userError msg)

instance : MonadQueueStore M where
  queueEntryRows q := return entriesSelected q (← get)
  countQueueEntries qs := do
    let w ← get
    return qs.map fun q => (entriesSelected q w).size
  queueEntryPage q skip take := do
    let all := entriesSelected q (← get)
    return (all.extract skip (skip + take), all.size)
  queueEntryEventRows entryId := return (← get).queueEvents.filter (·.entry_id == entryId)
  concertRunRowsWithId id := return (← get).concertRuns.filter (·.id == id)
  concertRunRows := return runsNewestFirst (← get).concertRuns
  concertRunCount status := return ((← get).concertRuns.filter (·.status == status)).size
  concertRunPage bound skip take := do
    let all := runsNewestFirst ((← get).concertRuns.filter fun r => decide (bound ≤ r.started_at))
    return (all.extract skip (skip + take), all.size)
  interruptedEntryIds := return (← get).interrupted.getD #[]
  queueEventRowsAfter after limit := do
    let rows := (← get).queueEvents.filter fun r => decide (r.id.toNat > after)
    return (rows.qsort (·.id.toNat < ·.id.toNat)).extract 0 limit
  latestQueueEventRows n := do
    return ((← get).queueEvents.qsort (·.id.toNat > ·.id.toNat)).extract 0 n
  queueEventRowsBetween lo hi :=
    return (← get).queueEvents.filter fun r => decide (lo ≤ r.changed_at) && decide (r.changed_at ≤ hi)
  saveQueueEntryRow row change := modify fun w =>
    let prev := w.queueEntries.find? (·.id == row.id)
    let (row, w) := numbered w "queue_entry" row.id (prev.bind (·.number)) row.number
      fun number => { row with number }
    let entries := match w.queueEntries.findIdx? (·.id == row.id) with
      | some i => w.queueEntries.set! i row
      | none   => w.queueEntries.push row
    let events := match change (prev.map (·.status)) with
      | none => w.queueEvents
      | some t => w.queueEvents.push
          { id := (w.queueEvents.size + 1 : Int), entry_id := row.id
            changed_at := Time.secsToIso8601 w.epoch, status := row.status
            actor := t.actor, reason := t.reason }
    { w with queueEntries := entries, queueEvents := events }
  saveConcertRunRow row := modify fun w =>
    match w.concertRuns.findIdx? (·.id == row.id) with
    | some i => { w with concertRuns := w.concertRuns.set! i row }
    | none   => { w with concertRuns := w.concertRuns.push row }
  appendInterruptedEntryIds ids := do
    failInterruptedIfAsked
    modify fun w => { w with interrupted := some (w.interrupted.getD #[] ++ ids) }
  writeInterruptedEntryIds ids := do
    failInterruptedIfAsked
    modify fun w => { w with interrupted := some ids }
  clearInterruptedEntryIds := modify fun w => { w with interrupted := none }

/-! ### The task records, run states and listener states -/

/-- Insert `row`, or replace the one `key` says is the same. -/
private def upsert [BEq κ] (key : ρ → κ) (rows : Array ρ) (row : ρ) : Array ρ :=
  match rows.findIdx? (key · == key row) with
  | some i => rows.set! i row
  | none   => rows.push row

/-- Whether `q` selects `r`, as its statement's `WHERE` clause does. -/
def _root_.Orchestra.TaskQuery.selects : TaskQuery → Store.TaskRow → Bool
  | .all, _ => true
  | .byId i, r => r.id == i
  | .series n, r => r.series == some n
  | .byNumber n, r => r.number == some (Int.ofNat n)

private def tasksNewestFirst (rows : Array Store.TaskRow) : Array Store.TaskRow :=
  newestFirst (fun r => (r.created_at, r.id)) rows

instance : MonadTaskStore M where
  taskRows q := return tasksNewestFirst ((← get).tasks.filter q.selects)
  recentTaskRows n := return (tasksNewestFirst (← get).tasks).extract 0 n
  countTaskRows := return (← get).tasks.size
  taskPage bound skip take := do
    let all := tasksNewestFirst ((← get).tasks.filter fun r => decide (bound ≤ r.created_at))
    return (all.extract skip (skip + take), all.size)
  seriesRowsNamed name := return (← get).series.filter (·.name == name)
  seriesRows := return (← get).series.qsort (·.name < ·.name)
  saveTaskRow row := modify fun w =>
    let (row, w) := numbered w "task" row.id ((w.tasks.find? (·.id == row.id)).bind (·.number))
      row.number
      fun number => { row with number }
    { w with tasks := upsert (·.id) w.tasks row }
  saveSeriesRow row := modify fun w => { w with series := upsert (·.name) w.series row }

instance : MonadRunStateStore M where
  saveRunStateRow taskId phase attempt state := modify fun w =>
    let row : Store.TaskRunStateRow :=
      { task_id := taskId, updated_at := Time.secsToIso8601 w.epoch, phase
        attempt := attempt, state }
    { w with runStates := upsert (·.task_id) w.runStates row }
  runStateRows taskId := return (← get).runStates.filter (·.task_id == taskId)
  deleteRunStateRow taskId := modify fun w =>
    { w with runStates := w.runStates.filter (·.task_id != taskId) }
  allRunStateRows := return (← get).runStates

private def failListenerIfAsked : M Unit := do
  let n := (← get).failListenerWrites
  if n > 0 then
    modify fun w => { w with failListenerWrites := n - 1 }
    throw (IO.userError "fake store: listener_state write failed")

instance : MonadListenerStore M where
  listenerStateRows name := return (← get).listenerStates.filter (·.name == name)
  saveListenerStateRow row := do
    failListenerIfAsked
    modify fun w => { w with listenerStates := upsert (·.name) w.listenerStates row }
  modifyListenerStateRow name f := do
    failListenerIfAsked
    let prev := (← get).listenerStates.find? (·.name == name)
    modify fun w => { w with listenerStates := upsert (·.name) w.listenerStates (f prev) }
    return prev
  deleteListenerStateRow name := modify fun w =>
    { w with listenerStates := w.listenerStates.filter (·.name != name) }

/-! ### Interactive sessions -/

private def sessionsNewestFirst (rows : Array Store.InteractiveSessionRow) :
    Array Store.InteractiveSessionRow :=
  newestFirst (fun r => (r.created_at, r.id)) rows

/-- Whether `q` selects `r`, as its statement's `WHERE` clause does. -/
def _root_.Orchestra.SessionQuery.selects : SessionQuery → Store.InteractiveSessionRow → Bool
  | .byId i, r => r.id == i
  | .resident n, r => r.resident == some n
  | .residents, r => r.resident.isSome
  | .all, _ => true

private def eventSeq (r : Store.InteractiveEventRow) : Int := r.seq

instance : MonadInteractiveStore M where
  sessionRows q := do
    let rows := (← get).sessions.filter q.selects
    return match q with
      | .residents => rows.qsort (·.resident.getD "" < ·.resident.getD "")
      | _ => sessionsNewestFirst rows
  sessionPage bound skip take := do
    let all := sessionsNewestFirst ((← get).sessions.filter fun r => decide (bound ≤ r.created_at))
    return (all.extract skip (skip + take), all.size)
  saveSessionRow row := modify fun w => { w with sessions := upsert (·.id) w.sessions row }
  saveEventRow row := modify fun w =>
    { w with sessionEvents := upsert (fun r => (r.session_id, eventSeq r)) w.sessionEvents row }
  eventRows id afterSeq atMost := do
    let all := ((← get).sessionEvents.filter fun r => r.session_id == id && eventSeq r > afterSeq)
      |>.qsort (eventSeq · < eventSeq ·)
    return (all.extract 0 atMost, all.size)
  saveSessionTokenRow sessionId revocationId := modify fun w =>
    { w with sessionTokens := upsert (·.revocation_id) w.sessionTokens
               { revocation_id := revocationId, session_id := sessionId
                 recorded_at := Time.secsToIso8601 w.epoch } }
  deleteSessionTokenRow revocationId := modify fun w =>
    { w with sessionTokens := w.sessionTokens.filter (·.revocation_id != revocationId) }
  sessionTokenRows := return (← get).sessionTokens

/-! ### A resident's data -/

private def inboxId (r : Store.ResidentInboxRow) : Int := r.id
private def scheduleId (r : Store.ResidentScheduleRow) : Int := r.id
private def watchId (r : Store.ResidentWatchRow) : Int := r.id

/-- Whether `q` selects `r`, as its statement's `WHERE` clause does. -/
def _root_.Orchestra.InboxQuery.selects : InboxQuery → Store.ResidentInboxRow → Bool
  | .ready resident, r => r.resident == resident && !r.confirmed
  | .byId i, r => inboxId r == Int.ofNat i

/-- Whether `q` selects `r`, as its statement's `WHERE` clause does. -/
def _root_.Orchestra.ScheduleQuery.selects : ScheduleQuery → Store.ResidentScheduleRow → Bool
  | .resident name, r => r.resident == name
  | .enabled, r => r.enabled
  | .disabled, r => !r.enabled

instance : MonadResidentStore M where
  insertInboxRow resident source eventId trusted payload := do
    let w ← get
    let sameKey (r : Store.ResidentInboxRow) :=
      r.resident == resident && r.source == source && r.event_id == eventId
    if w.inbox.any sameKey then return none
    let (n, s, k) := w.residentIds
    set { w with
      residentIds := (n + 1, s, k)
      inbox := w.inbox.push
        { id := (Int.ofNat (n + 1) : Int), resident, source, event_id := eventId, trusted
          received_at := Time.secsToIso8601 w.epoch, payload, sent_in := none, sent_seq := none
          confirmed := false, auto_replied := none } }
    return some (n + 1)
  inboxRows q := return ((← get).inbox.filter q.selects).qsort (inboxId · < inboxId ·)
  recentInboxRows resident atMost := do
    let all := ((← get).inbox.filter (·.resident == resident)).qsort (inboxId · > inboxId ·)
    return (all.extract 0 atMost, all.size)
  markInboxRowsSent ids turn seq := modify fun w =>
    { w with inbox := w.inbox.map fun r =>
        if ids.any (Int.ofNat · == inboxId r) then
          { r with sent_in := some (Int.ofNat turn), sent_seq := some (Int.ofNat seq) }
        else r }
  confirmInboxRows resident turn := modifyGet fun w =>
    let hit (r : Store.ResidentInboxRow) :=
      r.resident == resident && r.sent_in == some (Int.ofNat turn) && !r.confirmed
    ((w.inbox.filter hit).size,
     { w with inbox := w.inbox.map fun r => if hit r then { r with confirmed := true } else r })
  claimAutoReplyRow resident id sourcePrefix eventId limit := modifyGet fun w =>
    let same := w.inbox.filter fun r =>
      r.resident == resident && r.event_id == eventId && r.source.startsWith sourcePrefix
    let hit (r : Store.ResidentInboxRow) := inboxId r == Int.ofNat id
    let free := !same.any (·.auto_replied == some true) && same.any (fun r => hit r && !r.confirmed)
    if !free then (false, w) else
      let mark (r : Store.ResidentInboxRow) :=
        if hit r then { r with auto_replied := some true } else r
      let w := { w with inbox := w.inbox.map mark }
      match limit with
      | none => (true, w)
      | some l =>
        let kept := w.autoReplies.filter fun r => r.resident != resident || r.pause == l.pause
        let there := kept.any fun r => r.resident == l.resident && r.site == l.site &&
          r.sender == l.sender && r.conversation == l.conversation && r.pause == l.pause
        (!there, { w with autoReplies := if there then kept else kept.push l })
  deleteInboxRows resident := modifyGet fun w =>
    ((w.inbox.filter (·.resident == resident)).size,
     { w with inbox := w.inbox.filter (·.resident != resident) })
  spendRows resident day :=
    return (← get).spend.filter fun r => r.resident == resident && r.day == day
  addSpendRow resident day usd := modify fun w =>
    let before := (w.spend.find? fun r => r.resident == resident && r.day == day).map (·.usd)
      |>.getD 0.0
    { w with spend := upsert (fun r => (r.resident, r.day)) w.spend
               { resident, day, usd := Store.floatColumn (before + usd) } }
  budgetRows resident := return (← get).residentBudgets.filter (·.resident == resident)
  saveBudgetRow resident usd := modify fun w =>
    { w with residentBudgets := upsert (·.resident) w.residentBudgets
               { resident, usd_per_day := Store.floatColumn usd
                 set_at := Time.secsToIso8601 w.epoch } }
  deleteBudgetRow resident := modifyGet fun w =>
    ((w.residentBudgets.filter (·.resident == resident)).size,
     { w with residentBudgets := w.residentBudgets.filter (·.resident != resident) })
  runtimeRows resident := return (← get).residentRuntimes.filter (·.resident == resident)
  saveRuntimeRow row := modify fun w =>
    { w with residentRuntimes := upsert (·.resident) w.residentRuntimes row }
  scheduleRows q := return ((← get).schedules.filter q.selects).qsort (scheduleId · < scheduleId ·)
  addScheduleRow row limit := do
    let w ← get
    let on := (w.schedules.filter fun r => r.resident == row.resident && r.enabled).size
    if on ≥ limit then return .full on
    let (n, s, k) := w.residentIds
    let row := { row with id := (Int.ofNat (s + 1) : Int), created_at := Time.secsToIso8601 w.epoch }
    set { w with residentIds := (n, s + 1, k), schedules := w.schedules.push row }
    return if w.scheduleReadBackFails then .unreadable else .added row
  deleteScheduleRow resident id := modifyGet fun w =>
    let hit (r : Store.ResidentScheduleRow) := r.resident == resident && scheduleId r == Int.ofNat id
    ((w.schedules.filter hit).size, { w with schedules := w.schedules.filter (!hit ·) })
  setScheduleTrustRow resident id trusted := modifyGet fun w =>
    let hit (r : Store.ResidentScheduleRow) := r.resident == resident && scheduleId r == Int.ofNat id
    ((w.schedules.filter hit).size,
      { w with schedules := w.schedules.map fun r => if hit r then { r with trusted := some trusted } else r })
  recordScheduleFire id due next enabled fired := modify fun w =>
    { w with schedules := w.schedules.map fun r =>
        if scheduleId r == Int.ofNat id && r.next_fire == some due then
          { r with next_fire := next, enabled, last_fired := fired.orElse fun _ => r.last_fired }
        else r }
  deleteScheduleRows ids := modify fun w =>
    { w with schedules := w.schedules.filter fun r => !ids.contains (scheduleId r) }
  watchRows resident :=
    return ((← get).watches.filter (·.resident == resident)).qsort (watchId · < watchId ·)
  saveWatchRow resident feed key note expiresAt := do
    let w ← get
    let sameKey (r : Store.ResidentWatchRow) := r.resident == resident && r.feed == feed && r.key == key
    if w.watches.any sameKey then
      let update (r : Store.ResidentWatchRow) :=
        if sameKey r then { r with note, expires_at := expiresAt } else r
      set { w with watches := w.watches.map update }
      return false
    let (n, s, k) := w.residentIds
    set { w with
      residentIds := (n, s, k + 1)
      watches := w.watches.push
        { id := (Int.ofNat (k + 1) : Int), resident, feed, key, note
          created_at := Time.secsToIso8601 w.epoch, expires_at := expiresAt } }
    return true
  deleteWatchRow resident feed key := modifyGet fun w =>
    let sameKey (r : Store.ResidentWatchRow) := r.resident == resident && r.feed == feed && r.key == key
    ((w.watches.filter sameKey).size, { w with watches := w.watches.filter (!sameKey ·) })
  deleteWatchRows ids := modify fun w =>
    { w with watches := w.watches.filter fun r => !ids.contains (watchId r) }

instance : MonadTimeZones M where
  zoneNamed name := do
    let name := name.trimAscii.toString
    if name == "UTC" || name == "Etc/UTC" || name == "Z" then return .ok { TimeZone.Zone.utc with name }
    unless TimeZone.validZoneName name do
      return .error
        s!"'{name}' is not a time zone name (an IANA name such as Europe/Berlin, or UTC)"
    match (← get).zones.find? (·.name == name) with
    | some z => return .ok z
    | none => return .error s!"unknown time zone '{name}' (an IANA name such as Europe/Berlin, or UTC)"

/-! ### kleis and the secrets file -/

private def kleisAnswer (call : KleisCall) : M (Nat × String) := do
  modify fun w => { w with kleisCalls := w.kleisCalls.push call }
  match (← get).kleisAnswers with
  | [] => throw (IO.userError "fake kleis: no answer scripted")
  | a :: rest =>
    modify fun w => { w with kleisAnswers := rest }
    match a with
    | .respond status _ body => return (status, body)
    | .fail msg              => throw (IO.userError msg)

instance : MonadKleis M where
  kleisPost path body := kleisAnswer (.post path ((Json.parse body).toOption.getD (.str body)))
  kleisGet path token := kleisAnswer (.get path token)
  kleisTerms := return (← get).kleisTerms
  kleisBundle ca := do
    if let some msg := (← get).bundleFailure then throw (IO.userError msg)
    modify fun w => { w with kleisBundles := w.kleisBundles.push ca }
    return if ca.isSome then "kleis/ca-bundle-setup.pem" else "kleis/ca-bundle.pem"

instance : MonadSecrets M where
  secretValues := return (← get).secrets

/-! ### The memory directories -/

/-- Where the fake keeps `dir`: the layout of the `IO` instance, relative to the data directory. -/
def memoryPath (dir : MemoryDir) : Except String System.FilePath := dir.relPath

instance : MonadMemoryDirs M where
  ensureMemoryDir dir := do
    let path ← match memoryPath dir with
      | .ok p => pure p
      | .error e => throw (IO.userError e)
    modify fun w => { w with memoryDirs := w.memoryDirs.push dir }
    return path

/-! ### Identities and API clients -/

instance : MonadIdentityStore M where
  identitiesLocation := return "identities"
  identityNames := return ((← get).identities.map (·.1)).toArray
  identityRecord name := do
    let w ← get
    return (w.identities.lookup name).map fun (text, _) =>
      (s!"identities/{name}/identity.json", applySecrets w.secrets text)
  identityAgents name := return ((← get).identities.lookup name).bind (·.2)

instance : MonadApiClientStore M where
  clientNames := return ((← get).clients.map (·.1)).toArray
  clientRecord name := return ((← get).clients.lookup name).map (s!"clients/{name}.json", ·)

/-! ### A listener's GitHub -/

instance : MonadGitHubPoll M where
  gitHubGet repo endpoint := do
    modify fun w => { w with gitHubGets := w.gitHubGets.push (repo, endpoint) }
    let w ← get
    if w.gitHubFailure.isSome then return none
    return w.gitHubPages.lookup endpoint
  reactRocket repo commentId inline := do
    gitHubRequest
    if let some msg := (← get).reactionFailure then throw (IO.userError msg)
    modify fun w => { w with reactions := w.reactions.push (repo, commentId, inline) }
  patLogin _ := return (← get).patOwner


/-! ### The queue daemon's socket -/

instance : MonadDaemonClient M where
  daemonRoundTrip request := do
    modify fun w => { w with daemonRequests := w.daemonRequests.push request }
    modify fun w => { w with
      daemonClaims := []
      queueEntries := w.queueEntries.map fun r =>
        if w.daemonClaims.contains r.id then { r with status := "running" } else r }
    match (← get).daemonAnswers with
    | [] => return .error "fake daemon: connection refused"
    | a :: rest =>
      modify fun w => { w with daemonAnswers := rest }
      return a

/-! ### Processes -/

private def processAt (i : Nat) : M FakeProcess := do
  let some p := (← get).processes[i]? | throw (IO.userError s!"fake process {i}: no such process")
  return p

private def setProcess (i : Nat) (f : FakeProcess → FakeProcess) : M Unit :=
  modify fun w => { w with processes := w.processes.modify i f }

/-- Start a process with `script`, and its index. -/
private def startProcess (spec : ProcessSpec) (script : ScriptedProcess) : M Nat :=
  modifyGet fun w =>
    (w.processes.size,
     { w with processes := w.processes.push { spec, script, pending := script.output.toList } })

private def spawnFake (spec : ProcessSpec) : M Nat := do
  let w ← get
  let some k := w.processRules.findIdx? (·.accepts spec)
    | throw (IO.userError s!"fake: no process scripted for {spec.cmd} {spec.args}")
  let some rule := w.processRules[k]? | throw (IO.userError "fake: no process rule")
  if rule.once then modify fun w => { w with processRules := w.processRules.eraseIdx k }
  startProcess spec rule.script

private def nextFake (i : Nat) : M (Option (ProcessStream × String)) := do
  let p ← processAt i
  match p.pending with
  | (_, l) :: rest =>
    if l == daemonDiesLine then
      setProcess i ({ · with pending := [] })
      modify fun w => { w with diedAt := some { w with diedAt := none } }
      throw (IO.userError "fake: the daemon died")
    setProcess i ({ · with pending := rest })
    return p.pending.head?
  | [] =>
    if p.running then
      throw (IO.userError s!"fake process {i} ({p.spec.cmd}) hangs: reading it would block forever")
    return none

private def writeFake (i : Nat) (text : String) : M Unit := do
  let p ← processAt i
  unless p.spec.stdin == .piped && !p.stdinClosed do
    throw (IO.userError s!"fake process {i} ({p.spec.cmd}): its standard input is not open")
  setProcess i fun p =>
    let (turn, rest) := match p.turnReplies with
      | t :: rest => (t, rest)
      | [] => (#[], [])
    { p with
      stdinWritten := p.stdinWritten.push text, turnReplies := rest
      pending := p.pending ++ turn.toList ++ (p.script.replies text).toList }

private def waitFake (i : Nat) : M UInt32 := do
  let p ← processAt i
  if p.running then
    throw (IO.userError s!"fake process {i} ({p.spec.cmd}) hangs: waiting for it would block forever")
  return p.exitCode

private def tryWaitFake (i : Nat) : M (Option UInt32) := do
  let p ← processAt i
  return if p.running then none else some p.exitCode

/-- Stop process `i` with `signal`, unless it has stopped already. -/
private def signalFake (i : Nat) (signal : Nat) : M Unit := do
  let p ← processAt i
  if p.running && !(signal == 15 && p.script.ignoresTerm) then
    setProcess i ({ · with signal := some signal })

instance : MonadProcess M where
  Proc := Nat
  spawnProcess := spawnFake
  nextOutput := nextFake
  writeStdin := writeFake
  closeStdin i := setProcess i ({ · with stdinClosed := true })
  waitProcess := waitFake
  tryWaitProcess := tryWaitFake
  terminateProcess i := signalFake i 15
  killProcess i := signalFake i 9
  runProcess spec input timeoutMs := do
    let i ← spawnFake spec
    if spec.stdin == .piped then writeFake i input
    setProcess i ({ · with stdinClosed := true })
    let p ← processAt i
    let timedOut := p.running
    if timedOut then
      let some ms := timeoutMs
        | throw (IO.userError s!"fake process {i} ({spec.cmd}) hangs and has no timeout")
      modify fun w => { w with epoch := w.epoch + Int.ofNat (ms / 1000) }
      signalFake i 15
    let p ← processAt i
    setProcess i ({ · with pending := [] })
    let text (s : ProcessStream) := String.join
      (p.pending.filterMap fun (s', l) => if s' == s then some (l ++ "\n") else none)
    return { exitCode := p.exitCode, stdout := text .stdout, stderr := text .stderr, timedOut }

/-! ### Git -/

/-- The URL the fake GitHub knows `repo` by: `Repo`'s. -/
def urlOf (repo : Repository) : String := s!"https://github.com/{repo}.git"

/-- `w` with a repository at `url` whose default branch holds one commit of `files`. -/
def withRemote (url : String) (files : List (String × String)) (w : World)
    (defaultBranch : String := "main") : World :=
  let id := s!"{String.ofList (List.replicate (40 - (toString (w.gitCommits.size + 1)).length) '0')}\
{w.gitCommits.size + 1}"
  { w with
    gitCommits := w.gitCommits.push { id, parent := none, message := "initial", files }
    gitRemotes := w.gitRemotes ++ [{ url, defaultBranch, branches := [(defaultBranch, id)] }] }

/-- The commit called `id`. -/
def commitOf (w : World) (id : String) : Option GitCommit := w.gitCommits.find? (·.id == id)

/-- The branch `branch` of the remote at `url`, if both exist. -/
def remoteBranch (w : World) (url branch : String) : Option String :=
  (w.gitRemotes.find? (·.url == url)).bind (·.branches.lookup branch)

private def gitRemote : M Unit := do
  if let some msg := (← get).gitFailure then throw (IO.userError msg)

private def dirKey (p : System.FilePath) : String := p.toString

private def dirAt? (p : System.FilePath) : M (Option FakeDir) :=
  return (← get).dirs.lookup (dirKey p)

private def repoAt (p : System.FilePath) : M FakeDir := do
  let some d ← dirAt? p | throw (IO.userError s!"fake git: {p} does not exist")
  unless d.git do throw (IO.userError s!"fake git: {p} is not a git repository")
  return d

private def setDir (p : System.FilePath) (d : FakeDir) : M Unit :=
  modify fun w => { w with dirs := (dirKey p, d) :: w.dirs.filter (·.1 != dirKey p) }

private def remoteOf (url : String) : M GitRemote := do
  let some r := (← get).gitRemotes.find? (·.url == url)
    | throw (IO.userError s!"fatal: repository '{url}' not found")
  return r

/-- The URL `remote` means in `d`: itself when it looks like one, else the remote's configured. -/
private def urlIn (d : FakeDir) (remote : String) : M String := do
  if remote.contains '/' || remote.contains ':' then return remote
  let some url := d.config.lookup s!"remote.{remote}.url"
    | throw (IO.userError s!"fatal: '{remote}' does not appear to be a git repository")
  return url

private def treeOf (id : Option String) : M (List (String × String)) := do
  let some id := id | return []
  return ((commitOf (← get) id).map (·.files)).getD []

private def resolve (d : FakeDir) (rev : String) : M (Option String) := do
  let rev := if rev.startsWith "refs/heads/" then (rev.drop 11).toString else rev
  if rev == "HEAD" then return d.head
  if let some c := d.branches.lookup rev then return some c
  return if (commitOf (← get) rev).isSome then some rev else none

/-- Write `content` at `path` in the directory `dir`, as a person or an agent editing it would. -/
def writeFile (dir : System.FilePath) (path content : String) : M Unit := do
  let some d ← dirAt? dir | throw (IO.userError s!"fake: {dir} does not exist")
  setDir dir { d with files := d.files.filter (·.1 != path) ++ [(path, content)] }

/-- Delete `path` in the directory `dir`. -/
def removeFile (dir : System.FilePath) (path : String) : M Unit := do
  let some d ← dirAt? dir | throw (IO.userError s!"fake: {dir} does not exist")
  setDir dir { d with files := d.files.filter (·.1 != path) }

/-- `d` switched to commit `id`, keeping the files `HEAD` does not track. -/
private def switchTo (d : FakeDir) (id : String) (branch : Option String) : M FakeDir := do
  let old ← treeOf d.head
  let new ← treeOf (some id)
  let untracked := d.files.filter fun (p, _) => (old.lookup p).isNone && (new.lookup p).isNone
  return { d with head := some id, branch, files := new ++ untracked }

private def statusOf (d : FakeDir) : M (Array String) := do
  let tree ← treeOf d.head
  let changed := tree.filterMap fun (p, c) =>
    match d.files.lookup p with
    | none => some s!" D {p}"
    | some c' => if c == c' then none else some s!" M {p}"
  let added := d.files.filterMap fun (p, _) => if (tree.lookup p).isNone then some s!"?? {p}" else none
  return (changed ++ added).toArray.qsort (·.drop 3 < ·.drop 3)

/-- A fresh repository at `dest`, cloned from `url`. -/
private def cloneFake (url : String) (dest : System.FilePath) : M Unit := do
  gitRemote
  if (← dirAt? dest).isSome then throw (IO.userError s!"fatal: destination path '{dest}' already exists")
  let r ← remoteOf url
  let some head := r.branches.lookup r.defaultBranch
    | throw (IO.userError s!"fake git: {url} has no {r.defaultBranch}")
  setDir dest {
    git := true, head := some head, branch := some r.defaultBranch, files := ← treeOf (some head)
    branches := (r.defaultBranch, head) :: r.branches.map fun (b, c) => (s!"origin/{b}", c)
    config := [("remote.origin.url", url)] }

private def newCommitId : M String := do
  let n := toString ((← get).gitCommits.size + 1)
  return String.ofList (List.replicate (40 - n.length) '0') ++ n

/-- Whether `ancestor` is `id` or one of its parents. -/
private partial def descends (w : World) (id ancestor : String) : Bool :=
  id == ancestor || match (commitOf w id).bind (·.parent) with
    | some p => descends w p ancestor
    | none => false

instance : MonadGit M where
  gitClone url dest _ := cloneFake url dest
  gitFetch dir remote refspecs _ := do
    gitRemote
    let d ← repoAt dir
    let url ← urlIn d remote
    let r ← remoteOf url
    let named := url != remote
    -- A refspec's source, as the remote's branch it names.
    let branchOf (ref : String) : String :=
      if ref.startsWith "refs/heads/" then (ref.drop 11).toString else ref
    -- A refspec's destination, as the fake keeps refs: `refs/remotes/o/b` is `o/b`, a branch its name.
    let localOf (ref : String) : String :=
      if ref.startsWith "refs/remotes/" then (ref.drop 13).toString else branchOf ref
    -- What each refspec fetches, and where it lands, if anywhere: `FETCH_HEAD` alone for a source
    -- with no destination, as git does.
    let mut fetched : List (String × Option String) := []
    if refspecs.isEmpty then
      -- The remote's configured refspec for a name; its `HEAD` alone, into `FETCH_HEAD`, for a URL.
      if named then
        let some c := r.branches.lookup r.defaultBranch
          | throw (IO.userError s!"fake git: {url} has no {r.defaultBranch}")
        fetched := (c, none) :: r.branches.map fun (b, c) => (c, some s!"{remote}/{b}")
      else
        let some c := r.branches.lookup r.defaultBranch
          | throw (IO.userError s!"fake git: {url} has no {r.defaultBranch}")
        fetched := [(c, none)]
    else
      for spec in refspecs do
        let spec := if spec.startsWith "+" then (spec.drop 1).toString else spec
        let (src, dst) := match spec.splitOn ":" with
          | [src, dst] => (src, if dst.isEmpty then none else some (localOf dst))
          | _ => (spec, none)
        let some c := r.branches.lookup (branchOf src)
          | throw (IO.userError s!"fatal: couldn't find remote ref {src}")
        fetched := fetched ++ [(c, dst)]
    let updates := fetched.filterMap fun (c, dst) => dst.map ((·, c))
    -- `FETCH_HEAD` is the first thing fetched, whatever else was updated.
    let fetchHead := (fetched.head?.map (·.1)).toList.map (("FETCH_HEAD", ·))
    let keep := d.branches.filter fun (b, _) => b != "FETCH_HEAD" && (updates.lookup b).isNone
    setDir dir { d with branches := keep ++ updates ++ fetchHead }
  gitRevParse dir rev := do resolve (← repoAt dir) rev
  gitCurrentBranch dir := return (← repoAt dir).branch
  gitCheckout dir rev := do
    let d ← repoAt dir
    if let some c := d.branches.lookup rev then setDir dir (← switchTo d c (some rev))
    else if let some c := d.branches.lookup s!"origin/{rev}" then
      setDir dir (← switchTo { d with branches := d.branches ++ [(rev, c)] } c (some rev))
    else if let some c ← resolve d rev then setDir dir (← switchTo d c none)
    else throw (IO.userError s!"error: pathspec '{rev}' did not match any file(s) known to git")
  gitCreateBranch dir name start := do
    let d ← repoAt dir
    let some c ← resolve d start | throw (IO.userError s!"fatal: '{start}' is not a commit")
    let d := { d with branches := d.branches.filter (·.1 != name) ++ [(name, c)] }
    if d.head == some c then setDir dir { d with branch := some name }
    else if (← statusOf d).any (!·.startsWith "??") then
      throw (IO.userError s!"error: your local changes would be overwritten by checking out {start}")
    else setDir dir (← switchTo d c (some name))
  gitConfigGet dir key := return (← repoAt dir).config.lookup key
  gitConfigSet dir key value := do
    let d ← repoAt dir
    setDir dir { d with config := d.config.filter (·.1 != key) ++ [(key, value)] }
  gitStatus dir := do statusOf (← repoAt dir)
  gitDiffNames dir base := do
    let d ← repoAt dir
    let some b ← resolve d base | throw (IO.userError s!"fatal: bad revision '{base}'")
    let baseTree ← treeOf (some b)
    let headTree ← treeOf d.head
    let paths := (baseTree.map (·.1) ++ headTree.map (·.1)).eraseDups
    return (paths.filter fun p => baseTree.lookup p != d.files.lookup p).toArray.qsort (· < ·)
  gitCommitAll dir message := do
    let d ← repoAt dir
    if (← statusOf d).isEmpty then return none
    let id ← newCommitId
    modify fun w => { w with
      gitCommits := w.gitCommits.push { id, parent := d.head, message, files := d.files } }
    let branches := match d.branch with
      | some b => d.branches.filter (·.1 != b) ++ [(b, id)]
      | none => d.branches
    setDir dir { d with head := some id, branches }
    return some id
  gitPush dir remote refspec token force := do
    gitRemote
    let d ← repoAt dir
    let url ← urlIn d remote
    let r ← remoteOf url
    let (src, dst) := match refspec.splitOn ":" with
      | [s, t] => (s, t)
      | _ => (refspec, refspec)
    let dst := if dst.startsWith "refs/heads/" then (dst.drop 11).toString else dst
    let some c ← resolve d src
      | throw (IO.userError s!"error: src refspec {src} does not match any")
    let w ← get
    if let some old := r.branches.lookup dst then
      unless force || descends w c old do
        throw (IO.userError s!"! [rejected] {src} -> {dst} (non-fast-forward)")
    modify fun w => { w with
      gitRemotes := w.gitRemotes.map fun r' =>
        if r'.url == url then { r' with branches := r'.branches.filter (·.1 != dst) ++ [(dst, c)] }
        else r'
      gitPushes := w.gitPushes.push { dir := dirKey dir, url, branch := dst, commit := c, token, force } }

/-! ### The workspace -/

private def wsCall (line : String) : M Unit :=
  modify fun w => { w with workspaceCalls := w.workspaceCalls.push line }

/-- Record the tokens operation `op` was given (`World.workspaceTokens`). -/
private def wsTokens (op : String) (token forkToken : Option String) : M Unit :=
  modify fun w => { w with workspaceTokens := w.workspaceTokens.push (op, token, forkToken) }

private def removeDir (p : System.FilePath) : M Unit := do
  let key := dirKey p
  let w ← get
  if w.dirs.any (fun (k, _) => k == key || k.startsWith (key ++ "/")) then
    modify fun w => { w with
      dirs := w.dirs.filter fun (k, _) => !(k == key || k.startsWith (key ++ "/"))
      removedDirs := w.removedDirs.push key }

/-- `dest`, made afresh as a clone of `upstream` with `origin` at `fork`, as `Repo` leaves a tree. -/
private def freshTree (dest : System.FilePath) (fork upstream : Repository) : M System.FilePath := do
  removeDir dest
  cloneFake (urlOf upstream) dest
  let d ← repoAt dest
  setDir dest { d with config := [("remote.origin.url", urlOf fork), ("remote.upstream.url", urlOf upstream)] }
  return dest

private def taskBase (fork : Repository) : System.FilePath :=
  s!"repos/{fork.owner}/{fork.name}-tasks"

private def configPathOf (fork : Repository) (taskId : String) : System.FilePath :=
  taskBase fork / s!"{taskId}.config"

/-- The configuration copy for `taskId`: the default branch's `.orchestra/` (or `.agent/`). -/
private def copyScriptsFake (fork upstream : Repository) (taskId : String) : M System.FilePath := do
  gitRemote
  let r ← remoteOf (urlOf upstream)
  let files ← treeOf (r.branches.lookup r.defaultBranch)
  let dest := configPathOf fork taskId
  removeDir dest
  setDir dest { files := files.filter fun (p, _) => p.startsWith ".orchestra/" || p.startsWith ".agent/" }
  return dest

/-- A slot kept for `resumeFrom` when its occupant is that, and otherwise made with `make`. -/
private def slotFake (key : String) (path : System.FilePath) (assign : Repo.SlotAssignment)
    (make : M Unit) : M System.FilePath := do
  let w ← get
  let kept := match assign.resumeFrom with
    | some r => w.slotOccupants.lookup key == some r && (w.dirs.lookup (dirKey path)).isSome
    | none => false
  unless kept do make
  if let some o := assign.occupant then
    modify fun w => { w with slotOccupants := (key, o) :: w.slotOccupants.filter (·.1 != key) }
  return path

private def emptyDir (p : System.FilePath) : M System.FilePath := do
  removeDir p
  setDir p {}
  return p

instance : MonadWorkspace M where
  ensureCloned fork upstream _ token forkToken := do
    wsCall s!"ensureCloned {fork}"
    wsTokens "ensureCloned" token forkToken
    let p : System.FilePath := s!"repos/{fork.owner}/{fork.name}"
    if (← dirAt? p).isSome then return p
    freshTree p fork upstream
  ensureSlot fork upstream assign token forkToken := do
    wsCall s!"ensureSlot {fork} {assign.slot}"
    wsTokens "ensureSlot" token forkToken
    let p : System.FilePath := s!"repos/{fork.owner}/{fork.name}-slots/{assign.slot}"
    slotFake s!"{fork}/{assign.slot}" p assign (discard <| freshTree p fork upstream)
  ensureTaskCheckout fork upstream taskId token forkToken := do
    wsCall s!"ensureTaskCheckout {fork} {taskId}"
    wsTokens "ensureTaskCheckout" token forkToken
    freshTree (taskBase fork / taskId) fork upstream
  prepareCheckout fork upstream taskId spec token buildTree := do
    wsCall s!"prepareCheckout {fork} {taskId} {spec.commit}"
    wsTokens "prepareCheckout" token none
    let w ← get
    unless (commitOf w spec.commit).isSome do
      throw (IO.userError s!"checkout: {spec.commit} is not a commit of {upstream}")
    let config ← copyScriptsFake fork upstream taskId
    let tree := taskBase fork / taskId
    if buildTree then
      removeDir tree
      setDir tree { git := true, head := some spec.commit, files := ← treeOf (some spec.commit)
                    config := [("remote.origin.url", urlOf fork)] }
    return (tree, config)
  prepareScripts fork upstream taskId _ token := do
    wsCall s!"prepareScripts {fork} {taskId}"
    wsTokens "prepareScripts" token none
    copyScriptsFake fork upstream taskId
  checkoutConfigPath fork taskId := return configPathOf fork taskId
  ensureCheckoutTmp fork taskId := do
    if let some e := (← get).checkoutTmpFailure then throw (IO.userError e)
    let p := taskBase fork / s!"{taskId}.tmp"
    if (← dirAt? p).isNone then setDir p {}
    return p
  seedPath fork := return s!"repos/{fork.owner}/{fork.name}-seed"
  cacheObjectsDir fork := return s!"repos/{fork.owner}/{fork.name}/.git/objects"
  ensureTaskWorkspace taskId := do
    wsCall s!"ensureTaskWorkspace {taskId}"
    emptyDir s!"workspaces/task-{taskId}"
  ensureWorkspace assign := do
    wsCall s!"ensureWorkspace {assign.slot}"
    let p : System.FilePath := s!"workspaces/slot-{assign.slot}"
    slotFake s!"workspace/{assign.slot}" p assign (discard <| emptyDir p)
  ensureAdhocWorkspace occupant resumeFrom := do
    wsCall "ensureAdhocWorkspace"
    slotFake "workspace/adhoc" "workspaces/adhoc" { slot := 0, occupant, resumeFrom }
      (discard <| emptyDir "workspaces/adhoc")
  poolOccupant fork slot := do
    let key := match fork with
      | some f => s!"{f}/{slot}"
      | none => s!"workspace/{slot}"
    return (← get).slotOccupants.lookup key
  workspacePathExists p := do
    let key := dirKey p
    return (← get).dirs.any fun (k, d) =>
      k == key || k.startsWith (key ++ "/") || d.files.any fun (f, _) =>
        s!"{k}/{f}" == key || s!"{k}/{f}".startsWith (key ++ "/")
  readWorkspaceFile p := do
    let key := dirKey p
    return (← get).dirs.findSome? fun (k, d) =>
      d.files.findSome? fun (f, c) => if s!"{k}/{f}" == key then some c else none
  writeWorkspaceFile p content := do
    let key := dirKey p
    let w ← get
    -- In the directory that holds it, or one of its own, as a file at the top of it.
    match w.dirs.find? fun (k, _) => key.startsWith (k ++ "/") with
    | some (k, _) => writeFile k (key.drop (k.length + 1)).toString content
    | none =>
      let parent := (p.parent.getD ".").toString
      setDir parent { files := [((p.fileName.getD key), content)] }
  removeTaskDir p := do
    wsCall s!"removeTaskDir {p}"
    removeDir p
  removeCheckoutDirs fork taskId := do
    wsCall s!"removeCheckoutDirs {fork} {taskId}"
    for p in [taskBase fork / taskId, taskBase fork / s!"{taskId}.src", configPathOf fork taskId,
              taskBase fork / s!"{taskId}.tmp"] do
      removeDir p

/-! ### The sandbox -/

private def sandboxAt (i : Nat) : M FakeSandbox := do
  let some s := (← get).sandboxes[i]? | throw (IO.userError s!"fake sandbox {i}: no such session")
  if s.closed then throw (IO.userError s!"fake sandbox {i} ({s.label}): already closed")
  return s

private def setSandbox (i : Nat) (f : FakeSandbox → FakeSandbox) : M Unit :=
  modify fun w => { w with sandboxes := w.sandboxes.modify i f }

private def openFake (spec : Exec.SessionSpec) (snapshot : Option Json) : M (Nat × SandboxInfo) := do
  let w ← get
  if let some msg := w.sandboxFailure then throw (IO.userError msg)
  let info := { w.sandboxTraits with
    id := s!"fake-{spec.label}", snapshot := snapshot <|> w.sandboxTraits.snapshot }
  modify fun w => { w with sandboxes := w.sandboxes.push {
    label := spec.label, workdir := spec.workdir.toString, info, reopened := snapshot.isSome } }
  return (w.sandboxes.size, info)

/-- How a scripted agent's run ends once its steps are done. -/
private structure ActedOut where
  output : Array (ProcessStream × String) := #[]
  exitCode : UInt32 := 0
  hangs : Bool := false
  ignoresTerm : Bool := false
  /-- Killed (`SIGKILL`) for a cancel it was watched for. -/
  killed : Bool := false
  /-- What it answers each turn written to its input with (`AgentStep.turn`). -/
  turns : List (Array (ProcessStream × String)) := []

/-- A tool call of the agent's (`AgentStep.mcp`), answered as the task's MCP server would. -/
private def callMcp (tool argsText : String) : M Unit := do
  let args := (Json.parse argsText).toOption.getD (Json.mkObj [])
  let answer ← match (← get).mcpServer with
    | none => pure (Json.str "fake: no MCP server is running")
    | some srv =>
      let call := Server.parseToolCall tool args
      match ← Server.evalGitHubToolCall srv.scope srv.throughKleis call with
      | some a => pure a
      | none =>
        match call with
        | .submitTaskOutput v =>
          modify fun w => { w with mcpOutput := some v }
          pure (Json.str "output recorded")
        | _ => pure (Json.str s!"fake: {tool} is not served here")
  modify fun w => { w with mcpCalls := w.mcpCalls.push (tool, args, answer) }

/-- Do `steps` in `workdir`, for a run that is killed on a cancel when `watched`. -/
private def actOut (workdir : System.FilePath) (steps : List AgentStep) (watched : Bool) :
    M ActedOut := do
  let mut out := #[]
  let mut turns := #[]
  let mut ignoresTerm := false
  for step in steps do
    match step with
    | .write path content => writeFile workdir path content
    | .remove path => removeFile workdir path
    | .branch name => gitCreateBranch workdir name "HEAD"
    | .commit message => discard <| gitCommitAll workdir message
    | .push branch remote force =>
      try gitPush workdir remote branch none force
      catch e => out := out.push (.stderr, toString e)
    | .say line => out := out.push (.stdout, line)
    | .sayErr line => out := out.push (.stderr, line)
    | .hang => return { output := out, hangs := true, turns := turns.toList, ignoresTerm }
    | .ignoreTerm => ignoresTerm := true
    | .exit code => return { output := out, exitCode := code, turns := turns.toList }
    | .turn lines => turns := turns.push (lines.toArray.map (ProcessStream.stdout, ·))
    | .cancel =>
      modify fun w => { w with cancelled := true }
      if watched then return { output := out, killed := true, turns := turns.toList }
    | .mcp tool args => callMcp tool args
    | .daemonDies =>
      return { output := out.push (.stdout, daemonDiesLine), hangs := true, turns := turns.toList }
  return { output := out, turns := turns.toList }

/-- Whether the task was cancelled: `World.cancelled`. What a generic run asks where `IO` asks the
    task's cancel token. -/
def cancelRequested : M Bool := return (← get).cancelled

instance : MonadSandbox M where
  Sandbox := Nat × SandboxInfo
  Run := FakeRun
  sandboxBackend := return (← get).sandboxBackendName
  openSandbox spec := openFake spec none
  reopenSandbox snapshot spec := openFake spec (some snapshot)
  sandboxInfo s := s.2
  sandboxEndpoint s e := do discard <| sandboxAt s.1; return e
  describeRun s spec := do discard <| sandboxAt s.1; return s!"{spec.command} {spec.args}"
  startRun s spec := do
    discard <| sandboxAt s.1
    let steps ← match (← get).agentScripts with
      | [] => throw (IO.userError s!"fake sandbox: no agent scripted for {spec.command}")
      | a :: rest => modify (fun w => { w with agentScripts := rest }) *> pure a
    modify fun w => { w with runsStarted := w.runsStarted.push (s.1, spec.command, spec.args) }
    let acted ← actOut spec.workdir steps.toList spec.cancel.isSome
    let pspec : ProcessSpec := {
      cmd := spec.command, args := spec.args, env := spec.env.map fun (k, v) => (k, some v)
      cwd := some spec.workdir, stdin := if spec.stdio == .stream then .piped else .null }
    -- A run given orchestra's terminal has no streams to read: what it says goes to the terminal.
    let output := if spec.stdio == .inherit then #[] else acted.output
    let i ← startProcess pspec
      { output, exitCode := acted.exitCode, hangs := acted.hangs || acted.killed
        ignoresTerm := acted.ignoresTerm }
    setProcess i fun p => { p with
      turnReplies := acted.turns, signal := if acted.killed then some 9 else none }
    return { process := i, label := s!"fake-run-{i}" }
  runScript s spec := do
    discard <| sandboxAt s.1
    modify fun w => { w with scriptsRun := w.scriptsRun.push (s.1, spec.path, spec.workdir.toString) }
    let name := (System.FilePath.mk spec.path).fileName.getD spec.path
    let w ← get
    if let some k := w.scriptQueue.findIdx? (·.1 == name) then
      if let some (_, r) := w.scriptQueue[k]? then
        set { w with scriptQueue := w.scriptQueue.eraseIdx k }
        return r
    return (w.scriptResults.lookup name).getD { exitCode := 0 }
  provideFiles s grants := do
    discard <| sandboxAt s.1
    setSandbox s.1 fun b => { b with provided := b.provided ++ grants.map (·.path) }
  putHomeFile s rel mode content := do
    discard <| sandboxAt s.1
    setSandbox s.1 fun b => { b with homeFiles := b.homeFiles.push (rel, mode, content) }
  syncBack s := do
    discard <| sandboxAt s.1
    setSandbox s.1 fun b => { b with syncs := b.syncs + 1 }
  closeSandbox s := do
    discard <| sandboxAt s.1
    setSandbox s.1 ({ · with closed := true })
  runLabel r := r.label
  runReplayBytes r := r.replayBytes
  runOutput r := nextFake r.process
  writeRunStdin r text := writeFake r.process text
  closeRunStdin r := setProcess r.process ({ · with stdinClosed := true })
  waitRun r := waitFake r.process
  tryWaitRun r := tryWaitFake r.process
  terminateRun r := signalFake r.process 15
  killRun r := signalFake r.process 9
  releaseRun r := modify fun w => { w with runsReleased := w.runsReleased.push r.process }

end Orchestra.Fake
