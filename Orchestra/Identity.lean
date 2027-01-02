import Lean.Data.Json
import Orchestra.Config
import Orchestra.Effects.IdentityStore
import Orchestra.Effects.MemoryDirs
import Orchestra.Effects.Logger
import Orchestra.Dirs
import Orchestra.Utils.Files
import Orchestra.Resident.Feed
import Orchestra.RemovedProjects

open Lean (Json FromJson ToJson)

/-!
# Identities

An *identity* is a persistent someone for a task to be. It is a configuration surface alongside
listeners and skills, and the only one that outlives the run it is used in: a task
names an identity, and the identity hands it a memory that was there before the task started and
is still there afterwards, plus the access (a kleis spec or token) its tasks run with.

```
<config>/identities/<name>/identity.json   -- the record
<config>/identities/<name>/AGENTS.md       -- its standing instructions, optional
<data>/identities/<name>/memory/           -- its memory, mounted read-write into the sandbox
```

A directory rather than one file because an identity is a bundle: the record says who it is to
orchestra, and `AGENTS.md` says how it works, in the format that is already the convention for
telling an agent that. Keeping the instructions in their own file is what makes them editable as
prose — a `"prompt"` string inside JSON is a paragraph with `\n` in it that nobody wants to
maintain.

## Why the memory is not under `<data>/memory`

The obvious home for it would be beside the global and per-repository memories, as
`<data>/memory/identities/<name>`. It is kept out of that tree instead: `<data>/memory` is the
shared memories' (`Orchestra.Effects.MemoryDirs` gives its layout), whose directory names are
derived from repositories, and an identity's memory there would be one name collision or one
layout change away from being some other task's. A separate root under `<data>/identities` is
reachable only by naming the identity.

For the same reason `memory: "none"` does not suppress it. That field chooses among the *shared*
memories; the identity's own memory is part of the identity, and a task that asked to run as
somebody and got none of their memory would have got the shell of an identity and not the thing.

## What "acting as" reaches, and what it does not

There is no per-identity GitHub credential: GitHub is reached with orchestra's App installation
token and the configured PAT, so a pull request an identity opens is opened by orchestra.

Permissions per identity are not here either. They want an authorization service to hold them
(kleis), and a permission list in this file would be a second, weaker answer to the question that
service exists to answer — one every task-configuration surface could already override, since
`tools` is written on the task.

What an identity *does* name is where its access comes from: a `kleis_spec` (or a `kleis_token`)
that tasks run as it derive their kleis tokens from, ahead of the listener action's and the
default (`Kleis.choose`, `docs/kleis.md`). The access itself is written in kleis, as a spec; the identity
only says which.

## An identity is assigned, never chosen

Nothing an agent says selects an identity: it is written on the task or the listener
action, both of which are configuration. `queue_task` does not offer it as a field either — a task
queued by a task inherits the identity of the task that queued it (`SpawnContext`), so an agent
can hand its own identity onwards but cannot put on another one.
-/

namespace Orchestra.Identity

/-- An identity's `resident` block: what makes it a resident, with one session that never ends
    (`docs/design/resident-sessions.md`). Every field is optional; what is absent falls back to the
    `residents` block of `config.json` (`ResidentSpec.settings`).

    `feeds` are the long-lived connections the daemon holds for it (`Orchestra.Resident.Feed`):
    each becomes a listener owned by the resident, whose events go to its inbox. -/
structure ResidentSpec where
  budgetPerDay : Option Float := none
  processIdleSeconds : Option Nat := none
  podIdleSeconds : Option Nat := none
  /-- When its idle conversation is closed and the next turn starts a new one
      (`ResidentsConfig.conversationIdleSeconds`); `some 0` is never. -/
  conversationIdleSeconds : Option Nat := none
  /-- The smallest context, in tokens, that is done for
      (`ResidentsConfig.conversationMinTokens`). -/
  conversationMinTokens : Option Nat := none
  batchWindowSeconds : Option Nat := none
  model : Option String := none
  /-- Optional tools its MCP server grants; `none` is every one a repository-less session can use. -/
  tools : Option (List String) := none
  /-- The agent backend, as a session's `backend`. -/
  agent : Option String := none
  /-- Its feeds: Zulip event queues, read through kleis with its own key. -/
  feeds : Array Resident.ZulipFeed := #[]
  /-- What it may put on the queue (`queue_task`, `Orchestra.Spawn`); without one it may not.
      Its tasks are not the resident: they run under no identity, so their kleis source is
      whatever a task's would be (`kleis.default_spec`), and `max_tasks` is per budget day. -/
  spawnPolicy : Option SpawnPolicy := none
  /-- The folders it alone is given (`additional_sandbox_paths`), and those the tasks it queues and
      the tasks run in its name are (the same key in its `spawn_policy`), which may not exceed its
      own. Not in `ResidentSettings`: read from the file as each run starts, so that one withdrawn
      does not come back with a resumed run (`Orchestra.ResidentFolders`). -/
  folders : SandboxPaths := {}
  taskFolders : SandboxPaths := {}
  /-- Whether it may list the whole queue and read any entry's log (`read_any_task`), not only what it
      queued itself. Its tasks do not inherit this. Not in `ResidentSettings`, which a session keeps
      from its start: it is read from the file at each use (`Interactive.Manager.residentMay`). -/
  readAnyTask : Bool := false
  /-- The image its pod runs in, on a backend that runs sessions in one (`execution_image`): for a
      resident whose work needs tools the default agent image does not carry. A resident has no
      repository to ask for an image, so without this it always runs in `execution.options.image`.
      It is the session's task image (`SessionSpec.taskImage`), so it is held to
      `allowed_task_images` like any task's; what the resident queues does not inherit it. -/
  executionImage : Option String := none
  /-- The container `resources` of its pod (`resources`), in place of
      `execution.options.resources`, whole, as a task file's are (`Config.IOTask.resources`): a
      resident mostly waits for messages, and a cluster that sizes its nodes by the large cpu
      request every task asks for would otherwise reserve that much for it around the clock. -/
  resources : Option Json := none
  /-- The `nodeSelector` of its pod (`node_selector`), in place of
      `execution.options.node_selector`, whole, as a task file's is
      (`Config.IOTask.nodeSelector`): for a resident whose image is only in one node's
      containerd, or whose accounts belong to that node's owner. What it queues inherits neither
      this nor its `resources`. -/
  nodeSelector : Option Json := none
  /-- The time zone its scheduled wake-ups are read in when they name none (`Europe/Berlin`);
      `none` is `residents.timezone`. -/
  timezone : Option String := none
  /-- The accounts its own conversation runs on (`auth_sources`), by the labels of its backend's
      `auth_sources`: every agent process of the session — a cold wake, a warm one, a cycle —
      picks among exactly these, against their usage as a queued task naming its own list does
      (`Usage.resolveLabel`), and never falls back to any other. Empty: the backend's default
      account(s), as for any session. For a resident that belongs to one owner and must spend that
      owner's subscriptions rather than whoever's the backend defaults to. What it queues is not
      bound by this: a queued task's accounts are its spawn policy's or its client's to decide. -/
  authSources : List String := []
  /-- How `authSources` are chosen between (`auth_mode`); `none` is what a task that names its
      own list without a mode gets, `ordered`. Without `authSources` it applies to the backend's
      default pool, as a task's `auth_mode` does. -/
  authMode : Option AuthMode := none
deriving Inhabited

/-- `Json` has no `Repr` of its own, and `ResidentSettings` derives one; the compressed document is
    what a reader of printed settings wants to see (as in `Config`). -/
local instance : Repr Json where
  reprPrec j _ := Std.Format.text j.compress

/-- A resident's settings with every default filled in. -/
structure ResidentSettings where
  budgetPerDay : Float
  processIdleSeconds : Nat
  podIdleSeconds : Nat
  /-- `0` is never. -/
  conversationIdleSeconds : Nat := 0
  conversationMinTokens : Nat := 50000
  batchWindowSeconds : Nat
  model : Option String
  tools : Option (List String)
  agent : String
  spawnPolicy : Option SpawnPolicy := none
  executionImage : Option String := none
  resources : Option Json := none
  nodeSelector : Option Json := none
  /-- The time zone its scheduled wake-ups default to. -/
  timezone : String := "UTC"
  /-- The accounts its conversation runs on (`ResidentSpec.authSources`); empty for the default. -/
  authSources : List String := []
  /-- How they are chosen between (`ResidentSpec.authMode`). -/
  authMode : Option AuthMode := none
deriving Inhabited, Repr

/-- The block's own values, and the configuration's where it has none. -/
def ResidentSpec.settings (r : ResidentSpec) (cfg : ResidentsConfig) : ResidentSettings :=
  let conversationIdleSeconds := r.conversationIdleSeconds.getD cfg.conversationIdleSeconds
  -- Never shorter than the conversation's: it takes the process to write the conversation's notes.
  let processIdleSeconds :=
    max (r.processIdleSeconds.getD cfg.processIdleSeconds) conversationIdleSeconds
  { budgetPerDay       := r.budgetPerDay.getD cfg.budgetPerDay
    processIdleSeconds, conversationIdleSeconds
    conversationMinTokens := r.conversationMinTokens.getD cfg.conversationMinTokens
    -- Never shorter than the process stage: the pod outliving its process is what warm means.
    podIdleSeconds     := max (r.podIdleSeconds.getD cfg.podIdleSeconds) processIdleSeconds
    batchWindowSeconds := r.batchWindowSeconds.getD cfg.batchWindowSeconds
    model := r.model, tools := r.tools, agent := r.agent.getD "claude"
    spawnPolicy := r.spawnPolicy, executionImage := r.executionImage
    resources := r.resources, nodeSelector := r.nodeSelector,
    timezone := r.timezone.getD cfg.timezone
    authSources := r.authSources, authMode := r.authMode }

/-- The labels of `s.authSources` its backend (`s.agent`) does not configure. Checked when the
    resident is taken up (`Interactive.Manager.refreshResidents`), not when the block is read: the
    block is read without the configuration, and the backend's accounts are the configuration's.
    A resident naming one is not taken up, rather than run on the rest: a misspelt account would
    otherwise drop out silently, and a list of one would leave nothing to run on. -/
def ResidentSettings.unknownAuthSources (s : ResidentSettings) (cfg : AppConfig) : List String :=
  let known := (cfg.agentAuthConfigs.find? (·.name == s.agent)).map
    (·.authSources.toList.map (·.label)) |>.getD []
  s.authSources.filter (!known.contains ·)

/-- The candidates and mode a session's agent process asks the account resolver for
    (`Usage.resolveLabel`): a resident's own `authSources` and `authMode`, and for any other
    session — or a resident that names none — nothing, which is the backend's default account(s),
    as before there was the field. -/
def sessionAuthRequest : Option ResidentSettings → List String × Option AuthMode
  | some s => (s.authSources, s.authMode)
  | none => ([], none)

/-- Read a `resident` block. Strict: a block that half-parsed would be a resident running on
    defaults nobody wrote — a hundred dollars a day instead of the five the operator asked for. -/
def parseResidentSpec (who : String) (j : Json) : Except String ResidentSpec := do
  let .obj kvs := j | throw s!"{who}: 'resident' must be an object"
  for key in ["upstream", "fork"] do
    if (j.getObjVal? key).isOk then
      throw s!"{who}: a resident has no repository, so its block may not set '{key}'"
  let known := ["budget_per_day", "process_idle_seconds", "pod_idle_seconds",
    "conversation_idle_seconds", "conversation_min_tokens",
    "batch_window_seconds", "model", "tools", "agent", "feeds", "spawn_policy", "additional_sandbox_paths", "read_any_task", "execution_image",
    "resources", "node_selector", "timezone", "auth_sources", "auth_mode"]
  for (k, _) in kvs.toArray do
    unless known.contains k do
      throw s!"{who}: unknown field '{k}' in 'resident' (known: {", ".intercalate known})"
  let optNat (k : String) : Except String (Option Nat) := match j.getObjVal? k with
    | .error _ => pure none
    | .ok v => match (FromJson.fromJson? v : Except String Nat) with
      | .ok n => pure (some n)
      | .error _ => throw s!"{who}: resident.{k} must be a whole number\
{if k.endsWith "_seconds" then " of seconds" else ""}"
  let optStr (k : String) : Except String (Option String) := match j.getObjVal? k with
    | .error _ => pure none
    | .ok v => match (FromJson.fromJson? v : Except String String) with
      | .ok s => pure (if s.trimAscii.isEmpty then none else some s)
      | .error _ => throw s!"{who}: resident.{k} must be a string"
  let budgetPerDay ← match j.getObjVal? "budget_per_day" with
    | .error _ => pure none
    | .ok v => match v.getNum? with
      | .ok n =>
        let f := n.toFloat
        if f < 0.0 then throw s!"{who}: resident.budget_per_day must not be negative"
        pure (some f)
      | .error _ => throw s!"{who}: resident.budget_per_day must be a number of USD"
  let tools ← match j.getObjVal? "tools" with
    | .error _ => pure none
    | .ok v => match (FromJson.fromJson? v : Except String (List String)) with
      | .ok ts => pure (some ts)
      | .error _ => throw s!"{who}: resident.tools must be a list of tool names"
  let feeds ← match j.getObjVal? "feeds" with
    | .error _ => pure #[]
    | .ok (.arr fs) => Resident.parseFeeds s!"{who}: resident.feeds" fs
    | .ok _ => throw s!"{who}: resident.feeds must be a list"
  let folders ← parseResidentPaths j s!"{who}: resident"
  let policyJson := (j.getObjVal? "spawn_policy").toOption.getD .null
  let taskFolders ← parseResidentPaths policyJson s!"{who}: resident.spawn_policy"
  -- Without the folders, which no other spawn policy may have.
  let policyJson := match policyJson with
    | .obj kvs => .obj (kvs.erase "additional_sandbox_paths")
    | other => other
  let spawnPolicy ← match parseSpawnPolicy? (Json.mkObj [("spawn_policy", policyJson)]) with
    | .error e => throw s!"{who}: resident.spawn_policy: {e}"
    | .ok none => pure none
    | .ok (some p) =>
      match p.validate knownTools with
      | .error e => throw s!"{who}: resident.{e}"
      | .ok () => pure (some p)
  let readAnyTask ← match j.getObjVal? "read_any_task" with
    | .error _ => pure false
    | .ok (.bool b) => pure b
    | .ok _ => throw s!"{who}: resident.read_any_task must be true or false"
  let executionImage ← parseExecutionImage? j s!"{who}: resident.execution_image"
  -- Read by the rules a task file's are read by, so the two cannot come to mean different things.
  let resources ← parseTaskResources? j s!"{who}: resident.resources"
  let nodeSelector ← parseTaskNodeSelector? j s!"{who}: resident.node_selector"
  -- A list, as a task file's `auth_sources` is; strictly, unlike a task file's, because a list
  -- that half-parsed would put the resident on the default account — exactly what it was written
  -- to keep it off. Whether the labels exist is the configuration's to say, and is checked when
  -- the resident is taken up (`ResidentSettings.unknownAuthSources`).
  let authSources ← match j.getObjVal? "auth_sources" with
    | .error _ => pure []
    | .ok v => match (FromJson.fromJson? v : Except String (List String)) with
      | .ok [] => throw s!"{who}: resident.auth_sources is empty, which leaves its conversation \
nothing to run on; leave it out for the backend's default account"
      | .ok ls =>
        if ls.any (·.trimAscii.isEmpty) then
          throw s!"{who}: resident.auth_sources names an empty label"
        pure ls.eraseDups
      | .error _ => throw s!"{who}: resident.auth_sources must be a list of auth source labels, \
such as [\"work\", \"personal\"]"
  let authMode ← match j.getObjVal? "auth_mode" with
    | .error _ => pure none
    | .ok v => match (FromJson.fromJson? v : Except String AuthMode) with
      | .ok m => pure (some m)
      | .error _ => throw s!"{who}: resident.auth_mode must be \"ordered\" or \"distribute\""
  return { budgetPerDay, tools, feeds, spawnPolicy, folders, taskFolders, readAnyTask, executionImage, resources, nodeSelector
           authSources, authMode
           processIdleSeconds := ← optNat "process_idle_seconds"
           podIdleSeconds     := ← optNat "pod_idle_seconds"
           conversationIdleSeconds := ← optNat "conversation_idle_seconds"
           conversationMinTokens   := ← optNat "conversation_min_tokens"
           batchWindowSeconds := ← optNat "batch_window_seconds"
           model := ← optStr "model", agent := ← optStr "agent"
           timezone := ← optStr "timezone" }

/-- One identity, as configuration writes it and as a task carries it. -/
structure Identity where
  /-- The name a task or listener action refers to it by, and the file it is stored in. -/
  name : String
  /-- One or two sentences saying who this is, shown to the agent in its system prompt.

      Worth writing even though nothing reads it mechanically: the agent is told the name
      regardless, and a name with nothing behind it ("maintainer") tells it as little as it tells
      a person reading the tracker afterwards. -/
  description : Option String := none
  /-- The kleis spec tasks run as this identity derive their tokens from (`Kleis.choose`), when
      the task names no source of its own. Above the listener action's. At most one of this and `kleisToken`. -/
  kleisSpec : Option String := none
  /-- A kleis token tasks run as this identity derive theirs from, instead of a spec: what the
      identity was handed by whoever owns the accounts it reaches. Resolved from `secrets.json`
      when the record is read, and redacted from `Repr`. -/
  kleisToken : Option String := none
  /-- Narrowings every task run as this identity carries, on top of the task's own. -/
  kleisNarrow : List String := []
  /-- The identity's `AGENTS.md`, whole, when it has one.

      Not a field of the JSON record: it is read from the file beside it by `loadIdentity`, the
      way `Skill.content` is. Instructions are prose and belong in a markdown file the operator
      edits, not in a string inside a config document.

      What it is *for* is the standing half of an identity — how this one works, what it always
      checks before it opens a pull request, which conventions it holds itself to — as against
      the per-run half, which is the task's prompt. It reaches the agent appended to its system
      prompt (`TaskRunner.identityInstructions`), not written into the checkout: a repository has
      its own `AGENTS.md` and orchestra has no business overwriting it, or leaving a file in a
      working tree that the agent would then have to remember not to commit. -/
  agents : Option String := none
  /-- The identity's `resident` block, when it is a resident (`ResidentSpec`). -/
  resident : Option ResidentSpec := none
deriving Inhabited

/-- Hand-written so the kleis token cannot be printed. `deriving Repr` would put it in whatever a
    `s!"{repr identity}"` in a debug line goes to, which for the daemon is its log — undoing, in
    one line somebody adds in a hurry, what the `ToJson` instance below is careful about. The
    fields worth seeing in a debug print are the name and whether there is a token at all. -/
instance : Repr Identity where
  reprPrec i _ :=
    let described := if i.description.isSome then "described" else "no description"
        let agents    := if i.agents.isSome then "AGENTS.md" else "no AGENTS.md"
    let kleis     := match i.kleisSpec, i.kleisToken with
      | some s, _    => s!"kleis spec {s}"
      | none, some _ => "kleis token <redacted>"
      | none, none   => "no kleis source"
    f!"identity {i.name} ({described}, {kleis}, {agents})"

instance : ToJson Identity where
  toJson i :=
    let fields : List (String × Json) := [("name", Json.str i.name)]
    let fields := if let some d := i.description then fields ++ [("description", Json.str d)]
                  else fields
    -- The spec is configuration and worth listing; the token is not.
    let fields := if let some s := i.kleisSpec then fields ++ [("kleis_spec", Json.str s)]
                  else fields
    let fields := if !i.kleisNarrow.isEmpty then fields ++ [("kleis_narrow", Lean.toJson i.kleisNarrow)]
                  else fields
    -- `agents` is left out too, but for a duller reason than the token: it is a file, and a
    -- listing that inlined every identity's instructions would be a listing nobody could read.
    -- The token is deliberately not serialized. This instance is what an API listing and
    -- `orchestra` printing a record would use, and a credential that goes out over either is a
    -- credential in a log. Reading a record back through `FromJson` is therefore not a
    -- round-trip, which is the right asymmetry: the file on disk is the only place the token
    -- lives.
    Json.mkObj fields

instance : FromJson Identity where
  fromJson? j := do
    let name        ← j.getObjValAs? String "name"
    let description := j.getObjValAs? String "description" |>.toOption
    -- A `taxis_token` is a leftover of the removed projects subsystem. Refused, not ignored: an
    -- identity that silently lost the token it was configured with would author as somebody else.
    if (j.getObjVal? "taxis_token").toOption.isSome then
      throw s!"identity '{name}': {projectsRemoved "'taxis_token'"}"
    -- Strict where the fields above are lenient: a token that is present but not a usable one
    -- fails the task at derive time, and one read as absent runs it under the default spec.
    -- Held to the same rules, for the same reason: a token that is present but unusable fails
    -- the task at derive time, and one silently read as absent would run it under the listener's or
    -- the default spec instead — the wrong access, with nothing to say so.
    let kleisSpec ← parseKleisSpec? j s!"identity '{name}': kleis_spec"
    let kleisToken ← match j.getObjVal? "kleis_token" with
      | .error _ => pure none
      | .ok v    =>
        match (FromJson.fromJson? v : Except String String) with
        | .error _ => throw s!"identity '{name}': 'kleis_token' must be a string"
        | .ok t =>
          if t.trimAscii.toString.isEmpty then
            throw s!"identity '{name}' has an empty 'kleis_token'; remove the field or fill it in"
          else if (t.splitOn "{{").length > 1 then
            throw s!"identity '{name}' still holds an unsubstituted placeholder in \
'kleis_token'; define it in secrets.json"
          else pure (some t.trimAscii.toString)
    -- One source per level: which of the two would win is a question with no right answer.
    if kleisSpec.isSome && kleisToken.isSome then
      throw s!"identity '{name}' names both a 'kleis_spec' and a 'kleis_token'; an identity has \
one source"
    let kleisNarrow ← parseKleisNarrow? j s!"identity '{name}': kleis_narrow"
    let resident ← match j.getObjVal? "resident" with
      | .error _ => pure none
      | .ok v    => some <$> parseResidentSpec s!"identity '{name}'" v
    return { name, description, kleisSpec, kleisToken, kleisNarrow, resident }

/-! ## Filesystem layout

The record's directory (`identitiesDir`, `identityFile`, `agentsFile`) is in
`Orchestra.Effects.IdentityStore`, with the store that reads it; the identity's own data
(`identityDataDir`, `memoryDir`, `ensureMemoryDir`) is in `Orchestra.Effects.MemoryDirs`, with the
other memories. -/

/-! ## Reading -/

variable {m : Type → Type} [Monad m] [MonadExceptOf IO.Error m] [MonadIdentityStore m]

/-- Read one identity. `none` when no record of that name exists.

    A file that exists and cannot be read is an error rather than a `none`, since an identity that
    answered `none` would leave the task it belongs to looking exactly like a task that named no
    identity at all — against no memory, with the run's whole point silently dropped.

    `{{secret}}` substitution is applied first (`identityRecord`), so the `kleis_token` can be held
    in `secrets.json` with the record naming it rather than holding it. -/
def loadIdentity (name : String) : m (Option Identity) := do
  if let .error e := Utils.checkConfigName "identity" name then throwThe IO.Error (.userError e)
  let some (path, contents) ← identityRecord name | return none
  let identity ← match decodeJsonFile Identity path contents with
    | .ok i => pure i
    | .error e => throwThe IO.Error (.userError e)
  -- The directory name is what every other surface names it by, so a record whose `name`
  -- disagrees would be reachable under one spelling and print itself under another.
  unless identity.name == name do
    throwThe IO.Error (.userError s!"{path}: this record names the identity '{identity.name}', \
but it is stored as '{name}'")
  -- Read as-is, with no substitution and no validation. It is prose for an agent, and the one
  -- thing orchestra could check about it — that it is not empty — is worth saying rather than
  -- refusing over, since a half-written file is still what its author meant to be there.
  let agents ← identityAgents name
  return some { identity with agents }

/-- Every configured identity, ordered by name so a listing is stable across calls.

    Unreadable records are reported (`logLine`) and skipped rather than failing the listing: this
    is what answers "which identities are there?", and one broken file should not stop it
    answering. The task path uses `requireIdentity`, which does fail. -/
def loadAllIdentities [MonadLogger m] : m (Array Identity) := do
  let names ← identityNames
  let mut out : Array Identity := #[]
  for name in names.qsort (· < ·) do
    try
      if let some i ← loadIdentity name then out := out.push i
    catch e : IO.Error =>
      logLine s!"[identity] {name}: not a usable identity record, so it is being skipped: {e}"
  return out

/-- Resolve the identity a task names, or fail saying which ones exist.

    Every path that runs a task as somebody goes through this. A name with no record behind it is
    a configuration mistake with no safe reading: running the task anyway would run it as the
    instance, against a memory the identity never sees, and it would look like it had worked. -/
def requireIdentity [MonadLogger m] (name : String) : m Identity := do
  match ← loadIdentity name with
  | some i => return i
  | none   =>
    let known := (← loadAllIdentities).map (·.name)
    let listed := if known.isEmpty then "none are configured"
                  else String.intercalate ", " known.toList
    let dir ← identitiesLocation
    throwThe IO.Error (.userError s!"no identity named '{name}' is configured in {dir} ({listed})")

end Orchestra.Identity
