import Lean.Data.Json
import Orchestra.Project.Basic
import Orchestra.Utils.Files

open Lean (Json FromJson ToJson)

namespace Orchestra.Project

/-! # Roles

A *role* is a reusable task template — backend, model, prompt template, the
permission set the agent is granted, and an optional auto-dispatch policy.
Role names are user-defined (`implementor`, `qa-bot`, `architect`, …); the
only things the dispatcher knows about are a small fixed set of triggers.

File layout, project overrides global by name:

```
~/.agent/roles/<name>.json                       -- global
~/.agent/projects/<pid>/roles/<name>.json        -- per-project override
```
-/

/-- Conditions under which the dispatcher will spawn a role automatically.
    Adding a new variant requires a code change; role *names* do not. -/
inductive RoleTrigger where
  /-- Spawnable while the project has at least one open issue. -/
  | hasOpenIssues
  /-- Spawnable while the project has at least one in-review issue. -/
  | hasInReviewIssues
  /-- Spawnable when the project has no open and no in-review issues
      (your "planner runs when there's nothing else to do" policy). -/
  | idle
  /-- Spawnable whenever the role is under its cap, bound to no issue. For a role that holds
      every hat at once: it decides for itself whether to plan, work or review, and claims any
      issue it works on through `claim_issue` rather than being handed one. `pre_claim` is
      meaningless here — there is no issue at spawn time to pre-claim. -/
  | always
deriving Repr, Inhabited, BEq, DecidableEq

instance : ToJson RoleTrigger where
  toJson
    | .hasOpenIssues     => "has_open_issues"
    | .hasInReviewIssues => "has_in_review_issues"
    | .idle              => "idle"
    | .always            => "always"

instance : FromJson RoleTrigger where
  fromJson?
    | .str "has_open_issues"      => .ok .hasOpenIssues
    | .str "has_in_review_issues" => .ok .hasInReviewIssues
    | .str "idle"                 => .ok .idle
    | .str "always"               => .ok .always
    | j => .error s!"unknown role trigger {j}; \
        expected has_open_issues | has_in_review_issues | idle | always"

/-- Auto-dispatch policy for a role. Default `max := 0` means "off unless a
    project-dispatcher listener explicitly sets a cap" (Q2 decision). -/
structure DispatchPolicy where
  trigger  : RoleTrigger
  /-- Default cap if the dispatcher config omits one. `0` means auto-spawn
      is opt-in only — you must set it in the dispatcher config to enable. -/
  max      : Nat  := 0
  /-- For `hasOpenIssues` roles: claim an issue at spawn time so the agent
      boots straight into work. Ignored for the other triggers. -/
  preClaim : Bool := false
deriving Repr, Inhabited

instance : ToJson DispatchPolicy where
  toJson d :=
    Json.mkObj
      [ ("trigger",   ToJson.toJson d.trigger)
      , ("max",       Json.num d.max)
      , ("pre_claim", Json.bool d.preClaim) ]

instance : FromJson DispatchPolicy where
  fromJson? j := do
    let trigger  ← j.getObjValAs? RoleTrigger "trigger"
    let max      := j.getObjValAs? Nat "max"      |>.toOption |>.getD 0
    let preClaim := j.getObjValAs? Bool "pre_claim" |>.toOption |>.getD false
    return { trigger, max, preClaim }

/-- A user-defined role template. -/
structure Role where
  name           : String
  permissions    : List String
  backend        : Option String := none
  model          : Option String := none
  systemPrompt   : Option String := none
  prependPrompt  : Option String := none
  readOnly       : Bool          := false
  priority       : Nat           := 10
  budget         : Option Float  := none
  /-- Prompt body — supports {{project_id}}, {{project_name}}, {{instructions}},
      and (when an issue is bound) {{issue_id}}, {{issue_title}}, {{issue_description}},
      {{issue_comments}}, {{issue_context}}, {{target_repo}}, {{target_branch}}, {{pr_number}},
      {{pr_branch}},
      {{pr_repo}}.
      Unrecognised placeholders pass through.

      Worker templates should include {{issue_description}}: it is the only way the issue body
      reaches an agent, since the tool that renders it (`get_issue`) needs `manage_issues`. -/
  promptTemplate : String
  /-- The identity tasks dispatched for this role are performed under, by name
      (`Orchestra.Identity`). `none` runs them as the instance itself.

      On the role because a role is what an agent dispatched by orchestra *is*, and the identity
      is the half of that which persists: every reviewer this role dispatches shares one memory
      of what it has already reviewed, and signs its verdicts on the tracker as one actor rather
      than as orchestra. -/
  identity       : Option String := none
  /-- The kleis spec a task dispatched for this role runs under when neither the task nor its
      identity names a source (`Kleis.choose`). Below the identity on purpose: a secretary
      dispatched for a role keeps the secretary's access. A role that wants *less* than its
      identity gives says so with `kleisNarrow`. -/
  kleisSpec      : Option String := none
  /-- Narrowings every task dispatched for this role carries (`mail: only read`). -/
  kleisNarrow    : List String := []
  /-- Optional auto-dispatch policy. `none` = manual-spawn only. -/
  dispatch       : Option DispatchPolicy := none
  /-- What a task dispatched for this role may itself put on the queue (`Orchestra.Spawn`).
      `none` — the default — means nothing, and it is not offered the `queue_task` tool.

      On the role rather than on the dispatcher's listener because that is where the rest of a
      dispatched task's shape is written: both dispatchers build their entries from
      `Listener.buildRoleEntry`, which reads this file and not the listener's `action` block. A
      role is also the right granularity for it — "a planner may queue implementors" is a
      statement about planners, not about the listener that happens to dispatch them. -/
  spawnPolicy    : Option SpawnPolicy := none
  /-- The image every task dispatched for this role runs in (`Config.IOTask.executionImage`), on a
      backend that runs tasks in images. On the role because the kind of work is what a role is:
      a reviewer that has to drive a review platform's CLI needs it on every repository it is
      dispatched to, which is why this beats the operator's per-repository pin. -/
  executionImage : Option String := none
deriving Repr, Inhabited

instance : ToJson Role where
  toJson r :=
    let base : List (String × Json) :=
      [ ("name",            Json.str r.name)
      , ("permissions",     ToJson.toJson r.permissions)
      , ("read_only",       Json.bool r.readOnly)
      , ("priority",        Json.num r.priority)
      , ("prompt_template", Json.str r.promptTemplate) ]
    let f := base
    let f := if let some b := r.backend       then f ++ [("backend",        Json.str b)] else f
    let f := if let some m := r.model         then f ++ [("model",          Json.str m)] else f
    let f := if let some s := r.systemPrompt  then f ++ [("system_prompt",  Json.str s)] else f
    let f := if let some s := r.prependPrompt then f ++ [("prepend_prompt", Json.str s)] else f
    let f := if let some b := r.budget        then f ++ [("budget",         ToJson.toJson b)] else f
    let f := if let some i := r.identity      then f ++ [("identity",       Json.str i)] else f
    let f := if let some s := r.kleisSpec     then f ++ [("kleis_spec",     Json.str s)] else f
    let f := if !r.kleisNarrow.isEmpty        then f ++ [("kleis_narrow",   ToJson.toJson r.kleisNarrow)] else f
    let f := if let some d := r.dispatch      then f ++ [("dispatch",       ToJson.toJson d)] else f
    let f := if let some p := r.spawnPolicy   then f ++ [("spawn_policy",   ToJson.toJson p)] else f
    let f := if let some i := r.executionImage then f ++ [("execution_image", Json.str i)] else f
    Json.mkObj f

instance : FromJson Role where
  fromJson? j := do
    let name           ← j.getObjValAs? String "name"
    let permissions    ← j.getObjValAs? (List String) "permissions"
    let promptTemplate ← j.getObjValAs? String "prompt_template"
    let backend       ← checkBackend? (j.getObjValAs? String "backend" |>.toOption)
    let model         := j.getObjValAs? String "model"          |>.toOption
    let systemPrompt  := j.getObjValAs? String "system_prompt"  |>.toOption
    let prependPrompt := j.getObjValAs? String "prepend_prompt" |>.toOption
    let readOnly      := j.getObjValAs? Bool "read_only" |>.toOption |>.getD false
    let priority      := j.getObjValAs? Nat "priority"   |>.toOption |>.getD 10
    let budget        := j.getObjValAs? Float "budget"   |>.toOption
    let identity      := j.getObjValAs? String "identity" |>.toOption
    let dispatch      := j.getObjValAs? DispatchPolicy "dispatch" |>.toOption
    -- Strict, unlike `dispatch`: a swallowed policy leaves the role's agents without the tool
    -- and nothing on the way to say the field was the reason.
    let spawnPolicy   ← parseSpawnPolicy? j
    -- Strict for the same reason: each decides what the role's tasks may reach.
    let kleisSpec     ← parseKleisSpec? j
    let kleisNarrow   ← parseKleisNarrow? j
    let executionImage ← parseExecutionImage? j
    return { name, permissions, backend, model, systemPrompt, prependPrompt
           , readOnly, priority, budget, promptTemplate, identity, kleisSpec, kleisNarrow
           , dispatch, spawnPolicy, executionImage }

/-! ## Filesystem layout -/

/-- Optional override for the global roles directory (tests redirect this). -/
initialize globalRolesDirOverride : IO.Ref (Option System.FilePath) ← IO.mkRef none

def setGlobalRolesDirOverride (p : Option System.FilePath) : IO Unit :=
  globalRolesDirOverride.set p

def globalRolesDir : IO System.FilePath := do
  match ← globalRolesDirOverride.get with
  | some p => return p
  | none   => return (← Dirs.configBase) / "roles"

def projectRolesDir (pid : Taxis.IssueId) : IO System.FilePath := do
  return (← projectDir pid) / "roles"

private def roleFileName (name : String) : String := s!"{name}.json"

/-- A role document, or `none` when the file is absent or does not decode.

    A file that is *there* and unreadable says so on stderr, the way a listener config does. Both
    failures answer `none`, and the caller cannot tell them apart: `orchestra spawn` reports
    "role not found" and the dispatcher skips the role in silence, neither of which points at the
    field that caused it. That was survivable while every field a role could get wrong was a
    required one — a role missing `permissions` is obviously broken — but `spawn_policy` is
    optional and strict, so one mistyped line inside it can take an otherwise working role off
    the tracker with nothing said. -/
private def loadRoleFromFile (path : System.FilePath) : IO (Option Role) := do
  if !(← path.pathExists) then return none
  let contents ← IO.FS.readFile path
  match Json.parse contents with
  | .error e =>
    IO.eprintln s!"[role] {path}: not valid JSON, so this role is being skipped: {e}"
    return none
  | .ok j    =>
    match FromJson.fromJson? j with
    | .error e =>
      IO.eprintln s!"[role] {path}: not a role, so this role is being skipped: {e}"
      return none
    | .ok r    => return some r

/-- Resolve a role by name. Project-scoped file wins over the global one;
    returns `none` only if neither file exists or both fail to parse. -/
def loadRole (pid : Taxis.IssueId) (name : String) : IO (Option Role) := do
  let projectPath := (← projectRolesDir pid) / roleFileName name
  if let some r ← loadRoleFromFile projectPath then return some r
  loadRoleFromFile ((← globalRolesDir) / roleFileName name)

/-- Convenience for diagnostics: report the two paths that would be searched. -/
def roleSearchPaths (pid : Taxis.IssueId) (name : String) :
    IO (System.FilePath × System.FilePath) := do
  return ((← projectRolesDir pid) / roleFileName name,
          (← globalRolesDir)      / roleFileName name)

private def stripJsonExt (s : String) : Option String :=
  let ext := ".json"
  if s.endsWith ext then some (s.dropEnd ext.length).toString else none

/-- Roles from the global directory only. Used by the project-independent dispatcher
    (`Listener.SourceConfig.labelDispatcher`), whose issues can span projects — there is no single
    project whose `roles/` directory would take precedence, so only globals apply there. -/
def loadGlobalRoles : IO (Array Role) := do
  let mut byName : Std.HashMap String Role := {}
  let gdir ← globalRolesDir
  if ← gdir.pathExists then
    for entry in ← System.FilePath.readDir gdir do
      if let some _ := stripJsonExt entry.fileName then
        if let some r ← loadRoleFromFile entry.path then
          byName := byName.insert r.name r
  return byName.toArray.map (·.2)

/-- All roles available for a project: project-scoped roles first, then any
    global roles whose names aren't already shadowed by a project file. -/
def loadAllRoles (pid : Taxis.IssueId) : IO (Array Role) := do
  let mut byName : Std.HashMap String Role := {}
  let pdir ← projectRolesDir pid
  if ← pdir.pathExists then
    for entry in ← System.FilePath.readDir pdir do
      if let some _ := stripJsonExt entry.fileName then
        if let some r ← loadRoleFromFile entry.path then
          byName := byName.insert r.name r
  let gdir ← globalRolesDir
  if ← gdir.pathExists then
    for entry in ← System.FilePath.readDir gdir do
      if let some _ := stripJsonExt entry.fileName then
        if let some r ← loadRoleFromFile entry.path then
          if !byName.contains r.name then
            byName := byName.insert r.name r
  return byName.toArray.map (·.2)

/-! ## Editing a role

Roles are stored verbatim, for the same reason listener configs are: a client edits the file it
was shown, and re-serialising a parsed `Role` would silently drop any field this version does not
know about and reformat everything else. Unlike listeners, role files are *not* secret-expanded
on read, so the raw text and the parsed record describe the same thing — the round trip is safe
either way, and going through the text is simply the one that loses nothing.

Only global roles (`<config>/roles/`) are writable here. A project-scoped override lives under
that project's data directory and belongs to the project, which the API addresses separately;
adding a second write path for it before anything asks for one would be guesswork. -/

/-- The global role file exactly as stored. -/
def loadGlobalRoleRaw (name : String) : IO (Option String) := do
  Utils.ensureConfigName "role" name
  let path := (← globalRolesDir) / roleFileName name
  if !(← path.pathExists) then return none
  return some (← IO.FS.readFile path)

/-- Every permission token a role's `permissions` may name.

    These are the *optional* tool groups: `create_pr`, `comment` and `label_issue` are gated in
    `Orchestra.Server`, the three issue groups in `Orchestra.Project.Tools`. The always-available
    tools (health, refresh_token, get_pr_comments) are not listed because naming them grants
    nothing — they are already there.

    `merge_pr` and `create_repository` are deliberately absent: a role is a template dispatched
    at whatever issue comes along, and neither landing a pull request nor creating a repository
    is something to grant a whole class of tasks. A task file or workflow step may still ask for
    either by name.

    Kept here, beside the field that holds them, so that validating a role does not depend on the
    MCP server's module: the CLI validates before sending and the API validates before storing,
    and neither should have to link the tool implementations to do it. -/
def Role.knownPermissions : List String :=
  ["create_pr", "comment", "label_issue", "manage_issues", "work_issues", "review_issues"]

/-- Whether `raw` is a role that can be stored under `name`, returning the role it describes.

    `permissions` is checked against the tool names the sandbox actually grants: a typo there is
    otherwise invisible until a dispatched agent finds itself without the tool it was told to
    use, hours later and in a log nobody is reading. -/
def validateRole (name : String) (raw : String)
    (knownPermissions : List String := Role.knownPermissions) : Except String Role := do
  Utils.checkConfigName "role" name
  let j ← match Json.parse raw with
    | .error e => .error s!"the body is not valid JSON: {e}"
    | .ok j    => pure j
  let role ← match (FromJson.fromJson? j : Except String Role) with
    | .error e => .error s!"the body is not a role: {e}"
    | .ok r    => pure r
  if role.name != name then
    .error s!"the body names this role '{role.name}', but it is being stored as '{name}'"
  if role.promptTemplate.trimAscii.isEmpty then
    .error "'prompt_template' is empty; a role with nothing to say dispatches an agent with an \
empty prompt"
  let unknown := role.permissions.filter (fun p => !knownPermissions.contains p)
  unless unknown.isEmpty do
    .error s!"unknown permission(s) {String.intercalate ", " unknown}; \
the tools a role may be granted are {String.intercalate ", " knownPermissions}"
  -- Against the same vocabulary: what a role may hand to a task it queues is bounded by what a
  -- role may be granted, so `queue_task` cannot become a way around this very check.
  if let some sp := role.spawnPolicy then
    sp.validate knownPermissions
  return role

/-- Store a global role verbatim. Validation is the caller's business — see `validateRole`. -/
def saveGlobalRoleRaw (name : String) (raw : String) : IO Unit := do
  Utils.ensureConfigName "role" name
  Utils.writeFileAtomically ((← globalRolesDir) / roleFileName name) raw

/-- Remove a global role. `false` when there was none of that name.

    A project-scoped role of the same name is left alone: it shadows the global one rather than
    extending it, so removing the global file does not remove the role from that project. -/
def deleteGlobalRole (name : String) : IO Bool := do
  Utils.ensureConfigName "role" name
  let path := (← globalRolesDir) / roleFileName name
  if !(← path.pathExists) then return false
  IO.FS.removeFile path
  return true

/-! ## Template rendering -/

/-- Variables available to a role template. Issue-specific fields are `none`
    for triggers that don't bind to one issue (e.g. planners).
    Supports: {{project_id}}, {{project_name}}, {{instructions}},
    {{issue_id}}, {{issue_title}}, {{issue_description}}, {{issue_comments}}, {{issue_context}},
    {{target_repo}}, {{target_branch}}, {{pr_number}}, {{pr_branch}}, {{pr_repo}}. -/
structure RenderVars where
  projectId    : String
  projectName  : String
  instructions : String
  issueId      : Option String := none
  issueTitle   : Option String := none
  /-- The issue's body. Nothing else puts it in front of the agent: `get_issue` is the only tool
      that renders it and that is gated on `manage_issues`, which worker roles do not have. -/
  issueDescription : Option String := none
  /-- The issue's comment thread. Carries a reviewer's reasoning to whoever picks the issue up
      next, which matters most for a rejection: there is no rejected status, so the
      request-changes review is the only record of what was wrong. -/
  issueComments : Option String := none
  /-- The issue's context notes: what earlier runs on it worked out. Taxis folds these away, so
      nothing puts them in front of an agent that does not ask — and an agent that does not know
      they exist will rediscover what the last one already established. -/
  issueContext : Option String := none
  targetRepo   : Option String := none
  targetBranch : Option String := none
  prNumber     : Option String := none
  prBranch     : Option String := none
  prRepo       : Option String := none
deriving Repr, Inhabited

/-- Substitute `{{name}}` placeholders. Unknown placeholders are left in place
    so a template error is loud, not silent. -/
def render (tmpl : String) (vars : RenderVars) : String :=
  let subs : List (String × String) :=
    [ ("{{project_id}}",    vars.projectId)
    , ("{{project_name}}",  vars.projectName)
    , ("{{instructions}}",  vars.instructions)
    , ("{{issue_id}}",      vars.issueId.getD "")
    , ("{{issue_title}}",   vars.issueTitle.getD "")
    , ("{{issue_description}}", vars.issueDescription.getD "")
    , ("{{issue_comments}}", vars.issueComments.getD "")
    , ("{{issue_context}}", vars.issueContext.getD "")
    , ("{{target_repo}}",   vars.targetRepo.getD "")
    , ("{{target_branch}}", vars.targetBranch.getD "")
    , ("{{pr_number}}",     vars.prNumber.getD "")
    , ("{{pr_branch}}",     vars.prBranch.getD "")
    , ("{{pr_repo}}",       vars.prRepo.getD "") ]
  subs.foldl (fun acc (k, val) => acc.replace k val) tmpl

/-- Build render vars for a project + optional issue. Pulls the effective
    target from `effectiveTarget` so per-issue overrides are honoured.
    If the issue has attached PRs, the most recent one populates the pr_* vars.

    `targetOverride` mirrors `Listener.buildRoleEntry`'s: for label-dispatched issues the target
    comes from taxis artifacts, and without threading it through here `{{target_repo}}` and
    `{{target_branch}}` would render empty in the very prompts that need them. -/
def renderVarsFor (project : Project) (issue? : Option Issue) (instructions : String)
    (targetOverride : Option RepoTarget := none) (comments : Option String := none)
    (context : Option String := none) : RenderVars :=
  match issue? with
  | none => { projectId := project.id.toString, projectName := project.name, instructions }
  | some i =>
    let target := targetOverride <|> effectiveTarget project i
    let pr? := i.attachedPRs.toList.reverse.head?
    { projectId    := project.id.toString
    , projectName  := project.name
    , instructions
    , issueId      := some i.id.toString
    , issueTitle   := some i.title
    , issueDescription := some i.description
    , issueComments := comments
    , issueContext := context
    , targetRepo   := target.map (·.repo.toString)
    , targetBranch := target.map (·.branch)
    , prNumber     := pr?.map (fun p => toString p.number)
    , prBranch     := pr?.map (·.branch)
    , prRepo       := pr?.map (·.repo.toString) }

end Orchestra.Project
