import Lean.Data.Json
import Std.Sync
import Orchestra.Config
import Orchestra.Workflow
import Orchestra.TaskStore
import Orchestra.Queue
import Orchestra.GitHub
import Orchestra.Utils.Files
import Orchestra.Usage
import Orchestra.Identity
import Orchestra.Resident.Feed
import Orchestra.Effects.ListenerStore
import Orchestra.Effects.GitHubPoll
import Orchestra.Effects.IdGen
import Orchestra.Fork

open Lean (Json FromJson ToJson)

namespace Orchestra.Listener

-- Repo entry: upstream + fork as Repository values

/-- A source/fork repo pair for a listener.
    `upstream` is the repository to watch (e.g. `"my-account/orchestra"`).
    `fork` is the fork repository to use for the action (e.g. `"my-fork/orchestra"`). -/
structure RepoEntry where
  upstream : Repository
  fork     : Repository
deriving BEq, Repr

instance : ToJson RepoEntry where
  toJson e := Json.mkObj [("upstream", ToJson.toJson e.upstream), ("fork", ToJson.toJson e.fork)]

instance : FromJson RepoEntry where
  fromJson? j := do
    let upstream ← j.getObjValAs? Repository "upstream"
    let fork     ← j.getObjValAs? Repository "fork"
    return { upstream, fork }

-- Source configuration

inductive SourceConfig where
  /-- Poll open issues. Optionally filtered by `labels`.
      If `trigger` is non-empty, only issues whose body contains `trigger` will fire.
      Only users in `authorizedUsers` may trigger (`isAuthorizedAuthor`: not the PAT's own account unless listed). -/
  | githubIssues    (repos : List RepoEntry) (labels : List String) (trigger : String)
                    (authorizedUsers : List String)
  /-- Poll PR reviews. Optionally filtered by `labels`.
      If `trigger` is non-empty, only reviews whose body contains `trigger` will fire.
      Only users in `authorizedUsers` may trigger (`isAuthorizedAuthor`: not the PAT's own account unless listed). -/
  | githubPrReviews (repos : List RepoEntry) (labels : List String) (trigger : String)
                    (authorizedUsers : List String)
  /-- Reacts to new issue/PR comments containing `trigger` with a rocket emoji and enqueues a task.
      Only users in `authorizedUsers` may trigger (`isAuthorizedAuthor`: not the PAT's own account unless listed). -/
  | githubComments  (repos : List RepoEntry) (labels : List String) (trigger : String)
                    (authorizedUsers : List String)
  | shell             (command : String) (args : List String)
  /-- Fires whenever the number of open issues or pull requests with the given
      labels on a repository is strictly below `max`.  Emits at most one task per
      tick; the tick is skipped while a task from this listener is already pending
      or running.
      `kind` controls what is counted: `"issues"` (default), `"pulls"`, or `"all"`.
      Template variables: `count`, `max`, `needed` (= max − count), `upstream`, `fork`. -/
  | githubLabelCount  (repos : List RepoEntry) (labels : List String) (max : Nat) (kind : String)
  /-- Fires once for each open issue or pull request that carries at least one of
      the configured `labels` (empty = any label).  Unlike `githubIssues`, this
      source covers **both** issues and pull requests.
      `kind` controls what is matched: `"issues"`, `"pulls"`, or `"all"` (default).
      Only items whose author is in `authorizedUsers` fire (`isAuthorizedAuthor`: not the PAT's
      own account unless listed).
      Template variables: `issue_number`, `title`, `body`, `url`, `author`,
      `labels` (all labels on the item, comma-separated),
      `matched_labels` (subset that matched the configured list),
      `is_pr` (`"true"` / `"false"`), `upstream`, `fork`. -/
  | githubLabels (repos : List RepoEntry) (labels : List String) (kind : String)
                 (authorizedUsers : List String)
  /-- A Zulip event queue, long-polled rather than polled (`docs/design/resident-sessions.md`
      §5): the daemon holds it open through kleis with the key of the resident the action
      delivers to (`deliver_to`, which this source requires), calls it again as soon as it
      returns, and hands what it admits to that resident's inbox. A resident's `feeds` become
      listeners of this kind (`residentFeedListeners`); `interval_seconds` is unused. -/
  | zulipFeed (feed : Resident.ZulipFeed)

instance : ToJson SourceConfig where
  toJson
    | .githubIssues repos labels trigger authorizedUsers =>
        Json.mkObj [("type", "github-issues"),
                    ("repos", ToJson.toJson repos),
                    ("labels", ToJson.toJson labels),
                    ("trigger", trigger),
                    ("authorized_users", ToJson.toJson authorizedUsers)]
    | .githubPrReviews repos labels trigger authorizedUsers =>
        Json.mkObj [("type", "github-pr-reviews"),
                    ("repos", ToJson.toJson repos),
                    ("labels", ToJson.toJson labels),
                    ("trigger", trigger),
                    ("authorized_users", ToJson.toJson authorizedUsers)]
    | .githubComments repos labels trigger authorizedUsers =>
        Json.mkObj [("type", "github-comments"),
                    ("repos", ToJson.toJson repos),
                    ("labels", ToJson.toJson labels),
                    ("trigger", trigger),
                    ("authorized_users", ToJson.toJson authorizedUsers)]
    | .shell cmd args =>
        Json.mkObj [("type", "shell"), ("command", cmd),
                    ("args", ToJson.toJson args)]
    | .githubLabelCount repos labels max kind =>
        Json.mkObj [("type", "github-label-count"),
                    ("repos", ToJson.toJson repos),
                    ("labels", ToJson.toJson labels),
                    ("max", Json.num max),
                    ("kind", kind)]
    | .githubLabels repos labels kind authorizedUsers =>
        Json.mkObj [("type", "github-labels"),
                    ("repos", ToJson.toJson repos),
                    ("labels", ToJson.toJson labels),
                    ("kind", kind),
                    ("authorized_users", ToJson.toJson authorizedUsers)]
    | .zulipFeed feed =>
        match ToJson.toJson feed with
        | .obj kvs => Json.mkObj ([("type", Json.str "zulip-feed")] ++
            (kvs.toArray.toList.filter (·.1 != "kind")))
        | j => j

/-- Parse a `repos` list from JSON.  If `"repos"` is absent, fall back to the singular
    `"fork"` string (treated as both `upstream` and `fork`). -/
private def parseRepos (j : Json) : Except String (List RepoEntry) :=
  match j.getObjValAs? (List RepoEntry) "repos" |>.toOption with
  | some rs => .ok rs
  | none    =>
    match j.getObjValAs? Repository "fork" with
    | .ok r  => .ok [{ upstream := r, fork := r }]
    | .error e => .error e

instance : FromJson SourceConfig where
  fromJson? j := do
    let ty ← j.getObjValAs? String "type"
    match ty with
    | "github-issues" =>
        let repos          ← parseRepos j
        let labels          := j.getObjValAs? (List String) "labels" |>.toOption |>.getD []
        let trigger         := j.getObjValAs? String "trigger" |>.toOption |>.getD ""
        let authorizedUsers := j.getObjValAs? (List String) "authorized_users" |>.toOption |>.getD []
        return .githubIssues repos labels trigger authorizedUsers
    | "github-pr-reviews" =>
        let repos          ← parseRepos j
        let labels          := j.getObjValAs? (List String) "labels" |>.toOption |>.getD []
        let trigger         := j.getObjValAs? String "trigger" |>.toOption |>.getD ""
        let authorizedUsers := j.getObjValAs? (List String) "authorized_users" |>.toOption |>.getD []
        return .githubPrReviews repos labels trigger authorizedUsers
    | "github-comments" =>
        let repos          ← parseRepos j
        let labels          := j.getObjValAs? (List String) "labels" |>.toOption |>.getD []
        let trigger        ← j.getObjValAs? String "trigger"
        let authorizedUsers := j.getObjValAs? (List String) "authorized_users" |>.toOption |>.getD []
        return .githubComments repos labels trigger authorizedUsers
    | "shell" =>
        let cmd  ← j.getObjValAs? String "command"
        let args  := j.getObjValAs? (List String) "args" |>.toOption |>.getD []
        return .shell cmd args
    | "project-dispatcher" =>
        .error (projectsRemoved "the listener (source type 'project-dispatcher')")
    | "label-dispatcher" =>
        .error (projectsRemoved "the listener (source type 'label-dispatcher')")
    | "github-label-count" =>
        let repos  ← parseRepos j
        let labels  := j.getObjValAs? (List String) "labels" |>.toOption |>.getD []
        let max    ← j.getObjValAs? Nat "max"
        let kind    := j.getObjValAs? String "kind" |>.toOption |>.getD "issues"
        return .githubLabelCount repos labels max kind
    | "github-labels" =>
        let repos          ← parseRepos j
        let labels          := j.getObjValAs? (List String) "labels" |>.toOption |>.getD []
        let kind            := j.getObjValAs? String "kind" |>.toOption |>.getD "all"
        let authorizedUsers := j.getObjValAs? (List String) "authorized_users" |>.toOption |>.getD []
        return .githubLabels repos labels kind authorizedUsers
    | "zulip-feed" =>
        let .obj kvs := j | .error "a source is an object"
        let asFeed := Json.mkObj ([("kind", Json.str "zulip")] ++
          (kvs.toArray.toList.filter (·.1 != "type")))
        return .zulipFeed (← Resident.parseZulipFeed "zulip-feed source" asFeed)
    | _ => .error s!"unknown source type: {ty}"

-- Action template

structure ActionConfig where
  /-- Upstream org/name. May be a template string (e.g. `"{{upstream}}"`).
      Defaults to `""`, in which case the `upstream` template variable is used. -/
  upstream       : String := ""
  /-- Fork org/name. May be a template string (e.g. `"{{fork}}"`).
      Defaults to `""`, in which case the `fork` template variable is used.

      Both empty, with no variable to fall back on either, queues a repository-independent task —
      one that runs in a scratch workspace with nothing checked out. Every GitHub event source
      supplies both variables, so that is reachable only from a listener that genuinely has no
      repository to hand, such as one on a `shell` source. -/
  fork           : String := ""
  mode           : TaskMode := .fork
  promptTemplate : String
  series         : Option String := none
  backend        : Option String := none
  model          : Option String := none
  agent          : Option String := none
  systemPrompt   : Option String := none
  /-- Maximum spend in USD. Defaults to 4.0 if not set. -/
  budget         : Option Float  := none
  /-- Which memory directories to make available to the agent. Defaults to `both`. -/
  memory         : MemoryMode    := .both
  /-- The identity tasks queued by this listener are performed under, by name
      (`Orchestra.Identity`). `none` runs them as the instance itself. -/
  identity       : Option String := none
  /-- The kleis spec tasks queued by this listener run under when neither the task nor its
      identity names a source (`Kleis.choose`). -/
  kleisSpec      : Option String := none
  /-- Narrowings every task this listener queues carries. -/
  kleisNarrow    : List String := []
  /-- Label of the authentication source to use. Must match a label in the backend's `auth_sources`. -/
  authSource     : Option String := none
  /-- Candidate authentication sources for tasks this listener queues, tried per `authMode`.

      A listener firing repeatedly is exactly the case multiple sources exist for: it can keep
      producing work after one account's weekly window closes. Which source each task lands on is
      decided when the daemon claims it, not here. -/
  authSources    : List String := []
  /-- How to choose among the candidates: `"ordered"` or `"distribute"`.
      Absent: `authSources` are walked `ordered`; with none named, the backend's pool is
      walked in its `default_auth_mode` (`Usage.resolutionFor`). -/
  authMode       : Option AuthMode := none
  /-- Optional tools to enable beyond the always-available ones.
      When absent, allowed tools are derived from `mode` for backwards compatibility. -/
  tools          : Option (List String) := none
  /-- If true, the workspace is mounted read-only in the sandbox. -/
  readOnly       : Bool := false
  /-- Priority of the queue entry. Defaults to 10. -/
  priority       : Nat  := 10
  /-- Path to a workflow YAML file. When set, a concert is started instead of a
      single task. Template variables are applied to the workflow's upstream/fork
      before conversion. -/
  workflowPath   : Option String := none
  /-- Issue/PR number to associate with the task. May be a template string
      (e.g. `"{{pr_number}}"`) or a literal (e.g. `"69"`). When absent the
      `issue_number` template variable provided by the event source is used. -/
  issueNumber    : Option String := none
  /-- Labels to apply automatically to every PR created via `create_pr` during this task. -/
  prLabels       : List String   := []
  /-- What the tasks this listener queues may themselves put on the queue (`Orchestra.Spawn`).
      `none` — the default — means nothing, and they are not offered the `queue_task` tool. -/
  spawnPolicy    : Option SpawnPolicy := none
  /-- The image the tasks this listener queues run in (`Config.IOTask.executionImage`), and the
      tasks of the workflow it starts, for the steps that name none of their own. -/
  executionImage : Option String := none
  /-- Hand each event to this resident's inbox instead of queueing a task
      (`docs/design/resident-sessions.md` §5.5): the rendered `prompt_template` becomes an inbox
      item from `listener:<name>`, keyed by the event's id so a replayed event is delivered once.
      Every task field is then unused. -/
  deliverTo      : Option String := none
  /-- Whether what `deliver_to` hands the resident is from a trusted source — one it may take
      instructions from. Off by default: a listener relays what other people wrote. -/
  trusted        : Bool := false

instance : ToJson ActionConfig where
  toJson a :=
    let base : List (String × Json) := [
      ("upstream",        a.upstream),
      ("fork",            a.fork),
      ("mode",            ToJson.toJson a.mode),
      ("prompt_template", a.promptTemplate)
    ]
    let fields := base
    let fields := if let some s := a.series       then fields ++ [("series",        Json.str s)]      else fields
    let fields := if let some s := a.backend      then fields ++ [("backend",       Json.str s)]      else fields
    let fields := if let some s := a.model        then fields ++ [("model",         Json.str s)]      else fields
    let fields := if let some s := a.agent        then fields ++ [("agent",         Json.str s)]      else fields
    let fields := if let some s := a.systemPrompt then fields ++ [("system_prompt", Json.str s)]      else fields
    let fields := if let some b := a.budget       then fields ++ [("budget",        ToJson.toJson b)] else fields
    let fields := fields ++ [("memory", ToJson.toJson a.memory)]
    let fields := if let some s := a.identity     then fields ++ [("identity",      Json.str s)]      else fields
    let fields := if let some s := a.kleisSpec    then fields ++ [("kleis_spec",    Json.str s)]      else fields
    let fields := if !a.kleisNarrow.isEmpty       then fields ++ [("kleis_narrow",  ToJson.toJson a.kleisNarrow)] else fields
    let fields := if let some s := a.authSource   then fields ++ [("auth_source",   Json.str s)]      else fields
    let fields := if !a.authSources.isEmpty       then fields ++ [("auth_sources",  ToJson.toJson a.authSources)] else fields
    let fields := if let some m := a.authMode     then fields ++ [("auth_mode",     ToJson.toJson m)]             else fields
    let fields := if let some t := a.tools        then fields ++ [("tools",         ToJson.toJson t)] else fields
    let fields := if a.readOnly                   then fields ++ [("read_only",      Json.bool true)]  else fields
    let fields := if a.priority != 10             then fields ++ [("priority",        Json.num a.priority)] else fields
    let fields := if let some p := a.workflowPath then fields ++ [("workflow_path",  Json.str p)]          else fields
    let fields := if let some n := a.issueNumber  then fields ++ [("issue_number",   Json.str n)]          else fields
    let fields := if !a.prLabels.isEmpty          then fields ++ [("pr_labels",      ToJson.toJson a.prLabels)] else fields
    let fields := if let some p := a.spawnPolicy  then fields ++ [("spawn_policy",   ToJson.toJson p)]         else fields
    let fields := if let some i := a.executionImage then fields ++ [("execution_image", Json.str i)]          else fields
    let fields := if let some r := a.deliverTo    then fields ++ [("deliver_to",     Json.str r)]               else fields
    let fields := if a.trusted                    then fields ++ [("trusted",        Json.bool true)]           else fields
    Json.mkObj fields

/-- The variables a `workflow_path` may name: the repositories, which come from the listener's own
    configuration (its source's `repos`), never from what an event says. A path chosen by an event
    could point the listener at a workflow somebody else put on this disk — a clone's checkout is
    one — and that workflow would then run with whatever tools and access it names. -/
def workflowPathVars : List String := ["upstream", "fork", "upstream_escaped", "fork_escaped"]

/-- The variables a single-task listener's `series` may name: the repositories, and the issue or
    pull request number the event is about. A series is a name the operator's own runs share and
    `orchestra resume` continues; built from an issue title, it would let whoever wrote the title
    choose which series the task joins — another listener's, a person's. A number only says which
    issue. -/
def seriesVars : List String := workflowPathVars ++ ["issue_number", "pr_number"]

/-- Why `template` names a placeholder outside `allowed`, or `none`. -/
def placeholdersOutside (field : String) (template : String) (allowed : List String) :
    Option String :=
  match (Orchestra.placeholderNames template).filter (!allowed.contains ·) with
  | [] => none
  | bad => some s!"'{field}' names {String.intercalate ", " (bad.map (s!"\{\{{·}}}"))}, but it \
may only name {String.intercalate ", " (allowed.map (s!"\{\{{·}}}"))}"

/-- `template` rendered with `vars`, in one pass, with only the variables `allowed` names: what
    `workflow_path` and `series` are rendered with, so a placeholder that slipped past the check at
    load time is left standing rather than filled from the event. -/
def renderRestricted (template : String) (vars : List (String × String))
    (allowed : List String) : String :=
  Orchestra.renderPlaceholders template (vars.filter (allowed.contains ·.1))

/-- Where a rendered `workflow_path` points. An absolute path is taken as it is. A relative one is
    looked up in `<configDir>/concerts/` first and then in `<configDir>` itself, so
    `"review.yaml"` names `<configDir>/concerts/review.yaml` and `"concerts/review.yaml"` names
    the same file. When neither exists the `concerts/` candidate is returned, so that reading it
    fails with the path the operator most likely meant. -/
def resolveWorkflowPath (configDir : System.FilePath) (path : String) : IO System.FilePath := do
  let p := System.FilePath.mk path
  if p.isAbsolute then return p
  let inConcerts := configDir / "concerts" / p
  if ← inConcerts.pathExists then return inConcerts
  let inConfig := configDir / p
  if ← inConfig.pathExists then return inConfig
  return inConcerts

instance : FromJson ActionConfig where
  fromJson? j := do
    checkNoProjectFields "the listener action" j
    let upstream       := j.getObjValAs? String "upstream" |>.toOption |>.getD ""
    let fork           := j.getObjValAs? String "fork"     |>.toOption |>.getD ""
    -- Absent is fine — a listener that queues repository-independent tasks has no answer for a
    -- field that is the deprecated spelling of a task's tools. Unreadable is not; see
    -- `parseTaskMode?`.
    let mode           ← parseTaskMode? j
    let promptTemplate ← j.getObjValAs? String "prompt_template"
    let series       := j.getObjValAs? String "series"        |>.toOption
    let backend      ← checkBackend? (j.getObjValAs? String "backend" |>.toOption)
    let model        := j.getObjValAs? String "model"         |>.toOption
    let agent        := j.getObjValAs? String "agent"         |>.toOption
    let systemPrompt := j.getObjValAs? String "system_prompt" |>.toOption
    -- Accept budget as either a JSON number (2.0) or a JSON string ("2.0")
    let budget : Option Float :=
      match j.getObjVal? "budget" |>.toOption with
      | none => none
      | some (.num n) => some n.toFloat
      | some (.str s) => match Lean.Json.parse s with
          | .ok (.num n) => some n.toFloat
          | _ => none
      | _ => none
    let memory := j.getObjValAs? MemoryMode "memory" |>.toOption |>.getD .both
    let identity := j.getObjValAs? String "identity" |>.toOption
    let authSource := j.getObjValAs? String "auth_source" |>.toOption
    let authSources := j.getObjValAs? (List String) "auth_sources" |>.toOption |>.getD []
    let authMode := j.getObjValAs? AuthMode "auth_mode" |>.toOption
    let tools := j.getObjValAs? (List String) "tools" |>.toOption
    if let some ts := tools then checkNoProjectTools "the listener action's 'tools'" ts
    let readOnly := j.getObjValAs? Bool "read_only" |>.toOption |>.getD false
    let priority     := j.getObjValAs? Nat    "priority"      |>.toOption |>.getD 10
    let workflowPath := j.getObjValAs? String "workflow_path" |>.toOption
    let issueNumber  := j.getObjValAs? String "issue_number"  |>.toOption
    let prLabels     := j.getObjValAs? (List String) "pr_labels" |>.toOption |>.getD []
    -- Absent is fine; present and unreadable is not, for the reason `parseSpawnPolicy?` gives:
    -- a swallowed policy takes the tool away without saying so.
    let spawnPolicy ← parseSpawnPolicy? j
    -- Strict, for the same reason: a swallowed spec or narrowing changes what the tasks reach.
    let kleisSpec ← parseKleisSpec? j
    let kleisNarrow ← parseKleisNarrow? j
    let deliverTo ← match j.getObjVal? "deliver_to" with
      | .error _ => pure none
      | .ok v => match (FromJson.fromJson? v : Except String String) with
        | .ok r => do
          if let .error e := Utils.checkConfigName "deliver_to resident" r then throw e
          pure (some r)
        | .error _ => throw "'deliver_to' must name a resident"
    if let some p := workflowPath then
      if let some e := placeholdersOutside "workflow_path" p workflowPathVars then throw e
    if let some s := series then
      if let some e := placeholdersOutside "series" s seriesVars then throw e
    if deliverTo.isSome && workflowPath.isSome then
      throw "an action delivers to a resident (deliver_to) or starts a workflow (workflow_path), not both"
    let trusted := j.getObjValAs? Bool "trusted" |>.toOption |>.getD false
    let executionImage ← parseExecutionImage? j
    return { upstream, fork, mode, promptTemplate, series, backend, model, agent, systemPrompt,
             budget, memory, identity, kleisSpec, kleisNarrow, authSource, authSources, authMode, tools, readOnly, priority,
             workflowPath, issueNumber, prLabels, spawnPolicy, deliverTo, trusted, executionImage }

-- Dispatch rate limits

/-- A ceiling on how often a listener may dispatch: at most `max` in any window of
    `windowSeconds` ending now.

    This is not `interval_seconds`, which says how often a listener *looks*. A source can hand a
    listener twenty events in a single tick, and a listener watching a busy repository can have
    something to do on every tick of the day; neither is a reason to spend twenty tasks' worth of
    an account's budget in a minute. Several limits compose — "five an hour and thirty a day" is
    two of them — and a dispatch has to fit under all of them.

    What is over the ceiling is *held*, not dropped: an event held back is not marked processed,
    so the listener offers it again on a later tick once the window has moved. -/
structure RateLimit where
  max           : Nat
  windowSeconds : Nat
deriving BEq, DecidableEq, Repr, Inhabited

/-- Seconds in a unit name, in the spellings a person actually writes. -/
private def unitSeconds? (u : String) : Option Nat :=
  match u.toLower with
  | "s" | "sec" | "secs" | "second" | "seconds" => some 1
  | "m" | "min" | "mins" | "minute" | "minutes" => some 60
  | "h" | "hr" | "hrs" | "hour" | "hours"       => some 3600
  | "d" | "day" | "days"                        => some 86400
  | "w" | "week" | "weeks"                      => some 604800
  | _                                           => none

/-- Read a window: a bare unit (`"hour"`), or a count and a unit (`"6h"`, `"90 minutes"`).
    `none` on anything else, so that a misspelled window is reported rather than quietly
    becoming no limit at all — which is the one way this feature could fail dangerously. -/
def parseWindow? (s : String) : Option Nat :=
  let cs     := s.trimAscii.toString.toList
  let digits := cs.takeWhile Char.isDigit
  let rest   := String.ofList (cs.drop digits.length) |>.trimAscii.toString
  let count  := if digits.isEmpty then some 1 else (String.ofList digits).toNat?
  match count, unitSeconds? rest with
  | some c, some u => if c == 0 then none else some (c * u)
  | _,      _      => none

/-- A limit as a person would say it: `"5 per hour"`, `"20 per 6 hours"`, `"3 per 90s"`. -/
def RateLimit.describe (l : RateLimit) : String :=
  let w   := l.windowSeconds
  let per :=
    if w == 1 then "second" else if w == 60 then "minute" else if w == 3600 then "hour"
    else if w == 86400 then "day" else if w == 604800 then "week"
    else if w % 604800 == 0 then s!"{w / 604800} weeks"
    else if w % 86400 == 0  then s!"{w / 86400} days"
    else if w % 3600 == 0   then s!"{w / 3600} hours"
    else if w % 60 == 0     then s!"{w / 60} minutes"
    else s!"{w}s"
  s!"{l.max} per {per}"

instance : ToJson RateLimit where
  toJson l := Json.mkObj [
    ("max",         ToJson.toJson l.max),
    ("per_seconds", ToJson.toJson l.windowSeconds)
  ]

instance : FromJson RateLimit where
  fromJson? j := do
    let max ← j.getObjValAs? Nat "max"
    match j.getObjValAs? Nat "per_seconds" |>.toOption with
    | some 0 => .error "'per_seconds' must be at least 1"
    | some w => return { max, windowSeconds := w }
    | none   =>
      match j.getObjValAs? String "per" |>.toOption with
      | none   => .error "a rate limit needs a window: 'per' (\"hour\", \"6h\", \"90 minutes\") \
or 'per_seconds'"
      | some p =>
        match parseWindow? p with
        | some w => return { max, windowSeconds := w }
        | none   => .error s!"'per' is not a window this understands: '{p}'. Write a unit \
(\"minute\", \"hour\", \"day\", \"week\"), a count and a unit (\"6h\", \"90 minutes\"), or give \
'per_seconds'"

/-- How many of `dispatches` fall in the `windowSeconds` ending at `now`, both epoch seconds.

    A stamp we cannot read does not count: a state edited by hand must not be able to hold
    a listener shut forever. A stamp in the *future* does — a clock that jumped is a reason to
    dispatch less, not more. -/
def countWithin (dispatches : Array String) (now : Int) (windowSeconds : Nat) : Nat :=
  dispatches.foldl (init := 0) fun n s =>
    match Usage.parseIso8601 s with
    | some t => if t > now - (windowSeconds : Int) then n + 1 else n
    | none   => n

/-- The first of `limits` that `dispatches` has already filled at `now`. `none` means there is
    room under every one of them, and the listener may dispatch. -/
def rateLimitHit? (limits : List RateLimit) (dispatches : Array String) (now : Int) :
    Option RateLimit :=
  limits.find? fun l => countWithin dispatches now l.windowSeconds ≥ l.max

/-- Drop the stamps no configured limit can still count, so that a listener running for months
    does not accumulate a row full of them. No limits means nothing worth remembering. -/
def pruneDispatches (limits : List RateLimit) (dispatches : Array String) (now : Int) :
    Array String :=
  if limits.isEmpty then #[] else
    let longest := limits.foldl (fun m l => max m l.windowSeconds) 0
    dispatches.filter fun s =>
      match Usage.parseIso8601 s with
      | some t => t > now - (longest : Int)
      | none   => false

/-- Whether a source pages by time — using `lastChecked` as the cursor for what it has not
    looked at yet — rather than re-deriving its candidates from the world each tick.

    `github-comments` asks GitHub for the comments updated `since` the last check, so the slice
    of time it has not read *is* its candidate set. Every other source asks for a state of the
    world — open issues, labelled items, a command's output — and filters
    what comes back against `processedIds`.

    That difference is what a *held* event costs. A source that re-derives offers a held event
    again on the next tick for nothing. A source that pages by time will not: advance its cursor
    past an event it held and the event is not late, it is gone. So a tick that held anything
    has to leave the cursor where it found it. -/
def pagesByTime : SourceConfig → Bool
  | .githubComments .. => true
  | _                  => false

/-- The processed-event set a tick leaves behind.

    `newIds` are the event ids the tick handled and `held` the ones a rate limit turned away.
    `replacement` is what a source that rewrites the whole set hands back — `github-labels`
    prunes the ids whose label was stripped, so that re-applying it fires the listener again —
    and it names every id that source saw this tick, the ones never reached included. That is
    why a replacement has `held` taken back out of it, rather than the held ids merely being
    left out of `newIds`: an event marked processed is not paced, it is lost, and a ceiling is
    supposed to slow work down rather than throw it away.

    Only ever the *new* ids are filtered. `previous` passes through untouched, so an id that was
    already processed cannot be un-processed by sharing a name with something held this tick. -/
def nextProcessedIds (previous newIds held : Array String)
    (replacement : Option (Array String)) : Array String :=
  match replacement with
  | some r => r.filter       fun id => !held.contains id
  | none   => previous ++ newIds.filter fun id => !held.contains id

/-- Where one limit stands right now. Reported by the API and by `orchestra listener show`, so
    that "why has this listener gone quiet" has an answer that does not need the log. -/
structure RateLimitStatus where
  rule          : RateLimit
  /-- Dispatches inside this limit's window. -/
  used          : Nat
  /-- When the window next has room, as epoch seconds. `none` when it has room already — or, for
      the degenerate `max: 0` that `validateListenerConfig` refuses to store, when it never
      will. Read `used < rule.max` for "may dispatch now"; this only answers "when". -/
  nextAllowedAt : Option Int
deriving Repr

/-- `limits` measured against the dispatches a listener has on record. -/
def rateLimitStatuses (limits : List RateLimit) (dispatches : Array String) (now : Int) :
    List RateLimitStatus :=
  limits.map fun l =>
    let inWindow := (dispatches.filterMap Usage.parseIso8601).filter
      (fun t => t > now - (l.windowSeconds : Int))
    let used := inWindow.size
    -- With the window full, room appears when the oldest dispatch still being counted ages out
    -- of it — the `(used - max + 1)`-th oldest, so that a window over its cap (a limit lowered
    -- since) reports when it will be back under rather than merely one short.
    let nextAllowedAt :=
      if used < l.max then none
      else (inWindow.qsort (· < ·))[used - l.max]?.map (· + (l.windowSeconds : Int))
    { rule := l, used, nextAllowedAt }

-- Listener config

/-- What a listener does; *not* what it is called.

    A listener is named by its file: `<config>/listeners/nightly.json` is the listener `nightly`,
    and that spelling is what keys its state row, its API routes and every line the daemon logs
    about it. The document used to carry a `name` of its own as well, and the two could disagree
    — a file placed by hand, or an example copied without renaming it. Everything that *listed*
    listeners then reported the in-file name while everything that *loaded* one built a path from
    it, so a mismatched listener was visible everywhere and reachable nowhere: the daemon's
    supervisor spawned a fiber for it, the fiber re-read its own config by name, found nothing,
    logged "config is gone" and retired, and fifteen seconds later the scan called it new again.
    One name, held by the filesystem, is the only version of this that cannot drift. -/
structure ListenerConfig where
  source          : SourceConfig
  action          : ActionConfig
  intervalSeconds : Nat := 60
  /-- Ceilings on how often this listener may dispatch, all of which a dispatch has to fit
      under. Empty — the default, and what every listener written before this field existed
      gets — means the source's own pace is the only limit. -/
  rateLimits      : List RateLimit := []

instance : ToJson ListenerConfig where
  toJson l :=
    let fields : List (String × Json) := [
      ("source",           ToJson.toJson l.source),
      ("action",           ToJson.toJson l.action),
      ("interval_seconds", ToJson.toJson l.intervalSeconds)
    ]
    -- Written out only when there are any, so that a config round-tripped through this instance
    -- does not grow a field its author never asked for.
    Json.mkObj (if l.rateLimits.isEmpty then fields
                else fields ++ [("rate_limits", ToJson.toJson l.rateLimits)])

instance : FromJson ListenerConfig where
  fromJson? j := do
    let source          ← j.getObjValAs? SourceConfig "source"
    let action          ← j.getObjValAs? ActionConfig "action"
    let intervalSeconds  := j.getObjValAs? Nat "interval_seconds" |>.toOption |>.getD 60
    -- Absent is fine; present and unreadable is not. A limit whose window is a typo would
    -- otherwise parse as no limit at all, which is the failure this field exists to prevent.
    let rateLimits ← match j.getObjVal? "rate_limits" with
      | .error _ => pure []
      | .ok j    => (FromJson.fromJson? j : Except String (List RateLimit))
    return { source, action, intervalSeconds, rateLimits }

-- Listener state

structure ListenerState where
  lastChecked  : String       -- ISO 8601 UTC, empty = never
  processedIds : Array String -- source-specific event IDs already queued
  /-- When false the daemon skips this listener each tick. Toggled via
      `orchestra listener enable/disable` without editing config files. -/
  enabled      : Bool := true
  /-- ISO 8601 UTC stamp of each dispatch this listener has made and a configured rate limit can
      still count, oldest first. Pruned to the longest window on every write, so a listener with
      no `rate_limits` carries none of these at all. -/
  dispatches   : Array String := #[]
  /-- A long-poll source's checkpoint: for a Zulip feed, the last message id it has seen. `none`
      for every polling source, and for a feed that has never connected. -/
  checkpoint   : Option String := none
  /-- What went wrong on a long-poll source's last attempt, while it is still wrong. -/
  error        : Option String := none
  /-- The revocation ids of the kleis tokens a long-poll source holds. -/
  revocations  : Array String := #[]

instance : ToJson ListenerState where
  toJson s := Json.mkObj [
    ("last_checked",   s.lastChecked),
    ("processed_ids",  ToJson.toJson s.processedIds),
    ("enabled",        Json.bool s.enabled),
    ("dispatches",     ToJson.toJson s.dispatches)
  ]

instance : FromJson ListenerState where
  fromJson? j := do
    let lastChecked  ← j.getObjValAs? String "last_checked"
    let processedIds  := j.getObjValAs? (Array String) "processed_ids" |>.toOption |>.getD #[]
    let enabled       := j.getObjValAs? Bool "enabled" |>.toOption |>.getD true
    let dispatches    := j.getObjValAs? (Array String) "dispatches" |>.toOption |>.getD #[]
    return { lastChecked, processedIds, enabled, dispatches }

/-- The state as a row of `listener_state`, under the name the listener's config file gives it.

    The name is supplied rather than carried: a listener is named by its file, and the document
    has not held a name of its own since that changed. `processed_ids` and `dispatches` are the
    compressed JSON arrays their own instances write — an empty one is `[]` and not NULL, since a
    listener that has handled nothing and one that has just been created are the same listener. -/
def ListenerState.toRow (name : String) (s : ListenerState) : Store.ListenerStateRow :=
  { name          := name
    last_checked  := s.lastChecked
    enabled       := s.enabled
    processed_ids := Store.jsonColumn s.processedIds
    dispatches    := Store.jsonColumn s.dispatches
    checkpoint    := s.checkpoint
    error         := s.error
    revocations   := if s.revocations.isEmpty then none else some (Store.jsonColumn s.revocations) }

/-- The state a row holds, or why this build cannot read it. -/
def ListenerState.ofRow? (row : Store.ListenerStateRow) : Except String ListenerState := do
  let processedIds ← Store.jsonOfColumn? "processed_ids" row.processed_ids
  let dispatches   ← Store.jsonOfColumn? "dispatches" row.dispatches
  let revocations  ← match row.revocations with
    | none => pure #[]
    | some r => Store.jsonOfColumn? "revocations" r
  return { lastChecked  := row.last_checked
           processedIds := processedIds
           enabled      := row.enabled
           dispatches   := dispatches
           checkpoint   := row.checkpoint
           error        := row.error
           revocations }

-- Directories

/-- Optional override for the listener config directory (tests redirect this). -/
initialize listenersConfigDirOverride : IO.Ref (Option System.FilePath) ← IO.mkRef none

def setListenersConfigDirOverride (p : Option System.FilePath) : IO Unit :=
  listenersConfigDirOverride.set p

def listenersConfigDir : IO System.FilePath := do
  match ← listenersConfigDirOverride.get with
  | some p => return p
  | none   => return (← Dirs.configBase) / "listeners"

/-- Where the JSON state files lived before the database: `<data>/listeners/state`, one
    `<name>.json` per listener. Read once, by `Orchestra.Store.Import`, and then left alone — the
    import copies, it does not delete.

    No override beside it, unlike the config directory above: state is a row of `listener_state`
    now, and `Dirs.setDataBaseOverride` — what `withTempData` sets — moves the whole database. -/
def legacyListenerStateDir : IO System.FilePath :=
  return (← Dirs.dataBase) / "listeners" / "state"

/-! ## Long-poll sources, and the listeners a resident's feeds become -/

/-- Whether a source is long-polled by a feed runner rather than polled on an interval. -/
def SourceConfig.isLongPoll : SourceConfig → Bool
  | .zulipFeed _ => true
  | _ => false

/-- The listener a resident's feed is: `resident-<resident>-<feed>`. -/
def residentFeedListenerName (resident feed : String) : String :=
  s!"resident-{resident}-{feed}"

/-- The listener one of a resident's feeds becomes: its source the feed, its action delivering to
    the resident. -/
def residentFeedListener (resident : String) (feed : Resident.ZulipFeed) : ListenerConfig :=
  { source := .zulipFeed feed
    action := { promptTemplate := "", deliverTo := some resident }
    intervalSeconds := 0 }

/-- Every listener a resident's `feeds` make, by name. Read from the identities each time, so a
    feed added to or removed from a `resident` block is picked up the way a listener file is.

    The identities are the process's own unless `identities` names a directory, as a test does;
    so for the readers below that take it. -/
def residentFeedListeners (identities : Identity.Dir := {}) :
    IO (Array (String × ListenerConfig)) := do
  let mut out := #[]
  for idn in ← (try withIdentityDir identities Identity.loadAllIdentities catch _ => pure #[]) do
    let some r := idn.resident | continue
    for f in r.feeds do
      out := out.push (residentFeedListenerName idn.name f.name, residentFeedListener idn.name f)
  return out

-- Config I/O

def listenerConfigFile (name : String) : IO System.FilePath := do
  return (← listenersConfigDir) / s!"{name}.json"

/-- The forms in which a secret's value `v`, substituted into a JSON file, can show up in an
    error about it: as it is, as it is written inside a JSON string (`"` and `\` escaped), and
    as the JSON string it spells decodes to (when the file holds it inside quotes). -/
private def secretForms (v : String) : List String :=
  let c := (Json.str v).compress
  let escaped := String.ofList (c.toList.drop 1).dropLast
  let decoded := match Json.parse ("\"" ++ v ++ "\"") with
    | .ok (.str d) => [d]
    | _ => []
  ([v, escaped] ++ decoded).filter (!·.isEmpty) |>.eraseDups

/-- `msg`, an error about the listener config `raw` read through `applySecrets secrets`, with each
    value substituted for a placeholder in `raw` put back as that placeholder, so an error that
    quotes a field does not quote the secret in it. Each value is put back in every form of
    `secretForms`, so one with `"` or `\` in it is caught as well. Longest form first, so a
    value that contains another is put back whole. -/
def unsubstituteSecrets (secrets : List (String × String)) (raw msg : String) : String :=
  let used := secrets.filter fun (k, v) =>
    !v.isEmpty && (raw.splitOn ("{{" ++ k ++ "}}")).length > 1
  let forms := used.flatMap fun (k, v) => (secretForms v).map (k, ·)
  (forms.mergeSort (·.2.length ≥ ·.2.length)).foldl (init := msg) fun acc (k, v) =>
    acc.replace v ("{{" ++ k ++ "}}")

def loadListenerConfig (name : String) (identities : Identity.Dir := {}) :
    IO (Option ListenerConfig) := do
  Utils.ensureConfigName "listener" name
  let path := (← listenersConfigDir) / s!"{name}.json"
  if !(← path.pathExists) then
    -- Not a file: perhaps one of a resident's feeds, which its identity defines.
    return (← residentFeedListeners identities).find? (·.1 == name) |>.map (·.2)
  let secrets ← loadSecrets
  let raw := applySecrets secrets (← IO.FS.readFile path)
  match Json.parse raw with
  | .error _ => return none
  | .ok j    =>
    match FromJson.fromJson? j with
    | .error _ => return none
    | .ok cfg  => return some cfg


/-- The name a listener config file gives its listener: its basename without the extension.

    Total on purpose — the caller has already established the `.json` suffix, and a stem that
    could not be a config name (a dotfile, say) is filtered by `checkConfigName` rather than by
    failing to be computed. -/
def listenerNameOfFile (fileName : String) : String :=
  (System.FilePath.mk fileName).fileStem.getD fileName

/-- Every listener, paired with the name its file gives it.

    Pairs rather than a `name` field on the config: the name belongs to the store, not to the
    document, and returning it beside the document is what stops a caller from having to decide
    which of two spellings to trust. -/
def loadAllListenerConfigs (identities : Identity.Dir := {}) :
    IO (Array (String × ListenerConfig)) := do
  let dir ← listenersConfigDir
  if !(← dir.pathExists) then return ← residentFeedListeners identities
  let secrets ← loadSecrets
  let entries ← System.FilePath.readDir dir
  let mut configs : Array (String × ListenerConfig) := #[]
  for entry in entries do
    let file := entry.fileName
    -- skips the state subdirectory entry (it has no .json extension anyway)
    if !file.endsWith ".json" then continue
    let name := listenerNameOfFile file
    -- The name keys the state row and the dashboard's detail route, so a file whose stem cannot
    -- be one — a dotfile, say — is skipped rather than returned. Nothing this API wrote can be
    -- in that state; a file placed by hand can.
    match Utils.checkConfigName "listener" name with
    | .error e => IO.eprintln s!"Warning: ignoring listener config {file}: {e}"; continue
    | .ok _    => pure ()
    let stored ← IO.FS.readFile entry.path
    let raw := applySecrets secrets stored
    let scrub := unsubstituteSecrets secrets stored
    match Json.parse raw with
    | .error e => IO.eprintln s!"Warning: failed to parse listener config {file}: {scrub e}"
    | .ok j    =>
      match FromJson.fromJson? j (α := ListenerConfig) with
      | .error e => IO.eprintln s!"Warning: failed to load listener config {file}: {scrub e}"
      | .ok cfg  => configs := configs.push (name, cfg)
  return configs ++ (← residentFeedListeners identities).filter fun (n, _) => !configs.any (·.1 == n)

/-! ### Editing a listener config

`loadListenerConfig` hands back a *parsed* config with `{{secret}}` placeholders already expanded
(`applySecrets`), which is what the daemon needs and exactly what an editor must not have: a
client that fetched one, changed a field and sent it back would persist the expanded secret into
a file whose whole point is that it does not contain one.

So the edit path never round-trips through `ListenerConfig`. `loadListenerConfigRaw` returns the
file as written, placeholders intact, and `saveListenerConfigRaw` stores the text the client
sent. `validateListenerConfig` type-checks that text — after substitution, so a config that
legitimately references a secret is judged against the value the daemon will see — without the
result ever reaching the disk. -/

/-- The listener config file exactly as stored, `{{secret}}` placeholders unexpanded. -/
def loadListenerConfigRaw (name : String) : IO (Option String) := do
  Utils.ensureConfigName "listener" name
  let path ← listenerConfigFile name
  if !(← path.pathExists) then return none
  return some (← IO.FS.readFile path)

/-- `raw`, a listener config file as stored, read without substituting its secrets: the config a
    display shows, `{{secret}}` placeholders in place of the values. `none` when the text only
    makes a config once its secrets are filled in (a placeholder standing for a number, say). -/
def displayListenerConfig? (raw : String) : Option ListenerConfig :=
  (Json.parse raw >>= FromJson.fromJson?).toOption

/-- `validateListenerConfig` once the name is known to be valid, with `secrets` loaded; its
    messages may still quote substituted values. -/
private def validateExpandedListenerConfig (name raw : String) (secrets : List (String × String))
    (identities : Identity.Dir) : IO (Except String ListenerConfig) := do
  let j ← match Json.parse (applySecrets secrets raw) with
    | .error e => return .error s!"the body is not valid JSON: {e}"
    | .ok j    => pure j
  let cfg ← match (FromJson.fromJson? j : Except String ListenerConfig) with
    | .error e => return .error s!"the body is not a listener config: {e}"
    | .ok c    => pure c
  -- A listener is named by its file, so `name` is not a field any more and a body that still
  -- carries one from before is simply ignored — except when the two disagree, which is the one
  -- case where ignoring it would store the document under a name its author did not intend.
  if let .ok stale := j.getObjValAs? String "name" then
    if stale != name then
      return .error s!"the body carries a legacy 'name' field of '{stale}', but it is being \
stored as '{name}'. A listener is named by its file; drop the field, or store this under \
'{stale}'"
  if (← residentFeedListeners identities).any (·.1 == name) then
    return .error s!"'{name}' is the listener of a resident's feed, which its identity's \
'resident' block defines; edit that, or name this listener otherwise"
  if cfg.source.isLongPoll && cfg.action.deliverTo.isNone then
    return .error "a zulip-feed source delivers to a resident: its action must name one in \
'deliver_to', whose kleis key it reads Zulip with"
  -- A long-polled source has no interval: its runner asks again as soon as it is answered, and a
  -- listener file declaring one need not invent a number nothing reads.
  if cfg.intervalSeconds == 0 && !cfg.source.isLongPoll then
    return .error "'interval_seconds' must be at least 1; a listener polling zero seconds apart \
would spin against its source as fast as the network allows"
  -- A ceiling of nothing is not a ceiling; it is an off switch, and there is already one of
  -- those that does not lose the listener's configured pace along the way.
  if cfg.rateLimits.any (·.max == 0) then
    return .error "a rate limit of 0 dispatches would stop this listener from ever firing; \
to switch one off, use 'orchestra listener disable' instead"
  -- Against the vocabulary a task's `tools` are checked against, so that what a listener may
  -- hand to a task it queues is bounded by the same list — see `knownTools`.
  if let some sp := cfg.action.spawnPolicy then
    if let .error e := sp.validate knownTools then
      return .error e
  return .ok cfg

/-- Whether `raw` is a listener config that can be stored under `name`.

    Returns the config as the daemon would read it, so a caller can report what it accepted.
    Everything that can be wrong is reported as a sentence naming the field, because the only
    consumer of these is a person who has just typed something wrong. The config is checked with
    its secrets substituted, but a message that quotes a field quotes it with the `{{secret}}`
    placeholder the body has (`unsubstituteSecrets`), never the value. -/
def validateListenerConfig (name : String) (raw : String) (identities : Identity.Dir := {}) :
    IO (Except String ListenerConfig) := do
  match Utils.checkConfigName "listener" name with
  | .error e => return .error e
  | .ok _    => pure ()
  let secrets ← loadSecrets
  return (← validateExpandedListenerConfig name raw secrets identities).mapError
    (unsubstituteSecrets secrets raw)

/-- Store a listener config verbatim. Validation is the caller's business — see
    `validateListenerConfig`, which the API and the CLI both run first. -/
def saveListenerConfigRaw (name : String) (raw : String) : IO Unit := do
  Utils.ensureConfigName "listener" name
  Utils.writeFileAtomically (← listenerConfigFile name) raw

/-- Remove a listener config and the state that belonged to it. `false` when there was none.

    The state goes with the config on purpose: it is a list of event ids already handled, and
    keeping it would mean a listener re-created under the same name silently ignored every event
    its predecessor had seen. -/
def deleteListenerConfig (name : String) : IO Bool := do
  Utils.ensureConfigName "listener" name
  let path ← listenerConfigFile name
  if !(← path.pathExists) then return false
  IO.FS.removeFile path
  deleteListenerStateRow name
  return true

-- State I/O

section State

variable {m : Type → Type}

/-- `Utils.ensureConfigName`, in any monad that can throw what `IO` throws. -/
private def ensureListenerName [Monad m] [MonadExceptOf IO.Error m] (name : String) : m Unit :=
  match Utils.checkConfigName "listener" name with
  | .ok _    => pure ()
  | .error e => throwThe IO.Error (.userError e)

/-- The state a row holds, or a blank one for no row; and why the row could not be read, when it
    could not. -/
private def stateOfRow? (row? : Option Store.ListenerStateRow) : ListenerState × Option String :=
  match row? with
  | none     => ({ lastChecked := "", processedIds := #[] }, none)
  | some row => match ListenerState.ofRow? row with
    | .ok s    => (s, none)
    | .error e => ({ lastChecked := "", processedIds := #[] }, some e)

private def reportUnreadable [Monad m] [MonadLogger m] (name : String) : Option String → m Unit
  | none   => pure ()
  | some e => logLine s!"[orchestra] listener '{name}': state row unreadable ({e}); starting again"

/-- What a listener has already seen, or a blank state for one that has never run.

    The name check stays even though there is no path to build out of it any more: it is what
    stops the HTTP and CLI surfaces from inventing listeners under names no config file could
    have, and it is enforced here rather than at either boundary because both write through this.

    A row this build cannot read is a blank state, which is what an unparseable file was. It is
    worth knowing about, though — a listener that starts again from nothing re-queues everything
    its source still shows — so it is said once, here, rather than swallowed. -/
def loadListenerState [Monad m] [MonadExceptOf IO.Error m] [MonadLogger m] [MonadListenerStore m]
    (name : String) : m ListenerState := do
  ensureListenerName name
  let rows ← listenerStateRows name
  let (s, unreadable) := stateOfRow? rows[0]?
  reportUnreadable name unreadable
  return s

def saveListenerState [Monad m] [MonadExceptOf IO.Error m] [MonadListenerStore m]
    (name : String) (state : ListenerState) : m Unit := do
  ensureListenerName name
  saveListenerStateRow (state.toRow name)

/-- Change a listener's state with `f`, applied to the row as it is now, atomically with respect to
    every other writer that goes through here (`modifyListenerStateRow`). Answers the state
    written. -/
def modifyListenerState [Monad m] [MonadExceptOf IO.Error m] [MonadLogger m]
    [MonadListenerStore m] (name : String) (f : ListenerState → ListenerState) :
    m ListenerState := do
  ensureListenerName name
  let prev ← modifyListenerStateRow name fun row? => (f (stateOfRow? row?).1).toRow name
  let (s, unreadable) := stateOfRow? prev
  reportUnreadable name unreadable
  return f s

end State

/-! ## One tick of a polling listener

What the daemon's poll fiber does every interval, other than polling and dispatching: whether the
listener is enabled, the rate limits before and during the tick, and what the tick leaves in the
listener's state. The poll and the dispatch of one event are passed in, and the daemon passes
`pollSource` and its own dispatch (`Daemon.run`); the fiber and its sleep stay there. -/

section Tick

variable {m : Type → Type}

/-- What a tick has spent and held back so far. -/
structure TickState where
  /-- The dispatch stamps the rate limits count, oldest first: the state's own at the start of the
      tick, and one for every dispatch made since. -/
  dispatches : Array String
  /-- Events this tick declined to handle because a ceiling was already full. They are
      deliberately *not* marked processed, so the listener offers them again once the window has
      moved; a rate limit paces work, it does not discard it. -/
  held : Array String := #[]

/-- Count one dispatch of listener `name` against its `limits`. Called at each point a dispatch
    actually happened, and written through immediately: the whole tick runs inside a `catch`, and
    a tick that dies after dispatching must not forget what it spent, or the ceiling is one failed
    poll away from being exceeded. -/
def noteDispatch [Monad m] [MonadExceptOf IO.Error m] [MonadClock m] [MonadLogger m]
    [MonadListenerStore m] (name : String) (limits : List RateLimit) :
    StateT TickState m Unit := do
  if limits.isEmpty then return
  -- Stamped when the dispatch happened rather than when the tick began. `nowEpoch`
  -- reads a clock rather than spawning one, so there is nothing to save by reusing a
  -- stale reading across a tick that may take a while.
  let now ← Usage.nowEpoch
  let stamps := pruneDispatches limits
    ((← get).dispatches.push (Usage.secsToIso8601 now)) now
  modify fun t => { t with dispatches := stamps }
  let _ ← modifyListenerState name fun cur => { cur with dispatches := stamps }

/-- A dispatch that has to be prepared first, and whose preparation may fail: run `prepare`,
    report a failure with `onError`, and count the dispatch (`noteDispatch`) only once it is
    prepared, outside the `catch`; then run what `prepare` answered, which starts it. `none`
    means nothing was prepared and nothing is counted.

    The count must not be inside the `catch`. A `catch` in `StateT TickState` restores the state
    from before the `try`, so a stamp whose write-through threw would be dropped from the tick's
    own count while the tick went on dispatching, and the window could let one dispatch more
    through than its limit. Out here a failed write ends the tick, as it does after any other
    dispatch, and the next tick reads the stored stamps. -/
def dispatchPrepared [Monad m] [MonadExceptOf IO.Error m] [MonadClock m] [MonadLogger m]
    [MonadListenerStore m] (name : String) (limits : List RateLimit)
    (prepare : m (Option (m Unit))) (onError : IO.Error → m Unit) : StateT TickState m Unit := do
  let prepared ← (try prepare catch e : IO.Error => do onError e; pure none : m (Option (m Unit)))
  let some start := prepared | return
  noteDispatch name limits
  start

/-- The daemon's concert dispatch: `dispatchPrepared`, where `prepare` answers the run to record
    and what launches the concert. The run is recorded as part of the start, after the dispatch
    is counted. Recorded during the preparation, a run whose count then failed to be written
    stayed `running` for ever, since nothing would start it, and the event, offered again on the
    next tick, recorded another. -/
def dispatchConcert [Monad m] [MonadExceptOf IO.Error m] [MonadClock m] [MonadLogger m]
    [MonadListenerStore m] [MonadQueueStore m] (name : String) (limits : List RateLimit)
    (prepare : m (Option (Queue.ConcertRun × m Unit))) (onError : IO.Error → m Unit) :
    StateT TickState m Unit :=
  dispatchPrepared name limits (onError := onError) (prepare := do
    let some (run, launch) ← prepare | return none
    return some do
      Queue.saveConcertRun run
      launch)

/-- The daemon's single-task dispatch: count it, then queue `entry`. Counted first for the reason
    `dispatchConcert` records its run after the count: queued first, an entry whose count then
    failed to be written stayed queued while the tick died with its event not marked processed,
    and the next tick queued the same event again. -/
def dispatchEntry [Monad m] [MonadExceptOf IO.Error m] [MonadClock m] [MonadLogger m]
    [MonadListenerStore m] [MonadQueueStore m] (name : String) (limits : List RateLimit)
    (entry : Queue.QueueEntry) : StateT TickState m Unit := do
  noteDispatch name limits
  Queue.saveEntry entry

/-- One tick of listener `name` with configuration `cfg`: `poll` the source for events, and hand
    each to `dispatch`, which calls `noteDispatch` for every dispatch it makes. Then record what
    the tick saw. `say` reports to whoever runs the daemon (its standard output).

    Throws what `poll` or `dispatch` throw; what was dispatched before that is still counted. -/
def runTick [Monad m] [MonadExceptOf IO.Error m] [MonadClock m] [MonadLogger m]
    [MonadListenerStore m] (name : String) (cfg : ListenerConfig) (say : String → m Unit)
    (poll : ListenerState → m (Array (String × List (String × String)) × Option (Array String)))
    (dispatch : String → List (String × String) → StateT TickState m Unit) : m Unit := do
  let state  ← loadListenerState name
  if !state.enabled then return
  -- This listener's dispatch ceilings. Empty is the common case — and every listener
  -- written before the field existed — and every use of `limits` below short-circuits
  -- on it, so an unpaced listener reads no clock, keeps no stamp and makes no check.
  let limits := cfg.rateLimits
  -- Already full before anything is polled: skip the tick outright rather than poll and
  -- throw the result away. A poll is neither free nor side-effect-free — a `shell`
  -- source runs its command, `github-comments` reacts 🚀 to every comment it picks up —
  -- and for a source that *consumes* what it reads, polling only to hold the result
  -- does not pace the work, it loses it. Nothing is missed by waiting: every source
  -- re-derives its candidates on a later tick, and `lastChecked` stays where it is, so
  -- the one source that pages by time still has its cursor.
  let ceilingHit ← if limits.isEmpty then pure none
    else pure (rateLimitHit? limits state.dispatches (← Usage.nowEpoch))
  if let some hit := ceilingHit then
    say s!"  Listener '{name}': at its rate limit of {hit.describe}; \
not polling until the window moves"
    return
  let (events, processedIdsReplacement) ← poll state
  let events : Array (String × List (String × String)) := events
  let handleAll : StateT TickState m Unit := do
    for (eventId, vars) in events do
      if !limits.isEmpty then
        -- The tick began with room and filled up part-way through it. What is left over
        -- is held: not marked processed, so a later tick offers it again.
        let now ← Usage.nowEpoch
        if let some hit := rateLimitHit? limits (← get).dispatches now then
          -- Once, not once per event: a full window holds back everything left in the
          -- tick, and a busy source would otherwise fill the log with the same sentence.
          if (← get).held.isEmpty then
            say s!"  Listener '{name}': reached its rate limit of {hit.describe}; \
holding the rest of this tick until the window moves"
          modify fun t => { t with held := t.held.push eventId }
          continue
      dispatch eventId vars
  let ((), tick) ← handleAll.run { dispatches := state.dispatches }
  let held := tick.held
  let newIds := events.filterMap (fun ev =>
    if (ev.1 : String).isEmpty then none else some ev.1)
  -- One reading for both stamps. `lastChecked` was `TaskStore.currentIso8601`, `date -u` in the
  -- same format as `secsToIso8601`, read from the same clock.
  let nowEpoch ← Usage.nowEpoch
  let nowIso := Usage.secsToIso8601 nowEpoch
  let stamps := tick.dispatches
  -- Applied to the row as it is now, under the state lock, so a disable issued mid-tick
  -- is not overwritten.
  let _ ← modifyListenerState name fun cur => { cur with
    -- For a source that pages by time, this is a fetch cursor and not just a display:
    -- advancing it past an event this tick held would drop that event rather than
    -- delay it. See `pagesByTime`. Re-reading the same slice next tick is
    -- free — what was dispatched from it is in `processedIds` and filtered there.
    lastChecked  := if !held.isEmpty && pagesByTime cfg.source
                    then state.lastChecked else nowIso
    processedIds := nextProcessedIds state.processedIds newIds held
                      processedIdsReplacement
    -- Pruned here as well as in `noteDispatch`, so that stamps left behind by a
    -- `rate_limits` since removed from the config are dropped rather than kept for
    -- ever: `pruneDispatches` answers `#[]` when there are no limits to count them.
    dispatches   := pruneDispatches limits stamps nowEpoch }

end Tick

-- Template rendering

/-- Replace every occurrence of `{{key}}` in `template` with the corresponding value. -/
def renderTemplate (template : String) (vars : List (String × String)) : String :=
  vars.foldl (fun acc (k, value) => acc.replace ("{{" ++ k ++ "}}") value) template

-- Queue entry builder

def buildQueueEntry (action : ActionConfig) (vars : List (String × String))
    (listenerName : Option String := none) : IO Queue.QueueEntry := do
  let id        ← TaskStore.generateId
  let createdAt ← TaskStore.currentIso8601
  let prompt    := renderTemplate action.promptTemplate vars
  -- Only the numbers and the repositories, in one pass (`seriesVars` says why).
  let series    := action.series.map (renderRestricted · vars seriesVars)
  let mode      := action.mode
  -- Render upstream/fork through templates; fall back to {{upstream}}/{{fork}} vars if empty.
  let lookupVar (key : String) : String :=
    vars.find? (fun p => p.1 == key) |>.map (·.2) |>.getD ""
  let upstreamStr :=
    let rendered := renderTemplate action.upstream vars
    if rendered.isEmpty then lookupVar "upstream" else rendered
  let forkStr :=
    let rendered := renderTemplate action.fork vars
    if rendered.isEmpty then lookupVar "fork" else rendered
  -- Neither named, by the action or by the event source, means a repository-independent task:
  -- the listener watches something that is not one repository's business — a shell command, a
  -- tracker — and the task it queues runs in a scratch workspace. Every GitHub event source
  -- supplies both variables, so this is reachable only from a listener that genuinely has no
  -- repository to hand, never from one whose event lost it on the way.
  let repo ← if upstreamStr.isEmpty && forkStr.isEmpty then pure none else do
    let upstream ← IO.ofExcept (Repository.parse upstreamStr)
    let fork     ← IO.ofExcept (Repository.parse forkStr)
    pure (some { upstream, fork : RepoPair })
  -- Resolve issue_number: prefer the explicit template field from the action config;
  -- fall back to the `issue_number` variable supplied by the event source.
  let issueNumber : Option Nat :=
    match action.issueNumber with
    | some tmpl => (renderTemplate tmpl vars).toNat?
    | none      => vars.find? (fun p => p.1 == "issue_number") |>.map (·.2) |>.bind (·.toNat?)
  IO.eprintln s!"[listener] buildQueueEntry: model={repr action.model} budget={repr action.budget} agent={repr action.agent} priority={action.priority}"
  return {
    id, createdAt, status := .pending,
    repo
    mode
    prompt
    agent        := action.agent
    systemPrompt := action.systemPrompt
    backend      := action.backend
    model        := action.model
    series
    budget       := action.budget
    memory       := action.memory
    identity     := action.identity
    kleisRoleSpec := action.kleisSpec
    kleisNarrow  := action.kleisNarrow
    authSource   := action.authSource
    authSources  := action.authSources
    authMode     := action.authMode
    tools        := action.tools
    readOnly     := action.readOnly
    priority     := action.priority
    issueNumber
    prLabels     := action.prLabels
    spawnPolicy  := action.spawnPolicy
    executionImage := action.executionImage
    listenerName
  }

/-- What one event becomes in a resident's inbox when the action names `deliver_to`: the source
    (`listener:<name>`), the event id it is deduplicated by, whether it is trusted, and the payload
    the turn renders — the action's `prompt_template` rendered with the event's variables, and the
    variables themselves. An event with no id of its own gets `fallbackId`. -/
def inboxItemFor (action : ActionConfig) (vars : List (String × String)) (listenerName : String)
    (eventId fallbackId : String) : String × String × Bool × Json :=
  let text := renderTemplate action.promptTemplate vars
  let payload := Json.mkObj [
    ("text", .str text), ("listener", .str listenerName),
    ("vars", Json.mkObj (vars.map fun (k, v) => (k, Json.str v)))]
  (s!"listener:{listenerName}", if eventId.isEmpty then fallbackId else eventId, action.trusted,
   payload)

-- Authorization helper

/-- Return the effective allowed-user list: source list if non-empty, else global list. -/
private def effectiveAllowed (sourceUsers globalUsers : List String) : List String :=
  if !sourceUsers.isEmpty then sourceUsers else globalUsers

/-- Return `true` if `author` is allowed to trigger given the effective allowed list.
    `"*"` admits everyone; an empty list admits nobody. (An empty list used to mean everyone;
    `unauthorizedListeners` is what refuses a configuration still written that way.) -/
def isAuthorized (allowed : List String) (author : String) : Bool :=
  allowed.contains "*" || (!author.isEmpty && allowed.contains author)

/-- `isAuthorized`, and not the account the repository's PAT belongs to (`patLogin`) unless
    `allowed` names it: agents post as that account, through the `comment` tool or any other way
    their token reaches GitHub, and `"*"` should not let what they wrote start another task. An
    operator whose own account is the PAT's, and who triggers listeners themself, lists it. -/
def isAuthorizedAuthor (allowed : List String) (patLogin : Option String) (author : String) : Bool :=
  isAuthorized allowed author &&
    match patLogin with
    | some l => author.toLower != l.toLower || allowed.contains author
    | none => true

/-- Whether `author` is the account the repository's PAT belongs to (`patLogin`). -/
def isPatAccount (patLogin : Option String) (author : String) : Bool :=
  patLogin.any fun l => !author.isEmpty && author.toLower == l.toLower

/-- How far either side of a task's queueing and its last status change `wroteDuringTask` counts
    as the task's: GitHub's clock and the daemon's are not the same clock, and an agent's last
    comment can land a little after its run is recorded as over. -/
def taskWindowMargin : Int := 120

/-- How long after an item was written `wroteDuringTask` looks for the last status change of a
    task that had ended by then. A task still pending or running is found however old it is. -/
def taskWindowLookback : Int := 2 * 86400

/-- How long after an item was created a later `updated_at` counts as an edit (`editedLater`).
    GitHub stamps the creation itself, and the labels or assignees set with it, a moment apart. -/
def editGrace : Int := 120

/-- The status column of an entry not yet over, whose window is still open. -/
private def isOpenStatus (status : String) : Bool :=
  status == "pending" || status == "running"

/-- Whether queue entry `row`'s window covers instant `t` (epoch seconds): from its queueing to
    `lastChange`, its last recorded status change, `taskWindowMargin` either side, and to no end
    while it is pending or running. An entry whose times cannot be read, or that is over with no
    change on record, is taken to span its queueing only, never nothing. -/
def entrySpans (row : Store.QueueEntryRow) (lastChange : Option String) (t : Int) : Bool :=
  match Time.parseIso8601 row.created_at with
  | none => true
  | some queued =>
    if t < queued - taskWindowMargin then false
    else if isOpenStatus row.status then true
    else
      let ended := (lastChange.bind Time.parseIso8601).getD queued
      t ≤ ended + taskWindowMargin

/-- Whether entry `row` is on `upstream` (compared as GitHub does, ignoring case). -/
private def onUpstream (upstream : Repository) (row : Store.QueueEntryRow) : Bool :=
  let slug := upstream.toString.toLower
  row.upstream.any (·.toLower == slug)

/-- Whether something written at `at_` (GitHub's timestamp) on `upstream` was written while a
    task on that upstream was queued or running (`entrySpans`). Agents that reach GitHub through
    kleis post with `gh api`, without `GitHub.agentCommentMarker`, as the account the PAT belongs
    to; when `authorized_users` names that account, this is what keeps their comments from being
    triggers. A timestamp that cannot be read counts as during a task.

    The entries looked at are those pending or running now, and those with a status change
    recorded from `taskWindowMargin` before `at_` to `taskWindowLookback` after it: an entry that
    is over spans `at_` only if its last change came at or after that, however long it waited on
    the queue before it ran. -/
def wroteDuringTask [Monad m] [MonadQueueRead m] (upstream : Repository) (at_ : String) :
    m Bool := do
  let some t := Time.parseIso8601 at_ | return true
  let open_ ← queueEntryRows (.statusEither "pending" "running")
  for row in open_ do
    if onUpstream upstream row && entrySpans row none t then return true
  let changes ← queueEventRowsBetween (Time.secsToIso8601 (t - taskWindowMargin))
    (Time.secsToIso8601 (t + taskWindowLookback))
  let mut seen : Array String := open_.map (·.id)
  for change in changes do
    if seen.contains change.entry_id then continue
    seen := seen.push change.entry_id
    let some row := (← queueEntryRows (.byId change.entry_id))[0]? | continue
    if !onUpstream upstream row then continue
    if isOpenStatus row.status then
      if entrySpans row none t then return true
      continue
    -- Only one queued early enough needs its whole history read.
    if !entrySpans { row with status := "running" } none t then continue
    let events ← queueEntryEventRows row.id
    let last := events.foldl (init := (none : Option (Int × String))) fun acc e =>
      match Time.parseIso8601 e.changed_at, acc with
      | some s, some (s', _) => if s > s' then some (s, e.changed_at) else acc
      | some s, none => some (s, e.changed_at)
      | none, _ => acc
    if entrySpans row (last.map (·.2)) t then return true
  return false

/-- Whether a task on `upstream` is pending or running now. -/
def taskOpenOn [Monad m] [MonadQueueRead m] (upstream : Repository) : m Bool := do
  return (← queueEntryRows (.statusEither "pending" "running")).any (onUpstream upstream)

/-- Whether an item GitHub stamps `createdAt` and `updatedAt` was changed after it was written:
    `updatedAt` more than `editGrace` after `createdAt`. An `updatedAt` GitHub did not send (`""`)
    is no edit; one that, or a `createdAt` that, cannot be read counts as one. -/
def editedLater (createdAt updatedAt : String) : Bool :=
  if updatedAt.isEmpty then false
  else match Time.parseIso8601 createdAt, Time.parseIso8601 updatedAt with
    | some c, some u => u > c + editGrace
    | _, _ => true

/-- Why a listener does not take an item that it otherwise would (`holdBack`). -/
inductive HoldBack where
  /-- The PAT's account wrote it, edited it or applied its label while a task on the upstream
      was queued or running (`wroteDuringTask`). It is never a trigger. -/
  | duringTask
  /-- It was edited after it was written, and a task on the upstream is pending or running. It
      is not a trigger while that lasts. -/
  | editedWhileTaskOpen
  /-- The labelling events of a labelled item could not be read. Decided on a later tick. -/
  | labelEventUnread
deriving Repr, BEq

/-- Whether a later tick needs to look at a held-back item again: never for `duringTask`. -/
def HoldBack.isFinal : HoldBack → Bool
  | .duringTask => true
  | _ => false

/-- What the log says about an item held back. -/
def HoldBack.describe (upstream : Repository) : HoldBack → String
  | .duringTask =>
    s!"written by the PAT's account while a task on {upstream} was queued or running"
  | .editedWhileTaskOpen => s!"edited after it was written, while a task on {upstream} is open"
  | .labelEventUnread => "its labelling events could not be read"

/-- Whether a listener must not take an item that its source, trigger and `authorized_users`
    would let through, and why (`HoldBack`). Agents that reach GitHub through kleis write as the
    PAT's account and without the agent marker, so the time matters, not only the author:

    - the PAT's account (`patLogin`) wrote it at `createdAt`, or last changed it at `updatedAt`,
      inside a task's window on `upstream` (`wroteDuringTask`);
    - its label was applied at `labelled`'s time by `labelled`'s account, and that is the PAT's
      account inside a task's window;
    - anyone edited it (`editedLater`) and a task on `upstream` is pending or running now: an
      edit carries no author of its own, and one made during a task may be the agent's.

    `updatedAt` is `""` where GitHub sends none, or where it says nothing about the trigger (a
    labelled item, decided by its labelling event).

    What this does not cover: tasks on other upstreams that post here, tasks with no repository,
    and resident and interactive sessions, none of which open a window on `upstream`. -/
def holdBack [Monad m] [MonadQueueRead m] (upstream : Repository) (patLogin : Option String)
    (author createdAt : String) (updatedAt : String := "")
    (labelled : Option (String × String) := none) : m (Option HoldBack) := do
  if isPatAccount patLogin author then
    if ← wroteDuringTask upstream createdAt then return some .duringTask
    if !updatedAt.isEmpty then
      if ← wroteDuringTask upstream updatedAt then return some .duringTask
  if let some (actor, at_) := labelled then
    if isPatAccount patLogin actor then
      if ← wroteDuringTask upstream at_ then return some .duringTask
  if editedLater createdAt updatedAt then
    if ← taskOpenOn upstream then return some .editedWhileTaskOpen
  return none

/-- Who applied one of `labels` to an item last, and when, from its `events` as
    `/issues/{n}/events` answers them, oldest first. With `labels` empty, any label. `none` when
    no labelling event of one is among them. -/
def lastLabelling (labels : List String) (events : Array Json) : Option (String × String) :=
  events.foldl (init := none) fun acc e =>
    let isLabelled := (e.getObjValAs? String "event" |>.toOption) == some "labeled"
    let name := e.getObjVal? "label" |>.toOption |>.bind (·.getObjValAs? String "name" |>.toOption)
    if !isLabelled || !(labels.isEmpty || name.any labels.contains) then acc
    else
      let actor := e.getObjVal? "actor" |>.toOption
        |>.bind (·.getObjValAs? String "login" |>.toOption) |>.getD ""
      let at_ := e.getObjValAs? String "created_at" |>.toOption |>.getD ""
      some (actor, at_)

/-- The `authorized_users` of a source that filters on who triggered it, `none` for one that does
    not (`shell`, `githubLabelCount`, Zulip). -/
def SourceConfig.authorizedUsers? : SourceConfig → Option (List String)
  | .githubIssues (authorizedUsers := u) .. => some u
  | .githubPrReviews (authorizedUsers := u) .. => some u
  | .githubComments (authorizedUsers := u) .. => some u
  | .githubLabels (authorizedUsers := u) .. => some u
  | _ => none

/-- The names of the listeners in `configs` that would admit nobody: a source that filters on its
    author, with no `authorized_users` of its own and none in the global config. Before `"*"` was
    required for "everyone", that configuration admitted every GitHub user, so a daemon finding
    one refuses to start rather than silently turn it off — or, read the old way, leave it open.
    A listener the operator has disabled counts too: enabling it later, while the daemon runs,
    would otherwise give one that silently admits nobody. -/
def unauthorizedListeners (configs : Array (String × ListenerConfig))
    (globalUsers : List String) : Array String :=
  configs.filterMap fun (name, cfg) =>
    match cfg.source.authorizedUsers? with
    | some u => if (effectiveAllowed u globalUsers).isEmpty then some name else none
    | none => none

section Poll

variable {m : Type → Type}

/-- The `processedIds` replacement of a source that otherwise appends what it found: `none`
    when nothing was held back for good, else the ids so far, the new ones and `settled`. -/
private def withSettled (state : ListenerState) (events : Array (String × List (String × String)))
    (settled : Array String) : Option (Array String) :=
  if settled.isEmpty then none else some (state.processedIds ++ events.map (·.1) ++ settled)

-- Source polling

/--
Poll a source for new events not yet in `state.processedIds`.
Returns a pair of:
- an array of `(eventId, templateVars)` pairs, and
- an optional replacement for `processedIds` (used by sources that need to prune stale IDs,
  e.g. `githubLabels` removes IDs for items whose label was since stripped so the listener
  re-fires when the label is re-applied).  `none` means "append new IDs as usual".
`eventId` is `""` for shell sources (no deduplication by ID).
Event IDs for GitHub sources are prefixed with the upstream slug
(e.g. `"my-account/orchestra:12345"`) so a single listener state
correctly deduplicates events across multiple repos.

Every GitHub read names the repository it reads, and the `MonadGitHubPoll` instance reads it with
that repository's PAT (`AppConfig.patFor` in the daemon, `pollSourceIO`): a listener's `repos` can
span accounts, so one listener can watch repositories no single PAT can see. Polling is also the
heaviest PAT consumer there is — every tick, per repository — and GitHub's rate limits are per
token, so splitting a source across two raises its ceiling as well as its reach.

`shell` runs a `shell` source's command with its arguments and answers what it printed.
-/
def pollSource [Monad m] [MonadExceptOf IO.Error m] [MonadLogger m] [MonadGitHubPoll m]
    [MonadQueueRead m]
    (source : SourceConfig) (state : ListenerState)
    (shell : String → List String → m String) (globalAuthorizedUsers : List String := [])
    : m (Array (String × List (String × String)) × Option (Array String)) := do
  match source with

  | .githubIssues repos labels trigger sourceAuthorizedUsers => do
    let allowed := effectiveAllowed sourceAuthorizedUsers globalAuthorizedUsers
    let labelParam := if labels.isEmpty then "" else "&labels=" ++ ",".intercalate labels
    let mut allEvents : Array (String × List (String × String)) := #[]
    -- Held back for good (`HoldBack.isFinal`): marked processed, not looked at every tick.
    let mut settled : Array String := #[]
    for entry in repos do
      let pat ← patLogin entry.upstream
      let endpoint := s!"/repos/{entry.upstream}/issues?state=open&per_page=100{labelParam}"
      let jsonOpt ← gitHubGet entry.upstream endpoint
      match jsonOpt with
      | none => pure ()
      | some json =>
        let .ok items := json.getArr? | pure ()
        for item in items do
          -- skip pull requests (issues endpoint returns PRs too)
          if (item.getObjVal? "pull_request").isOk then continue
          let .ok numJson := item.getObjVal? "number" | continue
          let numStr  := toString numJson
          let eventId := s!"{entry.upstream}:{numStr}"
          if state.processedIds.contains eventId then continue
          let author :=
            match item.getObjVal? "user" |>.toOption with
            | none   => ""
            | some u => u.getObjValAs? String "login" |>.toOption |>.getD ""
          if !isAuthorizedAuthor allowed pat author then continue
          let title  := item.getObjValAs? String "title"    |>.toOption |>.getD ""
          let body   := item.getObjValAs? String "body"     |>.toOption |>.getD ""
          if GitHub.isAgentComment body then continue
          -- If a trigger is set, skip issues whose body does not contain it
          if !trigger.isEmpty && !(body.splitOn trigger).length > 1 then continue
          let createdAt := item.getObjValAs? String "created_at" |>.toOption |>.getD ""
          let updatedAt := item.getObjValAs? String "updated_at" |>.toOption |>.getD ""
          if let some why ← holdBack entry.upstream pat author createdAt updatedAt then
            logLine s!"[listener] not taking {eventId}: {why.describe entry.upstream}"
            if why.isFinal then settled := settled.push eventId
            continue
          let url    := item.getObjValAs? String "html_url" |>.toOption |>.getD ""
          let vars   := [("issue_number", numStr), ("title", title), ("body", body),
                         ("url", url), ("author", author),
                         ("upstream", entry.upstream.toString), ("fork", entry.fork.toString),
                         ("upstream_escaped", entry.upstream.toString.replace "/" "_"),
                         ("fork_escaped", entry.fork.toString.replace "/" "_")]
          allEvents := allEvents.push (eventId, vars)
    return (allEvents, withSettled state allEvents settled)

  | .githubPrReviews repos labels trigger sourceAuthorizedUsers => do
    let allowed := effectiveAllowed sourceAuthorizedUsers globalAuthorizedUsers
    let mut allEvents : Array (String × List (String × String)) := #[]
    let mut settled : Array String := #[]
    for entry in repos do
      let pat ← patLogin entry.upstream
      -- Fetch open PRs
      let prJsonOpt ← gitHubGet entry.upstream s!"/repos/{entry.upstream}/pulls?state=open&per_page=100"
      let prArr ← match prJsonOpt with
        | none    => pure (#[] : Array Json)
        | some j  => match j.getArr? with
          | .ok a  => pure a
          | .error _ => pure #[]
      for pr in prArr do
        let .ok prNum := pr.getObjValAs? Nat "number" | continue
        let prTitle := pr.getObjValAs? String "title" |>.toOption |>.getD ""
        -- Filter by label if any are configured
        if !labels.isEmpty then
          let prLabels : List String :=
            (pr.getObjValAs? (Array Json) "labels" |>.toOption |>.getD #[]).toList.filterMap
              (fun l => l.getObjValAs? String "name" |>.toOption)
          if !labels.any (fun l => prLabels.contains l) then continue
        -- Fetch reviews for this PR
        let reviewJsonOpt ← gitHubGet entry.upstream
          s!"/repos/{entry.upstream}/pulls/{prNum}/reviews?per_page=100"
        let reviews ← match reviewJsonOpt with
          | none   => pure (#[] : Array Json)
          | some j => match j.getArr? with
            | .ok a  => pure a
            | .error _ => pure #[]
        for review in reviews do
          let .ok ridJson := review.getObjVal? "id" | continue
          let ridStr  := toString ridJson
          let eventId := s!"{entry.upstream}:{ridStr}"
          if state.processedIds.contains eventId then continue
          -- Only include submitted reviews with a non-empty body
          let reviewState := review.getObjValAs? String "state" |>.toOption |>.getD ""
          if reviewState != "COMMENTED" && reviewState != "CHANGES_REQUESTED" &&
             reviewState != "APPROVED" then continue
          let reviewer := match review.getObjVal? "user" |>.toOption with
            | none   => ""
            | some u => u.getObjValAs? String "login" |>.toOption |>.getD ""
          if !isAuthorizedAuthor allowed pat reviewer then continue
          let body := review.getObjValAs? String "body" |>.toOption |>.getD ""
          -- An agent's own review (`GitHub.markAgentComment`) never triggers a task.
          if GitHub.isAgentComment body then continue
          -- If a trigger is set, skip reviews whose body does not contain it
          if !trigger.isEmpty && !(body.splitOn trigger).length > 1 then continue
          -- A review has no `updated_at`; its body is fixed once it is submitted.
          let submittedAt := review.getObjValAs? String "submitted_at" |>.toOption |>.getD ""
          if let some why ← holdBack entry.upstream pat reviewer submittedAt then
            logLine s!"[listener] not taking {eventId}: {why.describe entry.upstream}"
            if why.isFinal then settled := settled.push eventId
            continue
          let url  := review.getObjValAs? String "html_url" |>.toOption |>.getD ""
          let vars := [
            ("pr_number",  toString prNum),
            ("pr_title",   prTitle),
            ("reviewer",   reviewer),
            ("body",       body),
            ("url",        url),
            ("upstream",   entry.upstream.toString),
            ("fork",       entry.fork.toString),
            ("upstream_escaped", entry.upstream.toString.replace "/" "_"),
            ("fork_escaped",     entry.fork.toString.replace "/" "_")
          ]
          allEvents := allEvents.push (eventId, vars)
    return (allEvents, withSettled state allEvents settled)

  | .githubComments repos labels trigger sourceAuthorizedUsers => do
    -- On the first run lastChecked is empty: initialise state and return nothing,
    -- so we don't flood the queue with all historical comments.
    if state.lastChecked.isEmpty then return (#[], none)
    let allowed := effectiveAllowed sourceAuthorizedUsers globalAuthorizedUsers
    let mut allEvents : Array (String × List (String × String)) := #[]
    for entry in repos do
      let pat ← patLogin entry.upstream
      -- Helper: extract an event from a comment JSON object, react with 🚀, return vars.
      -- `inline = true` handles inline PR review comments (different ID prefix, URL field, and
      -- reaction endpoint) vs regular issue/PR comments.
      let processCommentJson (inline : Bool) : Json → m (Option (String × List (String × String))) :=
        fun comment => do
          let .ok idNum := comment.getObjValAs? Nat "id" | return none
          let idStr   := if inline then s!"inline:{toString idNum}" else toString idNum
          let eventId := s!"{entry.upstream}:{idStr}"
          if state.processedIds.contains eventId then return none
          let body := comment.getObjValAs? String "body" |>.toOption |>.getD ""
          -- An agent's own comment (`GitHub.markAgentComment`) never triggers a task: agents post
          -- as the PAT's owner, who is likely to be an authorized user.
          if GitHub.isAgentComment body then return none
          -- Only process comments that contain the trigger string
          if !(body.splitOn trigger).length > 1 then return none
          let author := match comment.getObjVal? "user" |>.toOption with
            | none   => ""
            | some u => u.getObjValAs? String "login" |>.toOption |>.getD ""
          -- Authorization check: skip unauthorized users (no reaction either), and the PAT's own
          -- account unless it is listed (`isAuthorizedAuthor`)
          if !isAuthorizedAuthor allowed pat author then return none
          -- Nor what that account wrote or edited while a task on this upstream ran, nor an
          -- edited comment while one is open (`holdBack`). `since` pages by `updated_at`, so an
          -- edit brings an old comment back; held back here, it is not offered again.
          let createdAt := comment.getObjValAs? String "created_at" |>.toOption |>.getD ""
          let updatedAt := comment.getObjValAs? String "updated_at" |>.toOption |>.getD ""
          if let some why ← holdBack entry.upstream pat author createdAt updatedAt then
            logLine s!"[listener] not taking {eventId}: {why.describe entry.upstream}"
            return none
          -- React with a rocket emoji (best-effort; ignore failures)
          try reactRocket entry.upstream idNum inline catch _ : IO.Error => pure ()
          let url           := comment.getObjValAs? String "html_url" |>.toOption |>.getD ""
          -- Extract issue/PR number from the relevant parent URL field
          let parentUrlField := if inline then "pull_request_url" else "issue_url"
          let parentUrl      := comment.getObjValAs? String parentUrlField |>.toOption |>.getD ""
          let issueNum       := parentUrl.splitOn "/" |>.getLast? |>.getD ""
          -- For inline comments, also expose the numeric ID as `inline_comment_id` so prompt
          -- templates can pass it directly to the `comment` tool's `reply_to_comment_id` argument.
          let inlineCommentId := if inline then toString idNum else ""
          let vars := [("comment_id", idStr), ("inline_comment_id", inlineCommentId),
                       ("body", body), ("author", author),
                       ("url", url), ("issue_number", issueNum),
                       ("upstream", entry.upstream.toString), ("fork", entry.fork.toString),
                       ("upstream_escaped", entry.upstream.toString.replace "/" "_"),
                       ("fork_escaped", entry.fork.toString.replace "/" "_")]
          return some (eventId, vars)
      if labels.isEmpty then
        -- Use the global issue comments endpoint with a `since` filter
        let endpoint :=
          s!"/repos/{entry.upstream}/issues/comments?since={state.lastChecked}&per_page=100&direction=asc"
        let jsonOpt ← gitHubGet entry.upstream endpoint
        let comments ← match jsonOpt with
          | none   => pure (#[] : Array Json)
          | some j => match j.getArr? with
            | .ok a    => pure a
            | .error _ => pure #[]
        for comment in comments do
          if let some ev ← processCommentJson false comment then
            allEvents := allEvents.push ev
        -- Also fetch inline PR review comments
        let inlineEndpoint :=
          s!"/repos/{entry.upstream}/pulls/comments?since={state.lastChecked}&per_page=100&direction=asc"
        let inlineJsonOpt ← gitHubGet entry.upstream inlineEndpoint
        let inlineComments ← match inlineJsonOpt with
          | none   => pure (#[] : Array Json)
          | some j => match j.getArr? with
            | .ok a    => pure a
            | .error _ => pure #[]
        for comment in inlineComments do
          if let some ev ← processCommentJson true comment then
            allEvents := allEvents.push ev
      else
        -- Fetch only issues/PRs that carry one of the requested labels
        let labelParam := ",".intercalate labels
        let issuesOpt ← gitHubGet entry.upstream
          s!"/repos/{entry.upstream}/issues?state=open&labels={labelParam}&per_page=100"
        let issues ← match issuesOpt with
          | none   => pure (#[] : Array Json)
          | some j => match j.getArr? with
            | .ok a    => pure a
            | .error _ => pure #[]
        for issue in issues do
          let .ok issNum := issue.getObjValAs? Nat "number" | continue
          let commentsOpt ← gitHubGet entry.upstream
            s!"/repos/{entry.upstream}/issues/{issNum}/comments?since={state.lastChecked}&per_page=100"
          let comments ← match commentsOpt with
            | none   => pure (#[] : Array Json)
            | some j => match j.getArr? with
              | .ok a    => pure a
              | .error _ => pure #[]
          for comment in comments do
            if let some ev ← processCommentJson false comment then
              allEvents := allEvents.push ev
          -- Also fetch inline PR review comments for this PR
          let inlineCommentsOpt ← gitHubGet entry.upstream
            s!"/repos/{entry.upstream}/pulls/{issNum}/comments?since={state.lastChecked}&per_page=100"
          let inlineComments ← match inlineCommentsOpt with
            | none   => pure (#[] : Array Json)
            | some j => match j.getArr? with
              | .ok a    => pure a
              | .error _ => pure #[]
          for comment in inlineComments do
            if let some ev ← processCommentJson true comment then
              allEvents := allEvents.push ev
    return (allEvents, none)

  | .shell cmd args => do
    let out ← shell cmd args
    let trimmed := out.trimAscii.toString
    if trimmed.isEmpty then return (#[], none)
    return (#[("", [("output", trimmed)])], none)

  | .githubLabelCount repos labels max kind => do
    let mut allEvents : Array (String × List (String × String)) := #[]
    for entry in repos do
      let labelParam := if labels.isEmpty then "" else "&labels=" ++ ",".intercalate labels
      let endpoint := s!"/repos/{entry.upstream}/issues?state=open&per_page=100{labelParam}"
      let jsonOpt ← gitHubGet entry.upstream endpoint
      let items ← match jsonOpt with
        | none   => pure (#[] : Array Json)
        | some j => match j.getArr? with
          | .ok a  => pure a
          | .error _ => pure #[]
      -- Count items matching the configured kind.
      let shouldCount (item : Json) : Bool :=
        let isPr := (item.getObjVal? "pull_request").isOk
        match kind with
        | "issues" => !isPr
        | "pulls"  => isPr
        | _        => true  -- "all" or unrecognised
      let count := (items.filter shouldCount).size
      if count < max then
        let needed := max - count
        let vars := [("count", toString count), ("max", toString max),
                     ("needed", toString needed),
                     ("upstream", entry.upstream.toString), ("fork", entry.fork.toString),
                     ("upstream_escaped", entry.upstream.toString.replace "/" "_"),
                     ("fork_escaped",     entry.fork.toString.replace "/" "_")]
        allEvents := allEvents.push ("", vars)
    return (allEvents, none)

  | .githubLabels repos labels kind sourceAuthorizedUsers => do
    let allowed := effectiveAllowed sourceAuthorizedUsers globalAuthorizedUsers
    let mut allEvents : Array (String × List (String × String)) := #[]
    -- currentIds: all kind-matching labeled items visible this tick (used to prune
    -- processedIds so that a label removal followed by re-application re-triggers).
    let mut currentIds : Array String := #[]
    let mut settled : Array String := #[]
    for entry in repos do
      let pat ← patLogin entry.upstream
      -- Collect candidate items. One query per label (OR logic); one unlabelled query if empty.
      let mut items : Array Json := #[]
      if labels.isEmpty then
        let jsonOpt ← gitHubGet entry.upstream
          s!"/repos/{entry.upstream}/issues?state=open&per_page=100"
        items := match jsonOpt with
          | none   => #[]
          | some j => j.getArr?.toOption |>.getD #[]
      else
        for lbl in labels do
          let jsonOpt ← gitHubGet entry.upstream
            s!"/repos/{entry.upstream}/issues?state=open&per_page=100&labels={lbl}"
          let batch : Array Json := match jsonOpt with
            | none   => #[]
            | some j => j.getArr?.toOption |>.getD #[]
          items := items ++ batch
      for item in items do
        let isPr := (item.getObjVal? "pull_request").isOk
        let kindMatch := match kind with
          | "issues" => !isPr
          | "pulls"  => isPr
          | _        => true
        if !kindMatch then continue
        let .ok numJson := item.getObjVal? "number" | continue
        let numStr  := toString numJson
        let eventId := s!"{entry.upstream}:{numStr}"
        -- Deduplicate within this tick and record as currently visible.
        if currentIds.contains eventId then continue
        currentIds := currentIds.push eventId
        if state.processedIds.contains eventId then continue
        let itemLabelNames : List String :=
          (item.getObjValAs? (Array Json) "labels" |>.toOption |>.getD #[]).toList.filterMap
            (fun l => l.getObjValAs? String "name" |>.toOption)
        let matchedLabels :=
          if labels.isEmpty then itemLabelNames
          else labels.filter (fun l => itemLabelNames.contains l)
        if !labels.isEmpty && matchedLabels.isEmpty then continue
        let author := match item.getObjVal? "user" |>.toOption with
          | none   => ""
          | some u => u.getObjValAs? String "login" |>.toOption |>.getD ""
        if !isAuthorizedAuthor allowed pat author then continue
        -- What triggers is the label, so its time is the labelling event's, and who applied it
        -- counts as well as who wrote the item (`holdBack`). Read only when there is a PAT
        -- account to hold back.
        let createdAt := item.getObjValAs? String "created_at" |>.toOption |>.getD ""
        let updatedAt := item.getObjValAs? String "updated_at" |>.toOption |>.getD ""
        let mut labelled : Option (String × String) := none
        if let some login := pat then
          match ← gitHubGet entry.upstream
              s!"/repos/{entry.upstream}/issues/{numStr}/events?per_page=100" with
          | none =>
            logLine s!"[listener] not taking {eventId}: \
{HoldBack.labelEventUnread.describe entry.upstream}"
            continue
          | some j =>
            let events := j.getArr?.toOption |>.getD #[]
            -- Events come oldest first, so a full page may not hold the newest. The item's
            -- `updated_at`, which a labelling moves, then stands in as a labelling by the PAT's
            -- account; so it does when no labelling event is found.
            labelled := match lastLabelling matchedLabels events with
              | some l => if events.size < 100 then some l
                          else some (login, if l.2 < updatedAt then updatedAt else l.2)
              | none => some (login, updatedAt)
        if let some why ← holdBack entry.upstream pat author createdAt (labelled := labelled) then
          logLine s!"[listener] not taking {eventId}: {why.describe entry.upstream}"
          if why.isFinal then settled := settled.push eventId
          continue
        let title := item.getObjValAs? String "title"    |>.toOption |>.getD ""
        let body  := item.getObjValAs? String "body"     |>.toOption |>.getD ""
        let url   := item.getObjValAs? String "html_url" |>.toOption |>.getD ""
        let vars := [
          ("issue_number",   numStr),
          ("title",          title),
          ("body",           body),
          ("url",            url),
          ("author",         author),
          ("labels",         ",".intercalate itemLabelNames),
          ("matched_labels", ",".intercalate matchedLabels),
          ("is_pr",          if isPr then "true" else "false"),
          ("upstream",       entry.upstream.toString),
          ("fork",           entry.fork.toString),
          ("upstream_escaped", entry.upstream.toString.replace "/" "_"),
          ("fork_escaped",     entry.fork.toString.replace "/" "_")
        ]
        allEvents := allEvents.push (eventId, vars)
    -- Prune processedIds to only currently-visible items so that a label removal
    -- followed by re-application causes the listener to fire again.
    let prunedProcessed := state.processedIds.filter currentIds.contains
    return (allEvents, some (prunedProcessed ++ allEvents.map (·.1) ++ settled))

  -- Not polled: the daemon runs a long-poll source in a fiber of its own
  -- (`Orchestra.Resident.Zulip.runFeed`), which delivers into an inbox itself.
  | .zulipFeed _ => return (#[], none)

end Poll

/-- Run a `shell` source's command: its standard output, with standard input and error closed. -/
def runShellSource (cmd : String) (args : List String) : IO String := do
  let child ← IO.Process.spawn {
    cmd
    args := args.toArray
    stdin  := .null
    stdout := .piped
    stderr := .null
  }
  let out ← child.stdout.readToEnd
  let _   ← child.wait
  return out

/-- `pollSource` as the daemon runs it: each repository read with its PAT from `patFor`, a `shell`
    source's command run as a process. -/
def pollSourceIO (source : SourceConfig) (state : ListenerState) (patFor : Repository → String)
    (globalAuthorizedUsers : List String := []) :
    IO (Array (String × List (String × String)) × Option (Array String)) :=
  withPats patFor <| pollSource source state
    (fun cmd args => (runShellSource cmd args : IO String)) globalAuthorizedUsers

end Orchestra.Listener
