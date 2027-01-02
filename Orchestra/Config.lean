import Lean.Data.Json
import Orchestra.Backend
import Orchestra.Dirs
import Orchestra.Exec.Spec
import Orchestra.RemovedProjects
import Std.Sync

open Lean (Json FromJson ToJson)

namespace Orchestra

private initialize uniqueTokenMutex : Std.BaseMutex ← Std.BaseMutex.new
private initialize uniqueTokenCounter : IO.Ref Nat ← IO.mkRef 0
/-- Set once `uniqueToken` has reported a clock past its 16-digit field; see there. -/
private initialize uniqueTokenOverflowed : IO.Ref Bool ← IO.mkRef false

/-- Lowercase hex, zero-padded to four digits. -/
private def hex4 (n : Nat) : String :=
  let digit := fun (k : Nat) =>
    let v := (n >>> (4 * k)) &&& 15
    if v < 10 then Char.ofNat (v + '0'.toNat) else Char.ofNat (v - 10 + 'a'.toNat)
  String.ofList [digit 3, digit 2, digit 1, digit 0]

/-- A process-wide unique identifier, increasing for as long as the host stays up.

    `IO.monoNanosNow` on its own is not sufficient once the queue daemon runs tasks on
    several threads: two workers can read the same nanosecond, and the value names task
    records, per-task log files and temp directories, where a collision means two live tasks
    silently overwriting each other's state. Appending a mutex-guarded counter makes distinct
    calls yield distinct results regardless of clock resolution.

    Both components are fixed-width and zero-padded, so lexicographic ordering on the result
    agrees with chronological ordering — but only within a single boot. `IO.monoNanosNow`
    counts from an unspecified epoch which on Linux is boot, so a reboot restarts it at zero
    and every id minted afterwards sorts below every id minted before. **Nothing may order
    records by id.** Every store records a wall-clock timestamp beside the id and sorts on that
    (`Orchestra.Time.sortNewestFirst`); an id is a name, and inside one boot a tiebreaker for
    timestamps that only resolve to the second.

    Within a boot the field has a ceiling too: at 10^16 ns — about 116 days of uptime — the
    clock outgrows the 16 digits and the padding truncates it, wrapping ids back to `0000…`.
    Widening the field is not free, because ids are compared against those already on disk and
    a wider field sorts *below* every existing id, so the discontinuity would be immediate
    rather than once per 116 days. The width therefore stays, and the overflow is reported
    instead of passing silently. -/
def uniqueToken : IO String := do
  let nanos ← IO.monoNanosNow
  uniqueTokenMutex.lock
  let n ← try uniqueTokenCounter.modifyGet (fun n => (n, n + 1))
          finally uniqueTokenMutex.unlock
  let digits := toString nanos
  if digits.length > 16 then
    -- Warn once rather than on every id: past the ceiling this fires for the rest of the
    -- process's life, and the ordering anomaly it describes is a single event, not a stream.
    if ← uniqueTokenOverflowed.modifyGet (fun seen => (!seen, true)) then
      IO.eprintln s!"Warning: the monotonic clock ({digits} ns) has outgrown the 16-digit id \
field, so new ids sort before existing ones. Records are ordered by their recorded timestamp \
rather than by id, so listings and the queue keep their order; only the tiebreak between two \
records stamped in the same second inverts. Ids stop reading as ascending until this host \
reboots."
  let padded := ("0000000000000000" ++ digits).takeEnd 16
  return padded.toString ++ hex4 (n % 65536)

/-- A GitHub repository identified by its owner and name. -/
structure Repository where
  owner : String
  name  : String
deriving BEq, Repr, Inhabited

/-- Whether `s` can be a GitHub account (user or organisation) name: 1–39 ASCII letters, digits,
    hyphens and underscores (the last for enterprise-managed users), starting with a letter or
    digit. GitHub's own rule is narrower still; this is the part that matters here, because both
    halves of a repository become path components (clone directories, memory directories). -/
def Repository.validOwner (s : String) : Bool :=
  let ok (c : Char) := c.isAlphanum || c == '-' || c == '_'
  !s.isEmpty && s.length ≤ 39 && s.all (fun c => c.toNat < 128 && ok c)
    && (s.front.isAlphanum)

/-- Whether `s` can be a GitHub repository name: 1–100 ASCII letters, digits, `.`, `-` and `_`,
    and neither `.` nor `..`. -/
def Repository.validName (s : String) : Bool :=
  let ok (c : Char) := c.isAlphanum || c == '-' || c == '_' || c == '.'
  !s.isEmpty && s.length ≤ 100 && s.all (fun c => c.toNat < 128 && ok c)
    && s != "." && s != ".."

/-- Parse `"owner/repo"` into a `Repository`.

    Both halves are held to GitHub's character rules (`validOwner`, `validName`); the one
    exception is a name of `*`, which policies' `repos` lists use for every repository of an owner
    (`Repository.covers`). -/
def Repository.parse (s : String) : Except String Repository :=
  match s.splitOn "/" with
  | [owner, repo] =>
    if !Repository.validOwner owner then
      .error s!"invalid repository '{s}': '{owner}' is not a valid GitHub owner name"
    else if !(Repository.validName repo || repo == "*") then
      .error s!"invalid repository '{s}': '{repo}' is not a valid GitHub repository name"
    else .ok { owner, name := repo }
  | _ => .error s!"invalid repository format '{s}', expected 'owner/repo'"

/-- Return the canonical `"owner/repo"` string. -/
def Repository.toString (r : Repository) : String := s!"{r.owner}/{r.name}"

instance : ToString Repository where
  toString r := r.toString

instance : ToJson Repository where
  toJson r := Json.str r.toString

/-- `r` as GitHub compares it: owner and name without regard to case, and a trailing `.git` on
    the name dropped, since `acme/Widgets.git` and `acme/widgets` are one repository there. -/
def Repository.normalized (r : Repository) : Repository :=
  let name := r.name.toLower
  { owner := r.owner.toLower
  , name := if name.endsWith ".git" then (name.dropEnd 4).toString else name }

/-- `r` with a trailing `.git` dropped from its name, and its case kept. The name a repository is
    stored and used under once a policy admitted it: `.git` is a clone URL's suffix, not part of
    the name, and left on it would miss a `github.pats` entry or image pin written without it, or
    create a fork under a second name. The case is kept because GitHub ignores it — every lookup
    that matters compares without it (`Repository.normalized`, `matchRepoPattern?`) — and it is
    how the repository is shown back to whoever named it. -/
def Repository.withoutGitSuffix (r : Repository) : Repository :=
  if r.name.toLower.endsWith ".git" then { r with name := (r.name.dropEnd 4).toString } else r

/-- Whether a policy's `repos` entry matches `want`: the same repository, or, for an entry
    `owner/*`, any repository of that owner. A whole organisation is how an owner that keeps
    adding repositories is granted without a list to keep in step. Compared as GitHub compares
    (`Repository.normalized`). -/
def Repository.covers (entry want : Repository) : Bool :=
  let e := entry.normalized
  let w := want.normalized
  e == w || (e.name == "*" && e.owner == w.owner)

/-- One entry of a policy's `repos`: `owner/name` or `owner/*` admits the repositories it covers
    (`Repository.covers`), and the same with a leading `!` excludes them.

    An exclusion wins over every inclusion, wherever in the list either stands. That is what makes
    `["acme/*", "!acme/secrets"]` mean "every repository of acme but one": the order of a JSON list
    is not something an operator should have to get right for an exclusion to hold. -/
structure RepoPattern where
  repo    : Repository
  exclude : Bool := false
deriving BEq, Repr, Inhabited

instance : Coe Repository RepoPattern where
  coe r := { repo := r }

/-- Why `s` is not a GitHub owner or repository name, or `none` when it may be one. Letters,
    digits, `-`, `_` and `.`; GitHub's own rules are narrower, but this is enough to refuse a
    typo — a space, a stray `/` or `!`, an empty half — when the file is read rather than
    leaving an entry in place that matches nothing. -/
private def repoSegmentError? (what s : String) : Option String :=
  if s.isEmpty then some s!"the {what} is empty"
  else if s == "." || s == ".." then some s!"'{s}' is not a {what}"
  else if s.all (fun c => c.isAlphanum || c == '-' || c == '_' || c == '.') then none
  else some s!"'{s}' is not a {what} (letters, digits, '-', '_' and '.' only)"

/-- Parse a `repos` entry: `owner/name`, `owner/*`, or either with a leading `!`. Strict, since
    an entry read loosely is an inclusion or an exclusion that silently matches nothing. -/
def RepoPattern.parse (s : String) : Except String RepoPattern := do
  let bad (why : String) : Except String RepoPattern :=
    .error s!"invalid repository entry '{s}': {why}; expected 'owner/repo', 'owner/*', \
'!owner/repo' or '!owner/*'"
  let (exclude, body) := if s.startsWith "!" then (true, (s.drop 1).toString) else (false, s)
  match body.splitOn "/" with
  | [owner, name] =>
    if let some e := repoSegmentError? "owner" owner then return ← bad e
    if name == "*" then return { repo := { owner, name }, exclude }
    let bare := if name.toLower.endsWith ".git" then (name.dropEnd 4).toString else name
    if let some e := repoSegmentError? "repository name" bare then return ← bad e
    return { repo := { owner, name }, exclude }
  | _ => bad "it is not two names separated by one '/'"

/-- The entry as it is written: `owner/repo`, with a leading `!` for an exclusion. -/
def RepoPattern.toString (p : RepoPattern) : String :=
  (if p.exclude then "!" else "") ++ p.repo.toString

instance : ToString RepoPattern where
  toString := RepoPattern.toString

instance : ToJson RepoPattern where
  toJson p := Json.str p.toString

instance : FromJson RepoPattern where
  fromJson? j := do RepoPattern.parse (← FromJson.fromJson? (α := String) j)

/-- Whether `p` is an inclusion that covers `want`. An exclusion covers nothing here: alone, an
    entry cannot say whether a repository is admitted — `RepoPattern.admits` over the whole list
    does — but this is enough to ask whether any entry names it as one work may run against. -/
def RepoPattern.covers (p : RepoPattern) (want : Repository) : Bool :=
  !p.exclude && p.repo.covers want

/-- Whether the `repos` list `ps` admits `want`: some inclusion covers it and no exclusion does. -/
def RepoPattern.admits (ps : List RepoPattern) (want : Repository) : Bool :=
  ps.any (·.covers want) &&
    !ps.any (fun p => p.exclude && p.repo.covers want)

/-- What a `repos` list admits, as a refusal states it: the inclusions, then what is carved out of
    them — `acme/* except acme/secrets`. -/
def RepoPattern.describe (ps : List RepoPattern) : String :=
  let incl := ps.filter (!·.exclude) |>.map (·.repo.toString)
  let excl := ps.filter (·.exclude) |>.map (·.repo.toString)
  let base := if incl.isEmpty then "no repository" else ", ".intercalate incl
  if excl.isEmpty then base else s!"{base} except {", ".intercalate excl}"

instance : FromJson Repository where
  fromJson? j := do
    let s ← FromJson.fromJson? (α := String) j
    Repository.parse s |>.mapError id

/-- The repositories a task works on: the upstream it targets, and the fork it pushes to.

    The two halves are never separable. An agent holding a fork it can push to but no upstream to
    open the pull request against — or the reverse — is not a state anything downstream knows what
    to do with, so they travel as one value and a task either has the pair or has no repository at
    all. `Option RepoPair` is the only spelling of "no repository"; `parseRepoPair?` is how that is
    read out of a config. -/
structure RepoPair where
  upstream : Repository
  fork     : Repository
deriving BEq, Repr, Inhabited

/-- Read the `upstream`/`fork` pair out of the object `j`.

    Both keys or neither. Absent means the task is repository-independent: it runs in a scratch
    workspace with nothing checked out. That is worth saying explicitly rather than inferring from
    half a pair — reading a lone `upstream` as "no repository" would send a task that was written
    to open a pull request into an empty directory, and the failure would surface far from the key
    that caused it. -/
def parseRepoPair? (j : Json) : Except String (Option RepoPair) :=
  match j.getObjVal? "upstream", j.getObjVal? "fork" with
  | .error _, .error _ => .ok none
  | .ok u,    .ok f    => do
    let upstream ← FromJson.fromJson? (α := Repository) u
    let fork     ← FromJson.fromJson? (α := Repository) f
    return some { upstream, fork }
  | .ok _,    .error _ =>
    .error "'upstream' is set but 'fork' is not; a task names both repositories or neither"
  | .error _, .ok _    =>
    .error "'fork' is set but 'upstream' is not; a task names both repositories or neither"

/-- The `upstream`/`fork` JSON fields of a repository pair, and nothing at all when there is none
    — which is what `parseRepoPair?` reads back as a repository-independent task. -/
def repoPairFields (repo : Option RepoPair) : List (String × Json) :=
  match repo with
  | some p => [("upstream", ToJson.toJson p.upstream), ("fork", ToJson.toJson p.fork)]
  | none   => []

/-- How a task's repository is named in listings and logs. -/
def repoLabel (repo : Option RepoPair) : String :=
  match repo with
  | some p => p.fork.toString
  | none   => "(no repository)"

/-- Where a task's per-run logs live, relative to `<data>/logs`.

    A repository's own `owner/repo` — two path components — or one fixed name for every
    repository-independent task. That name carries no `/`, so it sits at a level no repository's
    log directory can reach and the two cannot collide. -/
def repoLogDir (repo : Option RepoPair) : String :=
  match repo with
  | some p => p.fork.toString
  | none   => "no-repository"

inductive TaskMode where
  | fork
  | pr
deriving Repr, Inhabited

instance : FromJson TaskMode where
  fromJson?
    | .str "fork" => .ok .fork
    | .str "pr" => .ok .pr
    | j => .error s!"expected \"fork\" or \"pr\", got {j}"

instance : ToJson TaskMode where
  toJson
    | .fork => "fork"
    | .pr => "pr"

/-- Read the deprecated `mode` field out of the object `j`.

    Absent reads as `fork` — grant nothing — which is what a task that writes neither `mode` nor
    `tools` has always got, and the only answer a repository-independent task could have. Present
    but unreadable is still an error: `"mode": "PR"` swallowed as `fork` would leave a task that
    was written to open a pull request holding no tools at all, and, because the deprecation
    warning only fires when the fallback grants something, nothing on the way would say so. -/
def parseTaskMode? (j : Json) : Except String TaskMode :=
  match j.getObjVal? "mode" with
  | .error _ => .ok .fork
  | .ok v    => FromJson.fromJson? v

/-- Controls which memory directories are made available to the agent.
    - `none`    – no memory directories
    - `global`  – global memory only (`<data>/memory/`)
    - `project` – per-project memory only (`<data>/memory/<project>/`)
    - `both`    – global and per-project memory (default) -/
inductive MemoryMode where
  | none
  | global
  | project
  | both
deriving Repr, Inhabited

instance : FromJson MemoryMode where
  fromJson?
    | .str "none"    => .ok .none
    | .str "global"  => .ok .global
    | .str "project" => .ok .project
    | .str "both"    => .ok .both
    | j => .error s!"expected \"none\", \"global\", \"project\", or \"both\", got {j}"

instance : ToJson MemoryMode where
  toJson
    | .none    => "none"
    | .global  => "global"
    | .project => "project"
    | .both    => "both"

/-- The set of types that tasks may use as input or output. -/
inductive ResultType where
  | string
  | int
  | nat
  | bool
  | list (t : ResultType)
  | unit
  | mapping (fields : List (String × ResultType))
  deriving Repr, BEq, Inhabited

/-- The Lean `Type` corresponding to a `ResultType`. -/
abbrev ResultType.Type : ResultType → Type
  | .string      => String
  | .unit        => Unit
  | .bool        => Bool
  | .nat         => Nat
  | .int         => Int
  | .list t      => List t.Type
  | .mapping _   => Json

instance (t : ResultType) : Inhabited t.Type :=
  match t with
  | .string    => ⟨""⟩
  | .unit      => ⟨()⟩
  | .bool      => ⟨false⟩
  | .nat       => ⟨0⟩
  | .int       => ⟨0⟩
  | .list _    => ⟨[]⟩
  | .mapping _ => ⟨.null⟩

private partial def resultTypeFromJson : Json → Except String ResultType
  | .str "string" => .ok .string
  | .str "int"    => .ok .int
  | .str "nat"    => .ok .nat
  | .str "bool"   => .ok .bool
  | .str "unit"   => .ok .unit
  | j =>
      match j.getObjVal? "list" |>.toOption with
      | some inner => resultTypeFromJson inner |>.map .list
      | none       =>
        match j.getObjVal? "mapping" |>.toOption with
        | some arr => do
            let pairs ← arr.getArr?
            let fields ← pairs.toList.mapM fun p => do
              let key ← p.getObjValAs? String "key"
              let typ ← resultTypeFromJson (← p.getObjVal? "type")
              return (key, typ)
            return .mapping fields
        | none => .error s!"expected ResultType, got {j.compress}"

instance : FromJson ResultType where
  fromJson? := resultTypeFromJson

private partial def resultTypeToJson : ResultType → Json
  | .string      => "string"
  | .int         => "int"
  | .nat         => "nat"
  | .bool        => "bool"
  | .unit        => "unit"
  | .list t      => Json.mkObj [("list", resultTypeToJson t)]
  | .mapping fs  =>
      let arr := fs.map fun (k, t) => Json.mkObj [("key", k), ("type", resultTypeToJson t)]
      Json.mkObj [("mapping", .arr arr.toArray)]

instance : ToJson ResultType where
  toJson := resultTypeToJson

/-- Human-readable description of a value of the given result type, for use in tool descriptions. -/
partial def ResultType.toDescription : ResultType → String
  | .string      => "a JSON string"
  | .int         => "a JSON integer (may be negative)"
  | .nat         => "a JSON non-negative integer"
  | .bool        => "a JSON boolean"
  | .unit        => "null"
  | .list t      => s!"a JSON array where each element is {t.toDescription}"
  | .mapping fs  =>
      let fields := fs.map fun (k, t) => "\"" ++ k ++ "\": " ++ t.toDescription
      "a JSON object with fields: {" ++ String.intercalate ", " fields ++ "}"

/-- JSON Schema describing values of the given result type. -/
partial def ResultType.toJsonSchema : ResultType → Json
  | .string     => Json.mkObj [("type", "string")]
  | .int        => Json.mkObj [("type", "integer")]
  | .nat        => Json.mkObj [("type", "integer")]
  | .bool       => Json.mkObj [("type", "boolean")]
  | .unit       => Json.mkObj [("type", "null")]
  | .list t     => Json.mkObj [("type", "array"), ("items", t.toJsonSchema)]
  | .mapping fs =>
      let props := Json.mkObj (fs.map fun (k, t) => (k, t.toJsonSchema))
      let req   := Json.arr (fs.map (fun (k, _) => Json.str k) |>.toArray)
      Json.mkObj [("type", "object"), ("properties", props), ("required", req)]

/-- Serialize a value of the Lean type corresponding to `t` into JSON. -/
partial def ResultType.valueToJson : (t : ResultType) → t.Type → Json
  | .string, s    => ToJson.toJson s
  | .int, i       => ToJson.toJson i
  | .nat, n       => ToJson.toJson n
  | .bool, b      => ToJson.toJson b
  | .unit, ()     => .null
  | .list t, l    => .arr (l.map (ResultType.valueToJson t) |>.toArray)
  | .mapping _, j => j

/-- Deserialize a JSON value into the Lean type corresponding to `t`. -/
partial def ResultType.valueFromJson : (t : ResultType) → Json → Except String t.Type
  | .string, j    => FromJson.fromJson? j
  | .int, j       => FromJson.fromJson? j
  | .nat, j       => FromJson.fromJson? j
  | .bool, j      => FromJson.fromJson? j
  | .unit, _      => .ok ()
  | .list t, j    => do
      let arr ← j.getArr?
      arr.toList.mapM (ResultType.valueFromJson t)
  | .mapping fs, j => do
      let _ ← j.getObj?
      for (key, t) in fs do
        let v ← j.getObjVal? key
        let _ ← ResultType.valueFromJson t v
      return j

/-- How a task picks among several configured authentication sources.

    Lives here rather than beside the usage monitor because it is a *config* value — tasks,
    queue entries and listener actions all carry one — and `Orchestra.Usage`, which consumes it,
    imports this module. -/
inductive AuthMode where
  /-- Use the sources in the order listed, falling through to the next when one is limited.
      The default: with a single source it is indistinguishable from having no modes at all. -/
  | ordered
  /-- Spread work across every source that is not limited, preferring the least-consumed. -/
  | distribute
deriving Repr, BEq, Inhabited

def AuthMode.toString : AuthMode → String
  | .ordered    => "ordered"
  | .distribute => "distribute"

def AuthMode.ofString? : String → Option AuthMode
  | "ordered"    => some .ordered
  | "distribute" => some .distribute
  | _            => none

instance : ToJson AuthMode where toJson m := Json.str m.toString
instance : FromJson AuthMode where
  fromJson?
    | .str s => match AuthMode.ofString? s with
      | some m => .ok m
      | none   => .error s!"expected \"ordered\" or \"distribute\", got \"{s}\""
    | j => .error s!"expected auth mode string, got {j}"

/-- The optional tools a configuration may grant a task or a spawn policy: the names `tools` takes
    beyond the always-available ones. The one list every grant is checked against. -/
def knownTools : List String := ["create_pr", "comment", "label_issue"]

/-- What a task may queue, and how much of it, through the `queue_task` MCP tool. Absent from a
    task's config means the task cannot queue anything: `queue_task` is not offered at all,
    rather than offered and always refused.

    Lives here rather than beside the tool for the same reason `AuthMode` does — tasks, queue
    entries and listener actions all carry one. `Orchestra.Spawn` holds the rules it
    states and the module doc that explains them.

    Every list is a *widening*: it says what the agent may name instead of inheriting the
    spawning task's own value. Empty — the default on every field — means it may name nothing,
    which still leaves it able to queue a copy of itself. -/
structure SpawnPolicy where
  /-- Backends a queued task may be put on. Empty: only the spawning task's own. -/
  backends      : List String := []
  /-- Models a queued task may be put on. Empty: only the spawning task's own.

      Not checked against the backend — orchestra does not hold a model list per backend, and a
      policy that named one would go stale on the vendor's schedule rather than the operator's.
      A model the backend does not know fails when the task runs, the same way it does when a
      task file names one. -/
  models        : List String := []
  /-- Tools a queued task may be granted, by the same names a task's `tools` uses. Empty:
      only the tools the spawning task itself holds.

      May exceed what the spawning task holds — see the module docs; that is the operator's call
      to make, and the reason it is written in a config file rather than derived. -/
  tools         : List String := []
  /-- Repositories a queued task may run against, as `owner/name` upstreams. Empty: only the
      spawning task's own repository (and nothing at all, for a repository-independent one).
      An entry `!owner/name` or `!owner/*` excludes what it covers, over any inclusion
      (`RepoPattern`).

      The fork is never named here. It is resolved when the task is queued, by the same rule
      every other dispatch path uses (`GitHub.resolveFork`): the target itself when the App can
      push to it, a fork in the default organisation otherwise. -/
  repos         : List RepoPattern := []
  /-- How many tasks one task may queue over its whole run. Counted over the queue rather than
      in memory, so a daemon restart mid-run cannot reset it.

      Defaults to 1. A queued task costs an agent run's worth of somebody's money, and the
      failure of a too-generous default is a queue full of work nobody asked for; the failure of
      a too-strict one is a refusal with the number in it, which the operator can raise. -/
  maxTasks      : Nat := 1
  /-- Ceiling on a queued task's budget in USD, and the budget it gets when the agent names none.

      Both halves matter: without the default, a policy capping the budget at 2.0 would still
      hand an unbudgeted task the daemon's own default of 4.0. -/
  maxBudget     : Option Float := none
  /-- Priority of the queued task. Operator-set: the agent has no say, since a priority is only
      meaningful relative to every other entry in the queue. -/
  priority      : Nat := 10
  /-- Whether the queued task's workspace is mounted read-only. Absent inherits the queueing
      task's own answer, which is what stops an empty policy from handing a read-only reviewer a
      read-write child — the one way "queue a copy of itself" could have granted more than the
      task had. Set it explicitly for the case the tool exists for: a read-only reviewer queueing
      a task that has to write. -/
  readOnly      : Option Bool := none
  /-- Images a queued task may be run in (`execution_image`). Empty: only the spawning task's
      own, which for most tasks is none — so the queued task runs wherever its repository and the
      operator's configuration put it.

      A list rather than a prefix, unlike `allowed_image_prefixes` for what a repository asks for:
      a task's image beats the operator's per-repository pin (`docs/kubernetes.md`), so naming one
      is the strongest thing a policy can let an agent or an API client say about where its work
      runs, and an operator granting it should be able to read off exactly what was granted. -/
  images        : List String := []
  /-- Nodes a queued task may be pinned to (`node`), by name — the `kubernetes.io/hostname` label
      every node carries, which is what the queued task's `node_selector` becomes. Empty: the
      request may name none, and the task runs wherever the configuration puts it. Not inherited
      either way: a task queued by a pinned one is not pinned unless it asks.

      For a cluster of several nodes whose owners are not interchangeable: a resident of one node's
      owner queueing work that must run there, on that node's accounts (`authSources`) or in an
      image only that node's containerd has. -/
  nodes         : List String := []
  /-- Authentication-source labels a queued task may name (`auth_sources`), as a queue entry's
      `authSources`: the accounts it runs on, tried in the backend's `default_auth_mode`. Empty:
      the request may name none, and the task gets the backend's default source, as today. Every
      label named must be listed; whether it exists in the backend's `auth_sources` is checked
      when the task runs, like an entry's. -/
  authSources   : List String := []
  /-- Whether a queued task must be pinned to one of `nodes`: a request that names no node is
      refused. Off by default, and then naming none is allowed — which is the point of having it:
      `nodes` alone only bounds what may be named, so a client could still leave the node out and
      run wherever the configuration puts it. With this on, an operator can confine a client to
      one node. -/
  requireNode   : Bool := false
  /-- Whether a queued task must name its accounts from `authSources`: a request that names none
      is refused, rather than run on the backend's default source. Off by default; the
      counterpart of `requireNode`, and set with it for a client that must run on one node's
      owner's accounts and nobody else's. -/
  requireAuthSources : Bool := false
deriving Repr, Inhabited

instance : ToJson SpawnPolicy where
  toJson p :=
    let f : List (String × Json) := []
    let f := if p.backends.isEmpty then f else f ++ [("backends", ToJson.toJson p.backends)]
    let f := if p.models.isEmpty   then f else f ++ [("models",   ToJson.toJson p.models)]
    let f := if p.tools.isEmpty    then f else f ++ [("tools",    ToJson.toJson p.tools)]
    let f := if p.repos.isEmpty    then f else f ++ [("repos",    ToJson.toJson p.repos)]
    let f := if p.images.isEmpty   then f else f ++ [("images",   ToJson.toJson p.images)]
    let f := if p.nodes.isEmpty    then f else f ++ [("nodes",    ToJson.toJson p.nodes)]
    let f := if p.authSources.isEmpty then f
      else f ++ [("auth_sources", ToJson.toJson p.authSources)]
    let f := if p.requireNode then f ++ [("require_node", Json.bool true)] else f
    let f := if p.requireAuthSources then f ++ [("require_auth_sources", Json.bool true)] else f
    let f := f ++ [("max_tasks", Json.num p.maxTasks)]
    let f := match p.maxBudget with
      | some b => f ++ [("max_budget", ToJson.toJson b)]
      | none   => f
    let f := if p.priority != 10 then f ++ [("priority", Json.num p.priority)] else f
    let f := match p.readOnly with
      | some b => f ++ [("read_only", Json.bool b)]
      | none   => f
    Json.mkObj f

instance : FromJson SpawnPolicy where
  fromJson? j := do
    -- Only a resident has folders to hand on; its block reads the key itself and takes it out
    -- before it comes here (`Identity.parseResidentSpec`).
    if (j.getObjVal? "additional_sandbox_paths").isOk then
      throw "'additional_sandbox_paths' may only be in the spawn_policy of a resident's block"
    -- Every list is read strictly. A `repos` entry misspelled as `"my-account orchestra"`, or a
    -- `backends` written as a bare string, would otherwise be swallowed as the empty list — and
    -- the empty list is not "no opinion" here, it is "the agent may name nothing", so the policy
    -- would quietly do the opposite of what it says while still parsing.
    let listOr (key : String) : Except String (List String) :=
      match j.getObjVal? key with
      | .error _ => .ok []
      | .ok v    => FromJson.fromJson? v
    let backends ← (← listOr "backends").mapM checkBackend
    let models   ← listOr "models"
    let tools    ← listOr "tools"
    checkNoProjectTools "the spawn policy" tools
    let images   ← listOr "images"
    let nodes    ← listOr "nodes"
    let authSources ← listOr "auth_sources"
    let repos ← match j.getObjVal? "repos" with
      | .error _ => pure []
      | .ok v    => (FromJson.fromJson? v : Except String (List RepoPattern))
    let maxTasks      := j.getObjValAs? Nat   "max_tasks"       |>.toOption |>.getD 1
    if (j.getObjVal? "allow_pre_claim").toOption.isSome then
      throw (projectsRemoved "'allow_pre_claim' from the spawn policy")
    let maxBudget     := j.getObjValAs? Float "max_budget"      |>.toOption
    let priority      := j.getObjValAs? Nat   "priority"        |>.toOption |>.getD 10
    let readOnly      := j.getObjValAs? Bool  "read_only"       |>.toOption
    -- Strictly, as the lists are: a `require_node: "yes"` read as false would let a client the
    -- operator meant to confine run anywhere, and still parse.
    let flag (key : String) : Except String Bool :=
      match j.getObjVal? key with
      | .error _ | .ok .null => .ok false
      | .ok (.bool b) => .ok b
      | .ok _ => .error s!"'{key}' must be true or false"
    let requireNode ← flag "require_node"
    let requireAuthSources ← flag "require_auth_sources"
    return { backends, models, tools, repos, maxTasks, maxBudget, priority,
             readOnly, images, nodes, authSources, requireNode, requireAuthSources }

/-- Read a `spawn_policy` out of the object `j`.

    Absent is fine — most tasks queue nothing. Present and unreadable is not: a policy that
    failed to parse would leave the tool switched off entirely, and "the agent never called it"
    looks exactly like "the agent could not see it". -/
def parseSpawnPolicy? (j : Json) : Except String (Option SpawnPolicy) :=
  match j.getObjVal? "spawn_policy" with
  | .error _  => .ok none
  -- An explicit `null` is how "not set" is serialised — by `Option`'s own `ToJson`, among
  -- others — so a document this module wrote has to read back as the policy-less task it was.
  | .ok .null => .ok none
  | .ok v     => (FromJson.fromJson? v : Except String SpawnPolicy).map some

/-- Whether `p` names only tools that exist, given the vocabulary the caller validates against
    (`knownTools`, the one list every tool grant is checked against). Taken as a parameter so a
    caller that is validating a narrower vocabulary can pass it. -/
def SpawnPolicy.validate (p : SpawnPolicy) (knownTools : List String) : Except String Unit := do
  let unknown := p.tools.filter (fun t => !knownTools.contains t)
  unless unknown.isEmpty do
    .error s!"spawn_policy names unknown tool(s) {String.intercalate ", " unknown}; \
the tools a queued task may be granted are {String.intercalate ", " knownTools}"
  for ref in p.images do
    if let some e := Exec.imageRefError? ref then
      .error s!"spawn_policy 'images': {e}"
  -- Exclusions only carve out of inclusions; a list of nothing else admits no repository, which
  -- is not what an empty list means ("only the spawning task's own") and not what was meant.
  if !p.repos.isEmpty && p.repos.all (·.exclude) then
    .error s!"spawn_policy 'repos' lists only exclusions ({", ".intercalate (p.repos.map (·.toString))}), \
which admits no repository; add what they are carved out of, such as 'owner/*'"
  if p.maxTasks == 0 then
    .error "spawn_policy 'max_tasks' is 0, which refuses every call; drop the whole \
'spawn_policy' block to take the tool away instead"
  -- Requiring a value from an empty list refuses every call, as `max_tasks = 0` does.
  if p.requireNode && p.nodes.isEmpty then
    .error "spawn_policy sets 'require_node' but lists no 'nodes', which refuses every call"
  if p.requireAuthSources && p.authSources.isEmpty then
    .error "spawn_policy sets 'require_auth_sources' but lists no 'auth_sources', which refuses \
every call"
  if let some b := p.maxBudget then
    if b ≤ 0.0 then
      .error "spawn_policy 'max_budget' must be greater than 0; a task budgeted at nothing \
cannot run"

/-! ## A task's kleis source (`Orchestra.Kleis`, `docs/kleis.md`) -/

/-- Why `name` cannot be a kleis spec name, or `none` when it can. A spec is a file in kleis's
    `config/specs/`, so its name is held to what such a file name can be: letters, digits, `-`,
    `_` and `.`, not starting with a dot. Checked here rather than left to kleis so that a typo in
    a task file is reported when the file is read, not after its task has been dispatched. -/
def kleisSpecNameError? (name : String) : Option String :=
  if name.isEmpty then some "a spec name is empty"
  else if name.startsWith "." then some s!"'{name}' is not a spec name (it starts with a dot)"
  else if name.all (fun c => c.isAlphanum || c == '-' || c == '_' || c == '.') then none
  else some s!"'{name}' is not a spec name (letters, digits, '-', '_' and '.' only)"

/-- The secret a `{{key}}` reference names, or `none` when `ref` is not exactly one reference. -/
def secretRefKey? (ref : String) : Option String :=
  if ref.startsWith "{{" && ref.endsWith "}}" && ref.length > 4 then
    let key := ((ref.drop 2).dropEnd 2).toString
    if key.all (fun c => c.isAlphanum || c == '-' || c == '_' || c == '.') then some key else none
  else none

/-- Why `ref` cannot be a task's `kleis_token`, or `none` when it can.

    A task names its token as a `{{secret}}` reference, never as the token itself: a task is kept
    in the queue and the task store, which are listed over the API and shown on the dashboard, and
    a bearer token written there is held by everyone who can read them. The reference is resolved
    from `secrets.json` at launch (`Kleis.resolveTokenRef`), .
    -/
def kleisTokenRefError? (ref : String) : Option String :=
  match secretRefKey? ref with
  | some _ => none
  | none => some ("kleis_token must be a reference to a secret in secrets.json, such as " ++
      "\"{{my_token}}\", never the token itself")

/-- Read an optional list of narrowings (`kleis_narrow`) out of `j`, strictly: present and not a
    list of strings is an error, since a narrowing silently dropped is access somebody believes
    was taken away. -/
def parseKleisNarrow? (j : Json) (what : String := "kleis_narrow") : Except String (List String) :=
  match j.getObjVal? "kleis_narrow" with
  | .error _ => .ok []
  | .ok .null => .ok []
  | .ok v => match (FromJson.fromJson? v : Except String (List String)) with
    | .ok ns =>
      if ns.any (·.trimAscii.isEmpty) then .error s!"{what}: a narrowing is empty"
      else .ok ns
    | .error _ => .error s!"{what} must be a list of strings, such as [\"mail: only read\"]"

/-- Read an optional `kleis_spec` out of `j`, strictly: a misspelt or mistyped spec read as
    absent would run the task under whatever the next level names instead. -/
def parseKleisSpec? (j : Json) (what : String := "kleis_spec") : Except String (Option String) :=
  match j.getObjVal? "kleis_spec" with
  | .error _ => .ok none
  | .ok .null => .ok none
  | .ok (.str s) => match kleisSpecNameError? s with
    | some e => .error s!"{what}: {e}"
    | none => .ok (some s)
  | .ok _ => .error s!"{what} must be a string naming a kleis spec"

/-- Read an optional task-level `kleis_token` reference out of `j`, strictly. -/
def parseKleisTokenRef? (j : Json) : Except String (Option String) :=
  match j.getObjVal? "kleis_token" with
  | .error _ => .ok none
  | .ok .null => .ok none
  | .ok (.str s) => match kleisTokenRefError? s with
    | some e => .error e
    | none => .ok (some s)
  | .ok _ => .error "kleis_token must be a string: a reference to a secret, such as \"{{my_token}}\""

/-! ## The image a task runs in (`docs/kubernetes.md`) -/

/-- Read an optional `execution_image` out of `j`, strictly: present and not a usable image
    reference is an error, since an image read as absent would run the task without the tools it
    was configured to have, and fail somewhere in the middle of its run for a reason nothing in
    the log points at. `key` is the spelling — a workflow step says `execution-image`. -/
def parseExecutionImage? (j : Json) (what : String := "execution_image")
    (key : String := "execution_image") : Except String (Option String) :=
  match j.getObjVal? key with
  | .error _ => .ok none
  | .ok .null => .ok none
  | .ok (.str s) => match Exec.imageRefError? s with
    | some e => .error s!"{what}: {e}"
    | none => .ok (some s)
  | .ok _ => .error s!"{what} must be a string naming an image, such as \
\"ghcr.io/acme/reviewer:1.4\""

/-! ## The resources a task's pod asks for (`docs/kubernetes.md`) -/

/-- `j` as a task's `resources`, if it is one: an object, kept verbatim, or none. The one rule
    everything that reads an override back — a queue entry's JSON and its row — applies, so the
    two cannot come to disagree about what they keep. -/
def taskResourcesObject? (j : Json) : Option Json :=
  match j with
  | .obj _ => some j
  | _ => none

/-- Read an optional `resources` out of `j`: a Kubernetes container `resources` object, kept
    verbatim. Only its shape is checked here — an object — since the cluster is the authority on
    what goes inside it, and refuses a malformed quantity with its own message when the pod is
    created. Strict about the shape for the reason the image is: an override read as absent runs
    the task with the configured default, which is what it was written to get away from, and the
    task then dies of memory somewhere in the middle of its run. -/
def parseTaskResources? (j : Json) (what : String := "resources") :
    Except String (Option Json) :=
  match j.getObjVal? "resources" with
  | .error _ | .ok .null => .ok none
  | .ok v@(.obj _) => .ok (some v)
  | .ok _ => .error s!"{what} must be an object of Kubernetes container resources, such as \
{"{"}\"requests\": {"{"}\"cpu\": \"2\", \"memory\": \"8Gi\"}, \"limits\": {"{"}\"memory\": \"28Gi\"}}"

/-! ## The node a task's pod is placed on (`docs/kubernetes.md`) -/

/-- `j` as a task's `node_selector`, if it is one: an object, kept verbatim, or none. The rule a
    queue entry's JSON and its row apply when they read an override back, as
    `taskResourcesObject?` is for `resources`; lenient about what is inside, since orchestra wrote
    it, and the API server judges it when the pod is created. -/
def taskNodeSelectorObject? (j : Json) : Option Json :=
  match j with
  | .obj _ => some j
  | _ => none

/-- The example every refusal of a `node_selector` gives. -/
private def nodeSelectorExample : String :=
  "{\"kubernetes.io/hostname\": \"node-a\"}"

/-- `v` as a task's `node_selector`, or why it is not one: an object whose values are all strings,
    which is what a pod's `nodeSelector` is — labels to match, by name. Stricter than
    `parseTaskResources?` about what is inside, because here the inside is simple enough to judge,
    and a selector the API server refuses fails the task only once its credentials are minted. -/
def taskNodeSelector? (v : Json) (what : String := "node_selector") : Except String Json :=
  match v with
  | .obj kvs =>
    if kvs.toArray.all (fun (_, x) => x matches .str _) then .ok v
    else .error s!"{what} must map node labels to strings, such as {nodeSelectorExample}"
  | _ => .error s!"{what} must be an object of node labels, such as {nodeSelectorExample}"

/-- Read an optional `node_selector` out of `j`: the labels a node must carry for the task's pod to
    be placed on it, in place of the configured `execution.options.node_selector`. Strict, for the
    reason `resources` is: a pin read as absent runs the task on whichever node the scheduler likes
    — the one whose containerd has no copy of its image, or whose owner's accounts it must not
    use. -/
def parseTaskNodeSelector? (j : Json) (what : String := "node_selector") :
    Except String (Option Json) :=
  match j.getObjVal? "node_selector" with
  | .error _ | .ok .null => .ok none
  | .ok v => some <$> taskNodeSelector? v what

/-- The `nodeSelector` that pins a pod to the node called `name`: its `kubernetes.io/hostname`
    label, which the kubelet sets on every node to the node's name. What `--node` and a queue
    request's `node` mean. -/
def hostnameSelector (name : String) : Json :=
  Json.mkObj [("kubernetes.io/hostname", .str name)]

/-- The node selector `orchestra queue add` was asked for on its command line, if any: either
    `--node-selector`, a JSON object as a task file would hold it, or `--node <name>`, shorthand
    for the one label every node carries, `{"kubernetes.io/hostname": "<name>"}`. Both at once is
    refused rather than one quietly winning: they say the same thing, and a command line that says
    it twice probably says two different things. -/
def nodeSelectorFromFlags (selector? node? : Option String) :
    Except String (Option Json) :=
  match selector?, node? with
  | some _, some _ => .error "give either --node or --node-selector, not both"
  | none, none => .ok none
  | none, some n =>
    if n.trimAscii.isEmpty then .error "--node needs the name of a node"
    else .ok (some (hostnameSelector n.trimAscii.toString))
  | some s, none => do
    let v ← (Json.parse s).mapError (s!"--node-selector is not JSON: {·}")
    some <$> taskNodeSelector? v "--node-selector"

/-! ## The commit a task's workspace is checked out at (`Repo.prepareCheckout`) -/

/-- Where a task's checkout should stand, when the default branch is the wrong place: a review of a
    pull request's head, a task that is scored against a past commit and must not see what came
    after it.

    The daemon fetches and checks it out before the sandbox exists, with its own token, because a
    read-only checkout is exactly the one whose agent cannot do it itself. -/
structure CheckoutSpec where
  /-- The commit, as a full 40- or 64-hex object name, lower case. A full name rather than a
      branch or an abbreviation because it is the only spelling that cannot come to mean another
      commit between the time a task is queued and the time it runs. -/
  commit   : String
  /-- The upstream ref to fetch it from — `refs/pull/<n>/head` or `refs/heads/<branch>` — and that
      it must be reachable from. Without one the commit must be reachable from one of the
      upstream's branches as fetched when the task starts. -/
  fetchRef : Option String := none
  /-- Leave the checkout with no other refs and no reflog, in a repository of its own holding only
      the objects reachable from `commit`, so nothing that came after it is there to be found. -/
  isolate  : Bool := false
deriving Repr, Inhabited, BEq

instance : ToJson CheckoutSpec where
  toJson c := Json.mkObj <|
    [("commit", Json.str c.commit)]
    ++ (match c.fetchRef with | some r => [("fetch_ref", Json.str r)] | none => [])
    ++ (if c.isolate then [("isolate", Json.bool true)] else [])

/-- Why `sha` cannot be a checkout's `commit`, or `none` when it can: 40 hex digits (SHA-1) or 64
    (SHA-256), lower case. -/
def commitNameError? (sha : String) : Option String :=
  if (sha.length == 40 || sha.length == 64) && sha.all (fun c => c.isDigit || ('a' ≤ c && c ≤ 'f'))
  then none
  else some s!"'{sha}' is not a full commit name (40 or 64 lower-case hex digits)"

/-- Why `ref` cannot be a checkout's `fetch_ref`, or `none` when it can.

    Only `refs/pull/<n>/head`, `refs/pull/<n>/merge` and `refs/heads/<branch>`: the refs a commit
    of the task's *own upstream* is found under, which is all a checkout is for. Nothing else is
    fetched — not a tag that can be moved, not `refs/remotes/…` or a local ref, which would name
    something on this machine rather than on the upstream — and the branch name is held to what
    `git check-ref-format` accepts, so it reaches `git fetch` as a ref and never as an option. -/
def fetchRefError? (ref : String) : Option String :=
  let bad := some s!"'{ref}' is not a ref a checkout may fetch: refs/pull/<number>/head, \
refs/pull/<number>/merge or refs/heads/<branch>"
  if ref.startsWith "refs/pull/" then
    match (ref.drop 10).toString.splitOn "/" with
    | [n, kind] =>
      if !n.isEmpty && n.all Char.isDigit && (kind == "head" || kind == "merge") then none else bad
    | _ => bad
  else if ref.startsWith "refs/heads/" then
    let branch := (ref.drop 11).toString
    let parts := branch.splitOn "/"
    let okChar (c : Char) : Bool :=
      c.isAlphanum || c == '-' || c == '_' || c == '.' || c == '/' || c == '+'
    if branch.isEmpty || !branch.all okChar || (branch.splitOn "..").length > 1
        || branch.endsWith ".lock" || branch.endsWith "/" || branch.endsWith "."
        || parts.any (fun p => p.isEmpty || p.startsWith ".") then bad
    else none
  else bad

/-- Read an optional `checkout` out of `j`, strictly: a checkout read as absent runs the task on the
    default branch, which for a review is the wrong code and for a scored task is the answer. -/
def parseCheckout? (j : Json) (what : String := "checkout") :
    Except String (Option CheckoutSpec) :=
  match j.getObjVal? "checkout" with
  | .error _ | .ok .null => .ok none
  | .ok v => do
    let .obj kvs := v | .error s!"{what} must be an object such as \
{"{"}\"commit\": \"<sha>\", \"fetch_ref\": \"refs/pull/7/head\"}"
    let unknown := kvs.toList.map (·.1) |>.filter (!["commit", "fetch_ref", "isolate"].contains ·)
    unless unknown.isEmpty do
      .error s!"{what}: unknown field(s) {String.intercalate ", " unknown}; a checkout carries \
commit, fetch_ref and isolate"
    let commit ← match v.getObjVal? "commit" with
      | .ok (.str s) => match commitNameError? s with
        | some e => .error s!"{what}: {e}"
        | none => pure s
      | .ok _ => .error s!"{what}: 'commit' must be a string"
      | .error _ => .error s!"{what} has no 'commit'"
    let fetchRef ← match v.getObjVal? "fetch_ref" with
      | .error _ | .ok .null => pure none
      | .ok (.str s) => match fetchRefError? s with
        | some e => .error s!"{what}: {e}"
        | none => pure (some s)
      | .ok _ => .error s!"{what}: 'fetch_ref' must be a string"
    let isolate ← match v.getObjVal? "isolate" with
      | .error _ | .ok .null => pure false
      | .ok (.bool b) => pure b
      | .ok _ => .error s!"{what}: 'isolate' must be true or false"
    return some { commit, fetchRef, isolate }

instance : FromJson CheckoutSpec where
  fromJson? j := do
    match ← parseCheckout? (Json.mkObj [("checkout", j)]) with
    | some c => pure c
    | none => throw "a checkout is an object with a 'commit'"

/-- `Json` has no `Repr` of its own, and `IOTask` derives one; the compressed document is what a
    reader of a printed task wants to see (as for `ExecutionConfig.options`). -/
local instance : Repr Json where
  reprPrec j _ := Std.Format.text j.compress

/-- What a task may spend, in USD, when nothing set its `budget`. -/
def defaultTaskBudgetUsd : Float := 4.0

/-- A typed task with phantom input type `i` and output type `o`. -/
structure IOTask (i o : ResultType) where
  /-- The repositories this task works on, or `none` for a **repository-independent** task.

      Such a task runs in the sandbox like any other, but with nothing checked out: instead of a
      clone slot it gets an empty scratch workspace, and the tools that name a repository —
      `create_pr`, `merge_pr`, `label_issue`, `comment`, `get_pr_comments` — are withheld. It is
      the shape meta-work takes: maintenance that belongs to no single repository, where cloning one repository would mean
      picking an arbitrary one of the several the task is about.

      Withholding those tools is a guardrail, not an isolation boundary. Where the config names an
      installation the task still holds a GitHub App token in its sandbox, and a task granted
      `merge_pr` can still merge a pull request by number. What it cannot do is act on a repository *this task* named,
      because it named none. -/
  repo : Option RepoPair
  /-- Legacy mode field (deprecated). Use `tools` instead.
      If `tools` is absent, this field is used to derive the allowed tools:
      - `fork` → no tools
      - `pr`   → `["create_pr"]` -/
  mode : TaskMode := .fork
  prompt : String
  /-- Condition the run is held to: the agent must not stop before it holds, and a second model
      call — not the agent itself — decides whether it does.

      Deliberately not derived from `prompt`. The prompt may carry a whole thread of
      context, which is the wrong thing to judge "is this done?" against. Backends with no goal mechanism ignore it (see
      `AgentDef.goalArgs`). -/
  goal : Option String := none
  agent : Option String := none
  systemPrompt : Option String := none
  prependPrompt : Option String := none
  /-- Agent backend to use: "claude" (default), "vibe", "pi" or "agy". -/
  backend : Option String := none
  /-- Model override passed to the agent (e.g. "sonnet", "devstral-small"). -/
  model : Option String := none
  /-- Maximum spend in USD. Defaults to 4.0 if not set. -/
  budget : Option Float := none
  /-- Which memory directories to make available to the agent. Defaults to `both`. -/
  memory : MemoryMode := .both
  /-- The identity this task is performed under, by name (`Orchestra.Identity`). `none` — the
      default — runs the task as the instance itself: and no memory
      beyond the shared ones `memory` selects.

      Naming one that is not configured fails the task rather than falling back to `none`: the
      fallback would run the work as the wrong actor, into the wrong memory, and look like it had
      worked. Held as a name rather than a resolved record because a queue entry carrying one
      may sit pending for hours, and the record it names is configuration that can change in the
      meantime — the run should get the identity as it stands when it starts. -/
  identity : Option String := none
  /-- The token this task's kleis token is derived from, as a `{{secret}}` reference — the first
      source `Kleis.choose` consults. Held as the reference, never resolved, for the reason
      `kleisTokenRefError?` gives; resolved from `secrets.json` at launch. -/
  kleisToken : Option String := none
  /-- The kleis spec this task's token is derived from, when the task names one itself. -/
  kleisSpec : Option String := none
  /-- The spec of the listener action that queued this task: consulted after the task's own
      source and its identity's (`Kleis.choose`), so a task run under an identity keeps that
      identity's access whatever action queued it. Written when the entry is built, since the
      action is not at hand at launch. -/
  kleisRoleSpec : Option String := none
  /-- Narrowings of this task's kleis token (`mail: only read`), accumulated from every level
      that set one — the task's own, its listener action's, the task that queued it
      — and, at launch, its identity's. Each is applied, so the result is their intersection. -/
  kleisNarrow : List String := []
  /-- Label of the authentication source to use for this task.
      Must match a label in the agent's `auth_sources` config. -/
  authSource : Option String := none
  /-- Candidate authentication sources, tried according to `authMode`.

      Takes precedence over `authSource`. Resolution to one label is deferred until the task is
      about to launch, not fixed when it is queued: an entry can wait hours for a slot, and the
      source that was free when it was created may be exhausted by the time it runs. -/
  authSources : List String := []
  /-- How to choose among the candidates. Ignored when fewer than two are in play.

      `none` means the task did not say. With no `authSources` of its own, the task takes the
      backend's pool and the backend's `default_auth_mode` decides — the only way a pooled default
      gets walked in the mode it was configured with, so absent is not the same as `ordered`, and
      the two must stay distinguishable. With `authSources` of its own and no mode, the list is
      walked `ordered`, in the order written (`Usage.resolutionFor`). The paths that can name
      candidates but have no field for a mode — `queue_task` and API clients — write the
      backend's `default_auth_mode` here explicitly instead
      (`ResolvedSpawn.withDefaultAuthMode`). -/
  authMode : Option AuthMode := none
  /-- Optional tools to enable beyond the always-available ones (health, refresh_token,
      get_pr_comments): `"create_pr"`, `"merge_pr"`, `"label_issue"`, `"comment"`,
      `"create_repository"`.
      When absent, the allowed tools are derived from `mode` for backwards compatibility. -/
  tools : Option (List String) := none
  /-- If true, the project folder is mounted read-only in the sandbox.
      Useful for tasks that should only read the codebase (e.g. review tasks). -/
  readOnly : Bool := false
  /-- Optional series name for grouping tasks in a sequence. -/
  series : Option String := none
  /-- Priority of this task. Natural number; higher = more important.
      Defaults to 10 if not set. -/
  priority : Nat := 10
  /-- Issue or PR number this task was launched from.
      When set, enables the `comment` tool to post to that issue/PR. -/
  issueNumber : Option Nat := none
  /-- Labels to automatically apply to every pull request created by `create_pr` during this task.
      Labels that do not exist on the target repository are created automatically. -/
  prLabels : List String := []
  /-- Labels to add to the issue or PR when using the `triage` backend. -/
  triageAddLabels : List String := []
  /-- Labels to remove from the issue or PR when using the `triage` backend. -/
  triageRemoveLabels : List String := []
  /-- What this task may put on the queue itself (`Orchestra.Spawn`). `none` — the default —
      means it may queue nothing, and the `queue_task` tool is not offered to it.

      Never set on a task that was itself queued by that tool: see `Orchestra.Spawn` for why the
      fan-out is bounded by a rule rather than by a depth counter. -/
  spawnPolicy : Option SpawnPolicy := none
  /-- The image this task runs in, on a backend that runs tasks in images (`kubernetes`).

      A property of the *task*, where the image a repository asks for is a property of the
      repository: what kind of work this is — a review that drives a review platform's CLI, a
      release that needs signing tools — decides what has to be installed as much as the
      repository does, and it does not change with the repository. So it beats both the operator's
      per-repository pin, unless that pin is `absolute`, and the repository's own
      `.orchestra/config.json` (`Kubernetes.imageFor`, and `docs/kubernetes.md` for the whole
      order). A backend that runs tasks on this machine
      cannot change images; it says so once and runs the task as usual (`Exec.SessionSpec`).

      Set by whatever describes the task: a task file, a listener action, a workflow step.
      An agent's `queue_task` and an API client's request may name one only from their policy's
      `images` (`Orchestra.Spawn`). -/
  executionImage : Option String := none
  /-- The commit the task's workspace is checked out at, instead of the default branch
      (`CheckoutSpec`, `Repo.prepareCheckout`). Set by a task file, a queue entry, `queue_task` and
      an API client's request; meaningless, and refused, for a task with no repository. -/
  checkout : Option CheckoutSpec := none
  /-- The container `resources` of this task's pod, on a backend that runs tasks in pods
      (`kubernetes`), in place of the configured `execution.options.resources`: for the task
      whose build needs more memory than the default gives, or less of the cluster than it
      reserves. The whole object replaces the default; the two are never merged.

      Set by a task file, and carried on its queue entry through retries, restart resumes and
      continuations (`Queue.carriedForContinuation`). Not something an agent's `queue_task` or an
      API client can ask for. Besides a task file, only what can reach the daemon's control socket
      can set it — its `add_task` takes a whole queue entry — which is operator-only once that
      socket is authenticated (PR #224). -/
  resources : Option Json := none
  /-- The `nodeSelector` of this task's pod, on a backend that runs tasks in pods (`kubernetes`),
      in place of the configured `execution.options.node_selector`: for the task that has to run
      on one particular node of a cluster of several — because the Claude accounts it uses belong
      to that node's owner, or because its image is only in that node's containerd. The whole
      object replaces the configured one; the two are never merged.

      Set by a task file or `orchestra queue add --node`/`--node-selector`, and carried on its
      queue entry as `resources` is, through retries, restart resumes and continuations. An
      agent's `queue_task` and an API client may ask only for a node by name (`node`, which
      becomes `hostnameSelector`), and only one their policy lists in `nodes` (`require_node` can
      make naming one mandatory); never an arbitrary selector, for the reason they cannot ask for
      `resources`: where work runs is the operator's decision, and a list of node names is what
      the operator can read off and grant. -/
  nodeSelector : Option Json := none
  /-- The API client that queued this task (`Queue.QueueEntry.apiClient`), carried from its queue
      entry. Never read from a task file. What it is used for: a task's upstream is fetched with the
      PAT (rather than anonymously, or with the fork's App installation token) only when the
      operator named that repository for it, and a client's `queue_policy.repos` is one place the
      operator does (`TaskRunner.TaskGitHubAuth.patVouchedFor`). -/
  apiClient : Option String := none
  /-- Who queued this task with `queue_task` (`Queue.QueueEntry.spawnedBy`), carried from its queue
      entry. Never read from a task file. Says whose task it is (`ResidentFolders.residentOf`). -/
  spawnedBy : Option String := none
deriving Repr, Inhabited

/-- The kind of authentication for an agent backend. -/
inductive AuthKind where
  /-- An OAuth token. -/
  | oauthToken (token : String)
  /-- An API key with an optional base URL. -/
  | apiKey (key : String) (baseUrl : Option String := none)
  /-- A Google sign-in that agy keeps in `vault`, a home directory only the daemon reads: agy's own
      state, signed in once there by the operator. Each run gets a short-lived access token
      from it and never the sign-in itself (`AgyVault`). agy's only. `agyBinary` is the `agy` the
      daemon runs in the vault (`agy_binary`); `~/.local/bin/agy` when unset
      (`AgyVault.resolveAgy`). -/
  | googleSignin (vault : String) (agyBinary : Option String := none)
deriving Repr, Inhabited

instance : FromJson AuthKind where
  fromJson? j := do
    -- Determine the kind from the fields present in the JSON object
    if let .ok token := j.getObjValAs? String "oauth_token" then
      return .oauthToken token
    if let .ok key := j.getObjValAs? String "api_key" then
      let baseUrl := j.getObjValAs? String "base_url" |>.toOption
      return .apiKey key baseUrl
    if let .ok vault := j.getObjValAs? String "google_signin" then
      if !(System.FilePath.mk vault).isAbsolute then
        .error s!"google_signin must be an absolute path (the vault directory), got {vault}"
      let agyBinary := j.getObjValAs? String "agy_binary" |>.toOption
      if let some b := agyBinary then
        if !(System.FilePath.mk b).isAbsolute then
          .error s!"agy_binary must be an absolute path, got {b}"
      return .googleSignin vault agyBinary
    .error "expected \"oauth_token\", \"api_key\" or \"google_signin\" field"

instance : ToJson AuthKind where
  toJson
    | .oauthToken token => Json.mkObj [("oauth_token", token)]
    | .apiKey key baseUrl =>
      let fields : List (String × Json) := [("api_key", key)]
      let fields := match baseUrl with
        | some url => fields ++ [("base_url", Json.str url)]
        | none => fields
      Json.mkObj fields
    | .googleSignin vault agyBinary =>
      Json.mkObj ([("google_signin", Json.str vault)] ++
        (agyBinary.map fun b => [("agy_binary", Json.str b)]).getD [])

/-- A single authentication source for an agent backend. -/
structure AuthSource where
  /-- Unique label identifying this source within its agent backend. -/
  label : String
  /-- The authentication kind and its credentials. -/
  kind  : AuthKind
deriving Repr, Inhabited

instance : FromJson AuthSource where
  fromJson? j := do
    let label ← j.getObjValAs? String "label"
    let kind ← @FromJson.fromJson? AuthKind _ j
    return { label, kind }

/-- Authentication source configuration for one agent backend. -/
structure AgentAuthConfig where
  /-- Backend name (e.g., `"claude"`, `"vibe"`). -/
  name : String
  /-- Available authentication sources for this backend. Labels must be unique. -/
  authSources : Array AuthSource := #[]
  /-- The sources a task that names none of its own runs on.

      Written as a single label to pin one account, or as a list to pool several. A pool is what
      lets accounts be kept level without every listener and workflow step naming them
      itself — which matters because a dispatch path can have no field to name them in:
      a concert step's YAML has nowhere to write them. Such a task arrives here with nothing named and take the pool.

      Empty means "not configured": with exactly one source configured that source is used
      anyway, and with several the task is asked to name one. -/
  defaultAuthSources : List String := []
  /-- How to choose among `defaultAuthSources` when it holds more than one.
      Ignored when it holds zero or one, which is every config that predates the pool. -/
  defaultAuthMode : AuthMode := .ordered
  /-- Additional TCP ports the agent is allowed to connect to inside the sandbox.
      Appended to the ports the agent backend already opens (MCP server port + 443). -/
  extraPorts : Array Nat := #[]
  /-- Whether to proactively poll subscription usage for this backend's OAuth sources.

      Polling is no longer free: the numbers ride on the rate-limit headers of an inference call,
      so each poll spends a real `max_tokens: 1` request (a `setup-token` cannot reach the metadata
      endpoint). Set `false` to stop the automatic polls — the daemon and claim-time selection —
      and rely on observed hits (`markLimited`) instead. `orchestra usage --refresh` still forces a
      one-off poll. Defaults to `true`, preserving prior behaviour. -/
  pollUsage : Bool := true
  /-- How the model's thinking is shown in the agent's trace (`AgentDef.thinkingDisplayArgs`).
      For claude, `"summarized"` puts a summary of each thinking block into the trace; left
      unset, the CLI's own default applies, which headless is to send thinking empty.

      Off unless set because the flag behind it is recent: a CLI older than it refuses to start.
      Set it once every machine that runs this backend has a CLI that knows the flag. -/
  thinkingDisplay : Option String := none
deriving Repr, Inhabited

instance : FromJson AgentAuthConfig where
  fromJson? j := do
    let name             ← j.getObjValAs? String "name"
    let authSources       := j.getObjValAs? (Array AuthSource) "auth_sources" |>.toOption |>.getD #[]
    -- Only agy can use a Google sign-in; any other backend would run with no credential at all.
    if name != "agy" && authSources.any (·.kind matches .googleSignin _ _) then
      throw s!"google_signin sources are agy's only, not {name}'s"
    -- One key, two spellings: a bare string is the pre-pool syntax and still pins, a list pools.
    -- Kept as one key so there is no second field to disagree with the first about what the
    -- default is.
    --
    -- Absent is fine; present-and-unreadable is not. Both of these decide which account real
    -- work runs on, and the failure is silent in the direction that hurts: a swallowed
    -- `"distributed"` leaves the pool walking in `ordered`, i.e. pinned to its first member —
    -- exactly what the pool was configured to stop — with nothing in the logs to say so.
    let defaultAuthSources ← match j.getObjVal? "default_auth_source" with
      | .error _ => pure []
      | .ok v    => match (FromJson.fromJson? v : Except String String) with
        | .ok s    => pure [s]
        | .error _ => match (FromJson.fromJson? v : Except String (List String)) with
          | .ok ls   => pure ls
          | .error _ => throw s!"default_auth_source must be a label or a list of labels, got {v}"
    let defaultAuthMode ← match j.getObjVal? "default_auth_mode" with
      | .error _ => pure AuthMode.ordered
      | .ok v    => (FromJson.fromJson? v : Except String AuthMode)
    let extraPorts        := j.getObjValAs? (Array Nat) "extra_ports" |>.toOption |>.getD #[]
    let pollUsage         := j.getObjValAs? Bool "poll_usage" |>.toOption |>.getD true
    -- Strict, like the defaults above: a value the CLI would reject is better refused here, at
    -- load, than by every run at spawn.
    let thinkingDisplay ← match j.getObjVal? "thinking_display" with
      | .error _ | .ok .null => pure none
      | .ok (.str d) =>
        if ["summarized", "omitted", "highlights"].contains d then pure (some d)
        else throw s!"thinking_display must be summarized, omitted or highlights, got {d}"
      | .ok v => throw s!"thinking_display must be a string, got {v}"
    return { name, authSources, defaultAuthSources, defaultAuthMode, extraPorts, pollUsage,
             thinkingDisplay }

structure Task where
  /-- The input type of this task. -/
  i : ResultType
  /-- The output type of this task. -/
  o : ResultType
  /-- The task configuration. -/
  ioTask : IOTask i o
deriving Repr, Inhabited

instance : FromJson Task where
  fromJson? j := do
    checkNoProjectFields "a task file" j
    let i          := j.getObjValAs? ResultType "input_type"  |>.toOption |>.getD .unit
    let o          := j.getObjValAs? ResultType "output_type" |>.toOption |>.getD .unit
    let repo       ← parseRepoPair? j
    let mode       ← parseTaskMode? j
    let prompt     ← j.getObjValAs? String "prompt"
    let goal       := j.getObjValAs? String "goal"           |>.toOption
    let agent      := j.getObjValAs? String "agent"          |>.toOption
    let systemPrompt := j.getObjValAs? String "system_prompt" |>.toOption
    let prependPrompt := j.getObjValAs? String "prepend_prompt" |>.toOption
    let backend    ← checkBackend? (j.getObjValAs? String "backend" |>.toOption)
    let model      := j.getObjValAs? String "model"          |>.toOption
    let budget     := j.getObjValAs? Float "budget"          |>.toOption
    let memory     := j.getObjValAs? MemoryMode "memory"     |>.toOption |>.getD .both
    let identity   := j.getObjValAs? String "identity"       |>.toOption
    let authSource := j.getObjValAs? String "auth_source"    |>.toOption
    let authSources := j.getObjValAs? (List String) "auth_sources" |>.toOption |>.getD []
    let authMode   := j.getObjValAs? AuthMode "auth_mode"    |>.toOption
    let tools      := j.getObjValAs? (List String) "tools"   |>.toOption
    if let some ts := tools then checkNoProjectTools "'tools'" ts
    let readOnly   := j.getObjValAs? Bool "read_only"        |>.toOption |>.getD false
    let series      := j.getObjValAs? String "series"          |>.toOption
    let priority    := j.getObjValAs? Nat "priority"           |>.toOption |>.getD 10
    let issueNumber := j.getObjValAs? Nat "issue_number" |>.toOption
    let prLabels          := j.getObjValAs? (List String) "pr_labels"           |>.toOption |>.getD []
    let triageAddLabels    := j.getObjValAs? (List String) "triage_add_labels"    |>.toOption |>.getD []
    let triageRemoveLabels := j.getObjValAs? (List String) "triage_remove_labels" |>.toOption |>.getD []
    -- Strict, unlike the fields above: a policy that fails to parse leaves the task unable to
    -- queue anything, and nothing on the way says the field was why.
    let spawnPolicy ← parseSpawnPolicy? j
    -- Strict, like the spawn policy: each of these decides what the task's token reaches.
    let kleisToken ← parseKleisTokenRef? j
    let kleisSpec ← parseKleisSpec? j
    let kleisRoleSpec ← match j.getObjVal? "kleis_role_spec" with
      | .ok v => parseKleisSpec? (Json.mkObj [("kleis_spec", v)]) "kleis_role_spec"
      | .error _ => pure none
    let kleisNarrow ← parseKleisNarrow? j
    -- Strict too: an image dropped as unreadable runs the task without the tools it needs.
    let executionImage ← parseExecutionImage? j
    let checkout ← parseCheckout? j
    if checkout.isSome && repo.isNone then
      throw "'checkout' names a commit of the task's repository, and this task has none"
    let resources ← parseTaskResources? j
    let nodeSelector ← parseTaskNodeSelector? j
    return { i, o, ioTask := { repo, mode, prompt, goal, agent, systemPrompt, prependPrompt, backend, model,
                                budget, memory, identity, kleisToken, kleisSpec, kleisRoleSpec,
                                kleisNarrow, authSource, authSources, authMode, tools, readOnly,
                                series, priority,
                                issueNumber, prLabels,
                                triageAddLabels, triageRemoveLabels, spawnPolicy,
                                executionImage, checkout, resources, nodeSelector } }

/-- Filesystem paths to expose inside the landrun sandbox. -/
structure SandboxPaths where
  /-- Absolute paths needing read+execute (binaries/libraries). -/
  rox : List String := []
  /-- Absolute paths needing read-only access. -/
  ro : List String := []
  /-- Absolute paths needing read-write access. -/
  rw : List String := []
  /-- Paths relative to $HOME needing read+execute. -/
  homeRox : List String := []
  /-- Paths relative to $HOME needing read-write access. -/
  homeRw : List String := []
  /-- Paths relative to $HOME needing read+write+execute. Needed by toolchain managers, which
      both install binaries and run them: `~/.elan` has to be writable (elan records settings and
      unpacks toolchains into it) *and* executable (the `lean`/`lake` it unpacks live under it).
      Read-only would break installs; write-without-execute would break running what was
      installed. -/
  homeRwx : List String := []
  /-- Additional TCP ports to allow outbound connections to (besides 443 and the MCP server port). -/
  extraPorts : List UInt16 := []
  /-- The folders granted to one run alone (`Orchestra.ResidentFolders`), which travel with the
      instance's extra paths to every backend. Filled in when the run starts, never read from a
      document. -/
  granted : Array Exec.PathGrant := #[]
deriving Repr

instance : FromJson SandboxPaths where
  fromJson? j := do
    let rox     := j.getObjValAs? (List String) "rox"      |>.toOption |>.getD []
    let ro      := j.getObjValAs? (List String) "ro"       |>.toOption |>.getD []
    let rw      := j.getObjValAs? (List String) "rw"       |>.toOption |>.getD []
    let homeRox := j.getObjValAs? (List String) "home_rox" |>.toOption |>.getD []
    let homeRw  := j.getObjValAs? (List String) "home_rw"  |>.toOption |>.getD []
    let homeRwx := j.getObjValAs? (List String) "home_rwx" |>.toOption |>.getD []
    return { rox, ro, rw, homeRox, homeRw, homeRwx }

/-- Read `additional_sandbox_paths` of the object `j`, for a resident. Strict, unlike the
    instance-wide setting: a grant that half-parsed would be one the operator did not write. -/
def parseResidentPaths (j : Json) (what : String) : Except String SandboxPaths := do
  let some v := (j.getObjVal? "additional_sandbox_paths").toOption | return {}
  let what := s!"{what}.additional_sandbox_paths"
  let .obj kvs := v | throw s!"{what} must be an object"
  let known := ["rox", "ro", "rw", "home_rox", "home_rw", "home_rwx"]
  for (k, l) in kvs.toArray do
    unless known.contains k do
      throw s!"{what}: unknown field '{k}' (known: {", ".intercalate known})"
    let .ok ps := (FromJson.fromJson? l : Except String (List String))
      | throw s!"{what}.{k} must be a list of paths"
    for p in ps do
      if k.startsWith "home_" then
        if p.isEmpty || p.startsWith "/" then
          throw s!"{what}.{k}: '{p}' is not a path relative to the home directory"
      else unless p.startsWith "/" do
        throw s!"{what}.{k}: '{p}' is not an absolute path"
  FromJson.fromJson? v

/-- Which execution backend runs this instance's agents, from the `execution` object in
    `config.json`.

    ```json
    "execution": { "backend": "landrun" }
    ```

    The default is `landrun`, which is what orchestra has always done and what the README's
    sandboxing section describes. `local` runs the agent unconfined and is only for machines
    without Landlock — see `Orchestra.Exec.Local`. `docs/execution.md` covers how a backend that
    runs the agent somewhere else entirely (a container, a Kubernetes pod) plugs in here. -/
structure ExecutionConfig where
  /-- Name of the backend, as `Orchestra.Exec.ofName?` knows it. -/
  backend : String := "landrun"
  /-- Whatever else that backend needs, passed through uninterpreted.

      Backend-specific settings live here rather than as fields of this structure so that adding
      one — a namespace, an image, a service account — is a change to the backend that reads it
      and to nothing else. The two backends that ship today read nothing. -/
  options : Json := Json.null
  /-- Whether a task checked out at a commit (`CheckoutSpec`) may run on a backend whose
      repository scripts run on this machine. Off by default; see `ExecutionConfig.checkoutRefusal?`
      for why, and what turning it on accepts. -/
  allowCheckoutHooksOnHost : Bool := false

instance : Repr ExecutionConfig where
  reprPrec c _ := Std.Format.text s!"\{ backend := {c.backend}, options := {c.options.compress} }"

instance : Inhabited ExecutionConfig where
  default := {}

instance : FromJson ExecutionConfig where
  fromJson? j := do
    let backend := j.getObjValAs? String "backend" |>.toOption |>.getD "landrun"
    let options := j.getObjVal? "options" |>.toOption |>.getD Json.null
    let allowCheckoutHooksOnHost :=
      j.getObjValAs? Bool "allow_checkout_hooks_on_host" |>.toOption |>.getD false
    return { backend, options, allowCheckoutHooksOnHost }

/-- Whether this backend runs a repository's scripts — `init.sh`, `before.sh`, `validation.sh`,
    `after.sh` — on this machine, outside any sandbox (with a scrubbed environment, `Exec.hostRunScript`): `landrun`
    and `local` do; `kubernetes` runs them in the task's pod. -/
def ExecutionConfig.scriptsRunOnHost (c : ExecutionConfig) : Bool :=
  c.backend == "landrun" || c.backend == "local"

/-- Why a task with checkout `c`, on agent backend `agentBackend`, may not run under `exec`, or
    `none`. Checked when such a task is queued, wherever it is queued from, and again when it runs.

    * **Scripts on the host.** A checkout task's hooks are the upstream default branch's
      (`Repo.prepareCheckout`), but they run *in the checked-out tree*: on `landrun` and `local`
      that is on this machine, unsandboxed, with the daemon's environment. And what a hook runs
      reads the tree — `lake` and elan follow its `lean-toolchain` and `lakefile`, `npm`, `uv` and
      `make` run its scripts — so a commit named by an API client or an agent would run its own
      code outside the sandbox through a perfectly trustworthy hook. Refused unless the operator
      sets `execution.allow_checkout_hooks_on_host`, for a deployment where everyone who can name
      a commit is trusted already; the task then says so loudly every time it runs.
    * **Isolation on `local`.** `local` confines nothing, so an isolated checkout would promise
      what the agent can walk straight past.
    * **Triage.** It runs no agent on a checkout and reads none. A checkout there would be
      ignored, which is worse than refused. -/
def ExecutionConfig.checkoutRefusal? (exec : ExecutionConfig) (c : Option CheckoutSpec)
    (agentBackend : Option String) : Option String := Id.run do
  let some spec := c | return none
  if agentBackend == some "triage" then
    return some s!"the '{agentBackend.getD ""}' backend runs no agent on a checkout; 'checkout' \
is for tasks that do"
  if spec.isolate && exec.backend == "local" then
    return some "'isolate' is refused on the 'local' execution backend, which confines nothing: \
the agent could read past the isolated checkout to everything the daemon can"
  if exec.scriptsRunOnHost && !exec.allowCheckoutHooksOnHost then
    return some s!"a task checked out at a commit runs its repository's hooks in that commit's \
tree, and the '{exec.backend}' execution backend runs them on this machine outside any sandbox; \
a commit someone else named would run its own code (a lakefile, package scripts) there. Use the \
kubernetes backend, or set execution.allow_checkout_hooks_on_host if everyone who can name a \
commit is trusted"
  return none

/-- Queue daemon concurrency and restart behaviour, from the `queue` object in `config.json`.

    The two limits default to 1, which is the serial behaviour the daemon had before parallel mode
    existed. `orchestra queue start`'s `--parallel` / `--parallel-per-repo` flags override
    these for a single run. -/
structure QueueConfig where
  /-- Maximum tasks running at once across all repositories. -/
  parallel : Nat := 1
  /-- Maximum tasks running at once on any one repository. Each gets its own clone slot, so
      raising this costs a working tree per slot — run `orchestra prepare --slots N` to match,
      or the first task to reach each new slot pays its repository's init hook. -/
  parallelPerRepo : Nat := 1
  /-- Whether a task interrupted by a daemon restart is picked up again by itself.

      On by default. A deploy drains for a while and then kills whatever is still running; each
      such task leaves an `unfinished` entry and, when its agent got far enough to name its
      conversation, a session id (`TaskRunner` writes it as soon as the agent announces it). On a
      backend that keeps workspaces (`Exec.keepsWorkspaces`) that is everything a continuation
      needs — the tree, `$HOME` and the conversation are on the task's own volume — so the new
      daemon queues one (`Queue.resumeEntryFor`) instead of waiting for someone to run
      `orchestra queue retry`, which would start over. Off leaves those entries `unfinished`,
      which is what every daemon did before this existed. -/
  resumeAfterRestart : Bool := true
  /-- Whether running tasks survive a daemon restart: handed over when the daemon is asked to stop
      rather than drained, and picked up again — same pod, same agent, same validation run — by
      the daemon that starts next.

      On by default. It only ever applies to tasks on a backend whose runs outlive
      the daemon (the kubernetes backend with `task_volumes`, `Exec.Backend.reattach`) that a
      signal or `queue shutdown --hand-off` stops; every other task drains on a stop and is resumed
      by `resumeAfterRestart` as before. Off, a stop drains everything and a start picks nothing
      up, which is what every daemon before this did. -/
  reattachAfterRestart : Bool := true
deriving Repr, Inhabited

instance : FromJson QueueConfig where
  fromJson? j := do
    -- All optional: a `queue` block that sets only one of them keeps the default for the
    -- others, and `max 1` because zero workers would be a daemon that silently does nothing.
    let parallel := j.getObjValAs? Nat "parallel" |>.toOption |>.getD 1
    let parallelPerRepo := j.getObjValAs? Nat "parallel_per_repo" |>.toOption |>.getD 1
    let resumeAfterRestart := j.getObjValAs? Bool "resume_after_restart" |>.toOption |>.getD true
    let reattachAfterRestart :=
      j.getObjValAs? Bool "reattach_after_restart" |>.toOption |>.getD true
    return { parallel := max 1 parallel, parallelPerRepo := max 1 parallelPerRepo,
             resumeAfterRestart, reattachAfterRestart }

/-- What bounds interactive sessions: the `interactive` block in `config.json`.

    Both are capacity, not access. A session pins a clone slot and an agent process for as long
    as it lives, and an abandoned browser tab should not hold either forever. Spelled like the
    `queue` block above, which bounds the same resources for tasks.

    Zero is allowed here, unlike the queue's limits, and means what it says: a daemon that will
    not hold interactive sessions at all. -/
structure InteractiveConfig where
  /-- Sessions that may be up at once, across all repositories. -/
  maxSessions : Nat := 2
  /-- How long a session may sit without a turn before the daemon closes it. -/
  idleTimeoutSeconds : Nat := 1800
deriving Repr, Inhabited

instance : FromJson InteractiveConfig where
  fromJson? j := do
    let maxSessions := j.getObjValAs? Nat "max_sessions" |>.toOption |>.getD 2
    let idleTimeoutSeconds :=
      j.getObjValAs? Nat "idle_timeout_seconds" |>.toOption |>.getD 1800
    return { maxSessions, idleTimeoutSeconds }

/-- What bounds resident sessions (`docs/design/resident-sessions.md`): the `residents` block in
    `config.json`. The defaults every identity's `resident` block falls back to, and the limits
    that hold across all of them.

    Separate from `interactive` on purpose: a resident is not a conversation somebody opened and
    may abandon, it is one the configuration keeps, and the number of them awake at once is a
    question about how many agent processes the daemon may hold for them — counted apart from
    `interactive.max_sessions`, so a person opening a chat is never refused because the secretary
    is up. -/
structure ResidentsConfig where
  /-- Off: no resident is created, woken or delivered to. Their records stay as they are. -/
  enabled : Bool := true
  /-- A day's spend, in USD, for a resident whose block names none. -/
  budgetPerDay : Float := 100.0
  /-- How long an idle resident keeps its agent process before it is stopped (warm sleep). -/
  processIdleSeconds : Nat := 1800
  /-- How long an asleep resident keeps its environment — its pod — before that goes too (cold). -/
  podIdleSeconds : Nat := 21600
  /-- How long a resident must have been idle for its conversation to be closed: it is asked to
      write what is still open to its memory directory, and its next turn starts a new one. `0` is
      never. Meant to be a little less than the agent's prompt cache lives, so that the last turn
      is read from the cache and no later one pays for the whole conversation again. -/
  conversationIdleSeconds : Nat := 0
  /-- A conversation whose context is smaller than this, in tokens, is not closed for being idle:
      taking it up again costs little more than starting over does. -/
  conversationMinTokens : Nat := 50000
  /-- How long the delivery loop waits after the oldest ready item before it hands the batch over. -/
  batchWindowSeconds : Nat := 3
  /-- The time zone the budget day rolls over in, as `TZ` takes it. -/
  timezone : String := "UTC"
  /-- Residents that may have an agent process at once. -/
  maxAwake : Nat := 4
  /-- The size of a resident's task volume, where the execution backend keeps one. `none` is the
      backend's own `task_volumes.size`. -/
  volumeSize : Option String := none
  /-- Turns a resident may be handed in any hour: a bound on a loop with another bot. -/
  maxTurnsPerHour : Nat := 60
  /-- How long before the kleis token a resident's agent process holds expires the process is
      cycled — stopped and started again at once, on a new token — before the next turn is
      handed over (`docs/design/resident-sessions.md` §7). -/
  tokenRefreshMarginSeconds : Nat := 7200
  /-- The longest a resident's turn may run. A turn still going after it is interrupted, the
      resident is put to sleep, and the turn's items are handed over again with the next one. -/
  turnTimeoutSeconds : Nat := 1800
  /-- The most scheduled wake-ups one resident may have pending (`Orchestra.Resident.Schedule`). -/
  maxSchedules : Nat := 50
  /-- The shortest a recurring wake-up may recur, and the soonest a one-shot may be due: what
      keeps a resident from waking itself in a loop. -/
  minScheduleIntervalSeconds : Nat := 300
  /-- How often an awake resident's memory directory is copied back from its environment to the
      daemon's disk (`Exec.Session.syncBack`), on top of every sleep, cycle and close: what bounds
      how much it can lose if the daemon is killed before it is put to sleep. `0` is never. -/
  memorySyncIntervalSeconds : Nat := 900
  /-- The longest one session's memory copy may take: when the daemon stops (alongside the
      drain) and on the timer of `memorySyncIntervalSeconds`. A cluster that does not answer must
      not hold the stop or the reaper, nor keep the other residents' copies from being made. -/
  memorySyncTimeoutSeconds : Nat := 120
deriving Repr, Inhabited

/-- A span of time as configuration writes it: a whole number of seconds, or a string with a
    unit — `90s`, `30m`, `2h`, `1d`. -/
def parseSpanSeconds (j : Json) : Except String Nat :=
  match j with
  | .num _ => match j.getNat? with
    | .ok n => .ok n
    | .error _ => .error "a span is a whole number of seconds"
  | .str s =>
    let s := s.trimAscii.toString
    let mult : Option Nat := match s.back with
      | 's' => some 1 | 'm' => some 60 | 'h' => some 3600 | 'd' => some 86400 | _ => none
    match mult, (s.dropEnd 1).toString.toNat?, s.toNat? with
    | some m, some n, _ => .ok (n * m)
    | _, _, some n => .ok n
    | _, _, _ => .error s!"'{s}' is not a span (7200, \"90m\", \"2h\")"
  | _ => .error "a span is a number of seconds or a string such as \"2h\""

instance : FromJson ResidentsConfig where
  fromJson? j := do
    let d : ResidentsConfig := {}
    let nat (k : String) (dflt : Nat) : Nat := j.getObjValAs? Nat k |>.toOption |>.getD dflt
    -- Strict about the one field that bounds spending: a budget that did not parse and fell back
    -- to the default would be a hundred dollars a day nobody chose.
    let budgetPerDay ← match j.getObjVal? "budget_per_day" with
      | .error _ => pure d.budgetPerDay
      | .ok v => match v.getNum? with
        | .ok n => pure n.toFloat
        | .error _ => throw "residents.budget_per_day must be a number of USD"
    if budgetPerDay < 0.0 then throw "residents.budget_per_day must not be negative"
    let tokenRefreshMarginSeconds ← match j.getObjVal? "token_refresh_margin" with
      | .error _ | .ok .null =>
        pure (nat "token_refresh_margin_seconds" d.tokenRefreshMarginSeconds)
      | .ok v => (parseSpanSeconds v).mapError (s!"residents.token_refresh_margin: {·}")
    let turnTimeoutSeconds ← match j.getObjVal? "turn_timeout_seconds" with
      | .error _ | .ok .null => pure d.turnTimeoutSeconds
      | .ok v => (parseSpanSeconds v).mapError (s!"residents.turn_timeout_seconds: {·}")
    if turnTimeoutSeconds == 0 then
      throw "residents.turn_timeout_seconds must be at least 1"
    let minScheduleIntervalSeconds ← match j.getObjVal? "min_schedule_interval" with
      | .error _ | .ok .null => pure (nat "min_schedule_interval_seconds" d.minScheduleIntervalSeconds)
      | .ok v => (parseSpanSeconds v).mapError (s!"residents.min_schedule_interval: {·}")
    let memorySyncIntervalSeconds ← match j.getObjVal? "memory_sync_interval" with
      | .error _ | .ok .null => pure d.memorySyncIntervalSeconds
      | .ok v => (parseSpanSeconds v).mapError (s!"residents.memory_sync_interval: {·}")
    let memorySyncTimeoutSeconds ← match j.getObjVal? "memory_sync_timeout" with
      | .error _ | .ok .null => pure d.memorySyncTimeoutSeconds
      | .ok v => (parseSpanSeconds v).mapError (s!"residents.memory_sync_timeout: {·}")
    if memorySyncTimeoutSeconds == 0 then
      throw "residents.memory_sync_timeout must be at least 1"
    let conversationIdleSeconds ← match j.getObjVal? "conversation_idle_seconds" with
      | .error _ | .ok .null => pure d.conversationIdleSeconds
      | .ok v => (parseSpanSeconds v).mapError (s!"residents.conversation_idle_seconds: {·}")
    return {
      tokenRefreshMarginSeconds, turnTimeoutSeconds, minScheduleIntervalSeconds
      memorySyncIntervalSeconds, memorySyncTimeoutSeconds
      maxSchedules := nat "max_schedules" d.maxSchedules
      enabled := j.getObjValAs? Bool "enabled" |>.toOption |>.getD d.enabled
      budgetPerDay
      processIdleSeconds := nat "process_idle_seconds" d.processIdleSeconds
      podIdleSeconds     := nat "pod_idle_seconds" d.podIdleSeconds
      conversationIdleSeconds
      conversationMinTokens := nat "conversation_min_tokens" d.conversationMinTokens
      batchWindowSeconds := nat "batch_window_seconds" d.batchWindowSeconds
      timezone := j.getObjValAs? String "timezone" |>.toOption |>.getD d.timezone
      maxAwake := max 1 (nat "max_awake" d.maxAwake)
      volumeSize := j.getObjValAs? String "volume_size" |>.toOption
      maxTurnsPerHour := max 1 (nat "max_turns_per_hour" d.maxTurnsPerHour) }

/-- A GitHub personal access token and the repositories it is the right token for.

    Keyed by repository rather than named per task the way `AuthSource` is, because which PAT is
    *correct* is a property of the repository and not a choice: an orchestra working across two
    accounts has exactly one token that can see each, and no policy to make about which. Keying it
    also reaches the dispatch paths that have no field to name a label in — a concert step's YAML
    has nowhere to write one —
    which under a label scheme would quietly fall back to the wrong account on precisely the
    repositories a second token was added for.

    This covers only what a PAT does: pull requests against an upstream, reviews, comments, labels
    and listener polling. Cloning, pushing, forking and merging go through GitHub App installation
    tokens, so a repository in a new organisation still needs the App installed there (or a fork
    into `default_organization`); a second PAT does not stand in for that. -/
structure GitHubAuth where
  /-- Name for this source. Diagnostics print the label; they never print the token. -/
  label : String
  /-- The personal access token. -/
  token : String
  /-- Repositories this token covers, as `owner/name`, `owner/*`, or `*`. -/
  repos : List String
deriving Repr, Inhabited

/-- The characters GitHub allows in an owner or repository name. Anything else in a pattern half
    — a `*` mistaken for a glob, or the stray whitespace a wrapped JSON string leaves behind —
    cannot be part of a name, so it can only be a typo. -/
private def validSlugChar (c : Char) : Bool :=
  c.isAlphanum || c == '.' || c == '_' || c == '-'

/-- The reason `pattern` is not a usable repository pattern, or `none` if it is one.

    Three forms and no more: `*`, `owner/*`, `owner/name`. Anything else is rejected rather than
    approximated — a pattern that looks like it matches and does not routes a call to the wrong
    account, and GitHub answers an unauthorised private repository with a 404, so the symptom is
    "no such repository" rather than "wrong token".

    Every accepted pattern is one `matchRepoPattern?` can match, which is what makes this a gate
    rather than a formality: a half that is not a possible GitHub name is refused here, so no
    config can load holding a pattern that quietly covers nothing. -/
def repoPatternError? (pattern : String) : Option String :=
  if pattern == "*" then none
  else match pattern.splitOn "/" with
    | [owner, name] =>
      if owner.isEmpty || name.isEmpty then
        some s!"'{pattern}' has an empty half; write 'owner/name', 'owner/*' or '*'"
      else if owner == "*" then
        some s!"'{pattern}' wildcards the owner; write '*' to cover every repository"
      else if !owner.all validSlugChar || (name != "*" && !name.all validSlugChar) then
        some s!"'{pattern}' is not a supported pattern; write 'owner/name', 'owner/*' or '*', \
with no wildcards inside a name and no spaces"
      else none
    | _ => some s!"'{pattern}' is not 'owner/name', 'owner/*' or '*'"

/-- How specifically `pattern` matches `repo`, or `none` when it does not match.

    Higher is more specific: an exact `owner/name` (2) beats `owner/*` (1) beats `*` (0), so an
    exception written *below* the wildcard it excepts still wins and the file reads top-down.
    Matching is case-insensitive, as GitHub's own owner and repository names are. -/
def matchRepoPattern? (pattern : String) (repo : Repository) : Option Nat :=
  let pat   := pattern.toLower
  let owner := repo.owner.toLower
  let name  := repo.name.toLower
  if pat == "*" then some 0
  else match pat.splitOn "/" with
    | [o, "*"] => if o == owner then some 1 else none
    | [o, n]   => if o == owner && n == name then some 2 else none
    | _        => none

/-- The specificity with which `src` covers `repo` — its best-matching pattern — or `none`. -/
def GitHubAuth.matchScore (src : GitHubAuth) (repo : Repository) : Option Nat :=
  src.repos.foldl (init := none) fun best p =>
    match matchRepoPattern? p repo, best with
    | none,   b      => b
    | some s, none   => some s
    | some s, some b => some (max s b)

instance : FromJson GitHubAuth where
  fromJson? j := do
    let label ← j.getObjValAs? String "label"
    let token ← j.getObjValAs? String "token"
    let repos ← j.getObjValAs? (List String) "repos"
    if label.isEmpty then
      throw "a github.pats entry needs a non-empty 'label'"
    if token.trimAscii.toString.isEmpty then
      throw s!"github.pats entry '{label}' has an empty 'token'; remove the entry or fill it in"
    -- An unresolved `{{key}}` is a secret that secrets.json does not define. Left alone it becomes
    -- a token-shaped string authenticating as nobody, which GitHub reports as a 404 on every
    -- repository the entry covers — indistinguishable from the repository not existing.
    if (token.splitOn "{{").length > 1 then
      throw s!"github.pats entry '{label}' still holds an unsubstituted placeholder; define it in \
secrets.json"
    if repos.isEmpty then
      throw s!"github.pats entry '{label}' covers no repositories; give it at least one 'repos' \
pattern"
    for p in repos do
      if let some e := repoPatternError? p then
        throw s!"github.pats entry '{label}': {e}"
    return { label, token, repos }

/-- How agents reach GitHub when a kleis proxy holds the credentials instead of the sandbox.

    With this set, no sandbox is given a GitHub token. Each task gets a kleis token of its own,
    minted from the issuer credential below with facts naming the task's fork, upstream, issue and
    tools, and every program in the sandbox is pointed at the proxy with `HTTPS_PROXY`. The agent
    then uses the real `git` and `gh` against the real URLs, and what it may do is decided by the
    grants configured in kleis rather than by which MCP tools it was offered — see `docs/kleis.md`.

    The issuer token is a credential: it can mint tokens for any job. It is redacted from `Repr`
    for the same reason the identity tokens are. -/
structure KleisConfig where
  /-- Where orchestra itself reaches kleisd, e.g. `http://127.0.0.1:8080`: for minting and
      revoking tokens and fetching the CA. -/
  url : String
  /-- `host:port` at which the sandboxes reach the proxy, when that is not the host and port of
      `url` — a pod reaching a service name, say. -/
  proxy : Option String := none
  /-- The issuer credential, from `kleis issuer token orchestra`. Empty when it is read from
      {name}`issuerTokenFile` instead. -/
  issuerToken : String := ""
  /-- A file holding the issuer credential, read each time it is needed: where kleisd keeps it
      itself (an `[[issuer]]` with a `token_file`), renewing it before it expires, so nothing has
      to be copied into `secrets.json` or rotated by hand. -/
  issuerTokenFile : Option String := none
  /-- The kleis CA certificate, PEM. Fetched from the daemon when unset. -/
  caFile : Option String := none
  /-- The grants a task's token names, in the order kleis tries them, on the legacy path: a task
      with no source (`Kleis.choose`) has its token minted through `/tokens` naming these. Kept
      while deployments move to `default_spec`, then removed (`docs/kleis.md`). -/
  grants : List String := ["orchestra-github"]
  /-- The spec a task with no other source runs under (`Kleis.choose`), e.g. `"worker"`. With it
      set every task's token is derived from a spec or a token (`/.kleis/v1/derive`) and none is
      minted from `grants`; without it a task with no source of its own keeps the legacy mint. -/
  defaultSpec : Option String := none
  /-- How long a task's token lives. Revoked when the task ends, so this only bounds a token whose
      task never got to revoke it — a daemon that died mid-task. -/
  ttl : String := "12h"
  /-- When set, a task may push only refs under this prefix (`task_push_prefix`). -/
  pushPrefix : Option String := none
  /-- Hosts the sandbox reaches directly rather than through the proxy, on top of the loopback
      and the MCP server's host. -/
  noProxy : List String := []

instance : Repr KleisConfig where
  reprPrec c _ := s!"\{ url := {repr c.url}, proxy := {repr c.proxy}, issuerToken := <redacted>, issuerTokenFile := {repr c.issuerTokenFile}, \
caFile := {repr c.caFile}, grants := {repr c.grants}, defaultSpec := {repr c.defaultSpec}, \
ttl := {repr c.ttl}, pushPrefix := {repr c.pushPrefix}, noProxy := {repr c.noProxy} }"

instance : FromJson KleisConfig where
  fromJson? j := do
    -- Strict when present, every key: a mistyped value read as absent would fall back to its
    -- default without a word, and for `push_prefix` the default is no restriction at all. An
    -- unknown key is refused for the same reason — `push_prefx` is a restriction somebody
    -- believes is in force.
    let known := ["url", "proxy", "issuer_token", "issuer_token_file", "ca_file", "grants", "ttl",
                  "push_prefix", "no_proxy", "default_spec"]
    if let Json.obj fields := j then
      for (k, _) in fields.toArray do
        if !known.contains k then throw s!"kleis has no setting `{k}`"
    let opt {α} [FromJson α] (k : String) : Except String (Option α) :=
      match j.getObjVal? k with
      | .error _ => .ok none
      | .ok v => match FromJson.fromJson? v with
        | .ok a => .ok (some a)
        | .error e => .error s!"kleis.{k}: {e}"
    let url ← j.getObjValAs? String "url"
    -- Only an origin: the daemon's own endpoints are matched from the start of the path, so a
    -- path prefix here would put every mint at an address kleis does not answer.
    let rest := match url.splitOn "://" with
      | [_, r] => r
      | _ => url
    if (rest.splitOn "/").drop 1 |>.any (!·.isEmpty) then
      throw s!"kleis.url is an origin such as http://kleis:8080, without a path: {url}"
    let issuerToken := (← opt (α := String) "issuer_token").getD ""
    let issuerTokenFile ← opt (α := String) "issuer_token_file"
    if issuerToken.isEmpty && issuerTokenFile.isNone then
      throw "kleis needs `issuer_token` or `issuer_token_file`"
    -- An unresolved `{{key}}` is a secret secrets.json does not define; sent as it is, every mint
    -- would fail as an unaccepted token rather than as the missing secret it is.
    if (issuerToken.splitOn "{{").length > 1 then
      throw "kleis.issuer_token names a secret that is not defined in secrets.json"
    let defaults : KleisConfig := { url, issuerToken }
    let proxy ← opt (α := String) "proxy"
    let caFile ← opt (α := String) "ca_file"
    let grants := (← opt (α := List String) "grants").getD defaults.grants
    let ttl := (← opt (α := String) "ttl").getD defaults.ttl
    let pushPrefix ← opt (α := String) "push_prefix"
    let noProxy := (← opt (α := List String) "no_proxy").getD []
    let defaultSpec ← opt (α := String) "default_spec"
    if let some s := defaultSpec then
      if let some e := kleisSpecNameError? s then throw s!"kleis.default_spec: {e}"
    return { url, issuerToken, issuerTokenFile, proxy, caFile, grants, defaultSpec, ttl, pushPrefix,
             noProxy }

/-- The attribution text a run's agent is asked to put on what it writes, already templated for
    that run: what `AgentDef.attributionArgs` hands its backend. -/
structure Attribution where
  /-- Appended to pull request descriptions. -/
  pr : String
  /-- Appended to commit messages; `none` leaves the backend's own trailer in place. -/
  commit : Option String := none
deriving Repr, DecidableEq, Inhabited

/-- The `attribution` block: the banner agents append to the pull requests (and optionally the
    commits) they write.

    It is set through the agent's own attribution setting rather than added by orchestra after the
    fact, because under kleis the agent opens its pull requests itself, with `gh` — there is no
    orchestra step on that path that could add it. -/
structure AttributionConfig where
  /-- Off drops the setting entirely, leaving each backend's own default. -/
  enabled : Bool := true
  /-- The pull request banner. `{backend}`, `{model}`, `{task}` (the run's number,
      `orchestra#1234`) and `{task_id}` (its long id) are filled in per run. -/
  pr : String :=
    "Generated by [orchestra](https://github.com/chrisflav/orchestra/) using {backend} ({model}), \
task {task}"
  /-- The commit trailer, templated like `pr`. Unset by default: the backend's own
      `Co-Authored-By` trailer is a git convention worth keeping as it is. -/
  commit : Option String := none
deriving Repr, Inhabited

instance : FromJson AttributionConfig where
  fromJson? j := do
    let defaults : AttributionConfig := {}
    let enabled := j.getObjValAs? Bool "enabled" |>.toOption |>.getD defaults.enabled
    let pr := j.getObjValAs? String "pr" |>.toOption |>.getD defaults.pr
    let commit := j.getObjValAs? String "commit" |>.toOption
    return { enabled, pr, commit }

/-- Fill `{backend}`, `{model}`, `{task}` and `{task_id}` in. A run with no model named runs on
    whatever the backend defaults to, and says so rather than leaving the placeholder or an empty
    gap. `task` is how the run is named to people (`orchestra#1234`), the id when it has no
    number. -/
def AttributionConfig.render (cfg : AttributionConfig) (backend : String) (model : Option String)
    (taskId : String) (task : String := taskId) : Option Attribution :=
  if !cfg.enabled then none else
  let fill (s : String) : String :=
    s.replace "{backend}" backend |>.replace "{model}" (model.getD "default model")
     |>.replace "{task_id}" taskId |>.replace "{task}" task
  some { pr := fill cfg.pr, commit := cfg.commit.map fill }

structure AppConfig where
  appId : Nat
  privateKeyPath : String
  installationId : Option Nat := none
  /-- The personal access token used wherever `patEntries` covers no repository: the single-token
      install, and the fallback under a multi-token one. Read `AppConfig.patFor` rather than this
      field — a call that reads it directly is a call that ignores the per-repository sources. -/
  pat : String := ""
  /-- Per-repository personal access tokens, most specific match wins (`AppConfig.patFor`).
      Empty is the ordinary single-token install, where every call falls back to `pat`. -/
  patEntries : Array GitHubAuth := #[]
  pluginDirs : Array String := #[]
  /-- Long-lived Claude OAuth token set via `claude setup-token`.
      Exposed to the agent as `CLAUDE_CODE_OAUTH_TOKEN`. -/
  claudeToken : Option String := none
  /-- Anthropic API key passed to the agent as ANTHROPIC_API_KEY. -/
  anthropicApiKey : Option String := none
  /-- Anthropic base URL passed to the agent as ANTHROPIC_BASE_URL. -/
  anthropicBaseUrl : Option String := none
  /-- Anthropic auth token passed to the agent as ANTHROPIC_AUTH_TOKEN. -/
  anthropicAuthToken : Option String := none
  /-- GitHub logins allowed to trigger any listener; `"*"` admits everyone, empty admits nobody.
      Can be overridden per listener via `authorized_users` in the source config. -/
  authorizedUsers : List String := []
  /-- Per-backend authentication source configurations.
      Allows configuring multiple named authentication sources for each agent backend. -/
  agentAuthConfigs : Array AgentAuthConfig := #[]
  /-- Additional sandbox paths to expose to every agent launched by this instance.
      Merged on top of the agent-backend's built-in paths.
      Useful for granting rw access to directories like `.cache`. -/
  additionalSandboxPaths : SandboxPaths := {}
  /-- Organisation under which orchestra may create repositories, i.e. where it forks a
      target repository the GitHub App cannot push to. Used by every task with a repository:
      when the App has no write access to a task's target repo, the target is forked into this
      org and the fork is what the agent pushes to. `none` disables forking — a task whose
      target is not writable is then skipped rather than dispatched at a repo it cannot push to. -/
  defaultOrganization : Option String := none
  /-- Queue daemon concurrency. Read only by `orchestra queue start`. -/
  queue : QueueConfig := {}
  /-- Which execution backend runs this instance's agents. -/
  execution : ExecutionConfig := {}
  /-- What bounds interactive sessions. -/
  interactive : InteractiveConfig := {}
  /-- Defaults and limits for resident sessions. -/
  residents : ResidentsConfig := {}
  /-- The kleis proxy agents reach GitHub through, instead of holding a token themselves. -/
  kleis : Option KleisConfig := none
  /-- The banner agents put on the pull requests they open. -/
  attribution : AttributionConfig := {}
deriving Repr

instance : FromJson AppConfig where
  fromJson? j := do
    -- First, so that a config written for the projects subsystem says so before anything else.
    if (j.getObjVal? "taxis").toOption.isSome then
      throw (projectsRemoved "the 'taxis' section from config.json")
    let ghApp ← j.getObjVal? "github_app"
    let appId ← ghApp.getObjValAs? Nat "app_id"
    let privateKeyPath ← ghApp.getObjValAs? String "private_key_path"
    let installationId := ghApp.getObjValAs? Nat "installation_id" |>.toOption
    let pat := (do
      let gh ← j.getObjVal? "github"
      gh.getObjValAs? String "pat"
    ) |>.toOption |>.getD ""
    -- Strict when present, for the reason spelled out at `agents` below: a dropped entry does not
    -- fail, it silently routes that repository's pull requests, reviews and comments to whichever
    -- account `github.pat` holds — and GitHub answers the resulting unauthorised read with a 404,
    -- so the report is "no such repository" rather than "wrong token".
    let patEntries ← match j.getObjVal? "github" >>= (·.getObjVal? "pats") with
      | .error _ => pure #[]
      | .ok v    => (FromJson.fromJson? v : Except String (Array GitHubAuth))
    -- Labels name a source in diagnostics, and two sources answering to one name make those
    -- diagnostics unreadable at exactly the moment they are being read.
    for i in [:patEntries.size] do
      for k in [:i] do
        if patEntries[i]!.label == patEntries[k]!.label then
          throw s!"github.pats has two entries labelled '{patEntries[i]!.label}'; labels must be \
unique"
    let pluginDirs := j.getObjValAs? (Array String) "plugin_dirs" |>.toOption |>.getD #[]
    let claudeToken := j.getObjValAs? String "claude_token" |>.toOption
    let anthropicApiKey := j.getObjValAs? String "anthropic_api_key" |>.toOption
    let anthropicBaseUrl := j.getObjValAs? String "anthropic_base_url" |>.toOption
    let anthropicAuthToken := j.getObjValAs? String "anthropic_auth_token" |>.toOption
    let authorizedUsers := j.getObjValAs? (List String) "authorized_users" |>.toOption |>.getD []
    -- Strict when present. Swallowing the error here drops the whole `agents` block, and the
    -- backends then fall through to the legacy flat token fields — which on a config that
    -- defines `agents` means no credentials at all, reported as "no auth sources configured"
    -- with no mention of the key that failed to parse. Absent stays absent: that is the legacy
    -- flat-token install, which is a supported config and not a mistake.
    let agentAuthConfigs ← match j.getObjVal? "agents" with
      | .error _ => pure #[]
      | .ok v    => (FromJson.fromJson? v : Except String (Array AgentAuthConfig))
    let additionalSandboxPaths := j.getObjValAs? SandboxPaths "additional_sandbox_paths" |>.toOption |>.getD {}
    let queue := j.getObjValAs? QueueConfig "queue" |>.toOption |>.getD {}
    let execution := j.getObjValAs? ExecutionConfig "execution" |>.toOption |>.getD {}
    let interactive := j.getObjValAs? InteractiveConfig "interactive" |>.toOption |>.getD {}
    -- Strict when present, like `kleis`: the block carries the daily budget.
    let residents ← match j.getObjVal? "residents" with
      | .error _ => pure {}
      | .ok v    => (FromJson.fromJson? v : Except String ResidentsConfig)
    let defaultOrganization := j.getObjValAs? String "default_organization" |>.toOption
    -- Strict when present: a `kleis` block that failed to parse and was dropped would put the
    -- GitHub App's token back into every sandbox, which is the thing the block exists to stop.
    let kleis ← match j.getObjVal? "kleis" with
      | .error _ => pure none
      | .ok v    => some <$> (FromJson.fromJson? v : Except String KleisConfig)
    let attribution := j.getObjValAs? AttributionConfig "attribution" |>.toOption |>.getD {}
    return { appId, privateKeyPath, installationId, pat, patEntries, pluginDirs,
             claudeToken, anthropicApiKey, anthropicBaseUrl, anthropicAuthToken, authorizedUsers,
             agentAuthConfigs, additionalSandboxPaths, queue, execution, interactive,
             residents, defaultOrganization, kleis, attribution }

/-- The configured PAT source covering `repo`, or `none` when only the global `github.pat` does.

    The most specific match wins, and ties go to the entry written first, so a config reads
    top-down: a broad `owner/*` line, then the individual repositories that are exceptions to it. -/
def AppConfig.patSourceFor (cfg : AppConfig) (repo : Repository) : Option GitHubAuth :=
  let winner := cfg.patEntries.foldl (init := (none : Option (GitHubAuth × Nat))) fun best src =>
    match src.matchScore repo with
    | none   => best
    | some s => match best with
      | none         => some (src, s)
      | some (_, bs) => if s > bs then some (src, s) else best
  winner.map (·.1)

/-- The personal access token to authenticate calls about `repo` with.

    Every path that reaches GitHub with a PAT already holds the repository it is acting on, so
    this is what those call sites use in place of `cfg.pat`. Falls back to `cfg.pat` when no
    source covers `repo`, which is the whole of a single-token install. -/
def AppConfig.patFor (cfg : AppConfig) (repo : Repository) : String :=
  match cfg.patSourceFor repo with
  | some src => src.token
  | none     => cfg.pat

/-- Where `patFor` took `repo`'s token from, for diagnostics. Never the token itself. -/
def AppConfig.patLabelFor (cfg : AppConfig) (repo : Repository) : String :=
  match cfg.patSourceFor repo with
  | some src => src.label
  | none     => "github.pat"

/-- One line per configured PAT source naming what it covers, for the daemon to log at startup.

    Which token a repository resolves to is otherwise invisible until a call fails, and it fails
    as a 404. Empty for a single-token install, which has nothing to disambiguate. -/
def AppConfig.patCoverage (cfg : AppConfig) : Array String :=
  cfg.patEntries.map fun src => s!"{src.label}: {", ".intercalate src.repos}"

structure TaskFile where
  tasks : Array Task
deriving Repr

instance : FromJson TaskFile where
  fromJson? j := do
    let tasks ← j.getObjValAs? (Array Task) "tasks"
    return { tasks }

private def expandHome (path : String) : IO System.FilePath := do
  if path.startsWith "~/" then
    match ← IO.getEnv "HOME" with
    | some h => return System.FilePath.mk h / (path.drop 2).toString
    | none => throw (.userError "HOME not set")
  else return .mk path

def loadJsonFile (α : Type) [FromJson α] (path : System.FilePath) : IO α := do
  let contents ← IO.FS.readFile path
  match Json.parse contents with
  | .error e => throw (.userError s!"{path}: JSON parse error: {e}")
  | .ok j =>
    match FromJson.fromJson? j with
    | .error e => throw (.userError s!"{path}: {e}")
    | .ok v => return v

/-- Load `secrets.json` from the config base directory.
    Returns a list of `(key, value)` pairs for use in template substitution.
    If the file does not exist the empty list is returned silently. -/
def loadSecrets : IO (List (String × String)) := do
  let path := (← Dirs.configBase) / "secrets.json"
  if !(← path.pathExists) then return []
  let contents ← IO.FS.readFile path
  match Json.parse contents with
  | .error e => throw (.userError s!"{path}: JSON parse error: {e}")
  | .ok j =>
    match j with
    | .obj kvs =>
      let pairs ← kvs.toList.mapM fun (k, v) => do
        match v with
        | .str s => return (k, s)
        | _ => throw (.userError s!"{path}: secret '{k}' must be a string")
      return pairs
    | _ => throw (.userError s!"{path}: expected a JSON object")

/-- Replace every `{{key}}` occurrence in `text` with the corresponding secret value. -/
def applySecrets (secrets : List (String × String)) (text : String) : String :=
  secrets.foldl (fun acc (k, v) => acc.replace ("{{" ++ k ++ "}}") v) text

/-- `contents`, the text of the file at `path`, as an `α`; the error names `path`. -/
def decodeJsonFile (α : Type) [FromJson α] (path : System.FilePath) (contents : String) :
    Except String α :=
  match Json.parse contents with
  | .error e => .error s!"{path}: JSON parse error: {e}"
  | .ok j =>
    match FromJson.fromJson? j with
    | .error e => .error s!"{path}: {e}"
    | .ok v => .ok v

/-- Like `loadJsonFile` but substitutes `{{key}}` patterns from `secrets` before parsing. -/
def loadJsonFileWithSecrets (α : Type) [FromJson α] (path : System.FilePath)
    (secrets : List (String × String)) : IO α := do
  let contents := applySecrets secrets (← IO.FS.readFile path)
  match decodeJsonFile α path contents with
  | .error e => throw (.userError e)
  | .ok v => return v

def loadAppConfig (path : Option System.FilePath := none) : IO AppConfig := do
  let configPath : System.FilePath ← match path with
    | some p => expandHome p.toString
    | none   => do pure ((← Dirs.configBase) / "config.json")
  let secrets ← loadSecrets
  loadJsonFileWithSecrets AppConfig configPath secrets

def loadTaskFile (path : System.FilePath) : IO TaskFile :=
  loadJsonFile TaskFile path

/--
Load a system prompt from the prompts directory (`<config>/prompts/<name>.md`).
If `name` is `none`, reads `default.md`. Returns `none` if the file does not exist.
-/
def loadSystemPrompt (name : Option String := none) : IO (Option String) := do
  let promptName := name.getD "default"
  let promptPath := (← Dirs.configBase) / "prompts" / s!"{promptName}.md"
  if ← promptPath.pathExists then
    return some (← IO.FS.readFile promptPath)
  else
    return none

/--
Load a prepend prompt from the prompts directory (`<config>/prompts/<name>.md`).
If `name` is `none`, reads `default-prepend.md`. Returns `none` if the file does not exist.
-/
def loadPrependPrompt (name : Option String := none) : IO (Option String) := do
  let promptName := name.getD "default-prepend"
  let promptPath := (← Dirs.configBase) / "prompts" / s!"{promptName}.md"
  if ← promptPath.pathExists then
    return some (← IO.FS.readFile promptPath)
  else
    return none

end Orchestra
