import Orchestra.Agents.Agy
import Orchestra.Agents.Claude
import Orchestra.Agents.Pi
import Orchestra.Agents.Vibe
import Orchestra.Exec
import Orchestra.Identity
import Orchestra.QueueNotify
import Orchestra.TaskStore

/-!
# Folders granted to one resident

`additional_sandbox_paths` in `config.json` opens its folders to every agent of the instance. The
same key in a resident's block opens them to that resident alone, and in the block's
`spawn_policy` to the tasks it queues and the tasks run in its name, which may not be given more
than the resident has.

Nothing about a grant is recorded: it is read from the operator's configuration when a run starts,
a resumed one like any other, so that one withdrawn is gone with the next start. What a run is
given depends only on whose it is (`residentOf`), which no agent can say of itself.

The grants go into `SandboxPaths.granted`, and from there into what every execution backend is
handed (`Sandbox.grantsFor`), marked `Provenance.resident`.
-/

namespace Orchestra.ResidentFolders

open Orchestra.Exec

/-- Whether access `want` is no more than `have_`. -/
def accessWithin : (want have_ : Access) → Bool
  | .ro, _ | _, .rwx => true
  | want, have_ => want == have_

/-- The paths of `p` as grants, each resolved as the kernel would (`Landrun.canonicalize`), so that
    what is compared is what will be opened. -/
def grantsOf (p : SandboxPaths) : IO (Array PathGrant) := do
  let home ← hostHome
  let listed : List (Access × Scope × List String) :=
    [(.rox, .absolute, p.rox), (.ro, .absolute, p.ro), (.rw, .absolute, p.rw),
     (.rox, .home, p.homeRox), (.rw, .home, p.homeRw), (.rwx, .home, p.homeRwx)]
  let mut out := #[]
  for (access, scope, paths) in listed do
    for path in paths do
      let g := PathGrant.resolve home { path, access, scope }
      out := out.push { path := ← Landrun.canonicalize g.path, access, required := true
                      , from_ := .resident }
  return out

/-- The folders a resident has, and those of its tasks. -/
structure Folders where
  own   : Array PathGrant := #[]
  tasks : Array PathGrant := #[]
deriving Inhabited

/-- The folders `spec` grants, or why it may not: one reaches orchestra's own directories, or the
    spawn policy gives tasks more than the resident has. -/
def check (spec : Identity.ResidentSpec) : IO (Except String Folders) := do
  let own ← grantsOf spec.folders
  let tasks ← grantsOf spec.taskFolders
  let guarded ← (← Landrun.guardedDirs).mapM Landrun.canonicalize
  for g in own ++ tasks do
    if Landrun.reachesGuarded g g.path guarded then
      return .error s!"additional_sandbox_paths: {g.path} is, contains or lies inside orchestra's \
own data or configuration directory"
  for t in tasks do
    unless own.any fun g => Landrun.pathWithin t.path g.path && accessWithin t.access g.access do
      return .error s!"spawn_policy.additional_sandbox_paths: {t.path} ({repr t.access}) is more \
than the resident itself has"
  return .ok { own, tasks }

/-- The folders of `name` as configuration has them now: none when it is no resident, and none —
    said in the log — when its record cannot be read or may not grant what it does. -/
def current (name : String) (identities : Identity.Dir := {}) : IO Folders := do
  try
    let some idn ← withIdentityDir identities (Identity.loadIdentity name) | return {}
    let some spec := idn.resident | return {}
    match ← check spec with
    | .ok f => return f
    | .error e => throw (IO.userError e)
  catch e =>
    IO.eprintln s!"resident {name}: none of its additional_sandbox_paths are granted: {e}"
    return {}

/-- Every resident's folders, for what the daemon's own `PATH` is kept clear of. -/
def allGrants : IO (Array PathGrant) := do
  let mut out := #[]
  for idn in ← withIdentityDir {} Identity.loadAllIdentities do
    if let some spec := idn.resident then out := out ++ (← grantsOf spec.folders)
  return out

/-- What the operator should know of `folders`: which lie inside a path every agent may open, where
    a grant of their own cannot make them private, since the sandbox only ever adds access; and
    that the `local` backend keeps nothing private. -/
def warnings (cfg : AppConfig) (folders : Folders) : IO (List String) := do
  if folders.own.isEmpty then return []
  let agents := [AgentDef.claude, AgentDef.pi, AgentDef.vibe, AgentDef.agy]
  let mut everybody := #[← Landrun.canonicalize "/tmp"]
  for p in cfg.additionalSandboxPaths :: agents.map (·.sandboxPaths) do
    everybody := everybody ++ (← grantsOf p).map (·.path)
  let mut out := []
  for g in folders.own do
    if let some o := everybody.find? (Landrun.pathWithin g.path ·) then
      out := out ++ [s!"{g.path} lies inside {o}, which is open to every agent, so granting it to \
this resident does not make it private"]
  if cfg.execution.backend == "local" then
    out := out ++ ["the 'local' execution backend confines nothing, so every agent can open its \
additional_sandbox_paths"]
  return out

private def withGranted (cfg : AppConfig) (granted : Array PathGrant) : AppConfig :=
  { cfg with additionalSandboxPaths := { cfg.additionalSandboxPaths with granted } }

/-- `cfg` for a process of resident `name`'s own session. -/
def forResident (cfg : AppConfig) (name : String) (identities : Identity.Dir := {}) :
    IO AppConfig :=
  return withGranted cfg (← current name identities).own

/-- The resident a run belongs to: who queued it (`QueueNotify.residentFor`), or else the identity
    it runs as. A run that continues others belongs to whoever those belong to — a daemon's resume
    does not say who queued the first — and to nobody when two of the chain belong to different
    residents, since it would carry the folders of one into the conversation of the other. -/
def residentOf (identity apiClient spawnedBy continuesFrom : Option String) :
    IO (Option String) := do
  let direct (identity apiClient spawnedBy : Option String) : IO (Option String) := do
    let e : Queue.QueueEntry := { id := "", createdAt := "", repo := none, prompt := "", apiClient, spawnedBy }
    return (← QueueNotify.residentFor ApiClient.loadClient e).or identity
  let mut owner ← direct identity apiClient spawnedBy
  let mut next := continuesFrom
  let mut seen : List String := []
  while next.isSome do
    let some id := next | break
    if seen.contains id then break
    seen := id :: seen
    let some record ← TaskStore.loadTask id | break
    let entry ← Queue.entryForTask id
    let before ← direct record.identity (entry.bind (·.apiClient)) (entry.bind (·.spawnedBy))
    if owner.isSome && before.isSome && owner != before then return none
    owner := owner.or before
    next := record.continuesFrom
  return owner

/-- `cfg` for a task: with the folders the spawn policy of its resident gives tasks, if it has
    one. None, said in the log, when whose it is cannot be read. -/
def forTask (cfg : AppConfig) (identity apiClient spawnedBy continuesFrom : Option String)
    (identities : Identity.Dir := {}) : IO AppConfig := do
  let owner ← try residentOf identity apiClient spawnedBy continuesFrom
    catch e => do
      IO.eprintln s!"  Warning: could not tell whose task this is, so it gets no resident's \
folders: {e}"
      pure none
  let some name := owner | return withGranted cfg #[]
  return withGranted cfg (← current name identities).tasks

end Orchestra.ResidentFolders
