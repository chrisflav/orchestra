import Orchestra.Effects.MemoryDirs
import Orchestra.Queue
import Orchestra.TaskStore

/-!
# Moving an old memory tree into the per-repository layout

`Orchestra.Effects.MemoryDirs` describes the layout: `<data>/memory/_global` and
`<data>/memory/<owner>/<name>`, side by side. The layout before it had global memory at
`<data>/memory` itself, and each repository's directory inside it as `<owner>-<name>`.

`migrate` moves an old tree into the new one. It runs at start-up — `Daemon.run` and
`orchestra run` call `ensure` — and is idempotent: a tree carrying the layout marker is left alone.

What an old top-level entry was cannot be read off the entry itself: global memory is whatever the
agents wrote there, directories included, and `<owner>-<name>` does not say where the owner ends.
So it is decided against the repositories this instance has run tasks for (`knownRepositories`):

- a directory whose name is `<owner>-<name>` for exactly one of them becomes that repository's;
- one whose name fits several of them (`a-b/c` and `a/b-c`) goes to `_unclaimed`, which no task is
  given, for the operator to sort out;
- everything else becomes global memory, which it already was.

A crash part-way is picked up where it stopped. Every top-level entry is first moved into a
staging directory, and only once that is complete (`.staged`) are they moved to their places —
otherwise a rerun could not tell a new `<owner>` directory from an old global one. The layout
marker is written before the staging directory is removed, so a rerun never restages a tree that
is already in the new layout.
-/

namespace Orchestra.MemoryLayout

/-- Where one top-level entry of an old tree goes. -/
inductive Target where
  | global
  | project (upstream : Repository)
  | unclaimed
deriving BEq, Repr

/-- The directory name the old layout gave `upstream`. -/
def legacyProjectName (upstream : Repository) : String :=
  s!"{upstream.owner}-{upstream.name}"

/-- Where the old top-level entry `name` goes, given the repositories in `known`. -/
def plan (known : List Repository) (name : String) (isDir : Bool) : Target :=
  if !isDir then .global else
  let matching := known.filter (legacyProjectName · == name)
  -- Distinct repositories, as GitHub counts them; two spellings of one are one directory.
  let distinct := matching.foldl (init := ([] : List Repository)) fun acc r =>
    if acc.any (fun a => a.owner.toLower == r.owner.toLower && a.name.toLower == r.name.toLower)
    then acc else acc ++ [r]
  match distinct with
  | [] => .global
  | [r] => .project r
  | _ => .unclaimed

/-- The name of the directory, under `<data>/memory`, holding what the migration could not
    attribute. No task is given it. -/
def unclaimedName : String := "_unclaimed"

private def stagingName : String := "_migrating"
private def stagedMarker : String := ".staged"

/-- Move `src` to `dst`, or, if `dst` is taken, to a free name in `_unclaimed`. Returns where it
    went. -/
private def place (memBase src dst : System.FilePath) (name : String) : IO System.FilePath := do
  let dst ← if ← dst.pathExists then do
      let unclaimed := memBase / unclaimedName
      IO.FS.createDirAll unclaimed
      let mut i := 0
      let mut cand := unclaimed / name
      while ← cand.pathExists do
        i := i + 1
        cand := unclaimed / s!"{name}.{i}"
      pure cand
    else pure dst
  if let some parent := dst.parent then IO.FS.createDirAll parent
  IO.FS.rename src dst
  return dst

/-- Hold an exclusive lock on `<memBase>.lock`, next to the tree, while `act` runs: the daemon and
    `orchestra run` both migrate at start-up, and two migrations at once would interleave. The
    lock file is outside the tree, so it is neither staged nor counted as content. -/
private def withMigrationLock (memBase : System.FilePath) (act : IO α) : IO α := do
  let lockPath := memBase.withFileName s!".{memBase.fileName.getD "memory"}.lock"
  if let some parent := lockPath.parent then IO.FS.createDirAll parent
  let h ← IO.FS.Handle.mk lockPath .append
  h.lock
  try act finally h.unlock

/-- Whether the top-level entry `name` of a tree that already has `_global` is in the current
    layout: `_global` itself, `_unclaimed`, or the directory of an owner in `known`. -/
private def alreadyPlaced (known : List Repository) (name : String) : Bool :=
  name == MemoryDir.globalName || name == unclaimedName ||
    known.any (·.owner.toLower == name)

/-- Move the tree at `memBase` into the current layout, deciding what each old top-level entry was
    against `known` (`plan`). Returns one line per entry moved, for the log. A tree already in the
    current layout is left as it is.

    The steps, each of which a rerun after a crash picks up: stage every top-level entry, mark the
    staging complete (`.staged`), place each staged entry, write the layout marker, and only then
    remove the staging directory. A staging directory left behind next to a current marker is
    what a crash during that last step leaves, and is removed. A tree that already has `_global`
    but no marker is not restaged wholesale: `_global`, `_unclaimed` and the known owners'
    directories stay where they are, so none of them can end up inside global memory. -/
def migrate (memBase : System.FilePath) (known : List Repository) : IO (Array String) :=
  withMigrationLock memBase do
  let staging := memBase / stagingName
  if ← MemoryDir.layoutCurrent memBase then
    if ← staging.pathExists then IO.FS.removeDirAll staging
    return #[]
  IO.FS.createDirAll memBase
  -- First: everything at the top level into the staging directory.
  unless ← (staging / stagedMarker).pathExists do
    let hasGlobal ← (memBase / MemoryDir.globalName).pathExists
    IO.FS.createDirAll staging
    for e in ← memBase.readDir do
      if e.fileName == stagingName then continue
      if hasGlobal && alreadyPlaced known e.fileName then continue
      IO.FS.rename e.path (staging / e.fileName)
    IO.FS.writeFile (staging / stagedMarker) ""
  -- Then: each staged entry to its place.
  let mut log := #[]
  for e in ← staging.readDir do
    if e.fileName == stagedMarker then continue
    let isDir ← e.path.isDir
    let target := plan known e.fileName isDir
    let dst := match target with
      | .global => memBase / MemoryDir.globalName / e.fileName
      | .project r => memBase / r.owner.toLower / r.name.toLower
      | .unclaimed => memBase / unclaimedName / e.fileName
    let placed ← place memBase e.path dst e.fileName
    let what := match target with
      | .global => "global memory"
      | .project r => s!"the memory of {r}"
      | .unclaimed => "unclaimed (it fits more than one repository)"
    log := log.push s!"{e.fileName} -> {placed} ({what})"
  IO.FS.createDirAll (memBase / MemoryDir.globalName)
  -- The marker before the clean-up: from here on a rerun only removes the staging directory.
  Utils.writeFileAtomically (memBase / MemoryDir.layoutMarker) MemoryDir.layoutVersion
  IO.FS.removeDirAll staging
  return log

/-- The repositories this instance has queued or run tasks for: the upstream of every queue entry
    and task record. Memory is keyed by upstream, so forks would only add chances of an ambiguous
    match. -/
def knownRepositories : IO (List Repository) := do
  let mut known : Array Repository := #[]
  for e in ← Queue.loadAllEntries do
    if let some r := e.repo then known := known.push r.upstream
  for t in ← TaskStore.loadAllTasks do
    if let some r := t.repo then known := known.push r.upstream
  return known.toList.eraseDups

/-- Bring `<data>/memory` into the current layout if it is not already, printing what moved. A
    tree that does not exist yet, or is empty, just gets the marker, without loading every queue
    entry and task record. -/
def ensureAt (memBase : System.FilePath) : IO Unit := do
  if ← MemoryDir.layoutCurrent memBase then return
  -- Bind the existence check first: `(← a) || (← b)` would run `readDir` on a missing directory.
  let present ← memBase.pathExists
  let empty ← if present then do
      let entries ← memBase.readDir
      pure entries.isEmpty
    else pure true
  if empty then
    MemoryDir.ensureLayout memBase
    return
  let log ← migrate memBase (← knownRepositories)
  unless log.isEmpty do
    IO.println s!"Moved {memBase} into the per-repository memory layout:"
    for line in log do IO.println s!"  {line}"

/-- `ensureAt` for `<data>/memory`. -/
def ensure : IO Unit := do
  ensureAt ((← Dirs.dataBase) / "memory")

end Orchestra.MemoryLayout
