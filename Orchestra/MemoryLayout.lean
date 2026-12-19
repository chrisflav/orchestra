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
otherwise a rerun could not tell a new `<owner>` directory from an old global one.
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

/-- Move the tree at `memBase` into the current layout, deciding what each old top-level entry was
    against `known` (`plan`). Returns one line per entry moved, for the log. A tree already in the
    current layout is left as it is. -/
def migrate (memBase : System.FilePath) (known : List Repository) : IO (Array String) := do
  if ← MemoryDir.layoutCurrent memBase then return #[]
  IO.FS.createDirAll memBase
  let staging := memBase / stagingName
  -- First: everything at the top level into the staging directory.
  unless ← (staging / stagedMarker).pathExists do
    IO.FS.createDirAll staging
    for e in ← memBase.readDir do
      if e.fileName == stagingName then continue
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
  IO.FS.removeFile (staging / stagedMarker)
  IO.FS.removeDirAll staging
  Utils.writeFileAtomically (memBase / MemoryDir.layoutMarker) MemoryDir.layoutVersion
  return log

/-- The repositories this instance has queued or run tasks for: the upstreams and forks of every
    queue entry and task record. -/
def knownRepositories : IO (List Repository) := do
  let mut known : Array Repository := #[]
  for e in ← Queue.loadAllEntries do
    if let some r := e.repo then known := known.push r.upstream |>.push r.fork
  for t in ← TaskStore.loadAllTasks do
    if let some r := t.repo then known := known.push r.upstream |>.push r.fork
  return known.toList.eraseDups

/-- Bring `<data>/memory` into the current layout if it is not already, printing what moved. -/
def ensure : IO Unit := do
  let memBase := (← Dirs.dataBase) / "memory"
  if ← MemoryDir.layoutCurrent memBase then return
  let log ← migrate memBase (← knownRepositories)
  unless log.isEmpty do
    IO.println s!"Moved {memBase} into the per-repository memory layout:"
    for line in log do IO.println s!"  {line}"

end Orchestra.MemoryLayout
