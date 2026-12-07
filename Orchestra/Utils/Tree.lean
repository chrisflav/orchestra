/-!
# Files the daemon writes into, removes from, and unpacks beside a tree an agent wrote

An agent can leave a symlink anywhere it can write. A daemon-side `writeFile` on a path through
such a link writes wherever the link points — the operator's configuration, the database — and a
recursive removal that follows one empties its target. So the daemon keeps its own bookkeeping out
of agent trees, writes what it must write by replacing the path rather than opening it
(`writeFileReplacing`), removes trees without following links (`removeTree`), and checks a tree it
unpacked from somewhere it does not trust before using it (`refuseEscapingSymlinks`).
-/

namespace Orchestra.Utils

/-- The kind of `p` itself, a symlink not followed; `none` when nothing is there. -/
def pathKind (p : System.FilePath) : IO (Option IO.FS.FileType) := do
  match ← p.symlinkMetadata.toBaseIO with
  | .ok md => return some md.type
  | .error _ => return none

/-- Remove `p` and everything under it, following no symlink: a link, at the top or anywhere
    below, is removed itself and its target left alone. Nothing at `p` is not an error.

    `IO.FS.removeDirAll` (Lean 4.31) does not follow links *below* the directory it is given, but
    it does read the directory it is given through one: handed a link to `~/.config`, it empties
    `~/.config` before failing to remove the link.

    A directory is made readable and writable before it is emptied, so a tree an agent left with a
    `chmod 000` directory in it still goes. Best effort: a directory owned by someone else keeps its
    mode, and the removal fails as it would have. -/
partial def removeTree (p : System.FilePath) : IO Unit := do
  match ← pathKind p with
  | none => pure ()
  | some .dir =>
    let rwx : IO.AccessRight := { read := true, write := true, execution := true }
    try IO.setAccessRights p { user := rwx } catch _ => pure ()
    for ent in ← p.readDir do removeTree ent.path
    IO.FS.removeDir p
  | some _ => IO.FS.removeFile p

/-- Write `contents` to `path` without writing through whatever is there: the new contents go to a
    fresh file beside it, which is then renamed over `path`. A rename replaces a symlink rather
    than following it, so a link an agent left at `path`, or at the temporary name, is what goes.
    The directory `path` is in is the caller's to vouch for. -/
def writeFileReplacing (path : System.FilePath) (contents : String) : IO Unit := do
  let tmp := System.FilePath.mk (path.toString ++ ".orchestra-new")
  removeTree tmp
  -- A directory where the file should be would make the rename fail.
  if (← pathKind path) == some .dir then removeTree path
  IO.FS.writeFile tmp contents
  IO.FS.rename tmp path

/-- Every path under `root`, recursively, without following symlinks into directories. -/
partial def walk (root : System.FilePath) : IO (Array System.FilePath) := do
  let mut out := #[]
  for e in ← root.readDir do
    out := out.push e.path
    if (← pathKind e.path) == some .dir then out := out ++ (← walk e.path)
  return out

/-- The symlinks under `root` that lead outside it, or nowhere — resolved on the real filesystem,
    so a chain of links is followed to where it really ends — and the links that are fine. -/
def escapingSymlinks (root : System.FilePath) : IO (Array System.FilePath) := do
  let base ← IO.FS.realPath root
  let mut bad := #[]
  for p in ← walk root do
    if (← pathKind p) == some .symlink then
      match ← (IO.FS.realPath p).toBaseIO with
      | .ok target =>
        unless target == base || target.toString.startsWith (base.toString ++ "/") do
          bad := bad.push p
      | .error _ => bad := bad.push p
  return bad

/-- Throw when `root` holds a symlink that leads outside it, or nowhere (`escapingSymlinks`).
    `what` names the tree in the message. A link within the tree is fine. -/
def refuseEscapingSymlinks (root : System.FilePath) (what : String := "the tree") : IO Unit := do
  let bad ← escapingSymlinks root
  unless bad.isEmpty do
    throw (.userError s!"{what} holds symlinks leading outside it, or nowhere: \
{bad.toList.map (·.toString)}; refusing to use it")

end Orchestra.Utils
