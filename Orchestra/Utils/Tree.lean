import Std.Data.HashMap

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

/-- Every symlink under `root`, as its path relative to `root` and its target, read without
    following anything. Not below a link to a directory, as `walk`. -/
def symlinkTargets (root : System.FilePath) : IO (Array (String × String)) := do
  -- `find` and `readlink` because Lean has no `readlink`; `-P` follows no link. Run from `root`,
  -- so each path is `./` and the path below it. Each path and target is ended by a NUL, which
  -- neither can hold. Portable rather than GNU's `-printf "%P\0%l\0"`: this runs on every
  -- backend's host. `readlink` ends its output with one newline, which `$(…)` would strip along
  -- with any the target itself ends in, so a `.` holds them in place and exactly one is dropped.
  let script := "for l do
  t=$(readlink \"$l\" && echo .) || exit 1
  t=${t%.}
  printf '%s\\000%s\\000' \"$l\" \"${t%?}\"
done"
  let out ← IO.Process.output {
    cmd := "find", cwd := root,
    args := #["-P", ".", "-mindepth", "1", "-type", "l", "-exec", "sh", "-c", script, "sh", "{}", "+"] }
  unless out.exitCode == 0 do
    throw (.userError s!"could not list the symlinks under {root}: {out.stderr.trimAscii}")
  let parts := (out.stdout.splitOn "\x00").toArray
  let mut links := #[]
  for i in [0:parts.size / 2] do
    links := links.push ((parts[2 * i]!.drop 2).toString, parts[2 * i + 1]!)
  return links

/-- Where `rel`, a path below the root of a tree whose symlinks are `links` (relative path ↦
    target), leads, resolved one component at a time the way the kernel would — but without ever
    leaving the tree: `none` as soon as a `..` would climb above its root, a link is absolute, or
    links nest deeper than the kernel would follow (40). The result is relative to the root, and
    `[]` is the root itself.

    Lexical in the root's own name: nothing here ever looks at what is above it. That is the
    point. A tree is checked where it was unpacked and then *moved* — into a slot, over a seed —
    and a link that climbs out and back in by name (`../<dir>.orchestra-incoming-…/x`), directly
    or through another link (`d -> .`, `l -> d/../…`), leads into the tree where it is checked and
    outside it once it has been moved. -/
partial def resolveWithin (links : Std.HashMap String String) (rel : String) :
    Option (List String) :=
  go (rel.splitOn "/") [] 0
where
  /-- `todo`: components still to resolve; `cur`: the link-free directory reached so far,
      innermost first. -/
  go (todo : List String) (cur : List String) (hops : Nat) : Option (List String) :=
    match todo with
    | [] => some cur.reverse
    | c :: rest =>
      if c == "" || c == "." then go rest cur hops
      else if c == ".." then
        match cur with
        | [] => none
        | _ :: up => go rest up hops
      else
        let next := c :: cur
        match links[String.intercalate "/" next.reverse]? with
        | none => go rest next hops
        | some target =>
          if hops ≥ 40 || target.startsWith "/" then none
          -- The link's target is read in the directory the link is in: `cur`.
          else go (target.splitOn "/" ++ rest) cur (hops + 1)

/-- The symlinks under `root` that lead outside it, or nowhere — and the links that are fine.

    A link is fine when it is relative, resolves without ever climbing above `root`
    (`resolveWithin` — so it still leads into the tree after the tree is moved, which is what
    every caller does with one it unpacked), and leads to something that exists. -/
def escapingSymlinks (root : System.FilePath) : IO (Array System.FilePath) := do
  let links ← symlinkTargets root
  let byPath : Std.HashMap String String := links.foldl (init := {}) fun m (p, t) => m.insert p t
  let mut bad := #[]
  for (rel, _) in links do
    let p := root / rel
    match resolveWithin byPath rel with
    | none => bad := bad.push p
    | some _ =>
      -- What it resolved to is inside `root` by construction; whether it is there is the
      -- filesystem's to say.
      match ← (IO.FS.realPath p).toBaseIO with
      | .ok _ => pure ()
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
