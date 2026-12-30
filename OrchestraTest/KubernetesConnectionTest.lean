import OrchestraTest.TestM
import Orchestra

open Orchestra
open Orchestra.Exec

/-!
# Writes into a pod over a connection that stalls or drops

Starting a task writes into its pod through `kubectl exec`: the run helper and each command's
environment (`putFile`), the directories (`mkdirInPod`), the checkout and the other staged
directories (`stageIn`). The connection each of those goes over is the API server's to the node's
kubelet, and it can stall without failing, or drop. A stall used to hold the task, and its slot,
for ever; a drop failed the task.

So each is run against a stand-in for `kubectl` that does what such a connection does: hangs, drops
once (half way through the archive, for a copy), drops every time, or fails for a reason of the
pod's own. The writes are bounded (`Config.kubectlTimeoutSeconds`, `copyBoundSeconds`), tried again
when the connection is what failed (`retryOnConnection`), and otherwise fail at once with what the
pod said. `openSession` over a pod that cannot be written to fails, naming the write, and deletes
the pod.
-/

namespace OrchestraTest.KubernetesConnection

open Orchestra.Exec.Kubernetes

private def withScratch (label : String) (act : System.FilePath → IO α) : IO α := do
  let root := System.FilePath.mk "/tmp" / s!"orchestra-{label}-{← IO.monoNanosNow}"
  IO.FS.createDirAll root
  try act root
  finally try Utils.removeTree root catch _ => pure ()

/-- What a dropped connection to the kubelet looks like on `kubectl exec`'s standard error, as
    the cluster said it. -/
private def droppedError : String :=
  "error: unable to upgrade connection: error dialing backend: EOF"

/-- A stand-in for `kubectl` in `root`. Every call is logged to `root/calls`. Anything but an
    `exec` succeeds and says nothing (the pod is created, ready, deleted). An `exec` runs what
    follows `--` here, on this machine, unless `root/mode` says otherwise:

    - `hang`: it never answers, leaving its pid in `root/hung`;
    - `drop-once`: the first `exec` lets 3 KiB of its input through and then drops;
    - `stale`: the first `exec` drops for the daemon, but what it started in the pod goes on: it
      has 3 KiB of its input at once, and the next 4 KiB (or as many bytes as `root/tail` says;
      not the rest) only once the second `exec` has finished, which waits for it to end;
    - `drop`: every `exec` drops;
    - `real`: every `exec` fails as a `tar` in the pod that may not write would;
    - `create-hang`: a `create` never answers; everything else succeeds. -/
private def fakeKubectl (root : System.FilePath) (mode : String) : IO System.FilePath := do
  let kubectl := root / "kubectl"
  IO.FS.writeFile (root / "mode") mode
  IO.FS.writeFile kubectl s!"#!/bin/sh
echo \"$1 $2 $3 $4 $5\" >> '{root}/calls'
mode=$(cat '{root}/mode')
case \" $* \" in
  *' create '*) [ \"$mode\" = create-hang ] && exec sleep 600; exit 0 ;;
  *' exec '*) ;;
  *) exit 0 ;;
esac
n=$(( $(cat '{root}/n' 2>/dev/null || echo 0) + 1 ))
echo $n > '{root}/n'
while [ \"$#\" -gt 0 ] && [ \"$1\" != \"--\" ]; do shift; done
shift
case $mode in
  hang) echo $$ > '{root}/hung'; exec sleep 600 ;;
  drop-once)
    if [ $n -eq 1 ]; then
      head -c 3072 | \"$@\" 2>/dev/null
      cat > /dev/null
      echo '{droppedError}' >&2
      exit 1
    fi ;;
  stale)
    if [ $n -eq 1 ]; then
      cat > '{root}/stale.tar'
      ( \{ head -c 3072 '{root}/stale.tar'
          while [ ! -e '{root}/go' ]; do sleep 0.05; done
          tail -c +3073 '{root}/stale.tar' |
            head -c $(cat '{root}/tail' 2>/dev/null || echo 4096); } | \"$@\"
        touch '{root}/stale-done' ) > /dev/null 2>&1 < /dev/null &
      sleep 0.5
      echo '{droppedError}' >&2
      exit 1
    fi
    \"$@\"; rc=$?
    touch '{root}/go'
    while [ ! -e '{root}/stale-done' ]; do sleep 0.05; done
    exit $rc ;;
  drop) cat > /dev/null; echo '{droppedError}' >&2; exit 1 ;;
  real) cat > /dev/null; echo 'tar: ./f: Cannot open: Permission denied' >&2; exit 2 ;;
esac
exec \"$@\"
"
  IO.FS.createDirAll (root / "markers")
  let out ← IO.Process.output { cmd := "chmod", args := #["+x", kubectl.toString] }
  unless out.exitCode == 0 do throw (.userError s!"chmod: {out.stderr}")
  return kubectl

/-- A configuration for the stand-in: one second for a call, retries a tenth of a second apart,
    the attempts' markers (`supersedeScript`) beside it. -/
private def configFor (kubectl : System.FilePath) : Config :=
  { kubectl := kubectl.toString, mcpHost := "localhost", kubectlTimeoutSeconds := 1
    connectionRetryMs := 100
    markerDir := ((kubectl.parent.getD ".") / "markers").toString }

/-- How many `exec`s the stand-in was asked for. -/
private def execCalls (root : System.FilePath) : IO Nat := do
  let calls ← try IO.FS.readFile (root / "calls") catch _ => pure ""
  return (calls.splitOn "\n").filter (fun l => (l.splitOn " exec ").length > 1) |>.length

/-- What `act` threw, or `none` if it did not. -/
private def thrown (act : IO Unit) : IO (Option String) := do
  try act; return none
  catch e => return some (toString e)

private def contains (s part : String) : Bool := (s.splitOn part).length > 1

/-! ## Which failures are the connection's -/

@[test]
def connectionFailuresAreTold : Test := do
  TestM.assert (connectionFailure droppedError) "a connection the kubelet dropped"
  TestM.assert (connectionFailure "Defaulted container \"agent\" out of: agent\nerror: unable \
to upgrade connection: error dialing backend: dial tcp 10.0.0.7:10250: i/o timeout")
    "the kubelet not reached"
  TestM.assert (connectionFailure "did not finish within 60s; killed") "a call that stalled"
  TestM.assert (connectionFailure "error: error sending request: Post \"https://api:6443/api/v1/\
namespaces/o/pods/p/exec\": EOF\ntar: -: Wrote only 4096 of 10240 bytes")
    "a stream cut off under the daemon's tar"
  TestM.assert (!connectionFailure "tar: ./f: Cannot open: Permission denied")
    "not what the pod's tar said"
  TestM.assert (!connectionFailure "error: unable to upgrade connection: container not found \
(\"agent\")") "not a container that is gone, in the same words"
  TestM.assert (!connectionFailure "Error from server (NotFound): pods \"p\" not found")
    "not a pod that is gone"
  TestM.assert (!connectionFailure "tar: Unexpected EOF in archive\ntar: Error is not recoverable")
    "not a tar that read a cut stream, on its own"
  TestM.assert (connectionFailure "error: http2: server sent GOAWAY and closed the connection")
    "an API server going away"
  TestM.assert (connectionFailure "error: context deadline exceeded") "a deadline"
  TestM.assert (connectionFailure "dial tcp 10.0.0.7:10250: connect: connection timed out")
    "a connection that timed out"
  TestM.assert (connectionFailure "error: unable to upgrade connection: 503 Service Unavailable")
    "an API server that cannot answer"

@[test]
def copyBoundGrowsWithTheCopy : Test := do
  let cfg : Config := { mcpHost := "h" }
  TestM.assertEqual (copyBoundSeconds cfg 0) 60 (msg := "an empty copy gets a call's time")
  TestM.assertEqual (copyBoundSeconds cfg (300 * 1048576) 0) 1260
    (msg := "300 MiB get twenty minutes more at the default 256 KiB/s")
  TestM.assertEqual (copyBoundSeconds cfg 0 100000) 450
    (msg := "a hundred thousand empty files cost a KiB each")
  match Config.fromJson (Lean.Json.mkObj [("mcp_host", .str "h"),
      ("kubectl_timeout_seconds", .num 30), ("copy_bytes_per_second", .num 0)]) with
  | .ok c =>
    TestM.assertEqual c.kubectlTimeoutSeconds 30 (msg := "kubectl_timeout_seconds is read")
    TestM.assertEqual c.copyBytesPerSecond 1 (msg := "a rate of nothing is read as the least")
  | .error e => TestM.fail e

@[test]
def treeSizeLeavesOutTheExcludes : Test := do
  let n ← withScratch "k8s-tree-bytes" fun root => do
    IO.FS.createDirAll (root / "src" / ".lake")
    IO.FS.writeFile (root / "src" / "a") "12345"
    IO.FS.writeFile (root / "src" / ".lake" / "big") (String.ofList (List.replicate 1000 'x'))
    IO.FS.createDirAll (root / "src" / "mem")
    IO.FS.writeFile (root / "src" / "mem" / "m") "123"
    treeSize (root / "src") #[".lake", "./mem"]
  TestM.assertEqual n (5, 1) (msg := "only what is not excluded or staged on its own")

/-! ## Writing a file -/

@[test]
def putFileGetsThroughADroppedConnection : Test := do
  let (contents, calls) ← withScratch "k8s-put-drop-once" fun root => do
    let kubectl ← fakeKubectl root "drop-once"
    IO.FS.createDirAll (root / "pod")
    putFile (configFor kubectl) "pod" (root / "pod" / "env").toString "A=1\n"
    return (← IO.FS.readFile (root / "pod" / "env"), ← execCalls root)
  TestM.assertEqual contents "A=1\n" (msg := "the file is written")
  TestM.assertEqual calls 2 (msg := "on the second attempt")

@[test]
def putFileFailsOnAConnectionThatKeepsDropping : Test := do
  let (err, calls) ← withScratch "k8s-put-drop" fun root => do
    let kubectl ← fakeKubectl root "drop"
    IO.FS.createDirAll (root / "pod")
    let err ← thrown (putFile (configFor kubectl) "pod" (root / "pod" / "env").toString "A=1\n")
    return (err, ← execCalls root)
  TestM.assertEqual calls connectionAttempts (msg := "tried as often as it may be")
  match err with
  | some e =>
    TestM.assert (contains e "could not write" && contains e "error dialing backend")
      s!"and then fails, naming the file and the connection: {e}"
  | none => TestM.fail "a write that never got through did not fail"

@[test]
def putFileDoesNotRetryARealFailure : Test := do
  let (err, calls) ← withScratch "k8s-put-real" fun root => do
    let kubectl ← fakeKubectl root "real"
    IO.FS.createDirAll (root / "pod")
    let err ← thrown (putFile (configFor kubectl) "pod" (root / "pod" / "env").toString "A=1\n")
    return (err, ← execCalls root)
  TestM.assertEqual calls 1 (msg := "a failure of the pod's own is not tried again")
  match err with
  | some e => TestM.assert (contains e "Permission denied") s!"and says what the pod said: {e}"
  | none => TestM.fail "a write the pod refused did not fail"

@[test]
def mkdirInPodGetsThroughADroppedConnection : Test := do
  let (made, calls) ← withScratch "k8s-mkdir-drop-once" fun root => do
    let kubectl ← fakeKubectl root "drop-once"
    mkdirInPod (configFor kubectl) "pod" (root / "pod" / "a" / "b").toString
    return (← (root / "pod" / "a" / "b").isDir, ← execCalls root)
  TestM.assert made "the directory is made"
  TestM.assertEqual calls 2 (msg := "on the second attempt")

/-! ## Copying a directory -/

/-- A directory worth more than one 3 KiB cut: files in a subdirectory, a symlink, and a file
    larger than the cut, so the first attempt leaves one half written. -/
private def makeTree (dir : System.FilePath) : IO Unit := do
  IO.FS.createDirAll (dir / "sub")
  IO.FS.writeFile (dir / "a") "a\n"
  IO.FS.writeFile (dir / "sub" / "b") (String.ofList (List.replicate 8000 'b'))
  IO.FS.writeFile (dir / "z") (String.ofList (List.replicate 5000 'z'))
  let out ← IO.Process.output { cmd := "ln", args := #["-s", "a", (dir / "link").toString] }
  unless out.exitCode == 0 do throw (.userError s!"ln: {out.stderr}")

@[test]
def stageInCopiesAgainOverAHalfCopy : Test := do
  let (same, calls) ← withScratch "k8s-stage-drop-once" fun root => do
    let kubectl ← fakeKubectl root "drop-once"
    makeTree (root / "src")
    IO.FS.createDirAll (root / "pod")
    stageIn (configFor kubectl) "pod" (root / "src").toString (root / "pod").toString
    let diff ← IO.Process.output
      { cmd := "diff", args := #["-r", "--no-dereference", (root / "src").toString,
          (root / "pod").toString] }
    return (diff.exitCode == 0, ← execCalls root)
  TestM.assertEqual calls 2 (msg := "the copy cut off half way is made again")
  TestM.assert same "and the tree in the pod is the tree, whole"

/-- The bad order: the first attempt's stream stalls, the daemon gives up on it and copies again,
    and only after that copy has finished does the stalled stream deliver more. A `tar` in the pod
    left to read it would unlink files the second attempt wrote and leave one cut off; the second
    attempt stopped it before it began (`supersedeScript`). -/
@[test]
def stageInIsNotUndoneByAStaleAttempt : Test := do
  let (same, calls) ← withScratch "k8s-stage-stale" fun root => do
    let kubectl ← fakeKubectl root "stale"
    -- Ten files of 3000 bytes, 3584 in the archive each: the stale input ends inside the fifth,
    -- whose header it carries, so a `tar` left reading it would make that file again, cut off.
    IO.FS.writeFile (root / "tail") "12288"
    for i in [0:10] do
      IO.FS.createDirAll (root / "src")
      IO.FS.writeFile (root / "src" / s!"f{i}") (String.ofList (List.replicate 3000 'f'))
    IO.FS.createDirAll (root / "pod")
    stageIn (configFor kubectl) "pod" (root / "src").toString (root / "pod").toString
    let diff ← IO.Process.output
      { cmd := "diff", args := #["-r", "--no-dereference", (root / "src").toString,
          (root / "pod").toString] }
    return (diff.exitCode == 0, ← execCalls root)
  TestM.assertEqual calls 2 (msg := "copied again after the first attempt dropped")
  TestM.assert same "and the stale attempt's input, arriving after, changes nothing"

@[test]
def putFileIsNotUndoneByAStaleAttempt : Test := do
  let contents ← withScratch "k8s-put-stale" fun root => do
    let kubectl ← fakeKubectl root "stale"
    IO.FS.createDirAll (root / "pod")
    let big := String.ofList (List.replicate 9000 'e')
    putFile (configFor kubectl) "pod" (root / "pod" / "env").toString big
    return (← IO.FS.readFile (root / "pod" / "env")).length
  TestM.assertEqual contents 9000 (msg := "the file the retry wrote stays whole")

@[test]
def stageInStalledIsKilledAndFails : Test := do
  let (err, calls, hungAlive, tookMs) ← withScratch "k8s-stage-hang" fun root => do
    let kubectl ← fakeKubectl root "hang"
    makeTree (root / "src")
    IO.FS.createDirAll (root / "pod")
    let started ← IO.monoMsNow
    let err ← thrown <|
      stageIn (configFor kubectl) "pod" (root / "src").toString (root / "pod").toString
    let tookMs := (← IO.monoMsNow) - started
    -- The last stand-in that hung is gone with the pipeline it was in.
    let pid := (← IO.FS.readFile (root / "hung")).trimAscii.toString
    let alive ← IO.Process.output { cmd := "kill", args := #["-0", pid] }
    return (err, ← execCalls root, alive.exitCode == 0, tookMs)
  TestM.assertEqual calls connectionAttempts (msg := "a stall is the connection's, tried again")
  TestM.assert (!hungAlive) "the kubectl that hung is killed, not left behind"
  TestM.assert (tookMs < 15000) s!"within the bound, not for ever ({tookMs} ms)"
  match err with
  | some e =>
    TestM.assert (contains e "could not copy" && contains e "did not finish within 1s")
      s!"and then fails, saying it stalled: {e}"
  | none => TestM.fail "a copy that never finished did not fail"

/-! ## Opening a session -/

@[test]
def openSessionOverAStalledPodFailsAndDeletesIt : Test := do
  let (err, deleted) ← withScratch "k8s-open-hang" fun root => do
    let kubectl ← fakeKubectl root "hang"
    IO.FS.createDirAll (root / "work")
    IO.FS.writeFile (root / "work" / "README") "hi\n"
    let spec : SessionSpec := {
      workdir := root / "work", label := "t-1"
      grants := #[{ path := (root / "work").toString, access := .rwx, from_ := .orchestra }] }
    let err ← thrown (discard <| openSession (configFor kubectl) spec)
    let calls ← IO.FS.readFile (root / "calls")
    return (err, contains calls "delete pod")
  match err with
  | some e =>
    TestM.assert (contains e "could not write" && contains e "did not finish within")
      s!"the task fails, naming the write that stalled: {e}"
  | none => TestM.fail "a session over a pod that cannot be written to opened"
  TestM.assert deleted "and the pod is deleted"

@[test]
def openSessionWhoseCreateStallsDeletesThePod : Test := do
  let (err, deleted) ← withScratch "k8s-create-hang" fun root => do
    let kubectl ← fakeKubectl root "create-hang"
    IO.FS.createDirAll (root / "work")
    let spec : SessionSpec := {
      workdir := root / "work", label := "t-2"
      grants := #[{ path := (root / "work").toString, access := .rwx, from_ := .orchestra }] }
    let err ← thrown (discard <| openSession (configFor kubectl) spec)
    let calls ← IO.FS.readFile (root / "calls")
    return (err, contains calls "delete pod orchestra-")
  match err with
  | some e =>
    TestM.assert (contains e "could not create pod" && contains e "did not finish within")
      s!"the task fails, saying the create stalled: {e}"
  | none => TestM.fail "a session whose pod create stalled opened"
  TestM.assert deleted "and the pod it may have made is deleted by name"

/-! ## A checkout that borrows its objects -/

/-- `git args` in `cwd`, with an identity, failing the test on an error; its output, trimmed. -/
private def git (cwd : System.FilePath) (args : Array String) : IO String := do
  let out ← IO.Process.output { cmd := "git", cwd := cwd, args := #["-c", "user.name=t", "-c", "user.email=t@example.invalid"] ++ args }
  unless out.exitCode == 0 do throw (.userError s!"git {args}: {out.stderr}")
  return out.stdout.trimAscii.toString

private def mentions (hay needle : String) : Bool := (hay.splitOn needle).length > 1

/-- A repository at `dir` with one commit holding `size` random bytes, packed: its objects are then
    as large as the file, and plain to measure. -/
private def repoWithPack (dir : System.FilePath) (size : Nat) (subject : String) : IO Unit := do
  IO.FS.createDirAll dir
  discard <| git dir #["init", "-q"]
  let random := s!"head -c {size} /dev/urandom > big"
  discard <| IO.Process.output { cmd := "sh", cwd := dir, args := #["-c", random] }
  discard <| git dir #["add", "big"]
  discard <| git dir #["commit", "-q", "-m", subject]
  discard <| git dir #["gc", "-q"]

/-- The pack files under `objects`, by name. -/
private def packsIn (objects : System.FilePath) : IO (List String) := do
  let dir := objects / "pack"
  unless ← dir.pathExists do return []
  return ((← dir.readDir).map (·.fileName)).toList.filter (·.endsWith ".pack")

/-- `act` with `Dirs.dataBase` at `root`. -/
private def withDataAt (root : System.FilePath) (act : IO α) : IO α := do
  let previous ← Dirs.dataBaseOverride.get
  Dirs.setDataBaseOverride (some root)
  try act finally Dirs.setDataBaseOverride previous

/-- A per-task checkout cloned from the cache (`Repo.cloneBorrowing`), with a commit of its own on
    top, is copied into the pod whole: the cache's objects are copied in beside the checkout's
    own, and the pod's repository borrows nothing — its `alternates` is not there, and `git fsck`
    finds every object. On the host the checkout holds only its own new objects.

    The data directory is reached through a symlink, as an operator's may be. The checkout's
    `alternates` names the cache's real path, which is the one the task runner passes
    (`Repo.cacheObjectsDir`), so the history arrives; told to expect the linked spelling instead,
    the staging fails rather than leaving the pod a checkout without it. -/
@[test]
def stageInGivesABorrowingCheckoutItsObjects : Test := do
  let fork : Repository := { owner := "acme", name := "widgets" }
  let (alternatesInPod, fsckOk, log, written, hostObjects, cacheObjects, linkedRefused) ←
      withScratch "k8s-stage-borrowed" fun root => do
    let kubectl ← fakeKubectl root "plain"
    let realData := root / "real-data"
    IO.FS.createDirAll realData
    let data := root / "data"
    discard <| IO.Process.output { cmd := "ln", args := #["-s", realData.toString, data.toString] }
    withDataAt data do
      let cache ← Repo.clonePath fork
      repoWithPack cache 300000 "in the cache"
      let src := root / "src"
      Repo.cloneBorrowing fork fork cache src
      IO.FS.writeFile (src / "new") "the task's own\n"
      discard <| git src #["add", "new"]
      discard <| git src #["commit", "-q", "-m", "in the checkout"]
      let expected ← Repo.cacheObjectsDir fork
      let written ← IO.FS.readFile (src / ".git" / "objects" / "info" / "alternates")
      let pod := root / "pod"
      IO.FS.createDirAll pod
      stageIn (configFor kubectl) "pod" src.toString pod.toString (workspace := true)
        (borrow := some expected)
      let fsck ← IO.Process.output { cmd := "git", args := #["fsck", "--full"], cwd := pod }
      let du (d : System.FilePath) : IO Nat := do
        let out ← IO.Process.output { cmd := "du", args := #["-sk", d.toString] }
        return ((out.stdout.splitOn "\t").headD "0").trimAscii.toString.toNat!
      let pod2 := root / "pod2"
      IO.FS.createDirAll pod2
      let linkedRefused ← try
          stageIn (configFor kubectl) "pod" src.toString pod2.toString (workspace := true)
            (borrow := some (Repo.cacheObjectsPath cache))
          pure false
        catch e => pure (mentions (toString e) "refusing to stage")
      return (← (pod / ".git" / "objects" / "info" / "alternates").pathExists,
        fsck.exitCode == 0, ← git pod #["log", "--format=%s"],
        written.trimAscii.toString == (realData / "repos" / "acme" / "widgets" / ".git" /
          "objects").toString,
        ← du (src / ".git" / "objects"), ← du (cache / ".git" / "objects"), linkedRefused)
  TestM.assert written "the checkout's alternates names the cache's real path"
  TestM.assert (!alternatesInPod) "the pod's repository borrows nothing"
  TestM.assert fsckOk "and holds every object it needs"
  TestM.assertEqual log "in the checkout\nin the cache"
  TestM.assert (hostObjects < cacheObjects)
    s!"on the host the checkout holds its own objects only ({hostObjects} KiB, the cache {cacheObjects} KiB)"
  TestM.assert linkedRefused "an entry other than the expected spelling fails the staging"

/-- A workspace checkout's `alternates` must name exactly the store the daemon says it borrows. Any
    other entry — another store, a relative or linked spelling of the same one, an entry when
    none is expected — fails, as does an `alternates` that is not a regular file. -/
@[test]
def onlyTheExpectedObjectStoreIsBorrowed : Test := do
  let results ← withScratch "k8s-borrowed-form" fun root => do
    let good := root / "cache" / ".git" / "objects"
    let other := root / "other" / ".git" / "objects"
    for d in [good, other] do IO.FS.createDirAll d
    let link := root / "link"
    discard <| IO.Process.output { cmd := "ln", args := #["-s", (root / "cache").toString, link.toString] }
    let co := root / "co"
    let file := co / ".git" / "objects" / "info" / "alternates"
    IO.FS.createDirAll (co / ".git" / "objects" / "info")
    let attempt (contents : String) (expected : Option System.FilePath) :
        IO (Except String (List String)) := do
      Utils.removeTree file
      IO.FS.writeFile file contents
      try
        let dirs ← borrowedObjectDirs co expected
        return .ok (dirs.map (·.toString.drop root.toString.length |>.toString)).toList
      catch e => return .error (toString e)
    let ok ← attempt s!"# the cache\n{good}\n\n" (some good)
    let another ← attempt s!"{good}\n{other}\n" (some good)
    let relative ← attempt "../../../cache/.git/objects\n" (some good)
    let linked ← attempt s!"{link / ".git" / "objects"}\n" (some good)
    let unexpected ← attempt s!"{good}\n" none
    let comments ← attempt "# nothing\n" none
    Utils.removeTree file
    let none_ ← (borrowedObjectDirs co (some good)).toBaseIO
    discard <| IO.Process.output { cmd := "ln", args := #["-s", (root / "x").toString, file.toString] }
    let linkFile ← (borrowedObjectDirs co (some good)).toBaseIO
    return (ok, another, relative, linked, unexpected, comments,
      none_.toOption.map (·.size), linkFile.toOption.isNone)
  let (ok, another, relative, linked, unexpected, comments, missing, linkRefused) := results
  TestM.assert (ok.toOption == some ["/cache/.git/objects"]) s!"the expected store: {repr ok}"
  for (what, r) in [("another store", another), ("a relative path", relative),
                    ("a linked spelling", linked), ("an unexpected entry", unexpected)] do
    TestM.assert (match r with | .error e => mentions e "refusing to stage" | _ => false)
      s!"{what} fails the staging: {repr r}"
  TestM.assert (comments.toOption == some []) "comments alone borrow nothing"
  TestM.assert (missing == some 0) "no alternates, nothing borrowed"
  TestM.assert linkRefused "an alternates that is a link fails"

/-- A staged tree that is not the workspace — a seed exported from a pod, a memory directory — is
    never read for borrowed objects, and carries no `alternates` file into the pod, at any depth:
    a repository an agent left in a seed, pointing at another repository's object store on this
    machine, gets none of that store copied in. The workspace's own nested repositories (a
    submodule's store) lose theirs as well. -/
@[test]
def aSeedsAlternatesAreNeverFollowedNorCarried : Test := do
  let (inPod, otherPacks, podPacks, wsNested, wsTop) ← withScratch "k8s-seed-alternates" fun root => do
    let kubectl ← fakeKubectl root "plain"
    let other := root / "other"
    repoWithPack other 100000 "someone else's"
    let otherObjects := other / ".git" / "objects"
    let seed := root / "seed"
    repoWithPack (seed / "deep" / "repo") 1000 "the seed's"
    IO.FS.createDirAll (seed / ".git" / "objects" / "info")
    for d in [seed / ".git", seed / "deep" / "repo" / ".git"] do
      IO.FS.writeFile (d / "objects" / "info" / "alternates") s!"{otherObjects}\n"
    let pod := root / "pod"
    IO.FS.createDirAll pod
    stageIn (configFor kubectl) "pod" seed.toString pod.toString
    -- A workspace whose nested repository names the other store; its own names nothing.
    let ws := root / "ws"
    repoWithPack ws 1000 "the workspace's"
    IO.FS.createDirAll (ws / "sub" / ".git" / "objects" / "info")
    IO.FS.writeFile (ws / "sub" / ".git" / "objects" / "info" / "alternates") s!"{otherObjects}\n"
    let wsPod := root / "ws-pod"
    IO.FS.createDirAll wsPod
    stageIn (configFor kubectl) "pod" ws.toString wsPod.toString (workspace := true)
    let any (dirs : List System.FilePath) : IO Bool :=
      dirs.anyM fun d => (d / "objects" / "info" / "alternates").pathExists
    return (← any [pod / ".git", pod / "deep" / "repo" / ".git"], ← packsIn otherObjects,
      (← packsIn (pod / ".git" / "objects")) ++ (← packsIn (pod / "deep" / "repo" / ".git" / "objects")),
      ← any [wsPod / "sub" / ".git"], ← git wsPod #["log", "--format=%s"])
  TestM.assert (!inPod) "no alternates file reaches the pod"
  TestM.assert (podPacks.all (!otherPacks.contains ·)) s!"none of the other store is copied: {podPacks}"
  TestM.assert (!wsNested) "a nested repository's alternates is left out of the workspace"
  TestM.assertEqual wsTop "the workspace's"

end OrchestraTest.KubernetesConnection
