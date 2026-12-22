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
    - `drop`: every `exec` drops;
    - `real`: every `exec` fails as a `tar` in the pod that may not write would. -/
private def fakeKubectl (root : System.FilePath) (mode : String) : IO System.FilePath := do
  let kubectl := root / "kubectl"
  IO.FS.writeFile (root / "mode") mode
  IO.FS.writeFile kubectl s!"#!/bin/sh
echo \"$*\" >> '{root}/calls'
case \" $* \" in *' exec '*) ;; *) exit 0 ;; esac
n=$(( $(cat '{root}/n' 2>/dev/null || echo 0) + 1 ))
echo $n > '{root}/n'
while [ \"$#\" -gt 0 ] && [ \"$1\" != \"--\" ]; do shift; done
shift
case $(cat '{root}/mode') in
  hang) echo $$ > '{root}/hung'; exec sleep 600 ;;
  drop-once)
    if [ $n -eq 1 ]; then
      head -c 3072 | \"$@\" 2>/dev/null
      cat > /dev/null
      echo '{droppedError}' >&2
      exit 1
    fi ;;
  drop) cat > /dev/null; echo '{droppedError}' >&2; exit 1 ;;
  real) cat > /dev/null; echo 'tar: ./f: Cannot open: Permission denied' >&2; exit 2 ;;
esac
exec \"$@\"
"
  let out ← IO.Process.output { cmd := "chmod", args := #["+x", kubectl.toString] }
  unless out.exitCode == 0 do throw (.userError s!"chmod: {out.stderr}")
  return kubectl

/-- A configuration for the stand-in: one second for a call, retries a tenth of a second apart. -/
private def configFor (kubectl : System.FilePath) : Config :=
  { kubectl := kubectl.toString, mcpHost := "localhost", kubectlTimeoutSeconds := 1
    connectionRetryMs := 100 }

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

@[test]
def copyBoundGrowsWithTheCopy : Test := do
  let cfg : Config := { mcpHost := "h" }
  TestM.assertEqual (copyBoundSeconds cfg 0) 60 (msg := "an empty copy gets a call's time")
  TestM.assertEqual (copyBoundSeconds cfg (300 * 1048576)) 360
    (msg := "300 MiB get five minutes more at the default 1 MiB/s")
  match Config.fromJson (Lean.Json.mkObj [("mcp_host", .str "h"),
      ("kubectl_timeout_seconds", .num 30), ("copy_bytes_per_second", .num 0)]) with
  | .ok c =>
    TestM.assertEqual c.kubectlTimeoutSeconds 30 (msg := "kubectl_timeout_seconds is read")
    TestM.assertEqual c.copyBytesPerSecond 1 (msg := "a rate of nothing is read as the least")
  | .error e => TestM.fail e

@[test]
def treeBytesLeavesOutTheExcludes : Test := do
  let n ← withScratch "k8s-tree-bytes" fun root => do
    IO.FS.createDirAll (root / "src" / ".lake")
    IO.FS.writeFile (root / "src" / "a") "12345"
    IO.FS.writeFile (root / "src" / ".lake" / "big") (String.ofList (List.replicate 1000 'x'))
    IO.FS.createDirAll (root / "src" / "mem")
    IO.FS.writeFile (root / "src" / "mem" / "m") "123"
    treeBytes (root / "src") #[".lake", "./mem"]
  TestM.assertEqual n 5 (msg := "only what is not excluded or staged on its own")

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

end OrchestraTest.KubernetesConnection
