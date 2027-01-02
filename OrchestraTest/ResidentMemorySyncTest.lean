import OrchestraTest.TestM
import Orchestra

open Lean (Json FromJson)
open Orchestra
open Orchestra.Interactive

/-!
# Resident memory reaches the daemon's disk, and never goes backwards

A resident's identity memory lives in its pod while it is awake, and the daemon's copy is what the
next pod starts from. These check each way it comes back — a cycle, the clock while awake, the
start of a daemon stop, the start-up sweep of a previous daemon's pods — and the merge rule they
share: nothing on the daemon's side is deleted, and nothing is replaced by an older copy.
-/

namespace OrchestraTest.ResidentMemorySync

private def mentions (hay needle : String) : Bool := (hay.splitOn needle).length > 1

private def parseApp (extra : String) : Except String AppConfig :=
  Json.parse s!"\{\"github_app\": \{\"app_id\": 1, \"private_key_path\": \"/k\"}{extra}}" >>=
    FromJson.fromJson?

/-- A fresh directory under `/tmp`, removed afterwards. -/
private def withScratch (label : String) (act : System.FilePath → IO α) : IO α := do
  let root := System.FilePath.mk "/tmp" / s!"orchestra-{label}-{← IO.monoNanosNow}"
  IO.FS.createDirAll root
  try act root
  finally try Utils.removeTree root catch _ => pure ()

private def run (cmd : String) (args : Array String) : IO Unit := do
  let out ← IO.Process.output { cmd, args }
  unless out.exitCode == 0 do throw (.userError s!"{cmd} {args}: {out.stderr}")

private def readOr (p : System.FilePath) : IO String := do
  if ← p.pathExists then IO.FS.readFile p else pure "<missing>"

/-! ## The settings -/

@[test]
def theMemorySyncSettingsAreReadAsSpans : Test := do
  match parseApp "" with
  | .error e => TestM.fail e
  | .ok cfg =>
    TestM.assertEqual cfg.residents.memorySyncIntervalSeconds 900 (msg := "every 15 minutes")
    TestM.assertEqual cfg.residents.memorySyncTimeoutSeconds 120 (msg := "two minutes at a stop")
  match parseApp ", \"residents\": {\"memory_sync_interval\": \"30m\", \"memory_sync_timeout\": 45}" with
  | .error e => TestM.fail e
  | .ok cfg =>
    TestM.assertEqual cfg.residents.memorySyncIntervalSeconds 1800
    TestM.assertEqual cfg.residents.memorySyncTimeoutSeconds 45
  match parseApp ", \"residents\": {\"memory_sync_interval\": 0}" with
  | .error e => TestM.fail e
  | .ok cfg => TestM.assertEqual cfg.residents.memorySyncIntervalSeconds 0 (msg := "0 is never")
  match parseApp ", \"residents\": {\"memory_sync_timeout\": 0}" with
  | .ok _ => TestM.fail "a stop that gives a copy no time at all is refused"
  | .error e => TestM.assert (mentions e "memory_sync_timeout") (msg := s!"names the field: {e}")
  match parseApp ", \"residents\": {\"memory_sync_interval\": \"often\"}" with
  | .ok _ => TestM.fail "an interval that is not a span must not fall back to the default"
  | .error e => TestM.assert (mentions e "memory_sync_interval") (msg := s!"names the field: {e}")

@[test]
def anAwakeResidentsMemoryIsDueOnItsInterval : Test := do
  TestM.assert (!memorySyncDue 1000 1899 900) "not yet"
  TestM.assert (memorySyncDue 1000 1900 900) "due at the interval"
  TestM.assert (memorySyncDue 1000 100_000 900) "and long after it"
  TestM.assert (!memorySyncDue 0 100_000 0) "never with an interval of 0"

/-! ## Live sessions: a cycle, the clock, the start of a stop -/

private def sampleRecord (id : String) : SessionRecord := {
  id, status := .idle
  createdAt      := "2026-12-28T10:00:00Z"
  lastActivityAt := "2026-12-28T10:00:00Z" }

/-- A session in an environment whose `syncBack` is `onSync`, with no agent process. -/
private def liveSession (id : String) (onSync : IO Unit) (onRelease : IO Unit := pure ())
    (syncedAt : Int := 0) (comesBack : Bool := true) : IO LiveSession := do
  let exec : Exec.Session := {
    id, mcpEndpoint := pure, describe := fun _ => pure ""
    start := fun _ => throw (IO.userError "no agent here")
    runScript := fun _ => throw (IO.userError "no scripts here")
    syncBack := fun _ => do onSync; pure comesBack, close := pure () }
  return {
    id, fork := none, slot := 0, record := ← IO.mkRef (sampleRecord id)
    lock := ← Std.BaseMutex.new, stream := ← IO.mkRef none, exec
    processCost := ← IO.mkRef (.start 0.0), shutdownMcp := pure (), authLabel := ← IO.mkRef none
    backend := "claude", launch := fun _ _ => pure (.error "no agent here")
    budgetDay := ← IO.mkRef "2026-12-28", dailyBudget := ← IO.mkRef 5.0
    notes := ← IO.mkRef [], creds := ← IO.mkRef {}
    releaseCreds := onRelease
    torn := ← IO.mkRef false, turnStartedAt := ← IO.mkRef 0, abandoned := ← IO.mkRef false
    turnTrusted := ← IO.mkRef true
    contextTokens := ← IO.mkRef 0, wrapUp := ← IO.mkRef .none
    memorySyncedAt := ← IO.mkRef syncedAt, memorySyncFailures := ← IO.mkRef 0
    memorySyncTriedAt := ← IO.mkRef 0 }

@[test]
def aCycleBringsTheMemoryBackAndKeepsTheTokens : Test := do
  let (syncs, releases, syncedAt) ← Orchestra.withTempData "memsync-cycle" do
    let syncs ← IO.mkRef 0
    let releases ← IO.mkRef 0
    let s ← liveSession "resident-pm" (syncs.modify (· + 1)) (releases.modify (· + 1))
    saveSession (← s.record.get)
    stopProcess s (cycle := true)
    pure (← syncs.get, ← releases.get, ← s.memorySyncedAt.get)
  TestM.assertEqual syncs 1 (msg := "a cycle copies the memory back, as a warm sleep does")
  TestM.assertEqual releases 0 (msg := "and keeps the tokens until the new process is up")
  TestM.assert (syncedAt > 0) "and notes when, for the interval"

@[test]
def aWarmSleepBringsTheMemoryBackAndReleasesTheTokens : Test := do
  let (syncs, releases) ← Orchestra.withTempData "memsync-warm" do
    let syncs ← IO.mkRef 0
    let releases ← IO.mkRef 0
    let s ← liveSession "resident-pm" (syncs.modify (· + 1)) (releases.modify (· + 1))
    saveSession (← s.record.get)
    stopProcess s
    pure (← syncs.get, ← releases.get)
  TestM.assertEqual syncs 1
  TestM.assertEqual releases 1

@[test]
def anAwakeResidentsMemoryComesBackOnTheClock : Test := do
  let syncs ← IO.mkRef 0
  let now ← Usage.nowEpoch
  let stale ← liveSession "resident-a" (syncs.modify (· + 1)) (syncedAt := now - 1000)
  TestM.assert (← syncMemoryIfDue stale 900) "copied once the interval has passed"
  TestM.assertEqual (← syncs.get) 1
  TestM.assert (!(← syncMemoryIfDue stale 900)) "and not again straight after"
  let fresh ← liveSession "resident-b" (syncs.modify (· + 1)) (syncedAt := now)
  TestM.assert (!(← syncMemoryIfDue fresh 900)) "not before it"
  TestM.assert (!(← syncMemoryIfDue stale 0)) "never with an interval of 0"
  TestM.assertEqual (← syncs.get) 1

@[test]
def aFailedSyncIsTriedAgainLaterAndLaterUpToTheInterval : Test := do
  TestM.assertEqual (memorySyncRetrySeconds 1 900) 60 (msg := "a minute after the first failure")
  TestM.assertEqual (memorySyncRetrySeconds 2 900) 120 (msg := "doubled after the second")
  TestM.assertEqual (memorySyncRetrySeconds 3 900) 240
  TestM.assertEqual (memorySyncRetrySeconds 4 900) 480
  TestM.assertEqual (memorySyncRetrySeconds 5 900) 600 (msg := "at most ten minutes")
  TestM.assertEqual (memorySyncRetrySeconds 1000 900) 600 (msg := "however many failures")
  TestM.assertEqual (memorySyncRetrySeconds 3 120) 120 (msg := "never longer than the interval")
  TestM.assert (memorySyncAttemptDue 0 0 1000 0 900) "no failure: due on the interval alone"
  TestM.assert (!memorySyncAttemptDue 0 950 1000 1 900) "a failure 50s ago: not yet"
  TestM.assert (memorySyncAttemptDue 0 940 1000 1 900) "a failure a minute ago: again"
  TestM.assert (!memorySyncAttemptDue 900 940 1000 1 900) "and never before the interval itself"

@[test]
def aResidentWhoseSyncFailsIsNotCopiedOnEveryReaperPass : Test := do
  let syncs ← IO.mkRef 0
  let now ← Usage.nowEpoch
  let s ← liveSession "resident-f" (syncs.modify (· + 1)) (syncedAt := now - 1000)
    (comesBack := false)
  TestM.assert (← syncMemoryIfDue s 900) "tried once the interval has passed"
  TestM.assertEqual (← s.memorySyncFailures.get) 1 (msg := "one failure")
  TestM.assertEqual (← s.memorySyncedAt.get) (now - 1000) (msg := "a failure is not a sync")
  TestM.assert (!(← syncMemoryIfDue s 900)) "the next reaper pass leaves it alone"
  TestM.assertEqual (← syncs.get) 1 (msg := "copied once so far")
  s.memorySyncTriedAt.set (now - 61)
  TestM.assert (← syncMemoryIfDue s 900) "a minute later it is tried again"
  TestM.assertEqual (← s.memorySyncFailures.get) 2 (msg := "two failures")
  s.memorySyncTriedAt.set (now - 61)
  TestM.assert (!(← syncMemoryIfDue s 900)) "and after a second failure, a minute is not enough"
  s.memorySyncTriedAt.set (now - 121)
  TestM.assert (← syncMemoryIfDue s 900) "two are"
  TestM.assertEqual (← syncs.get) 3 (msg := "copied three times in all")
  -- One that works resets the count.
  let ok ← liveSession "resident-g" (pure ()) (syncedAt := now - 1000)
  ok.memorySyncFailures.set 4
  ok.memorySyncTriedAt.set (now - 600)
  TestM.assert (← syncMemoryIfDue ok 900) "due after its backoff"
  TestM.assertEqual (← ok.memorySyncFailures.get) 0 (msg := "a sync that works starts the count over")
  TestM.assert ((← ok.memorySyncedAt.get) ≥ now)

@[test]
def theStopCopiesEverySessionsMemoryAndAHangingOneHoldsNoneUp : Test := do
  let done ← IO.mkRef ([] : List String)
  let ok ← liveSession "resident-a" (done.modify ("a" :: ·))
  let failing ← liveSession "resident-b" (throw (IO.userError "the cluster said no"))
  let hanging ← liveSession "resident-c" (IO.sleep 4000)
  let ok2 ← liveSession "resident-d" (done.modify ("d" :: ·))
  let started ← IO.monoMsNow
  let late ← syncAllMemory #[hanging, ok, failing, ok2] 1
  let took := (← IO.monoMsNow) - started
  TestM.assertEqual ((← done.get).mergeSort (· ≤ ·)) ["a", "d"]
    (msg := "every session's memory is copied, whatever the others do")
  TestM.assertEqual late 1 (msg := "the one that ran out of time is counted")
  TestM.assert (took < 3000) s!"and the stop waits no longer than the bound ({took} ms)"
  TestM.assertEqual (← syncAllMemory #[] 1) 0 (msg := "nothing to do without sessions")

/-! ## The merge rule -/

/-- A stand-in `kubectl` that runs what `exec` is asked to run here, on this machine. -/
private def localExecKubectl (root : System.FilePath) : IO System.FilePath := do
  let kubectl := root / "kubectl"
  IO.FS.writeFile kubectl "#!/bin/sh\n\
while [ \"$#\" -gt 0 ] && [ \"$1\" != \"--\" ]; do shift; done\n\
shift\n\
exec \"$@\"\n"
  run "chmod" #["+x", kubectl.toString]
  return kubectl

@[test]
def aMemoryMergeNeverMakesTheHostCopyOlder : Test := do
  let (newerHost, newerPod, hostOnly, podOnly, emptyKept) ← withScratch "memsync-merge" fun root => do
    let kubectl ← localExecKubectl root
    let cfg : Exec.Kubernetes.Config := { kubectl := kubectl.toString, mcpHost := "localhost" }
    let host := root / "host"
    let pod := root / "pod"
    IO.FS.createDirAll host
    IO.FS.createDirAll pod
    -- Written here since the pod was given its copy: the pod's is older and must not win.
    IO.FS.writeFile (pod / "notes.md") "pod, stale\n"
    run "touch" #["-d", "2026-12-25 10:00", (pod / "notes.md").toString]
    IO.FS.writeFile (host / "notes.md") "host, newer\n"
    run "touch" #["-d", "2026-12-27 10:00", (host / "notes.md").toString]
    -- Written by the agent since: the pod's is newer and wins.
    IO.FS.writeFile (host / "learned.md") "host, old\n"
    run "touch" #["-d", "2026-12-25 10:00", (host / "learned.md").toString]
    IO.FS.writeFile (pod / "learned.md") "pod, newer\n"
    run "touch" #["-d", "2026-12-27 10:00", (pod / "learned.md").toString]
    IO.FS.writeFile (host / "only-here.md") "host only\n"
    IO.FS.writeFile (pod / "only-there.md") "pod only\n"
    let ok ← Exec.Kubernetes.syncOutReporting cfg "pod" host.toString pod.toString (merge := true)
    unless ok == .done do throw (IO.userError "the merge said it failed")
    -- An empty pod directory: nothing to bring, so nothing changes.
    let empty := root / "empty"
    IO.FS.createDirAll empty
    let _ ← Exec.Kubernetes.syncOutReporting cfg "pod" host.toString empty.toString (merge := true)
    return (← readOr (host / "notes.md"), ← readOr (host / "learned.md"),
      ← readOr (host / "only-here.md"), ← readOr (host / "only-there.md"),
      ← readOr (host / "learned.md"))
  TestM.assertEqual newerHost "host, newer\n" (msg := "a host file newer than the pod's is kept")
  TestM.assertEqual newerPod "pod, newer\n" (msg := "a pod file newer than the host's replaces it")
  TestM.assertEqual hostOnly "host only\n" (msg := "a file the pod lacks is never deleted")
  TestM.assertEqual podOnly "pod only\n" (msg := "a file only the pod has comes back")
  TestM.assertEqual emptyKept "pod, newer\n" (msg := "an empty pod directory changes nothing")

/-- `syncOutReporting cfg "pod" host pod` with the stand-in `kubectl`: a memory merge. -/
private def mergeFrom (kubectl host pod : System.FilePath) :
    IO Exec.Kubernetes.SyncOutcome := do
  let cfg : Exec.Kubernetes.Config := { kubectl := kubectl.toString, mcpHost := "localhost" }
  Exec.Kubernetes.syncOutReporting cfg "pod" host.toString pod.toString (merge := true)

@[test]
def aMergeComparesTimesToTheNanosecondAndTiesGoToThePod : Test := do
  let (hostLater, podLater, tie, same) ← withScratch "memsync-nanos" fun root => do
    let kubectl ← localExecKubectl root
    let host := root / "host"
    let pod := root / "pod"
    IO.FS.createDirAll host
    IO.FS.createDirAll pod
    let write (dir : System.FilePath) (name content stamp : String) : IO Unit := do
      IO.FS.writeFile (dir / name) content
      run "touch" #["-d", stamp, (dir / name).toString]
    -- Within one second, either way round: a comparison to the second would call these equal.
    write host "a.md" "host, later\n" "2026-12-27 10:00:00.700000000"
    write pod "a.md" "pod, earlier\n" "2026-12-27 10:00:00.300000000"
    write host "b.md" "host, earlier\n" "2026-12-27 10:00:00.300000000"
    write pod "b.md" "pod, later\n" "2026-12-27 10:00:00.700000000"
    -- The same time to the nanosecond and different bytes: the agent wrote last.
    write host "tie.md" "host\n" "2026-12-27 10:00:00.500000000"
    write pod "tie.md" "pod\n" "2026-12-27 10:00:00.500000000"
    write host "same.md" "same\n" "2026-12-27 10:00:00.500000000"
    write pod "same.md" "same\n" "2026-12-27 10:00:00.500000000"
    let outcome ← mergeFrom kubectl host pod
    unless outcome == .done do throw (IO.userError s!"the merge said {repr outcome}")
    return (← readOr (host / "a.md"), ← readOr (host / "b.md"), ← readOr (host / "tie.md"),
      ← readOr (host / "same.md"))
  TestM.assertEqual hostLater "host, later\n" (msg := "a host file later within the same second is kept")
  TestM.assertEqual podLater "pod, later\n" (msg := "a pod file later within the same second wins")
  TestM.assertEqual tie "pod\n" (msg := "equal times and different contents: the pod's copy wins")
  TestM.assertEqual same "same\n"

@[test]
def aMergeRenamesFilesIntoPlaceAndNeverWritesThroughOne : Test := do
  let (outside, inHost, linked, cut, cutExtra) ← withScratch "memsync-rename" fun root => do
    let kubectl ← localExecKubectl root
    let host := root / "host"
    let pod := root / "pod"
    IO.FS.createDirAll host
    IO.FS.createDirAll pod
    -- A host file with a second name outside the directory: written in place, both would change.
    IO.FS.writeFile (host / "learned.md") "host, old\n"
    run "touch" #["-d", "2026-12-25 10:00", (host / "learned.md").toString]
    run "ln" #[(host / "learned.md").toString, (root / "outside.md").toString]
    IO.FS.writeFile (pod / "learned.md") "pod, newer\n"
    -- Two names for one file in the pod: both come back.
    IO.FS.writeFile (pod / "one.md") "linked\n"
    run "ln" #[(pod / "one.md").toString, (pod / "two.md").toString]
    let outcome ← mergeFrom kubectl host pod
    unless outcome == .done do throw (IO.userError s!"the merge said {repr outcome}")
    -- A stream cut off half way: the archive is incomplete, and nothing of it is installed.
    let big := String.join (List.replicate 4000 "a line the agent learned\n")
    IO.FS.writeFile (pod / "learned.md") big
    IO.FS.writeFile (pod / "extra.md") "extra\n"
    let cutKubectl := root / "kubectl-cut"
    IO.FS.writeFile cutKubectl s!"#!/bin/sh\n\
tar -C {pod} --format=posix -cf - . | head -c 20000\n"
    run "chmod" #["+x", cutKubectl.toString]
    let _ ← mergeFrom cutKubectl host pod
    return (← readOr (root / "outside.md"), ← readOr (host / "learned.md"),
      ← readOr (host / "two.md"), ← readOr (host / "learned.md"), ← (host / "extra.md").pathExists)
  TestM.assertEqual outside "host, old\n"
    (msg := "the host's file is replaced by a rename, not written through its other name")
  TestM.assertEqual inHost "pod, newer\n"
  TestM.assertEqual linked "linked\n" (msg := "a hard link within the pod's tree comes back")
  TestM.assertEqual cut "pod, newer\n" (msg := "a copy cut off half way leaves the file as it was")
  TestM.assert (!cutExtra) "and installs nothing of what it carried"

@[test]
def aMergeKeepsTheHostsSideWhereADirectoryMeetsAFile : Test := do
  let (file, dir, inner) ← withScratch "memsync-kinds" fun root => do
    let kubectl ← localExecKubectl root
    let host := root / "host"
    let pod := root / "pod"
    IO.FS.createDirAll (host / "topics")
    IO.FS.writeFile (host / "topics" / "a.md") "host a\n"
    IO.FS.writeFile (host / "index") "host index\n"
    run "touch" #["-d", "2026-12-25 10:00", (host / "index").toString]
    IO.FS.createDirAll (pod / "index")
    IO.FS.writeFile (pod / "index" / "new.md") "pod\n"
    IO.FS.createDirAll pod
    IO.FS.writeFile (pod / "topics") "pod topics\n"
    let outcome ← mergeFrom kubectl host pod
    unless outcome == .done do throw (IO.userError s!"the merge said {repr outcome}")
    return (← readOr (host / "index"), ← readOr (host / "topics" / "a.md"),
      ← (host / "index" / "new.md").pathExists)
  TestM.assertEqual file "host index\n" (msg := "a newer pod directory does not replace a host file")
  TestM.assertEqual dir "host a\n" (msg := "a newer pod file does not replace a host directory")
  TestM.assert (!inner) "and nothing is written under the host's file"

@[test]
def aMergeRefusesLinksAndNamesThatLeadOutOfTheDirectory : Test := do
  let (escaped, kept, linkKind, dotdot, dotdotKept) ← withScratch "memsync-escape" fun root => do
    let kubectl ← localExecKubectl root
    let host := root / "host"
    let pod := root / "pod"
    IO.FS.createDirAll host
    IO.FS.createDirAll pod
    IO.FS.writeFile (host / "notes.md") "host\n"
    run "touch" #["-d", "2026-12-25 10:00", (host / "notes.md").toString]
    IO.FS.writeFile (pod / "notes.md") "pod\n"
    -- A link leading out of the tree: the whole tree is refused.
    run "ln" #["-s", "/etc/hostname", (pod / "evil").toString]
    let refused ← mergeFrom kubectl host pod
    let escaped := refused != .done || (← Utils.pathKind (host / "evil")).isSome
    let kept ← readOr (host / "notes.md")
    -- A link inside the tree is fine, and comes back as a link.
    IO.FS.removeFile (pod / "evil")
    run "ln" #["-s", "notes.md", (pod / "alias.md").toString]
    let _ ← mergeFrom kubectl host pod
    let linkKind ← Utils.pathKind (host / "alias.md")
    -- An archive whose member climbs out with `..`: nothing is written outside.
    let craft := root / "craft"
    IO.FS.createDirAll (craft / "in")
    IO.FS.writeFile (craft / "planted.md") "planted\n"
    run "tar" #["-C", (craft / "in").toString, "-P", "--format=posix", "-cf",
      (root / "crafted.tar").toString, "../planted.md"]
    let craftKubectl := root / "kubectl-craft"
    IO.FS.writeFile craftKubectl s!"#!/bin/sh\ncat {root / "crafted.tar"}\n"
    run "chmod" #["+x", craftKubectl.toString]
    let _ ← mergeFrom craftKubectl host pod
    return (escaped, kept, linkKind, ← (root / "planted.md").pathExists,
      ← readOr (host / "notes.md"))
  TestM.assert escaped "a tree with a link leading out is refused, and the link not installed"
  TestM.assertEqual kept "host\n" (msg := "and nothing else of it is merged either")
  TestM.assert (linkKind == some .symlink) "a link inside the tree comes back"
  TestM.assert (!dotdot) "a member named with `..` is not written outside the directory"
  TestM.assertEqual dotdotKept "pod\n"

@[test]
def aMergeLeavesFifosOutAndRefusesADanglingLink : Test := do
  let (fifoTop, fifoInNew, fileInNew, refused, kept, dangling) ← withScratch "memsync-special"
      fun root => do
    let kubectl ← localExecKubectl root
    let host := root / "host"
    let pod := root / "pod"
    IO.FS.createDirAll host
    IO.FS.createDirAll (pod / "topics")
    run "mkfifo" #[(pod / "pipe").toString]
    run "mkfifo" #[(pod / "topics" / "pipe").toString]
    IO.FS.writeFile (pod / "topics" / "a.md") "pod a\n"
    let outcome ← mergeFrom kubectl host pod
    unless outcome == .done do throw (IO.userError s!"the merge said {repr outcome}")
    let fifoTop ← Utils.pathKind (host / "pipe")
    let fifoInNew ← Utils.pathKind (host / "topics" / "pipe")
    let fileInNew ← readOr (host / "topics" / "a.md")
    -- A link to nothing: the whole tree is refused, and refused again at the next copy.
    IO.FS.writeFile (host / "notes.md") "host\n"
    run "touch" #["-d", "2026-12-25 10:00", (host / "notes.md").toString]
    IO.FS.writeFile (pod / "notes.md") "pod\n"
    run "ln" #["-s", "missing.md", (pod / "dangling").toString]
    let noted ← IO.mkRef ({} : Std.HashSet String)
    let cfg : Exec.Kubernetes.Config := { kubectl := kubectl.toString, mcpHost := "localhost" }
    let again := Exec.Kubernetes.syncOutReporting cfg "pod" host.toString pod.toString
      (merge := true) (noted := some noted)
    let first ← again
    let second ← again
    let notedWhileRefused := (← noted.get).contains s!"refused {host}"
    let kept ← readOr (host / "notes.md")
    let dangling ← Utils.pathKind (host / "dangling")
    -- Fixed in the pod: it comes back, and the refusal is forgotten.
    IO.FS.removeFile (pod / "dangling")
    let third ← again
    let refused := first matches .refused _ && second matches .refused _ && notedWhileRefused
      && third == .done && !(← noted.get).contains s!"refused {host}"
    return (fifoTop, fifoInNew, fileInNew, refused, kept, dangling)
  TestM.assert fifoTop.isNone "a FIFO is not memory, and does not come back"
  TestM.assert fifoInNew.isNone "nor one inside a directory that comes back whole"
  TestM.assertEqual fileInNew "pod a\n" (msg := "while the files beside it do")
  TestM.assert refused
    "a dangling link refuses the tree at every copy, noted once, and forgotten once it is fixed"
  TestM.assertEqual kept "host\n" (msg := "nothing of a refused tree is merged")
  TestM.assert dangling.isNone

@[test]
def leftoversOfACutOffMergeAreNeitherCarriedNorKept : Test := do
  TestM.assert (Exec.Kubernetes.isMergeLeftover "_global.orchestra-incoming-1a2b3c4d")
  TestM.assert (Exec.Kubernetes.isMergeLeftover "_global.orchestra-1a2b3c4d.tar")
  TestM.assert (Exec.Kubernetes.isMergeLeftover "notes.md.orchestra-new-1a2b3c4d")
  TestM.assert (!Exec.Kubernetes.isMergeLeftover "notes.md")
  TestM.assert (!Exec.Kubernetes.isMergeLeftover "orchestra-notes.tar")
  TestM.assert (!Exec.Kubernetes.isMergeLeftover ".orchestra-new-1a2b3c4d") "a tag alone is no leftover"
  TestM.assert (!Exec.Kubernetes.isMergeLeftover "notes.md.orchestra-new-1a2b")
    "a tag is eight hex digits"
  TestM.assert (!Exec.Kubernetes.isMergeLeftover "my.orchestra-new-ideas.md")
  TestM.assert (!Exec.Kubernetes.isMergeLeftover "notes.orchestra-1A2B3C4D.tar")
  TestM.assert (!Exec.Kubernetes.isMergeLeftover "release.orchestra-notes.tar")
  let (carried, gone, kept, found) ← withScratch "memsync-leftovers" fun root => do
    let kubectl ← localExecKubectl root
    -- Not brought back out of a pod.
    let host := root / "host"
    let pod := root / "pod"
    IO.FS.createDirAll host
    IO.FS.createDirAll pod
    IO.FS.writeFile (pod / "a.md.orchestra-new-00000000") "half\n"
    IO.FS.createDirAll (pod / "acme.orchestra-incoming-00000000")
    IO.FS.writeFile (pod / "acme.orchestra-incoming-00000000" / "x.md") "half\n"
    IO.FS.writeFile (pod / "real.md") "real\n"
    IO.FS.writeFile (pod / "my.orchestra-new-ideas.md") "real\n"
    let _ ← mergeFrom kubectl host pod
    let carried := (← (host / "a.md.orchestra-new-00000000").pathExists)
      || (← (host / "acme.orchestra-incoming-00000000").pathExists)
      || !(← (host / "real.md").pathExists)
      || !(← (host / "my.orchestra-new-ideas.md").pathExists)
    -- Removed at the start, beside and under each memory directory.
    let base := root / "data"
    let global := base / "memory" / "_global"
    let repo := base / "memory" / "acme" / "widgets"
    let ident := base / "identities" / "pm" / "memory"
    for d in [global, repo, ident] do IO.FS.createDirAll d
    let leftovers := #[
      base / "memory" / "_global.orchestra-incoming-1a2b3c4d",
      base / "memory" / "_global.orchestra-1a2b3c4d.tar",
      global / "notes.md.orchestra-new-1a2b3c4d",
      global / "topics" / "deep.md.orchestra-new-1a2b3c4d",
      base / "memory" / "acme" / "widgets.orchestra-incoming-3c4d5e6f",
      repo / "inner.orchestra-9f9f9f9f.tar",
      base / "identities" / "pm" / "memory.orchestra-incoming-5e6f7a8b"]
    for l in leftovers do
      IO.FS.createDirAll l.parent.get!
      IO.FS.writeFile l "left\n"
    -- Repositories whose memory directories are spelt like leftovers of `widgets`: a repository's
    -- name may contain dots. And a note whose name only looks like one.
    let lookalikes := #[base / "memory" / "acme" / "widgets.orchestra-new-ab12",
      base / "memory" / "acme" / "widgets.orchestra-incoming-ab12cd34"]
    for d in lookalikes do
      IO.FS.createDirAll d
      IO.FS.writeFile (d / "notes.md") "kept\n"
    IO.FS.writeFile (global / "my.orchestra-new-ideas.md") "kept\n"
    IO.FS.writeFile (global / "notes.md") "kept\n"
    IO.FS.writeFile (ident / "who.md") "kept\n"
    let found ← MemoryDir.existingDirs base
    for d in found do
      discard <| Exec.Kubernetes.removeMergeLeftovers d
        (fun p => MemoryDir.isMemoryDirPath base p.toString)
    let mut gone := true
    for l in leftovers do
      if (← Utils.pathKind l).isSome then gone := false
    let mut kept := ""
    for f in [global / "notes.md", global / "my.orchestra-new-ideas.md", ident / "who.md",
        lookalikes[0]! / "notes.md", lookalikes[1]! / "notes.md"] do
      kept := kept ++ (← readOr f)
    return (carried, gone, kept, found.map (·.toString))
  TestM.assert (!carried) "what a cut-off merge left in a pod does not come back, and the rest does"
  TestM.assertEqual found.size 5
    (msg := s!"the global, three repositories' and an identity's: {found}")
  TestM.assert gone "every leftover beside or under a memory directory is removed"
  TestM.assertEqual kept "kept\nkept\nkept\nkept\nkept\n"
    (msg := "and nothing else: not a lookalike note, not a repository's memory directory")

/-- Only a memory directory is spared what looks like a merge leftover: in a checkout such a name
    is the project's own file, and is copied both ways. -/
@[test]
def onlyAMemoryDirectoryLeavesMergeLeftoversOut : Test := do
  let (memIn, memOut, checkoutIn, checkoutOut) ← withScratch "memsync-checkout" fun root => do
    let kubectl ← localExecKubectl root
    let cfg : Exec.Kubernetes.Config := { kubectl := kubectl.toString, mcpHost := "localhost" }
    let name := "build.orchestra-1a2b3c4d.tar"
    let host := root / "host"
    IO.FS.createDirAll host
    IO.FS.writeFile (host / name) "own\n"
    let mut arrived := #[]
    for memory in [true, false] do
      let pod := root / s!"pod-{memory}"
      IO.FS.createDirAll pod
      Exec.Kubernetes.stageIn cfg "pod" host.toString pod.toString (memory := memory)
      arrived := arrived.push (← (pod / name).pathExists)
    -- Back out: a memory merge, and the checkout's wholesale copy.
    let mut back := #[]
    for merge in [true, false] do
      let pod := root / s!"out-{merge}"
      let dst := root / s!"dst-{merge}"
      IO.FS.createDirAll pod
      IO.FS.createDirAll dst
      IO.FS.writeFile (pod / name) "own\n"
      IO.FS.writeFile (pod / "other.md") "other\n"
      discard <| Exec.Kubernetes.syncOutReporting cfg "pod" dst.toString pod.toString merge
      back := back.push (← (dst / name).pathExists)
    return (arrived[0]!, back[0]!, arrived[1]!, back[1]!)
  TestM.assert (!memIn && !memOut) "a memory directory carries no merge leftover either way"
  TestM.assert checkoutIn "a checkout's file of that name is copied in"
  TestM.assert checkoutOut "and back out"

/-! ## The start-up sweep -/

@[test]
def thePodAnnotationNamesTheMemoryDirectories : Test := do
  let staged : Array Exec.Kubernetes.StagedPath := #[
    { hostPath := "/data/identities/pm/memory", podPath := "/home/agent/memory", writable := true
      isWorkspace := false },
    { hostPath := "/work/slot", podPath := "/work/slot", writable := true, isWorkspace := true },
    { hostPath := "/opt/plugins", podPath := "/opt/plugins", writable := false, isWorkspace := false },
    { hostPath := "/etc/ca.pem", podPath := "/etc/ca.pem", writable := true, isWorkspace := false
      isFile := true }]
  match Exec.Kubernetes.memoryAnnotationValue staged with
  | none => TestM.fail "a pod with a memory directory is annotated"
  | some v =>
    TestM.assertEqual (Exec.Kubernetes.parseMemoryAnnotation v)
      #[("/data/identities/pm/memory", "/home/agent/memory")]
      (msg := "only the memory directory: not the checkout, a read-only path or a file")
  TestM.assertEqual (Exec.Kubernetes.memoryAnnotationValue (staged.filter (·.isWorkspace))) none
    (msg := "a pod without one is not annotated")
  TestM.assertEqual (Exec.Kubernetes.parseMemoryAnnotation "") #[]
  TestM.assertEqual (Exec.Kubernetes.parseMemoryAnnotation "{\"host\": 1}") #[]
  TestM.assertEqual (Exec.Kubernetes.parseMemoryAnnotation "[{\"host\": \"\", \"pod\": \"/p\"}, 3]") #[]
  let spec : Exec.SessionSpec := { workdir := "/work/slot", label := "resident-pm" }
  let manifest := Exec.Kubernetes.podManifest { mcpHost := "localhost" } spec "orchestra-abc" "img"
    staged
  let ann := manifest.getObjVal? "metadata" |>.toOption
    |>.bind (·.getObjVal? "annotations" |>.toOption)
    |>.bind (·.getObjValAs? String Exec.Kubernetes.memoryAnnotation |>.toOption)
  TestM.assertEqual ann (Exec.Kubernetes.memoryAnnotationValue staged)
    (msg := "the pod manifest carries it")

@[test]
def onlyTheDaemonsOwnMemoryDirectoriesAreAccepted : Test := do
  let base := System.FilePath.mk "/var/lib/orchestra"
  for good in ["/var/lib/orchestra/memory/_global", "/var/lib/orchestra/memory/acme/widgets",
               "/var/lib/orchestra/identities/product-manager/memory"] do
    TestM.assert (MemoryDir.isMemoryDirPath base good) s!"{good} is one"
  for bad in ["/var/lib/orchestra/memory", "/var/lib/orchestra/memory/Acme/widgets",
              "/var/lib/orchestra/memory/acme/..", "/var/lib/orchestra/identities/../memory",
              "/var/lib/orchestra/identities/pm/memory/sub", "/var/lib/orchestra/identities/pm/memory/",
              "/var/lib/orchestra/identities/.pm/memory", "/var/lib/orchestra/work/slot",
              "/var/lib/orchestra-other/memory/_global", "/etc", "",
              "/var/lib/orchestra//memory/_global"] do
    TestM.assert (!MemoryDir.isMemoryDirPath base bad) s!"{bad} is not one"
  TestM.assert (MemoryDir.isMemoryDirPath "/var/lib/orchestra/" "/var/lib/orchestra/memory/_global")
    "a base written with a trailing separator is the same base"

@[test]
def theStartUpSweepBringsMemoryBackBeforeRemovingAPod : Test := do
  let (log, brought, kept, refused, failed) ← withScratch "memsync-reclaim" fun root => do
    let kubectl := root / "kubectl"
    -- Lists three pods, answers each one's annotation and phase from files, runs `exec` here,
    -- and logs everything it is asked.
    IO.FS.writeFile kubectl s!"#!/bin/sh\n\
echo \"$*\" >> {root / "log"}\n\
while [ \"$#\" -gt 0 ]; do\n\
  case \"$1\" in\n\
    -n) shift 2;;\n\
    --request-timeout=*) shift;;\n\
    *) break;;\n\
  esac\n\
done\n\
case \"$1\" in\n\
  get)\n\
    if [ \"$2\" = pods ]; then printf 'pod-a\\tresident-a\\npod-b\\tresident-b\\npod-c\\tresident-c\\n'; exit 0; fi\n\
    case \"$*\" in\n\
      *annotations*) cat {root}/ann-$3 2>/dev/null; exit 0;;\n\
      *status.phase*) cat {root}/phase-$3 2>/dev/null || echo Running; exit 0;;\n\
    esac;;\n\
  exec)\n\
    while [ \"$#\" -gt 0 ] && [ \"$1\" != \"--\" ]; do shift; done\n\
    shift\n\
    exec \"$@\";;\n\
esac\n\
exit 0\n"
    run "chmod" #["+x", kubectl.toString]
    let setUp (name : String) (phase : Option String) : IO System.FilePath := do
      let host := root / s!"host-{name}"
      let pod := root / "pods" / name / "memory"
      IO.FS.createDirAll host
      IO.FS.createDirAll pod
      IO.FS.writeFile (host / "before.md") "kept\n"
      IO.FS.writeFile (pod / "learned.md") s!"learned in {name}\n"
      let staged : Array Exec.Kubernetes.StagedPath :=
        #[{ hostPath := host.toString, podPath := pod.toString, writable := true, isWorkspace := false }]
      IO.FS.writeFile (root / s!"ann-pod-{name}") ((Exec.Kubernetes.memoryAnnotationValue staged).getD "")
      if let some p := phase then IO.FS.writeFile (root / s!"phase-pod-{name}") p
      return host
    let hostA ← setUp "a" none
    let hostB ← setUp "b" none
    let hostC ← setUp "c" (some "Failed")
    let cfg : Exec.Kubernetes.Config := { kubectl := kubectl.toString, mcpHost := "localhost" }
    Exec.Kubernetes.reclaim cfg (fun _ => pure true) (fun h => pure (h != hostB.toString))
    return ((← IO.FS.readFile (root / "log")).splitOn "\n", ← readOr (hostA / "learned.md"),
      ← readOr (hostA / "before.md"), ← (hostB / "learned.md").pathExists,
      ← (hostC / "learned.md").pathExists)
  TestM.assertEqual brought "learned in a\n" (msg := "the pod's memory is back on the host")
  TestM.assertEqual kept "kept\n" (msg := "and what the host had is still there")
  TestM.assert (!refused) "a path that is not one of the daemon's memory directories is not written"
  TestM.assert (!failed) "a pod that is not running is not copied from"
  let copyAt := log.findIdx? (fun l => mentions l "exec pod-a")
  let deleteAt := log.findIdx? (fun l => mentions l "delete pod")
  match copyAt, deleteAt with
  | some c, some d => TestM.assert (c < d) "the copy comes before the delete"
  | _, _ => TestM.fail s!"expected a copy and a delete in the log: {log}"
  TestM.assert (log.any fun l => mentions l "delete pod pod-a pod-b pod-c")
    "every leftover is removed all the same"

@[test]
def theStartUpSweepKeepsAPodItCouldNotReach : Test := do
  let (log, brought) ← withScratch "memsync-unreachable" fun root => do
    let kubectl := root / "kubectl"
    -- Two pods, both running and annotated: `exec` into pod-a fails for its connection every
    -- time, `exec` into pod-b runs here.
    IO.FS.writeFile kubectl s!"#!/bin/sh\n\
echo \"$*\" >> {root / "log"}\n\
while [ \"$#\" -gt 0 ]; do\n\
  case \"$1\" in\n\
    -n) shift 2;;\n\
    --request-timeout=*) shift;;\n\
    *) break;;\n\
  esac\n\
done\n\
case \"$1\" in\n\
  get)\n\
    if [ \"$2\" = pods ]; then printf 'pod-a\\tresident-a\\npod-b\\tresident-b\\n'; exit 0; fi\n\
    case \"$*\" in\n\
      *annotations*) cat {root}/ann-$3; exit 0;;\n\
      *status.phase*) echo Running; exit 0;;\n\
    esac;;\n\
  exec)\n\
    if [ \"$2\" = pod-a ]; then echo 'error dialing backend: dial tcp 10.0.0.7:10250: i/o timeout' >&2; exit 1; fi\n\
    while [ \"$#\" -gt 0 ] && [ \"$1\" != \"--\" ]; do shift; done\n\
    shift\n\
    exec \"$@\";;\n\
esac\n\
exit 0\n"
    run "chmod" #["+x", kubectl.toString]
    let mut hosts := #[]
    for name in ["a", "b"] do
      let host := root / s!"host-{name}"
      let pod := root / "pods" / name / "memory"
      IO.FS.createDirAll host
      IO.FS.createDirAll pod
      IO.FS.writeFile (pod / "learned.md") s!"learned in {name}\n"
      let staged : Array Exec.Kubernetes.StagedPath :=
        #[{ hostPath := host.toString, podPath := pod.toString, writable := true, isWorkspace := false }]
      IO.FS.writeFile (root / s!"ann-pod-{name}") ((Exec.Kubernetes.memoryAnnotationValue staged).getD "")
      hosts := hosts.push host
    let cfg : Exec.Kubernetes.Config :=
      { kubectl := kubectl.toString, mcpHost := "localhost", connectionRetryMs := 10 }
    Exec.Kubernetes.reclaim cfg (fun _ => pure true) (fun _ => pure true)
    return ((← IO.FS.readFile (root / "log")).splitOn "\n", ← readOr (hosts[1]! / "learned.md"))
  TestM.assertEqual brought "learned in b\n" (msg := "the pod that answered is copied from")
  TestM.assert ((log.filter fun l => mentions l "exec pod-a").length ≥ 2)
    "the copy from the one that did not is tried again"
  TestM.assert (log.any fun l => mentions l "delete pod pod-b")
    "the pod that was copied from is removed"
  TestM.assert (!log.any fun l => mentions l "delete" && mentions l "pod-a")
    s!"the pod that could not be reached is kept, with its memory: {log}"

/-- The wall clock in epoch seconds, and an epoch as a `metadata.creationTimestamp`. -/
private def nowEpoch : IO Nat := do
  return (← IO.Process.output { cmd := "date", args := #["+%s"] }).stdout.trimAscii.toString.toNat!

private def stampOf (epoch : Nat) : IO String := do
  return (← IO.Process.output
    { cmd := "date", args := #["-u", "-d", s!"@{epoch}", "+%Y-%m-%dT%H:%M:%SZ"] }).stdout.trimAscii.toString

/-- One start-up sweep over one running, annotated pod that `exec` cannot reach, `ageSeconds` old,
    kept `kept` times already, the first `sinceAgo` seconds ago. `annotate` refused unless
    `mayPatch`; the count's own read refused unless `mayRead`. Answers the `kubectl` calls. -/
private def sweepKept (kept : String) (sinceAgo : Option Nat) (ageSeconds : Nat)
    (mayPatch : Bool := true) (mayRead : Bool := true) : IO (List String) :=
  withScratch "memsync-kept" fun root => do
    let now ← nowEpoch
    let stamp ← stampOf (now - ageSeconds)
    let since := (sinceAgo.map fun a => toString (now - a)).getD ""
    let kubectl := root / "kubectl"
    let readKept := if mayRead then s!"printf '{stamp}\\t{kept}\\t{since}'; exit 0"
      else "echo 'Error from server (Forbidden)' >&2; exit 1"
    let annotate := if mayPatch then "exit 0"
      else "echo 'Error from server (Forbidden): pods \"pod-a\" is forbidden' >&2; exit 1"
    IO.FS.writeFile kubectl s!"#!/bin/sh\n\
echo \"$*\" >> {root / "log"}\n\
while [ \"$#\" -gt 0 ]; do\n\
  case \"$1\" in\n\
    -n) shift 2;;\n\
    --request-timeout=*) shift;;\n\
    *) break;;\n\
  esac\n\
done\n\
case \"$1\" in\n\
  get)\n\
    if [ \"$2\" = pods ]; then printf 'pod-a\\tresident-a\\t{stamp}\\n'; exit 0; fi\n\
    case \"$*\" in\n\
      *kept-by-sweeps*) {readKept};;\n\
      *annotations*) cat {root}/ann; exit 0;;\n\
      *status.phase*) echo Running; exit 0;;\n\
    esac;;\n\
  annotate) {annotate};;\n\
  exec) echo 'error dialing backend: dial tcp 10.0.0.7:10250: i/o timeout' >&2; exit 1;;\n\
esac\n\
exit 0\n"
    run "chmod" #["+x", kubectl.toString]
    let host := root / "host"
    IO.FS.createDirAll host
    let staged : Array Exec.Kubernetes.StagedPath :=
      #[{ hostPath := host.toString, podPath := "/home/agent/memory", writable := true
          isWorkspace := false }]
    IO.FS.writeFile (root / "ann") ((Exec.Kubernetes.memoryAnnotationValue staged).getD "")
    let cfg : Exec.Kubernetes.Config :=
      { kubectl := kubectl.toString, mcpHost := "localhost", connectionRetryMs := 10
        leftoverKeepSweeps := 3, leftoverKeepSeconds := 3600 }
    Exec.Kubernetes.reclaim cfg (fun _ => pure true) (fun _ => pure true)
    return (← IO.FS.readFile (root / "log")).splitOn "\n"

@[test]
def theStartUpSweepKeepsAnUnreachablePodOnlySoManyTimes : Test := do
  let deleted (log : List String) := log.any fun l => mentions l "delete pod pod-a"
  let annotated (log : List String) := log.any fun l => mentions l "annotate"
  let once ← sweepKept "1" (some 60) 7200
  TestM.assert (!deleted once) s!"kept by one sweep, it is kept: {once}"
  TestM.assert (once.any fun l => mentions l "annotate --overwrite pod pod-a orchestra.dev/kept-by-sweeps=2")
    s!"and this sweep is counted on it: {once}"
  let first ← sweepKept "" none 7200
  TestM.assert (!deleted first) "a pod no sweep has kept yet is kept"
  TestM.assert (first.any fun l => mentions l "orchestra.dev/kept-by-sweeps=1"
      && mentions l "orchestra.dev/kept-since=")
    s!"and counted from one, from now: {first}"
  let last ← sweepKept "3" (some 7200) 7200
  TestM.assert (deleted last) s!"kept by leftover_keep_sweeps sweeps over long enough, it is removed: {last}"
  TestM.assert (!annotated last) "without counting again"
  let quick ← sweepKept "5" (some 600) 7200
  TestM.assert (!deleted quick)
    s!"sweeps in quick succession do not use the bound up before leftover_keep_seconds: {quick}"

@[test]
def theStartUpSweepFallsBackToAPodsAgeWhenItCannotCount : Test := do
  let deleted (log : List String) := log.any fun l => mentions l "delete pod pod-a"
  let annotated (log : List String) := log.any fun l => mentions l "annotate"
  let young ← sweepKept "" none 600 (mayPatch := false)
  TestM.assert (!deleted young) s!"without patch on pods, a young pod is kept: {young}"
  let old ← sweepKept "" none 7200 (mayPatch := false)
  TestM.assert (deleted old) s!"and one older than leftover_keep_seconds is removed: {old}"
  let unreadYoung ← sweepKept "2" (some 7200) 600 (mayRead := false)
  TestM.assert (!deleted unreadYoung) s!"a count that cannot be read keeps a young pod: {unreadYoung}"
  TestM.assert (!annotated unreadYoung) "and is not written either, rather than reset"
  let unreadOld ← sweepKept "2" (some 7200) 7200 (mayRead := false)
  TestM.assert (deleted unreadOld) s!"by its age as listed, an old one is removed: {unreadOld}"
  TestM.assert (!annotated unreadOld) "without writing a count"

/-! ## A budget raised while a turn runs -/

/-- A turn that ends on its process's cap pauses the resident only if the day's budget is really
    spent: not when an operator raised it after that process was started. -/
@[test]
def aBudgetRaisedSinceTheProcessStartedIsNotSpent : Test := do
  let mgr ← Manager.new {} (fun _ => pure (some 0)) (fun _ _ => pure ())
  let s ← liveSession "resident-secretary" (pure ())
  let settings := ({} : Identity.ResidentSpec).settings { budgetPerDay := 5.0 }
  let (same, raised, spent, lowered, unknown) ← withTempData "resident-budget-raised" do
    mgr.setConfigured #[("secretary", settings)]
    Resident.addSpend "secretary" "2026-12-28" 5.0
    let ask := mgr.raisedSinceStart s "secretary" "2026-12-28"
    let same ← ask
    Resident.setDailyBudget "secretary" 8.0
    let raised ← ask
    Resident.addSpend "secretary" "2026-12-28" 3.0
    let spent ← ask
    Resident.setDailyBudget "secretary" 2.0
    pure (same, raised, spent, ← ask, ← mgr.raisedSinceStart s "nobody" "2026-12-28")
  TestM.assertEqual (same, raised, spent, lowered, unknown) (false, true, false, false, false)

end OrchestraTest.ResidentMemorySync
