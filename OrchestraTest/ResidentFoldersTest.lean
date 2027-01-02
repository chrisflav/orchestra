import OrchestraTest.TestM
import Orchestra

open Lean (Json)
open Orchestra
open Orchestra.Exec

/-!
# Folders granted to one resident

`additional_sandbox_paths` in a `resident` block and in its `spawn_policy`
(`Orchestra.ResidentFolders`): who gets them, what is refused, and what a resumed run has.
-/

namespace OrchestraTest.ResidentFolders

private def has (hay needle : String) : Bool := (hay.splitOn needle).length > 1

private def spec (block : String) : Except String Identity.ResidentSpec := do
  Identity.parseResidentSpec "identity 'a'" (← Json.parse block)

private def parsed (block : String) : IO Identity.ResidentSpec := IO.ofExcept (spec block)

private def block (own tasks : String) : String :=
  s!"\{\"additional_sandbox_paths\": {own}, \"spawn_policy\": \{\"repos\": [\"o/r\"], \
\"additional_sandbox_paths\": {tasks}}}"

private def app : AppConfig := { appId := 0, privateKeyPath := "" }

/-- Write resident `name`'s record under `dir`. -/
private def writeResident (dir : System.FilePath) (name block : String) : IO Unit := do
  IO.FS.createDirAll (dir / name)
  IO.FS.writeFile (dir / name / "identity.json") s!"\{\"name\": \"{name}\", \"resident\": {block}}"

/-- `act` with two folders, one readable and one writable, and residents `a`, which has both and
    gives its tasks the first, and `b`, which has none. -/
private def withResidents (act : Identity.Dir → String → String → IO α) : IO α :=
  IO.FS.withTempDir fun tmp => do
    let tmp ← IO.FS.realPath tmp
    let (data, out, ids) := (tmp / "data", tmp / "out", tmp / "ids")
    IO.FS.createDirAll data
    IO.FS.createDirAll out
    IO.FS.writeFile (data / "f") "secret"
    writeResident ids "a" (block s!"\{\"ro\": [\"{data}\"], \"rw\": [\"{out}\"]}" s!"\{\"ro\": [\"{data}\"]}")
    writeResident ids "b" "{\"spawn_policy\": {\"repos\": [\"o/r\"]}}"
    act { path? := some ids } data.toString out.toString

private def granted (cfg : AppConfig) : List (String × Access) :=
  cfg.additionalSandboxPaths.granted.toList.map fun g => (g.path, g.access)

@[test]
def theBlockIsReadStrictly : Test := do
  for (own, why) in [("[]", "must be an object"), ("{\"read\": [\"/x\"]}", "unknown field 'read'"),
      ("{\"ro\": \"/x\"}", "must be a list"), ("{\"ro\": [\"x\"]}", "not an absolute path"),
      ("{\"home_rw\": [\"/x\"]}", "not a path relative"), ("{\"home_rw\": [\"\"]}", "not a path relative")] do
    for b in [block own "{}", block "{}" own] do
      match spec b with
      | .ok _ => TestM.fail s!"{b} must be refused"
      | .error e => TestM.assert (has e why) (msg := e)
  let some plain := (spec "{}").toOption | TestM.fail "an empty block is fine"
  match ← Orchestra.ResidentFolders.check plain with
  | .ok f => TestM.assert (f.own.isEmpty && f.tasks.isEmpty) (msg := "nothing without the setting")
  | .error e => TestM.fail e

@[test]
def onlyAResidentsPolicyMayHaveFolders : Test := do
  match Json.parse "{\"spawn_policy\": {\"additional_sandbox_paths\": {\"ro\": [\"/x\"]}}}" >>= parseSpawnPolicy? with
  | .ok _ => TestM.fail "a task's or listener's spawn policy has no folders to give"
  | .error e => TestM.assert (has e "additional_sandbox_paths") (msg := e)

@[test]
def onlyTheResidentItselfGetsThem : Test := do
  let (a, b) ← withResidents fun ids data out => do
    let a ← Orchestra.ResidentFolders.forResident app "a" ids
    let b ← Orchestra.ResidentFolders.forResident app "b" ids
    return (granted a == [(data, .ro), (out, .rw)], granted b)
  TestM.assert a (msg := "a has both folders, as written")
  TestM.assertEqual b [] (msg := "b has none")

@[test]
def everyBackendIsHandedThemMarked : Test := do
  let results ← withResidents fun ids data out => do
    let handed (name : String) : IO (Array PathGrant × Array String) := do
      let cfg ← Orchestra.ResidentFolders.forResident app name ids
      let run := Sandbox.specFor AgentDef.claude "/work" { host := "127.0.0.1", port := 4711 } "" #[] #[]
        #[] #[] false #[] cfg.additionalSandboxPaths
      return (run.grants.filter (·.from_ == .resident), Landrun.argv (← Landrun.usable run (warn := false)))
    let (a, aArgs) ← handed "a"
    let (b, bArgs) ← handed "b"
    let flagged (args : Array String) (flag path : String) : Bool :=
      (args.zip (args.extract 1 args.size)).contains (flag, path)
    return [a.map (·.path) == #[data, out], flagged aArgs "--ro" data, flagged aArgs "--rw" out,
      b.isEmpty, !bArgs.contains data, !bArgs.contains out]
  TestM.assertEqual results [true, true, true, true, true, true]
    (msg := "in the spec and on landrun's command line, for a only")

@[test]
def theSandboxKeepsThemFromOthers : Test := do
  let results ← withResidents fun ids data _ => do
    let read (name : String) (cmd : String) (args : Array String) : IO UInt32 := do
      let cfg ← Orchestra.ResidentFolders.forResident app name ids
      let grants := (Sandbox.grantsFor { rox := ["/usr", "/bin", "/lib", "/lib64", "/nix"] }
        cfg.additionalSandboxPaths data false #[] #[]).filter fun g =>
          -- Without the workspace and `/tmp`, in which this test's folders are.
          g.from_ != .orchestra && g.path != "/tmp"
      let run ← Landrun.usable
        { command := cmd, args, workdir := "/", grants, env := #[] } (warn := false)
      return (← IO.Process.output { cmd := "landrun", args := Landrun.argv run }).exitCode
    try
      -- Whether landrun works here at all.
      if (← read "a" "true" #[]) != 0 then return none
      return some (← read "a" "cat" #[s!"{data}/f"], ← read "b" "cat" #[s!"{data}/f"],
        ← read "a" "touch" #[s!"{data}/new"])
    catch _ => return none
  match results with
  | none => TestM.skip "landrun does not run here"
  | some (a, b, write) =>
    TestM.assertEqual a 0 (msg := "a reads its folder")
    TestM.assert (b != 0) (msg := "b cannot")
    TestM.assert (write != 0) (msg := "and a cannot write where it may only read")

@[test]
def aPolicyMayNotGiveMoreThanTheResidentHas : Test := do
  let results ← withResidents fun _ data out => do
    let link := s!"{out}/link"
    let _ ← IO.Process.output { cmd := "ln", args := #["-s", "/usr", link] }
    let try_ (tasks : String) : IO Bool := do
      let s ← parsed (block s!"\{\"ro\": [\"{data}\"], \"rw\": [\"{out}\"]}" tasks)
      return (← Orchestra.ResidentFolders.check s).isOk
    return [← try_ s!"\{\"ro\": [\"{data}/sub\", \"{out}\"], \"rw\": [\"{out}\"]}",
      ← try_ "{\"ro\": [\"/usr\"]}", ← try_ s!"\{\"rw\": [\"{data}\"]}",
      ← try_ s!"\{\"rox\": [\"{data}\"]}", ← try_ s!"\{\"ro\": [\"{data}/../other\"]}",
      ← try_ s!"\{\"ro\": [\"{link}\"]}"]
  TestM.assertEqual results [true, false, false, false, false, false]
    (msg := "no other folder, no more access, and no way around it by '..' or a symlink")

@[test]
def orchestrasOwnFoldersAreRefused : Test := do
  let results ← IO.FS.withTempDir fun tmp => do
    let base ← Dirs.dataBase
    let link := (tmp / "link").toString
    let _ ← IO.Process.output { cmd := "ln", args := #["-s", base.toString, link] }
    IO.FS.createDirAll base
    let config ← Dirs.orchestraConfigDir
    [base.toString, s!"{base}/repos", s!"{base}/x/..", link, config.toString, "/"].mapM fun p => do
      let s ← parsed s!"\{\"additional_sandbox_paths\": \{\"ro\": [\"{p}\"]}}"
      return (p, (← Orchestra.ResidentFolders.check s).isOk)
  for (p, ok) in results do TestM.assert (!ok) (msg := s!"{p} must be refused")

@[test]
def aFolderOpenToEverybodyIsWarnedOf : Test := do
  let warn (cfg : AppConfig) (ro : String) : IO (List String) := do
    let s ← parsed s!"\{\"additional_sandbox_paths\": \{\"ro\": [\"{ro}\"]}}"
    Orchestra.ResidentFolders.warnings cfg (← IO.ofExcept (← Orchestra.ResidentFolders.check s))
  let shared := { app with additionalSandboxPaths := { rw := ["/srv/shared"] } }
  TestM.assertEqual (← warn shared "/srv/shared/../shared/a").length 1
  TestM.assertEqual (← warn shared "/srv/shared2").length 0
  TestM.assertEqual (← warn { app with execution := { backend := "local" } } "/srv/a").length 1
    (msg := "the local backend keeps nothing private")

@[test]
def queueTaskCannotAskForThem : Test := do
  TestM.assert (!has (Json.compress QueueTaskTool.queueTaskToolDef) "sandbox") (msg := "not offered")
  let asked := Json.mkObj [("prompt", "x"), ("additional_sandbox_paths", Json.mkObj [("ro", Json.arr #["/x"])])]
  match ApiClient.parseRequest asked with
  | .ok _ => TestM.fail "the API refuses the field"
  | .error e => TestM.assert (has e "additional_sandbox_paths") (msg := e)
  let got := do (({} : SpawnPolicy).resolve {} (← QueueTaskTool.parseArgs asked))
  TestM.assert (!has (toString (repr got.toOption)) "/x") (msg := "and queue_task carries nothing of it")

private def record (id : String) (continuesFrom : Option String := none)
    (identity : Option String := none) : TaskStore.TaskRecord :=
  { id, createdAt := "2027-01-02T10:00:00Z", repo := none, mode := .pr, prompt := "x"
    continuesFrom, identity }

private def entry (id : String) (spawnedBy : Option String) : Queue.QueueEntry :=
  { id := s!"q-{id}", createdAt := "2027-01-02T10:00:00Z", repo := none, prompt := "x"
    taskId := some id, spawnedBy }

@[test]
def aTaskHasItsOwnResidentsFoldersAndKeepsNoOthers : Test := do
  let results ← Orchestra.withTempData "resident-folders" <| withResidents fun ids data out => do
    Queue.saveEntry (entry "ta" (some "resident-a@2027-01-02"))
    TaskStore.saveTask (record "ta")
    TaskStore.saveTask (record "ta2" (continuesFrom := some "ta"))
    Queue.saveEntry (entry "tb" (some "resident-b@2027-01-02"))
    TaskStore.saveTask (record "tb")
    TaskStore.saveTask (record "tn")
    let task (identity spawnedBy from_ : Option String) : IO (List (String × Access)) :=
      return granted (← Orchestra.ResidentFolders.forTask app identity none spawnedBy from_ ids)
    let a := some "resident-a@2027-01-02"
    let b := some "resident-b@2027-01-02"
    let given := [(data, Access.ro)]
    let before := [
      ("queued by a", (← task none a none) == given),
      ("in a's name", (← task (some "a") none none) == given),
      ("queued by b", (← task none b none).isEmpty),
      ("nobody's", (← task none none none).isEmpty),
      ("a's resumed, twice", (← task none none (some "ta2")) == given),
      ("b's resumed", (← task none none (some "tb")).isEmpty),
      ("nobody's resumed", (← task none none (some "tn")).isEmpty),
      ("a's continued as b", (← task (some "b") none (some "ta")).isEmpty),
      ("b's continued as a", (← task (some "a") none (some "tb")).isEmpty)]
    -- The operator takes the tasks' folder back, and then the resident's.
    let some dir := ids.path? | return before
    writeResident dir "a" (block s!"\{\"rw\": [\"{out}\"]}" "{}")
    let after := [
      ("withdrawn from tasks", (← task none none (some "ta")).isEmpty),
      ("withdrawn from a", granted (← Orchestra.ResidentFolders.forResident app "a" ids) == [(out, .rw)])]
    writeResident dir "a" (block "{}" s!"\{\"ro\": [\"{data}\"]}")
    return before ++ after ++ [("more than a has", (← task none a none).isEmpty)]
  for (what, ok) in results do TestM.assert ok (msg := what)

end OrchestraTest.ResidentFolders
