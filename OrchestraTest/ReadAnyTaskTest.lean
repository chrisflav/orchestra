import OrchestraTest.TestM
import OrchestraTest.Fake
import OrchestraTest.Scenario
import Orchestra

open Lean (Json FromJson ToJson)
open Orchestra

/-!
# A resident reading everybody's tasks

`read_any_task` in a `resident` block: nothing without it; with it `list_queue`, and `read_task_log`
for every entry.
-/

namespace OrchestraTest.ReadAnyTask

private def has (hay needle : String) : Bool := (hay.splitOn needle).length > 1

private def block (extra : String) : Except String Bool := do
  return (← Identity.parseResidentSpec "identity 'pm'" (← Json.parse s!"\{{extra}}")).readAnyTask

@[test]
def itIsOffUnlessWritten : Test := do
  TestM.assertEqual (block "").toOption (some false) (msg := "off by default")
  for b in [true, false] do
    TestM.assertEqual (block s!"\"read_any_task\": {b}").toOption (some b)
  for bad in ["\"true\"", "1", "null"] do
    match block s!"\"read_any_task\": {bad}" with
    | .ok _ => TestM.fail s!"{bad} must be refused, not read as something"
    | .error e => TestM.assert (has e "resident.read_any_task") (msg := e)
  let spec : Identity.ResidentSpec := { readAnyTask := true }
  TestM.assert (spec.settings {}).readAnyTask

private def state (on : Bool) (served : IO.Ref (List String)) : Server.State :=
  { repo := none, allowedTools := [], appId := 0, privateKeyPath := "", installationId := none
    pat := "", residentReadsAnyTask := on
    residentTools := some ("pm", fun tool _ => do served.modify (· ++ [tool]); pure (.ok "served")) }

private def offered (st : Server.State) : List String :=
  match (Server.toolsList st).getObjVal? "tools" |>.toOption |>.bind (·.getArr? |>.toOption) with
  | none => []
  | some defs => defs.toList.filterMap (·.getObjValAs? String "name" |>.toOption)

private def refused (r : Json) : Bool := (r.getObjValAs? Bool "isError").toOption.getD false

@[test]
def theToolIsOfferedAndServedOnlyWithIt : Test := do
  for on in [true, false] do
    -- With an API client as well: a client reaches its own entries only.
    for watchTools in [true, false] do
      let served ← IO.mkRef ([] : List String)
      let st := { state on served with residentWatchTools := watchTools }
      TestM.assertEqual ((offered st).contains "list_queue") on
      let r ← Server.evalToolCall st (Server.parseToolCall "list_queue" (Json.mkObj []))
      TestM.assertEqual (refused r) (!on)
      TestM.assertEqual (← served.get) (if on then ["list_queue"] else []) (msg := "a refused call never gets further")
  let served ← IO.mkRef ([] : List String)
  let task := { state true served with residentTools := none }
  TestM.assert (!(offered task).contains "list_queue") (msg := "a task is no resident")

private def entry (id : String) (st : Queue.QueueStatus) : Queue.QueueEntry :=
  { id, createdAt := s!"2027-01-02T10:00:0{id.length}Z", repo := none, status := st
    prompt := s!"# Work {id}\n\nThe rest of it.", spawnedBy := some "resident-calcium@2027-01-02"
    taskId := if st == .pending then none else some s!"t-{id}" }

private def okText : Except String String → String
  | .ok s => s
  | .error e => s!"ERROR {e}"

/-- The answer to `args` where three entries are queued, and what the daemon was asked. -/
private def call (args : List (String × Json)) (answers : List (Except String String) := []) :
    Except String String × Array Json :=
  let rows := #[(entry "p" .pending).toRow, (entry "rr" .running).toRow, (entry "ddd" .done).toRow]
  let (result, w) := Fake.run (Resident.ListQueueTool.eval (Json.mkObj args))
    { queueEntries := rows, daemonAnswers := answers }
  (match result with | .ok r => r | .error e => .error s!"threw: {e}", w.daemonRequests)

@[test]
def everyonesTasksAreListed : Test := do
  let listed := okText (call []).1
  TestM.assert (has listed "Work p" && has listed "Work rr" && has listed "Work ddd") (msg := listed)
  TestM.assert (has listed "calcium") (msg := "says who queued it")
  TestM.assert (!has listed "The rest of it") (msg := "a line of the prompt, not all of it")
  let running := okText (call [("status", "running")]).1
  TestM.assert (has running "Work rr" && !has running "Work p") (msg := running)
  let one := okText (call [("limit", (1 : Nat))]).1
  TestM.assert (has one "\"total\":3") (msg := one)
  for bad in [[("status", Json.str "gone")], [("limit", (0 : Nat))], [("limit", (101 : Nat))]] do
    TestM.assert ((call bad).1 matches .error _) (msg := "refused, not guessed")

@[test]
def everyonesLogsAreReadWithTheAccessOnly : Test := do
  let line := "{\"type\":\"result\",\"subtype\":\"success\",\"result\":\"All done\"}"
  let read (any : Bool) (ref : String) : Except String String :=
    let req : ReadTaskLogTool.Request := { entry := ref }
    match (Fake.run (ReadTaskLogTool.eval Scenario.completionHost [] "pm" req (any := any))
        { queueEntries := #[(entry "ddd" .done).toRow], runLogs := #[("t-ddd", line)] }).1 with
    | .ok r => r
    | .error e => .error s!"threw: {e}"
  let other := okText (read true "ddd")
  TestM.assert (has other "All done") (msg := other)
  TestM.assert (!has other "you queued") (msg := "it is not said to be its own")
  TestM.assertEqual (okText (read false "ddd")) s!"ERROR {ReadTaskLogTool.notYours}"
  TestM.assertEqual (okText (read true "nope")) s!"ERROR {ReadTaskLogTool.noSuchEntry}"
  -- Offered with `read_any_task` alone: no `spawn_policy` is needed.
  for on in [true, false] do
    let served ← IO.mkRef ([] : List String)
    let st := { state on served with readTaskLog := some fun _ => pure (.ok "read") }
    TestM.assertEqual ((offered st).contains "read_task_log") on
    let r ← Server.evalToolCall st
      (Server.parseToolCall "read_task_log" (Json.mkObj [("entry", "orchestra#1")]))
    TestM.assertEqual (refused r) (!on)

end OrchestraTest.ReadAnyTask
