import OrchestraTest.TestM
import OrchestraTest.Fake
import OrchestraTest.Scenario
import Orchestra

open Lean (Json FromJson ToJson)
open Orchestra

/-!
# A resident cancelling anybody's task

`cancel_any_task` in a `resident` block: nothing without it; with it `cancel_task`, which stops or
withdraws any entry and says who did and why.
-/

namespace OrchestraTest.CancelAnyTask

private def has (hay needle : String) : Bool := (hay.splitOn needle).length > 1

private def block (extra : String) : Except String Bool := do
  return (← Identity.parseResidentSpec "identity 'pm'" (← Json.parse s!"\{{extra}}")).cancelAnyTask

@[test]
def itIsOffUnlessWritten : Test := do
  TestM.assertEqual (block "").toOption (some false) (msg := "off by default")
  for b in [true, false] do
    TestM.assertEqual (block s!"\"cancel_any_task\": {b}").toOption (some b)
  for bad in ["\"true\"", "1", "null"] do
    match block s!"\"cancel_any_task\": {bad}" with
    | .ok _ => TestM.fail s!"{bad} must be refused, not read as something"
    | .error e => TestM.assert (has e "resident.cancel_any_task") (msg := e)
  let spec : Identity.ResidentSpec := { cancelAnyTask := true }
  TestM.assert (spec.settings {}).cancelAnyTask

private def state (on : Bool) (served : IO.Ref (List String)) : Server.State :=
  { repo := none, allowedTools := [], appId := 0, privateKeyPath := "", installationId := none
    pat := "", residentCancelsAnyTask := on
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
      TestM.assertEqual ((offered st).contains "cancel_task") on
      let r ← Server.evalToolCall st (Server.parseToolCall "cancel_task" (Json.mkObj []))
      TestM.assertEqual (refused r) (!on)
      TestM.assertEqual (← served.get) (if on then ["cancel_task"] else []) (msg := "a refused call never gets further")
  let served ← IO.mkRef ([] : List String)
  let task := { state true served with residentTools := none }
  TestM.assert (!(offered task).contains "cancel_task") (msg := "a task is no resident")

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
  let (result, w) := Fake.run (Resident.CancelTaskTool.eval "pm" (Json.mkObj args))
    { queueEntries := rows, daemonAnswers := answers }
  (match result with | .ok r => r | .error e => .error s!"threw: {e}", w.daemonRequests)

@[test]
def cancellingNamesWhoAndWhy : Test := do
  let run (answers : List (Except String String)) (id : String) (args : List (String × Json)) :=
    call (("id", Json.str id) :: args) answers
  let why := [("reason", Json.str "duplicate of 12")]
  let field (j : Json) (k : String) := (j.getObjValAs? String k).toOption.getD ""
  let kinds (rs : Array Json) := (rs.map (field · "type")).toList
  let ok : Except String String := .ok "{\"ok\":true}"

  let (r, sent) := run [ok] "p" why
  TestM.assert (r matches .ok _) (msg := okText r)
  TestM.assertEqual (kinds sent) ["withdraw"] (msg := "a pending one is withdrawn")
  TestM.assertEqual (field sent[0]! "actor") "resident:pm"
  TestM.assertEqual (field sent[0]! "reason") "duplicate of 12"
  let (r, sent) := run [ok] "rr" why
  TestM.assert (r matches .ok _) (msg := okText r)
  TestM.assertEqual (kinds sent) ["cancel"] (msg := "a running one is stopped")
  let (r, sent) := run [.ok "{\"error\":\"entry p is no longer pending\"}", ok] "p" why
  TestM.assert (r matches .ok _) (msg := okText r)
  TestM.assertEqual (kinds sent) ["withdraw", "cancel"] (msg := "claimed meanwhile: stopped")

  -- What sends the daemon nothing at all.
  for (id, args) in [("ddd", why), ("p", []),
      ("nope", why), ("p", [("reason", Json.str (String.ofList (List.replicate 501 'x')))])] do
    let (r, sent) := run [ok] id args
    TestM.assert (r matches .error _) (msg := s!"{id}: {okText r}")
    TestM.assertEqual sent.size 0 (msg := id)
  let (r, _) := run [] "rr" why
  TestM.assert (has (okText r) "could not reach the queue daemon") (msg := okText r)

end OrchestraTest.CancelAnyTask
