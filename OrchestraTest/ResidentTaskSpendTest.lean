import OrchestraTest.TestM
import OrchestraTest.Fake
import Orchestra

open Lean (Json ToJson)
open Orchestra
open Orchestra.Resident.TaskSpend

/-!
# What a resident's tasks spent

`Orchestra.Resident.TaskSpend`: the sum on recorded values, the reports a log gives, which entries
carry a task on, and the line `orchestra resident show` prints.
-/

namespace OrchestraTest.ResidentTaskSpend

private def day : String := "2026-07-24"

private def entry (id : String) (spawnedBy : Option String := stamp "pm" day)
    (budget : Option Float := some 3.0) (taskId : Option String := some s!"t-{id}")
    (status : Queue.QueueStatus := .done) : Queue.QueueEntry :=
  { id, createdAt := s!"{day}T10:00:00Z", repo := none, prompt := s!"work {id}", spawnedBy, budget
    taskId, status }

private def report (total : Option Float) (session : String := "s") : TaskLog.CostReport :=
  { session, total }

private def task (e : Queue.QueueEntry) (costs : Array TaskLog.CostReport)
    (continuations : Array Run := #[]) : QueuedTask :=
  { root := { entry := e, costs }, continuations }

private def sum (tasks : Array QueuedTask) (policy : Option SpawnPolicy := none) : Summary :=
  summarize "pm" day policy tasks

private def near (a b : Float) : Bool := (a - b).abs < 0.000001

@[test]
def noTasksSpentNothing : Test := do
  let s := sum #[]
  TestM.assert (s.items.isEmpty && s.spent == 0.0 && s.budget == 0.0 && s.unknown == 0)
  TestM.assert s.ceiling.isNone

@[test]
def tasksAddUpAndOneWithoutABudgetHasTheDefault : Test := do
  let s := sum #[task (entry "a") #[report (some 1.5) "x"],
    task (entry "b" (budget := none)) #[report (some 2.25) "y"],
    task (entry "waiting" (taskId := none) (status := .pending)) #[]]
  TestM.assertEqual s.items.size 3
  TestM.assert (near s.spent 3.75) s!"got {s.spent}"
  TestM.assert (near s.budget (6.0 + defaultTaskBudgetUsd)) s!"got {s.budget}"
  TestM.assertEqual s.unknown 0 (msg := "one that never started has cost nothing, and that is known")

@[test]
def aCostThatIsNotKnownIsNotZero : Test := do
  let s := sum #[task (entry "a") #[report (some 1.0)],
    task (entry "gone") #[],
    task (entry "running" (status := .running)) #[report none],
    task (entry "retrying" (status := .running)) #[report (some 0.5), report none]]
  TestM.assertEqual s.unknown 3
  TestM.assertEqual (s.items.map (·.spent.isSome)) #[true, false, false, true]
  TestM.assert (near s.spent 1.5) s!"what is known still counts: {s.spent}"

@[test]
def anotherResidentsTaskOrAnotherDaysIsLeftOut : Test := do
  let c := #[report (some 1.0)]
  let s := sum #[task (entry "mine") c,
    task (entry "other" (spawnedBy := stamp "pm@ops" day)) c,
    task (entry "yesterday" (spawnedBy := stamp "pm" "2026-07-23")) c,
    task (entry "operator" (spawnedBy := none)) c]
  TestM.assertEqual (s.items.map (·.entry.id)) #["mine"]
  TestM.assert (near s.spent 1.0)

@[test]
def thePolicyBoundsTheDayOnlyWithABudget : Test := do
  TestM.assert ((sum #[] (some { maxTasks := 5, maxBudget := some 2.5 })).ceiling == some 12.5)
  TestM.assert (sum #[] (some { maxTasks := 5 })).ceiling.isNone

@[test]
def aResumedConversationCountsForAtLeastItsHighestReport : Test := do
  let is (rs : Array TaskLog.CostReport) (spent : Float) (complete : Bool) (msg : String) :=
    let (s, c) := spentOf rs
    TestM.assert (near s spent && c == complete) s!"{msg}: got {s}, complete {c}"
  is #[report (some 1.0)] 1.0 true "one report is the cost"
  is #[report (some 0.104), report (some 0.208), report (some 0.312)] 0.312 false "running totals"
  is #[report (some 1.0), report (some 0.4)] 1.0 false
    "a lower one may be new spend or a total saved before the first was reported"
  is #[report (some 1.0), report (some 0.4), report (some 0.6)] 1.0 false "nor does a third add up"
  is #[report (some 1.0) "x", report (some 2.0) "y"] 3.0 true "two conversations are both whole"
  is #[{ total := some 1.0 }, { total := some 2.0 }] 2.0 false "unnamed ones may be the same"
  -- Across entries too: the resume's log opens in the conversation of the run it carries on.
  let resume : Run := { entry := entry "r" (spawnedBy := none), costs := #[report (some 1.5)] }
  let s := sum #[task (entry "a") #[report (some 1.0)] #[resume]]
  TestM.assert (near s.spent 1.5) s!"got {s.spent}"
  TestM.assertEqual (s.unknown, s.items.map (·.complete)) (1, #[false]) (msg := "at least")
  TestM.assert (near s.budget 6.0) (msg := "each run has the budget")
  TestM.assertEqual (s.items.map (·.runs)) #[2]

@[test]
def aTaskStandsAsItsLatestRunDoes : Test := do
  let resume (id : String) (status : Queue.QueueStatus) : Run :=
    { entry := entry id (spawnedBy := none) (status := status) }
  let s := sum #[
    task (entry "a" (status := .unfinished)) #[] #[resume "r1" .unfinished, resume "r2" .running],
    task (entry "b" (status := .failed)) #[]]
  TestM.assert ((s.items.map fun i => (i.entry.id, i.status)) == #[("a", .running), ("b", .failed)])
  TestM.assertEqual ((s.items[0]?.map (·.toJson)).bind (·.getObjValAs? String "status" |>.toOption))
    (some "running")

@[test]
def theLogGivesAReportPerProcess : Test := do
  let init (s : String) := s!"\{\"type\":\"init\",\"session_id\":\"{s}\",\"model\":\"m\"}"
  let result (c : String) := s!"\{\"type\":\"result\",\"subtype\":\"success\"{c}}"
  let costs := (TaskLog.summarizeLog [init "x", result ",\"total_cost_usd\":1.5", init "x",
    init "y", result "", init "y"]).costs
  TestM.assert (costs ==
    #[report (some 1.5) "x", report none "x", report none "y", report none "y"]) s!"{repr costs}"
  TestM.assert ((TaskLog.summarizeLog [result ",\"total_cost_usd\":1.5"]).costs ==
    #[{ total := some 1.5 }]) (msg := "a log that names no conversation")

@[test]
def aTaskIsCarriedOnByItsResumesAndRetriesAndNothingElse : Test := do
  let next (id from_ prompt : String) : Queue.QueueEntry :=
    { entry id (spawnedBy := none) with continuesFrom := some from_, prompt }
  let x : Fake.M (Array QueuedTask) := do
    Queue.saveEntry (entry "a")
    Queue.saveEntry (next "resume" "t-a" Queue.restartResumePrompt)
    Queue.saveEntry (next "retry" "t-resume" "work a")
    Queue.saveEntry (next "followup" "t-a" "something else")
    Queue.saveEntry (entry "yesterday" (spawnedBy := stamp "pm" "2026-07-23"))
    tasksOn (fun _ id => return { costs := #[report (some 1.0) id] }) "pm" day
  let (r, _) := Fake.run x { epoch := 1784851200 }
  match r with
  | .ok tasks =>
    TestM.assertEqual (tasks.map (·.root.entry.id)) #["a"]
    TestM.assertEqual (tasks.flatMap (·.continuations.map (·.entry.id))) #["resume", "retry"]
    TestM.assert (near (sum tasks).spent 3.0)
  | .error _ => TestM.fail "reading the tasks failed"

@[test]
def theCommandLineSaysOwnTasksAndTotal : Test := do
  let answer (s : Summary) := Json.mkObj [("spentToday", ToJson.toJson (2.1 : Float)),
    ("budgetPerDay", ToJson.toJson (20.0 : Float)), ("tasksToday", s.toJson),
    ("totalSpentToday", ToJson.toJson (2.1 + s.spent))]
  let t (id : String) (c : Option Float) := task (entry id) #[report c id]
  TestM.assertEqual (line? (answer (sum #[t "a" (some 2.0), t "b" (some 3.0), t "c" (some 0.4)])))
    (some "own $2.10 of $20.00, tasks $5.40 of $9.00 (3 tasks), total $7.50")
  TestM.assertEqual (line? (answer (sum #[t "a" none] (some { maxTasks := 2, maxBudget := some 3.0 }))))
    (some "own $2.10 of $20.00, tasks at least $0.00 of $3.00 (1 task, 1 with cost not fully known, \
policy allows $6.00 a day), total at least $2.10")
  TestM.assertEqual (line? (Json.mkObj [("spentToday", ToJson.toJson (1.0 : Float))])) none
    (msg := "a daemon that does not say")

end OrchestraTest.ResidentTaskSpend
