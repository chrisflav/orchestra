import OrchestraTest.TestM
import Orchestra

open Lean (Json FromJson ToJson)
open Orchestra

/-!
# Goal support

A task's `goal` is the condition it is held to. For that to be worth anything the goal has to
survive every hop between the spawn site and the sandbox — queue entry, task record, task file —
so a daemon restart or a continuation doesn't quietly drop the bar. Checked here without touching
the network, along with how each backend is handed the goal.
-/

namespace OrchestraTest.Goal

private def repo : Repository := { owner := "o", name := "r" }

private def entryWithGoal (goal : Option String) : Queue.QueueEntry :=
  { id := "e1", createdAt := "2026-01-01T00:00:00Z"
  , repo := some { upstream := repo, fork := repo }, mode := .pr
  , prompt := "do the thing", goal }

private def recordWithGoal (goal : Option String) : TaskStore.TaskRecord :=
  { id := "t1", createdAt := "2026-01-01T00:00:00Z"
  , repo := some { upstream := repo, fork := repo }, mode := .pr
  , prompt := "do the thing", goal }

/-! ## Serialization round-trips -/

@[test]
def queueEntryRoundTripsGoal : Test := do
  let goal := "`lake build` and `lake test` both pass on the branch"
  match (FromJson.fromJson? (ToJson.toJson (entryWithGoal (some goal))) : Except String Queue.QueueEntry) with
  | .ok e => TestM.assertEqual e.goal (some goal) (msg := "queue entry goal")
  | .error err => TestM.fail s!"queue entry did not parse back: {err}"

@[test]
def queueEntryOmitsAbsentGoal : Test := do
  let j := ToJson.toJson (entryWithGoal none)
  TestM.assert (j.getObjVal? "goal" |>.toOption |>.isNone) "no goal key when there is no goal"
  match (FromJson.fromJson? j : Except String Queue.QueueEntry) with
  | .ok e => TestM.assertEqual e.goal none (msg := "absent goal reads back as none")
  | .error err => TestM.fail s!"queue entry did not parse back: {err}"

@[test]
def taskRecordRoundTripsGoal : Test := do
  let goal := "the migration is applied and the old table is gone"
  match (FromJson.fromJson? (ToJson.toJson (recordWithGoal (some goal))) : Except String TaskStore.TaskRecord) with
  | .ok r => TestM.assertEqual r.goal (some goal) (msg := "task record goal")
  | .error err => TestM.fail s!"task record did not parse back: {err}"

@[test]
def taskFileGoalIsRead : Test := do
  -- A task file may set a goal explicitly, without any issue behind it.
  let goal := "every doctest in the README runs"
  let j := Json.mkObj
    [ ("upstream", "o/r"), ("fork", "o/r"), ("mode", "pr")
    , ("prompt", "do the thing")
    , ("goal", Json.str goal) ]
  match (FromJson.fromJson? j : Except String Task) with
  | .ok t => TestM.assertEqual t.ioTask.goal (some goal) (msg := "task file goal")
  | .error err => TestM.fail s!"task did not parse: {err}"

@[test]
def taskFileWithoutGoalHasNone : Test := do
  let j := Json.mkObj
    [ ("upstream", "o/r"), ("fork", "o/r"), ("mode", "pr"), ("prompt", "do the thing") ]
  match (FromJson.fromJson? j : Except String Task) with
  | .ok t => TestM.assertEqual t.ioTask.goal none (msg := "no goal without the field")
  | .error err => TestM.fail s!"task did not parse: {err}"

/-! ## Backend invocation -/

@[test]
def claudeGoalArgsCarryTheConditionVerbatim : Test := do
  let goal := "`lake test` passes"
  let some args := AgentDef.claude.goalArgs goal
    | TestM.fail "claude supports goals"
  TestM.assert (args.contains "--settings") "the goal travels as a settings argument"
  TestM.assert (args.any (·.containsSubstr "Stop")) "installed as a Stop hook"
  let payload := args[1]?.getD ""
  match Json.parse payload with
  | .error err => TestM.fail s!"settings payload is not JSON: {err}"
  | .ok j =>
    let hook := j.getObjVal? "hooks" |>.toOption
      |>.bind (·.getObjVal? "Stop" |>.toOption)
      |>.bind (·.getArr? |>.toOption) |>.bind (·[0]?)
      |>.bind (·.getObjVal? "hooks" |>.toOption)
      |>.bind (·.getArr? |>.toOption) |>.bind (·[0]?)
    let kind := hook.bind (·.getObjValAs? String "type" |>.toOption)
    let condition := hook.bind (·.getObjValAs? String "prompt" |>.toOption)
    TestM.assertEqual kind (some "prompt") (msg := "an LLM-judged hook, not a shell command")
    TestM.assertEqual condition (some goal) (msg := "the condition, unmodified")

@[test]
def backendsWithoutGoalSupportSayNone : Test := do
  -- `none` is what makes `Sandbox.launchAgent` warn and run without a goal instead of handing
  -- the CLI a flag it has never heard of.
  for (name, agent) in [("vibe", AgentDef.vibe), ("pi", AgentDef.pi),
                        ("agy", AgentDef.agy)] do
    TestM.assert (agent.goalArgs "anything" |>.isNone) s!"{name} declines the goal cleanly"
