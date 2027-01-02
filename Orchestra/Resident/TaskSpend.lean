import Lean.Data.Json
import Orchestra.Config
import Orchestra.Queue
import Orchestra.TaskLog

open Lean (Json ToJson)

/-!
# What a resident's queued tasks spent

A resident's own spend per budget day is `resident_spend` (`Resident.spentOn`). The tasks it queues
with `queue_task` have budgets of their own and are not counted there; this adds them up, to be
shown next to it. Nothing here limits anything.

A task belongs to the day in its stamp, `spawned_by = "resident-<name>@<day>"`, whenever it ends.
What it cost is what its runs' logs say (`TaskLog.LogSummary.costs`): the run of the entry itself,
and those of the entries that carry it on (`continuations`).
-/

namespace Orchestra.Resident.TaskSpend

open Orchestra.Queue (QueueEntry)

/-- The `spawned_by` of what resident `name` queues on budget day `day`. -/
def stamp (name day : String) : String := s!"resident-{name}@{day}"

/-- One queue entry and what the log of its run reports. -/
structure Run where
  entry : QueueEntry
  costs : Array TaskLog.CostReport := #[]

/-- A queued task: the entry the resident queued, and the entries that carried it on. -/
structure QueuedTask where
  root : Run
  continuations : Array Run := #[]

def QueuedTask.runs (t : QueuedTask) : Array Run := #[t.root] ++ t.continuations

/-- What cost reports come to at least, and whether that is all of it.

    A report is the running total of its process, and a process resumed with `--resume` starts from
    a total Claude Code saved for the conversation: all of what was spent in it, some of it, or
    none. The log does not say which, so of two reports in one conversation neither their sum nor
    what the second adds to the first is the cost. What is certain is that the conversation cost no
    less than the highest of them: that is what counts, and a conversation with more than one
    report is not wholly known (`false`), nor is a process that has not reported. Reports that name
    no conversation may be of the same one, and are taken to be. -/
def spentOf (reports : Array TaskLog.CostReport) : Float × Bool := Id.run do
  let mut highest : List (Option String × Float) := []
  let mut complete := true
  for r in reports do
    -- This rests on a resumed process keeping the `session_id` of the conversation, as `--resume`
    -- does without `--fork-session`. Under a new id it would be taken for another conversation:
    -- its total would be added whole, and the sum shown as complete though it may be too high.
    let some total := r.total | complete := false; continue
    match highest.lookup r.session with
    | none => highest := (r.session, total) :: highest
    | some before =>
      complete := false
      highest := (r.session, max before total) :: highest.filter (·.1 != r.session)
  return (highest.foldl (fun s h => s + h.2) 0.0, complete)

/-- One queued task as it is shown. -/
structure Item where
  entry : QueueEntry
  /-- How its latest run stands: a task carried on by a resume or a retry is as that one is. -/
  status : Queue.QueueStatus
  /-- What is known to be spent; `none` when it ran and nothing says what it cost. -/
  spent : Option Float
  /-- Whether that is all of it: every process that was started has reported, and none of them
      resumed a conversation another had reported on (`spentOf`). Otherwise `spent` is a lower
      bound. -/
  complete : Bool
  /-- What its runs were allowed together. -/
  budget : Float
  /-- How many entries it was: 1, and one more for every retry or resume. -/
  runs : Nat

def QueuedTask.item (t : QueuedTask) : Item :=
  let runs := t.runs
  -- An entry with no task id never started, and has cost nothing.
  let started := runs.filter (·.entry.taskId.isSome)
  let reports := started.flatMap (·.costs)
  let (spent, complete) := spentOf reports
  { entry := t.root.entry
    status := (t.continuations.back?.getD t.root).entry.status
    spent := if started.isEmpty || reports.any (·.total.isSome) then some spent else none
    complete := complete && started.all (!·.costs.isEmpty)
    budget := runs.foldl (fun b r => b + r.entry.budget.getD defaultTaskBudgetUsd) 0.0
    runs := runs.size }

/-- What a resident's tasks of one day come to. -/
structure Summary where
  items : Array Item := #[]
  /-- What is known to be spent. -/
  spent : Float := 0.0
  /-- How many tasks have a cost that is not, or not wholly, known. -/
  unknown : Nat := 0
  /-- The sum of the budgets they were given. -/
  budget : Float := 0.0
  /-- What the spawn policy allows a day to come to, when it bounds both number and budget. Of the
      tasks as queued: `budget` counts each retry and resume as well, and can be higher. -/
  ceiling : Option Float := none

/-- Add up the tasks `name` queued on `day`; any other in `tasks` is left out. -/
def summarize (name day : String) (policy : Option SpawnPolicy) (tasks : Array QueuedTask) : Summary :=
  let items := (tasks.filter (·.root.entry.spawnedBy == some (stamp name day))).map QueuedTask.item
  { items
    spent := items.foldl (fun s i => s + i.spent.getD 0.0) 0.0
    unknown := (items.filter (!·.complete)).size
    budget := items.foldl (fun s i => s + i.budget) 0.0
    ceiling := policy.bind fun p => p.maxBudget.map (p.maxTasks.toFloat * ·) }

def Item.toJson (i : Item) : Json :=
  Json.mkObj [
    ("id", .str i.entry.id),
    ("label", .str i.entry.label),
    ("status", ToJson.toJson i.status),
    ("spent", match i.spent with | some s => ToJson.toJson s | none => .null),
    ("costComplete", .bool i.complete),
    ("budget", ToJson.toJson i.budget),
    ("runs", ToJson.toJson i.runs)]

def Summary.toJson (s : Summary) : Json :=
  Json.mkObj [
    ("count", ToJson.toJson s.items.size),
    ("spent", ToJson.toJson s.spent),
    ("unknownCost", ToJson.toJson s.unknown),
    ("budget", ToJson.toJson s.budget),
    ("ceiling", match s.ceiling with | some c => ToJson.toJson c | none => .null),
    ("items", .arr (s.items.map Item.toJson))]

/-! ## Reading it -/

/-- The entries that carry `root` on, oldest first: restart resumes, and retries that continue its
    run. Found by `continues_from`, since neither has the stamp. Other work can continue a run too
    (`queue add --continues`, a series); that has a prompt of its own, and is not this task. -/
def continuations [Monad m] [MonadLogger m] [MonadQueueRead m] (root : QueueEntry) :
    m (Array QueueEntry) := do
  let mut found : Array QueueEntry := #[]
  let mut todo := [root]
  -- Bounded, so that records that point at each other cannot hold a page up.
  for _ in [0:50] do
    let e :: rest := todo | break
    todo := rest
    let some tid := e.taskId | continue
    let next := (← Queue.entriesContinuing tid).filter fun c =>
      c.spawnedBy.isNone && c.id != root.id && !found.any (·.id == c.id) &&
        (c.prompt == root.prompt || Queue.isRestartResumePrompt c.prompt)
    found := found ++ next
    todo := todo ++ next.toList
  -- Stable, so that of two created in the same second the one carried on stays first.
  return (found.toList.mergeSort fun a b => decide (a.createdAt ≤ b.createdAt)).toArray

/-- The tasks `name` queued on `day`, oldest first, with what `summaryOf` reads from each run's
    log. Reads the entries with that stamp and what continues them, and no others. -/
def tasksOn [Monad m] [MonadLogger m] [MonadQueueRead m]
    (summaryOf : Option RepoPair → String → m TaskLog.LogSummary) (name day : String) :
    m (Array QueuedTask) := do
  let run (e : QueueEntry) : m Run := do
    let some tid := e.taskId | return { entry := e }
    return { entry := e, costs := (← summaryOf e.repo tid).costs }
  let roots := (← Queue.entriesSpawnedBy (stamp name day)).qsort (·.createdAt < ·.createdAt)
  roots.mapM fun e => do
    return { root := ← run e, continuations := ← (← continuations e).mapM run }

/-! ## Saying it -/

/-- Dollars to the cent. -/
def usd (x : Float) : String :=
  let cents := (x * 100.0).round.toUInt64.toNat
  s!"{cents / 100}.{if cents % 100 < 10 then "0" else ""}{cents % 100}"

/-- The line `orchestra resident show` prints from the API's answer `r`; `none` from a daemon that
    does not say. -/
def line? (r : Json) : Option String := do
  let num (j : Json) (k : String) : Option Float := (j.getObjValAs? Float k).toOption
  let t ← (r.getObjVal? "tasksToday").toOption
  let count ← (t.getObjValAs? Nat "count").toOption
  let unknown := (t.getObjValAs? Nat "unknownCost").toOption.getD 0
  let own := s!"own ${usd (← num r "spentToday")}" ++
    ((num r "budgetPerDay").map fun b => s!" of ${usd b}").getD ""
  let notes := s!"{count} task{if count == 1 then "" else "s"}" ++
    (if unknown == 0 then "" else s!", {unknown} with cost not fully known") ++
    ((num t "ceiling").map fun c => s!", policy allows ${usd c} a day").getD ""
  let least := if unknown == 0 then "" else "at least "
  return s!"{own}, tasks {least}${usd (← num t "spent")} of ${usd (← num t "budget")} ({notes}), \
total {least}${usd (← num r "totalSpentToday")}"

end Orchestra.Resident.TaskSpend
