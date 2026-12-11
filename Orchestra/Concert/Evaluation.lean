import Orchestra.Concert.Basic
import Orchestra.ConcertManager
import Orchestra.Queue
import Orchestra.TaskRunner
import Orchestra.TaskStore
import Std.Sync

open Lean (Json)

namespace Orchestra.Concert

open Orchestra.TaskRunner (runIOTask)
open Orchestra.ConcertManager (ConcertManager)

mutual
  private partial def evalWhile (appConfig : Orchestra.AppConfig) (debug : Bool)
      (cancelToken : Option Std.CancellationToken)
      (cond : Concert Bool) (body : Concert Unit) : IO Unit := do
    if ← eval appConfig debug cancelToken cond then
      eval appConfig debug cancelToken body
      evalWhile appConfig debug cancelToken cond body

  /-- Evaluate a Concert program directly in IO, running each task immediately. -/
  partial def eval (appConfig : Orchestra.AppConfig) (debug : Bool := false)
      (cancelToken : Option Std.CancellationToken := none) : Concert α → IO α
    | .pure a              => pure a
    | .abort               => throw (IO.userError "Concert aborted")
    | .op (.run o t input) k => do
        let spec := t.toIOTask input
        let ((_, _), maybeResult, _) ← runIOTask appConfig spec 0 debug input
          (cancelToken := cancelToken)
        let result := maybeResult.getD default
        eval appConfig debug cancelToken (k result)
    | .op (.while cond body) k => do
        evalWhile appConfig debug cancelToken cond body
        eval appConfig debug cancelToken (k ())
end

/-- The queue entry `evalQueued` submits for one step: what the step's `IOTask` says, keyed to the
    step. Its own definition so that what reaches the queue — the priority the daemon orders by,
    among the rest — can be checked without a daemon. -/
def stepQueueEntry (spec : IOTask i o) (stepKey createdAt : String)
    (concertId : Option String) : Queue.QueueEntry := {
    id            := stepKey
    createdAt
    status        := .pending
    repo          := spec.repo
    mode          := spec.mode
    prompt        := spec.prompt
    agent         := spec.agent
    systemPrompt  := spec.systemPrompt
    prependPrompt := spec.prependPrompt
    backend       := spec.backend
    model         := spec.model
    budget        := spec.budget
    memory        := spec.memory
    identity      := spec.identity
    kleisToken    := spec.kleisToken
    kleisSpec     := spec.kleisSpec
    kleisRoleSpec := spec.kleisRoleSpec
    kleisNarrow   := spec.kleisNarrow
    authSource    := spec.authSource
    tools         := spec.tools
    readOnly      := spec.readOnly
    priority      := spec.priority
    issueNumber   := spec.issueNumber
    triageAddLabels    := spec.triageAddLabels
    triageRemoveLabels := spec.triageRemoveLabels
    -- Or the same step would carry a spawn policy when the concert runs in process and
    -- lose it when the daemon runs it.
    spawnPolicy   := spec.spawnPolicy
    -- Likewise the step's image, which decides what tools it has.
    executionImage := spec.executionImage
    concertStepKey := some stepKey
    concertId
    inputType     := ResultType.unit
    outputType    := o
    inputJson     := none
  }

mutual
  private partial def evalQueuedWhile (mgr : ConcertManager) (appConfig : Orchestra.AppConfig)
      (debug : Bool) (cancelToken : Option Std.CancellationToken) (concertId : Option String)
      (cond : Concert Bool) (body : Concert Unit) : IO Unit := do
    if ← evalQueued mgr appConfig debug cancelToken concertId cond then
      evalQueued mgr appConfig debug cancelToken concertId body
      evalQueuedWhile mgr appConfig debug cancelToken concertId cond body

  /-- Evaluate a Concert program via the queue daemon: each task is submitted as a
      `QueueEntry` and the fiber suspends until the daemon signals completion. -/
  partial def evalQueued (mgr : ConcertManager) (appConfig : Orchestra.AppConfig)
      (debug : Bool := false) (cancelToken : Option Std.CancellationToken := none)
      (concertId : Option String := none) : Concert α → IO α
    | .pure a  => pure a
    | .abort   => throw (IO.userError "Concert aborted")
    | .op (.run o t input) k => do
        let spec       := t.toIOTask input
        let stepKey    ← TaskStore.generateId
        let promise    ← ConcertManager.register mgr stepKey
        let createdAt  ← TaskStore.currentIso8601
        let entry := stepQueueEntry spec stepKey createdAt concertId
        Queue.saveEntry entry
        -- Block until the queue worker signals completion (always resolved, safe to use result!)
        let resultJson ← IO.wait promise.result!
        let result :=
          match resultJson.bind (ResultType.valueFromJson o · |>.toOption) with
          | some out => out
          | none   => default
        evalQueued mgr appConfig debug cancelToken concertId (k result)
    | .op (.while cond body) k => do
        evalQueuedWhile mgr appConfig debug cancelToken concertId cond body
        evalQueued mgr appConfig debug cancelToken concertId (k ())
end

def evalWithConfig (c : Concert α) : IO α := do
  let appConfig ← loadAppConfig
  eval appConfig false none c

end Orchestra.Concert
