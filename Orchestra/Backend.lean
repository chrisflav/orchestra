import Orchestra.RemovedProjects

/-!
# Backend names

A backend is named by a plain string everywhere it is configured: task files, client files, queue
requests, workflow steps, listeners, spawn policies and the MCP
`queue_task` tool. Every one of those readers passes the name through `checkBackend?`, so a name
orchestra no longer runs is refused where it is read, instead of falling through to claude, which
is where an unknown name otherwise lands (`TaskRunner.agentDefOfBackend`).

A name also comes back from stored records, which are read unchecked: a queue entry a retry copies
(`Queue.retryRefusal?`), a task record a continuation copies (`Queue.continuationBackend`). Those
copies are checked too, and whatever path still reaches a run, `TaskRunner.runIOTask` refuses it
before anything starts.
-/

namespace Orchestra

/-- The error for a backend orchestra used to have and no longer does, or `none` for any other
    name. -/
def removedBackendError? : String → Option String
  | "opencode" => some "the opencode backend was removed; use claude, vibe, pi or agy"
  | "merger"   => some (projectsRemoved "the 'merger' backend, which only merged a project issue's pull request")
  | _          => none

/-- Accept backend `name`, or refuse it with the reason when it is one orchestra no longer runs.
    The one check every reader of a backend name goes through. -/
def checkBackend (name : String) : Except String String :=
  match removedBackendError? name with
  | some e => .error e
  | none   => .ok name

/-- `checkBackend` for an optional field: absent stays absent. -/
def checkBackend? : Option String → Except String (Option String)
  | none   => .ok none
  | some b => some <$> checkBackend b

end Orchestra
