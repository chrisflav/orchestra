import Db

/-!
# `0015_task_node_selector`

Adds `queue_entry.node_selector`: the `nodeSelector` of the pod an entry's task runs in, when its
task file or `orchestra queue add --node` named one (`Config.IOTask.nodeSelector`), as JSON.
Nullable and left NULL on existing rows, which is what every row written before it meant: the pod
gets the configured `execution.options.node_selector`.

On `queue_entry` and not on `task`, for the reason `0013_task_resources` gives: a retry and a
restart resume copy it from entry to entry, and the continuations built from a task record read it
from the entry that ran the task (`Queue.carriedForContinuation`).
-/

namespace Orchestra.Store.Migrations

def migration_0015_task_node_selector : Db.Migration.Migration where
  name := "0015_task_node_selector"
  steps := [
    .addColumn "queue_entry" "node_selector" { type := .text, nullable := true }]

end Orchestra.Store.Migrations
