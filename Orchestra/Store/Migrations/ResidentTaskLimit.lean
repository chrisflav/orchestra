import Db

/-!
# `0027_resident_task_limit`

How many tasks a resident may queue per budget day, as an operator set it from the dashboard, the
API or the CLI, in place of the `max_tasks` of its `spawn_policy`. No row means the configured one
is in force. In the database for the reason `0025_resident_budget` gives.
-/

namespace Orchestra.Store.Migrations

def migration_0027_resident_task_limit : Db.Migration.Migration where
  name := "0027_resident_task_limit"
  steps := [
    .createTable "resident_task_limit"
      { columns := .ofList
          [("resident", { type := .text, nullable := false }),
           ("max_tasks", { type := .int, nullable := false }),
           ("set_at", { type := .text, nullable := false })],
        primaryKey := ["resident"] }]

end Orchestra.Store.Migrations
