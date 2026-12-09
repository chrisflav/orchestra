import Db

/-!
# `0014_resident_schedules`

`resident_schedule`: the wake-ups a resident scheduled for itself, or its operator for it
(`docs/design/resident-sessions.md` §16) — one-shot or recurring, with the prompt each delivers,
when it is next due and when it last fired. Kept in the store rather than in the agent's session
so that a session restart, a reset or a daemon restart loses none of them.
-/

namespace Orchestra.Store.Migrations

def migration_0014_resident_schedules : Db.Migration.Migration where
  name := "0014_resident_schedules"
  steps := [
    .createTable "resident_schedule"
      { columns := .ofList
          [("id", { type := .int, nullable := false, autoIncrement := true }),
           ("resident", { type := .text, nullable := false }),
           ("kind", { type := .text, nullable := false }),
           ("spec", { type := .text, nullable := false }),
           ("timezone", { type := .text, nullable := false }),
           ("prompt", { type := .text, nullable := false }),
           ("created_by", { type := .text, nullable := false }),
           ("created_at", { type := .text, nullable := false }),
           ("next_fire", { type := .int, nullable := true }),
           ("last_fired", { type := .int, nullable := true }),
           ("enabled", { type := .bool, nullable := false }),
           ("missed", { type := .text, nullable := false })],
        primaryKey := ["id"] },
    .createIndex "resident_schedule" { name := "idx_resident_schedule_resident", keys := [{ column := "resident" }] }]

end Orchestra.Store.Migrations
