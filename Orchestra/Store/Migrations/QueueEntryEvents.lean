import Db

/-!
# `0017_queue_entry_events`

`queue_entry_event`: every change of a queue entry's status — when, to what, who made it and why
(`Queue.saveEntry`). What lets an API client, or the operator, see who queued an entry, when it
started, and who or what cancelled it, rather than only the status it has now. Entries written
before this migration have no history; the API says so with an empty list.
-/

namespace Orchestra.Store.Migrations

def migration_0017_queue_entry_events : Db.Migration.Migration where
  name := "0017_queue_entry_events"
  steps := [
    .createTable "queue_entry_event"
      { columns := .ofList
          [("id", { type := .int, nullable := false, autoIncrement := true }),
           ("entry_id", { type := .text, nullable := false }),
           ("changed_at", { type := .text, nullable := false }),
           ("status", { type := .text, nullable := false }),
           ("actor", { type := .text, nullable := true }),
           ("reason", { type := .text, nullable := true })],
        primaryKey := ["id"] },
    .createIndex "queue_entry_event" { name := "idx_queue_entry_event_entry_id", keys := [{ column := "entry_id" }] }]

end Orchestra.Store.Migrations
