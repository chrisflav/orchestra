import Db

/-!
# `0019_queue_notify_cursor`

Adds `queue_notify_cursor`: where a sweep for completion notices (`Orchestra.QueueNotify.sweep`)
has got to in `queue_entry_event`, by name. Kept in the database so a daemon restart, however long
the daemon was down, neither loses a completion nor delivers one twice.
-/

namespace Orchestra.Store.Migrations

def migration_0019_queue_notify_cursor : Db.Migration.Migration where
  name := "0019_queue_notify_cursor"
  steps := [
    .createTable "queue_notify_cursor"
      { columns := .ofList
          [("name", { type := .text, nullable := false }),
           ("cursor", { type := .int, nullable := false })],
        primaryKey := ["name"] }]

end Orchestra.Store.Migrations
