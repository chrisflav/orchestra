import Db

/-!
# `0018_queue_entry_notify`

Adds `queue_entry.notify`: whether whoever queued the entry is told when it ends
(`Orchestra.QueueNotify`). Nullable and left NULL on existing rows, which is the default — to tell.
-/

namespace Orchestra.Store.Migrations

def migration_0018_queue_entry_notify : Db.Migration.Migration where
  name := "0018_queue_entry_notify"
  steps := [.addColumn "queue_entry" "notify" { type := .bool, nullable := true }]

end Orchestra.Store.Migrations
