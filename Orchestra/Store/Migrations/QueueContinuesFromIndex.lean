import Db

/-!
# `0026_queue_continues_from_index`

An index on `queue_entry.continues_from`. What continues a run is looked up once per run of every
task a resident queued today, each time its page is rebuilt (`Resident.TaskSpend.continuations`),
which is every two seconds while somebody has it open; without one each lookup reads the whole
table.
-/

namespace Orchestra.Store.Migrations

def migration_0026_queue_continues_from_index : Db.Migration.Migration where
  name := "0026_queue_continues_from_index"
  steps := [
    .createIndex "queue_entry"
      { name := "idx_queue_entry_continues_from", keys := [{ column := "continues_from" }] }]

end Orchestra.Store.Migrations
