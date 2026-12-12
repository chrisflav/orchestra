import Db

/-!
# `0021_record_numbers`

Gives every task and queue entry a short number (`orchestra#1234`, `Orchestra.RecordNumber`):
the `record_number` table, which is the sequence they are drawn from, and a `number` column on
`task` and on `queue_entry`.

The records already there are numbered here, in the order they were created — by `created_at`,
then by id, which inside one second is the order they were minted in — entries and tasks
interleaved, since they share the sequence. Records written afterwards get theirs from the store
on their first write.
-/

namespace Orchestra.Store.Migrations

def migration_0021_record_numbers : Db.Migration.Migration where
  name := "0021_record_numbers"
  steps := [
    .createTable "record_number"
      { columns := .ofList
          [("id", { type := .int, nullable := false, autoIncrement := true }),
           ("record_id", { type := .text, nullable := false }),
           ("kind", { type := .text, nullable := false }),
           ("allocated_at", { type := .text, nullable := false })],
        primaryKey := ["id"] },
    .addColumn "task" "number" { type := .int, nullable := true },
    .addColumn "queue_entry" "number" { type := .int, nullable := true },
    .sql "INSERT INTO record_number (record_id, kind, allocated_at) \
          SELECT id, kind, created_at FROM \
            (SELECT id, 'queue_entry' AS kind, created_at FROM queue_entry \
             UNION ALL SELECT id, 'task' AS kind, created_at FROM task) AS existing \
          ORDER BY created_at, id",
    .sql "UPDATE queue_entry SET number = (SELECT n.id FROM record_number n \
          WHERE n.record_id = queue_entry.id AND n.kind = 'queue_entry')",
    .sql "UPDATE task SET number = (SELECT n.id FROM record_number n \
          WHERE n.record_id = task.id AND n.kind = 'task')",
    .createIndex "task" { name := "idx_task_number", keys := [{ column := "number" }], unique := true },
    .createIndex "queue_entry"
      { name := "idx_queue_entry_number", keys := [{ column := "number" }], unique := true }]

end Orchestra.Store.Migrations
