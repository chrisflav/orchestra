import Db

/-!
# `0022_record_number_unique`

Makes `record_number` hand out at most one number per record: a unique index on
`(kind, record_id)`. The store allocates with `INSERT … ON CONFLICT DO NOTHING` and then reads the
row back (`Store.recordNumberFor`), so two first writes of the same record that race each other
both get the one number, rather than the later replacing the earlier.

A race before this index could have left a record with more than one row here. The number its
`task` or `queue_entry` row carries is the one it keeps, so that row stays and the others go; a
record with no such row (its number was lost to the race) keeps its smallest.
-/

namespace Orchestra.Store.Migrations

def migration_0022_record_number_unique : Db.Migration.Migration where
  name := "0022_record_number_unique"
  steps := [
    .sql "DELETE FROM record_number r WHERE r.id <> COALESCE( \
            (SELECT t.number FROM task t, record_number k WHERE r.kind = 'task' \
               AND t.id = r.record_id AND k.id = t.number \
               AND k.kind = r.kind AND k.record_id = r.record_id), \
            (SELECT e.number FROM queue_entry e, record_number k WHERE r.kind = 'queue_entry' \
               AND e.id = r.record_id AND k.id = e.number \
               AND k.kind = r.kind AND k.record_id = r.record_id), \
            (SELECT min(k.id) FROM record_number k \
               WHERE k.kind = r.kind AND k.record_id = r.record_id))",
    .createIndex "record_number"
      { name := "idx_record_number_kind_record_id",
        keys := [{ column := "kind" }, { column := "record_id" }], unique := true }]

end Orchestra.Store.Migrations
