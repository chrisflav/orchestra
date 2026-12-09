import Db

/-!
# `0015_queue_not_before`

Adds `queue_entry.not_before` and `queue_entry.put_backs`: when an entry put back to `pending`
because its node is away may be claimed again (epoch seconds), and how many times in a row it has
been, which makes each wait longer than the last (`Queue.putBackDelaySeconds`). Both nullable and
left NULL on existing rows, which is what every row written before them meant: claimable at once,
never put back.

Columns on `queue_entry` rather than a table of their own: they are read with the pending entries
the daemon already loads to claim from (`Queue.pendingCandidates`), and they belong to one attempt —
a retry is a new entry and starts with neither.
-/

namespace Orchestra.Store.Migrations

def migration_0015_queue_not_before : Db.Migration.Migration where
  name := "0015_queue_not_before"
  steps := [
    .addColumn "queue_entry" "not_before" { type := .int, nullable := true },
    .addColumn "queue_entry" "put_backs" { type := .int, nullable := true }]

end Orchestra.Store.Migrations
