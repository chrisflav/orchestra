import Db

/-!
# `0023_concert_run_status`

An index on `concert_run (status)`, for how many concerts are running
(`Queue.runningConcertCount`). The overview shows that count, and it is rendered every two seconds
for as long as a dashboard is open; it used to read every concert run there has ever been to count
the running ones. The table only grows — a row per run, kept — and the running ones are a handful.
-/

namespace Orchestra.Store.Migrations

def migration_0023_concert_run_status : Db.Migration.Migration where
  name := "0023_concert_run_status"
  steps := [
    .createIndex "concert_run"
      { name := "idx_concert_run_status", keys := [{ column := "status" }] }]

end Orchestra.Store.Migrations
