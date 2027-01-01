import Db

/-!
# `0026_resident_auto_reply`

Adds `resident_inbox.auto_replied`: whether orchestra's automatic reply for a resident paused for
its spent budget was sent, or tried, for the item (`Orchestra.Resident.AutoReply`). Set before the
send, so no crash, replay or second pause sends another. Existing rows were never replied to.
-/

namespace Orchestra.Store.Migrations

def migration_0026_resident_auto_reply : Db.Migration.Migration where
  name := "0026_resident_auto_reply"
  steps := [
    .addColumn "resident_inbox" "auto_replied" { type := .bool, nullable := true }]

end Orchestra.Store.Migrations
