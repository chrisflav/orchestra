import Db

/-!
# `0027_resident_auto_reply`

Adds `resident_inbox.auto_replied`: whether orchestra's automatic reply for a resident paused for
its spent budget was sent, or tried, for the item (`Orchestra.Resident.AutoReply`). Set before the
send, so no crash, replay or second pause sends another. Existing rows were never replied to.

`interactive_session.pause_id` tells one pause of a resident from another on the same day, and a
row of `resident_auto_reply` is the one reply a bot gets in a conversation and a pause: its key is
what makes it one.
-/

namespace Orchestra.Store.Migrations

def migration_0027_resident_auto_reply : Db.Migration.Migration where
  name := "0027_resident_auto_reply"
  steps := [
    .addColumn "resident_inbox" "auto_replied" { type := .bool, nullable := true },
    .addColumn "interactive_session" "pause_id" { type := .text, nullable := true },
    .createTable "resident_auto_reply"
      { columns := .ofList
          [("resident", { type := .text, nullable := false }),
           ("site", { type := .text, nullable := false }),
           ("sender", { type := .int, nullable := false }),
           ("conversation", { type := .text, nullable := false }),
           ("pause", { type := .text, nullable := false })],
        primaryKey := ["resident", "site", "sender", "conversation", "pause"] }]

end Orchestra.Store.Migrations
