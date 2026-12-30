import Db

/-!
# `0024_resident_schedule_trust`

Adds `resident_schedule.trusted`: whether a schedule's deliveries reach its resident as trusted
inbox items. A schedule the resident makes in a turn that carried an untrusted item — a message
from a sender outside `allow_senders`, a listener event marked untrusted — is not, so what such a
sender asked for does not come back later as the resident's own trusted wake-up. Nullable and left
NULL on existing rows, read as trusted, which is what every schedule written before it was.
-/

namespace Orchestra.Store.Migrations

def migration_0024_resident_schedule_trust : Db.Migration.Migration where
  name := "0024_resident_schedule_trust"
  steps := [
    .addColumn "resident_schedule" "trusted" { type := .bool, nullable := true }]

end Orchestra.Store.Migrations
