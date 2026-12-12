/-!
# Record numbers: the short names of tasks and queue entries

Every queue entry and every task has a long id (`uniqueToken`, twenty hex digits) that keys its
row, and, once it has been written, a number: `orchestra#1234`. The numbers come from one
sequence the store keeps (the `record_number` table), shared by entries and tasks, so a number
names exactly one record of either kind, and a later record has a larger number. They are what
people see and type; the long id stays the key every table and file refers to.

This module is the spelling: how a number is written, and which strings a command or an endpoint
reads as one. Allocating them is the store's (`MonadQueueStore.saveQueueEntryRow`,
`MonadTaskStore.saveTaskRow`), and resolving a reference to a record is `Queue.resolveEntry` and
`TaskStore.resolveTask`.
-/

namespace Orchestra.RecordNumber

/-- The prefix a number is written with. -/
def pfx : String := "orchestra#"

/-- A number as people see it: `orchestra#1234`. -/
def format (n : Nat) : String := s!"{pfx}{n}"

/-- How a record is named to people: its number when it has one, otherwise its long id (a record
    not yet written, or one a store without numbers handed back). -/
def label (id : String) (number : Option Nat) : String :=
  match number with
  | some n => format n
  | none   => id

/-- The most digits a number is read with: every eighteen-digit number fits a PostgreSQL `bigint`
    (`< 2^63 ≈ 9.2 * 10^18`), and no number the sequence hands out is longer. -/
def maxDigits : Nat := 18

/-- The number `ref` spells, if it spells one: `orchestra#1234`, `#1234`, or plain `1234`.

    Plain digits are read as a number only when there are fewer than twenty of them: a long id is
    twenty hex digits, and one that happens to be all decimal must still be read as an id. Callers
    try `ref` as a long id first anyway (`Queue.resolveEntry`), so the rule only matters for a
    reference that names nothing either way.

    At most eighteen digits are read as a number, however it is written: the column is a
    PostgreSQL `bigint`, and a longer number could be out of its range, which the lookup would
    report as a database error rather than as a reference that names nothing. -/
def parse? (ref : String) : Option Nat :=
  let s := ref.trimAscii.toString
  let digits? : Option String :=
    if s.startsWith pfx then some (s.drop pfx.length).toString
    else if s.startsWith "#" then some (s.drop 1).toString
    else if s.length < 20 then some s
    else none
  match digits? with
  | some d =>
    if !d.isEmpty && d.length ≤ maxDigits && d.all Char.isDigit then d.toNat? else none
  | none   => none

end Orchestra.RecordNumber
