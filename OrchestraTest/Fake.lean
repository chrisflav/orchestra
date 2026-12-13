import Orchestra.Effects

/-!
# A fake world for code written against the capability classes

`Fake.M` is a pure monad — `EStateM` over a `Fake.World` — with an instance of every class in
`Orchestra.Effects`. A function generic in its monad runs here exactly as it runs in `IO`, except
that the clock is a field, the store is two arrays, the probe answers from a script and records
what it was sent, a wait moves the clock on, GitHub records the pull requests, merges, labels and
comments it was asked for instead of making them, the queue is three arrays and a list, the task
records, run states, listener states, sessions and a resident's tables are arrays too, the
configuration files and the zones besides UTC are lists, ids are counted, and a logged line is kept
rather than printed. Nothing here touches the
network, the database or the real time, so a test built on it needs no `withTempData`, cannot
flake on timing, and can reach states (a 429 with a given `retry-after`, a clock five minutes on,
a history write that fails) the `IO` instances give no handle on. See `docs/effects.md`.

`EStateM` rather than `StateT` over `Except`: a thrown error keeps the state it was thrown in, as a
write made in `IO` before a later failure stays made. A caught failure therefore still shows
in `log` and `probeCalls`.

The fake is deliberately dumb. It implements what the class documents and nothing it does not,
so a test that passes here and fails against PostgreSQL points at a gap in the class's contract,
which is the thing to fix.
-/

open Lean (Json)

namespace Orchestra.Fake

/-- What the fake probe answers to the next request. -/
inductive ProbeAnswer where
  /-- A response arrived, with this status, these headers and this body. -/
  | respond (status : Nat) (headers : Array (String × String) := #[]) (body : String := "")
  /-- No response arrived: the request throws, as `curl` failing to connect does. -/
  | fail (message : String)

/-- One request the fake probe was sent. -/
structure ProbeCall where
  url : String
  token : String
  body : String
  extraHeaders : Array String

/-- Which credential a fake GitHub request was made with. -/
inductive Credential where
  /-- The PAT (`MonadGitHubPat`). -/
  | pat
  /-- A token of this App installation (`MonadGitHubApp`). -/
  | installation (id : Nat)
deriving BEq, Repr

/-- One pull request the fake GitHub was asked to open. -/
structure PullRequest where
  repo : Repository
  head : String
  base : String
  title : String
  body : String
  labels : List String
  credential : Credential
deriving BEq, Repr

/-- One merge the fake GitHub was asked to perform. -/
structure Merge where
  repo : Repository
  number : Nat
  method : GitHub.MergeMethod
  deleteBranch : Bool
deriving BEq, Repr

/-- One comment or review the fake GitHub was asked to post, all with the PAT. -/
inductive Comment where
  | issue (repo : Repository) (number : Nat) (body : String)
  | review (repo : Repository) (number : Nat) (body : String)
      (inline : List (String × Nat × String × String))
  | reply (repo : Repository) (number commentId : Nat) (body : String)
  | inline (repo : Repository) (number : Nat) (body path : String) (line : Nat) (side : String)
deriving BEq, Repr

/-- One repository the fake GitHub was asked to create. -/
structure CreatedRepo where
  org : String
  name : String
  description : String
  isPrivate : Bool
  autoInit : Bool
deriving BEq, Repr

/-- One request the fake kleis was sent. -/
inductive KleisCall where
  /-- A POST to `path` with the issuer credential (`kleisPost`). -/
  | post (path : String) (body : Json)
  /-- A GET of `path` as the bearer of `token` (`kleisGet`). -/
  | get (path token : String)
deriving BEq

/-- Everything the effects can see or change. -/
structure World where
  /-- The wall clock, in epoch seconds. -/
  epoch : Int := 0
  /-- How many times `epochNanos` has been read; added to it so successive reads are distinct
      even when `epoch` has not moved, as successive reads of a real nanosecond clock are. -/
  nanoReads : Nat := 0
  /-- Every line logged, oldest first. -/
  log : Array String := #[]
  /-- The `usage_source` table. -/
  usageSources : Array Store.UsageSourceRow := #[]
  /-- The `usage_window` table, in id order. -/
  usageWindows : Array Store.UsageWindowRow := #[]
  /-- The id the next inserted `usage_window` row takes. -/
  nextWindowId : Int := 1
  /-- When set, every `usage_window` write fails with this message and changes nothing. -/
  failWindowWrites : Option String := none
  /-- The probe's answers, consumed one per request. A request with none left throws. -/
  probeAnswers : List ProbeAnswer := []
  /-- Every probe request made, oldest first. -/
  probeCalls : Array ProbeCall := #[]
  /-- Whether a PAT is configured. The fake GitHub acts on its behalf either way, as `gh`
      would act on an empty token's; asking first is the caller's job. -/
  hasPat : Bool := true
  /-- When set, every GitHub request, PAT or App, fails with this message and records nothing. -/
  gitHubFailure : Option String := none
  /-- Every pull request opened, oldest first. One opened is number `prsOpened.size` (from 1). -/
  prsOpened : Array PullRequest := #[]
  /-- `gh pr view`'s JSON for a pull request number. Viewing one not listed throws, as `gh` does. -/
  prViews : List (Nat × String) := []
  /-- Every merge requested, oldest first. -/
  merges : Array Merge := #[]
  /-- The labels the repository defines. Opening a pull request with labels adds the missing
      ones, as `GitHub.ensureLabels` does. The fake has one repository's worth of labels. -/
  repoLabels : List String := []
  /-- The labels on each issue or pull request, by number. -/
  issueLabels : List (Nat × List String) := []
  /-- The GraphQL response `prReviewThreads` answers with. -/
  reviewThreads : Json := Json.null
  /-- The pull request each review comment id belongs to. Asking about another id throws. -/
  reviewCommentPrs : List (Nat × Nat) := []
  /-- Every comment and review posted, oldest first. -/
  comments : Array Comment := #[]
  /-- The installation of every token minted, oldest first; one per `installationToken`. -/
  tokensMinted : Array Nat := #[]
  /-- Every repository created, oldest first. -/
  reposCreated : Array CreatedRepo := #[]
  /-- The `queue_entry` table, in insertion order. -/
  queueEntries : Array Store.QueueEntryRow := #[]
  /-- The `queue_entry_event` table, in id order. -/
  queueEvents : Array Store.QueueEntryEventRow := #[]
  /-- The `concert_run` table, in insertion order. -/
  concertRuns : Array Store.ConcertRunRow := #[]
  /-- The list of interrupted entries; `none` when there is no list. -/
  interrupted : Option (Array String) := none
  /-- When set, every write of the interrupted list fails with this message and changes nothing. -/
  failInterruptedWrites : Option String := none
  /-- The last number the `record_number` sequence handed out; 0 before the first. -/
  recordNumbers : Nat := 0
  /-- The `record_number` table: the number handed out to each `(kind, record_id)`, at most one
      each, as its unique index makes it. -/
  recordNumberRows : Array (String × String × Int) := #[]
  /-- The `task` table, in insertion order. -/
  tasks : Array Store.TaskRow := #[]
  /-- The `series` table, in insertion order. -/
  series : Array Store.SeriesRow := #[]
  /-- The `task_run_state` table, in insertion order. -/
  runStates : Array Store.TaskRunStateRow := #[]
  /-- The `listener_state` table, in insertion order. -/
  listenerStates : Array Store.ListenerStateRow := #[]
  /-- How many of the next `listener_state` writes fail; a failed write changes nothing. -/
  failListenerWrites : Nat := 0
  /-- What a listener's GitHub reads answer, by endpoint. An endpoint not listed answers `none`,
      as a failed `gh api` does; so does every read while `gitHubFailure` is set. -/
  gitHubPages : List (String × Json) := []
  /-- Every GitHub read made, oldest first: the repository whose PAT it was made with, and the
      endpoint. -/
  gitHubGets : Array (Repository × String) := #[]
  /-- Every 🚀 reaction made, oldest first: repository, comment id, and whether inline. -/
  reactions : Array (Repository × Nat × Bool) := #[]
  /-- When set, every reaction fails with this message and records nothing; reads still answer. -/
  reactionFailure : Option String := none
  /-- Whether the App can push to a repository. One not listed cannot (`some false`); every one
      answers `none`, could not tell, while `gitHubFailure` is set. -/
  pushAccess : List (Repository × Option Bool) := []
  /-- Every repository the App was asked whether it can push to, oldest first. -/
  pushProbes : Array Repository := #[]
  /-- Every fork asked for, oldest first: the repository and the organisation. A fork is
      `org/{name}`. -/
  forksMade : Array (Repository × String) := #[]
  /-- When set, every fork fails with this message and records nothing. -/
  forkFailure : Option String := none
  /-- The process's memory of fork resolutions (`rememberFork`), oldest first. -/
  knownForks : Array (Repository × Repository) := #[]
  /-- How many ids have been minted; the next is `id-{100001 + idsMinted}`. -/
  idsMinted : Nat := 0
  /-- kleis's answers, consumed one per request, POST or GET. A request with none left throws,
      as one kleis never answered does. -/
  kleisAnswers : List ProbeAnswer := []
  /-- Every request kleis was sent, oldest first. -/
  kleisCalls : Array KleisCall := #[]
  /-- The grants and TTL of the kleis being talked to (`kleisTerms`). -/
  kleisTerms : KleisTerms := { grants := ["orchestra-github"], ttl := "12h" }
  /-- The identity records, by name: `identity.json`'s text, before its `{{key}}` references are
      replaced, and the `AGENTS.md`, if there is one. Listed in this order. -/
  identities : List (String × String × Option String) := []
  /-- The API client files, by name, as text. Listed in this order. -/
  clients : List (String × String) := []
  /-- The App's installations, by the account they are on. -/
  installations : List (String × Nat) := []
  /-- Every installation looked up for a task's token, oldest first. -/
  installationLookups : Array InstallationLookup := #[]
  /-- `secrets.json`'s pairs. -/
  secrets : List (String × String) := []
  /-- Every wait, in milliseconds, oldest first. A wait moves `epoch` on by its whole seconds. -/
  slept : Array Nat := #[]
  /-- Every memory directory asked for, oldest first. -/
  memoryDirs : Array MemoryDir := #[]
  /-- Every CA bundle asked of kleis, oldest first: the setup's CA it was asked with, if any. -/
  kleisBundles : Array (Option String) := #[]
  /-- When set, every CA bundle fails with this message and records nothing. -/
  bundleFailure : Option String := none
  /-- The configuration files `loadConfigAt` reads, by path, and `loadDefaultConfig` reads as
      `config.json`. Reading one not listed throws, as reading a missing file does. -/
  configFiles : List (String × AppConfig) := []
  /-- The `interactive_session` table, in insertion order. -/
  sessions : Array Store.InteractiveSessionRow := #[]
  /-- The `interactive_event` table, in insertion order. -/
  sessionEvents : Array Store.InteractiveEventRow := #[]
  /-- The `session_token` table, in insertion order. -/
  sessionTokens : Array Store.SessionTokenRow := #[]
  /-- The `resident_inbox` table, in insertion order. -/
  inbox : Array Store.ResidentInboxRow := #[]
  /-- The `resident_spend` table, in insertion order. -/
  spend : Array Store.ResidentSpendRow := #[]
  /-- The `resident_runtime` table, in insertion order. -/
  residentRuntimes : Array Store.ResidentRuntimeRow := #[]
  /-- The `resident_schedule` table, in insertion order. -/
  schedules : Array Store.ResidentScheduleRow := #[]
  /-- The `resident_watch` table, in insertion order. -/
  watches : Array Store.ResidentWatchRow := #[]
  /-- How many ids each of `resident_inbox`, `resident_schedule` and `resident_watch` has handed
      out; the next row takes one more, as a sequence does, whatever was deleted since. -/
  residentIds : Nat × Nat × Nat := (0, 0, 0)
  /-- Whether a schedule added is stored but cannot be read back (`ScheduleAdd.unreadable`). -/
  scheduleReadBackFails : Bool := false
  /-- The zones `zoneNamed` knows besides UTC, by name. -/
  zones : List TimeZone.Zone := []
  /-- The queue daemon's answers, consumed one per request: the line it answers with, or why
      there is none. A request with none left is answered as by a socket nothing listens on. -/
  daemonAnswers : List (Except String String) := []
  /-- Every request handed to the queue daemon, oldest first. -/
  daemonRequests : Array Json := #[]
  /-- Entries the queue daemon claims while it handles the next request, before it answers: a
      claim that took the daemon's lock first. Each is `running` in the queue store by the time the
      answer comes. -/
  daemonClaims : List String := []

/-- The fake monad. -/
abbrev M := EStateM IO.Error World

/-- Run `x` in `w`: its result, or the error it ended on, and the world it left. -/
def run (x : M α) (w : World) : Except IO.Error α × World :=
  match x.run w with
  | .ok a w'    => (.ok a, w')
  | .error e w' => (.error e, w')

/-- Move the clock on by `secs` seconds. -/
def advance (secs : Int) : M Unit :=
  modify fun w => { w with epoch := w.epoch + secs }

instance : MonadClock M where
  epochSecs  := return (← get).epoch
  epochNanos := modifyGet fun w =>
    (w.epoch * 1000000000 + w.nanoReads, { w with nanoReads := w.nanoReads + 1 })
  sleepMs ms := modify fun w =>
    { w with slept := w.slept.push ms, epoch := w.epoch + Int.ofNat (ms / 1000) }

instance : MonadLogger M where
  logLine line := modify fun w => { w with log := w.log.push line }

instance : MonadUsageProbe M where
  postProbe url token body extraHeaders := do
    modify fun w => { w with probeCalls := w.probeCalls.push { url, token, body, extraHeaders } }
    match (← get).probeAnswers with
    | [] => throw (IO.userError s!"fake probe: no answer scripted for {url}")
    | a :: rest =>
      modify fun w => { w with probeAnswers := rest }
      match a with
      | .respond status headers body => return (status, headers, body)
      | .fail msg                    => throw (IO.userError msg)

private def gitHubRequest : M Unit := do
  if let some msg := (← get).gitHubFailure then throw (IO.userError msg)

/-- The labels of `number` in `w`. -/
def labelsOf (w : World) (number : Nat) : List String :=
  (w.issueLabels.lookup number).getD []

private def setLabels (number : Nat) (labels : List String) : M Unit :=
  modify fun w =>
    { w with issueLabels := (number, labels) :: w.issueLabels.filter (·.1 != number) }

private def openPr (pr : PullRequest) : M String := do
  gitHubRequest
  modify fun w => { w with
    prsOpened := w.prsOpened.push pr
    repoLabels := w.repoLabels ++ pr.labels.filter (!w.repoLabels.contains ·) }
  return s!"https://github.com/{pr.repo}/pull/{(← get).prsOpened.size}"

private def post (c : Comment) : M String := do
  gitHubRequest
  modify fun w => { w with comments := w.comments.push c }
  return s!"\{\"id\":{(← get).comments.size}}"

instance : MonadGitHubPat M where
  hasPat := return (← get).hasPat
  openPullRequest repo head base title body labels :=
    openPr { repo, head, base, title, body, labels, credential := .pat }
  pullRequestMergeState repo number := do
    gitHubRequest
    match (← get).prViews.lookup number with
    | some view => return view
    | none => throw (IO.userError s!"fake gh: no pull request {repo}#{number}")
  requestMerge repo number method deleteBranch := do
    gitHubRequest
    modify fun w => { w with merges := w.merges.push { repo, number, method, deleteBranch } }
    return s!"merged {repo}#{number}"
  repoLabels _ := do gitHubRequest; return (← get).repoLabels
  issueLabels _ number := do gitHubRequest; return labelsOf (← get) number
  addIssueLabels _ number labels := do
    unless labels.isEmpty do
      gitHubRequest
      setLabels number (labelsOf (← get) number ++ labels)
  removeIssueLabel _ number label := do
    gitHubRequest
    setLabels number ((labelsOf (← get) number).filter (· != label))
  prReviewThreads _ _ := do gitHubRequest; return (← get).reviewThreads
  postIssueComment repo number body := post (.issue repo number body)
  postPrReview repo number body inline :=
    post (.review repo number body (inline.toList.map fun c => (c.path, c.line, c.body, c.side)))
  reviewCommentPr repo commentId := do
    gitHubRequest
    match (← get).reviewCommentPrs.lookup commentId with
    | some pr => return pr
    | none => throw (IO.userError s!"fake gh: no review comment {commentId} on {repo}")
  replyToReviewComment repo number commentId body := post (.reply repo number commentId body)
  postReviewComment repo number body path line side :=
    post (.inline repo number body path line side)

instance : MonadGitHubApp M where
  installationToken installationId := do
    gitHubRequest
    modify fun w => { w with tokensMinted := w.tokensMinted.push installationId }
    return s!"ghs-fake-{installationId}-{(← get).tokensMinted.size}"
  openPullRequestAsApp installationId repo head base title body labels := do
    gitHubRequest
    modify fun w => { w with tokensMinted := w.tokensMinted.push installationId }
    openPr { repo, head, base, title, body, labels, credential := .installation installationId }
  createRepository org name description isPrivate autoInit := do
    gitHubRequest
    modify fun w => { w with
      reposCreated := w.reposCreated.push { org, name, description, isPrivate, autoInit } }
    return ({ owner := org, name }, .ok s!"ghs-push-{name}")
  canPush target := do
    modify fun w => { w with pushProbes := w.pushProbes.push target }
    let w ← get
    if w.gitHubFailure.isSome then return none
    return (w.pushAccess.lookup target).getD (some false)
  forkInto target org := do
    gitHubRequest
    if let some msg := (← get).forkFailure then throw (IO.userError msg)
    modify fun w => { w with forksMade := w.forksMade.push (target, org) }
    return { owner := org, name := target.name }
  rememberedFork target := return (← get).knownForks.find? (·.1 == target) |>.map (·.2)
  rememberFork target fork := modify fun w => { w with knownForks := w.knownForks.push (target, fork) }
  installationFor lookup := do
    gitHubRequest
    modify fun w => { w with installationLookups := w.installationLookups.push lookup }
    let w ← get
    let installationId ← match lookup with
      | .configured id => pure (some id)
      | .owner login => pure (w.installations.lookup login)
      | .organisation org =>
        match w.installations.lookup org with
        | some id => pure (some id)
        | none => throw (IO.userError s!"no installation found for owner '{org}'")
      | .noLookup => pure none
    match installationId with
    | none => return none
    | some id =>
      modify fun w => { w with tokensMinted := w.tokensMinted.push id }
      return some (id, s!"ghs-fake-{id}-{(← get).tokensMinted.size}")

private def configFile (path : String) : M AppConfig := do
  match (← get).configFiles.lookup path with
  | some c => return c
  | none => throw (IO.userError s!"no such file: {path}")

instance : MonadConfig M where
  loadConfigAt path := configFile path.toString
  loadDefaultConfig := configFile "config.json"

instance : MonadIdGen M where
  freshId := modifyGet fun w => (s!"id-{100001 + w.idsMinted}", { w with idsMinted := w.idsMinted + 1 })

private def windowId (r : Store.UsageWindowRow) : Int := r.id

private def ofSource (backend label : String) (r : Store.UsageWindowRow) : Bool :=
  r.backend == backend && r.label == label

/-- Append `rows` to the window table, numbering them from `nextWindowId`. -/
private def insertWindows (rows : Array Store.UsageWindowRow) : M Unit :=
  modify fun w => Id.run do
    let mut w := w
    for r in rows do
      w := { w with usageWindows := w.usageWindows.push { r with id := w.nextWindowId }
                    nextWindowId := w.nextWindowId + 1 }
    return w

private def failIfAsked : M Unit := do
  if let some msg := (← get).failWindowWrites then throw (IO.userError msg)

instance : MonadUsageStore M where
  usageSourceRow backend label :=
    return (← get).usageSources.find? fun r => r.backend == backend && r.label == label
  saveUsageSourceRow row := modify fun w =>
    let others := w.usageSources.filter fun r => !(r.backend == row.backend && r.label == row.label)
    { w with usageSources := others.push row }
  usageWindowRows backend label :=
    return (← get).usageWindows.filter (ofSource backend label)
  writeUsageWindowRows drop change add := do
    failIfAsked
    modify fun w =>
      let kept := w.usageWindows.filter fun r => !drop.contains (windowId r)
      let updated := kept.map fun r =>
        match change.find? (windowId · == windowId r) with
        | none   => r
        | some c => { r with reset_epoch := c.reset_epoch, last_epoch := c.last_epoch
                             peak_percent := c.peak_percent, last_percent := c.last_percent
                             samples := c.samples }
      { w with usageWindows := updated }
    insertWindows add
  replaceUsageWindowRows backend label rows := do
    failIfAsked
    modify fun w => { w with usageWindows := w.usageWindows.filter (!ofSource backend label ·) }
    insertWindows rows

/-! ### The queue store -/

/-- Whether `q` selects `r`, as its statement's `WHERE` clause does. -/
def _root_.Orchestra.QueueEntryQuery.selects : QueueEntryQuery → Store.QueueEntryRow → Bool
  | .all, _ => true
  | .byId i, r => r.id == i
  | .status s _, r => r.status == s
  | .statusEither a b, r => r.status == a || r.status == b
  | .task t, r => r.task_id == some t
  | .idOrTask i, r => r.id == i || r.task_id == some i
  | .spawnedBy t, r => r.spawned_by == some t
  | .external c x, r => r.api_client == some c && r.external_id == some x
  | .continuing t, r => r.continues_from == some t
  | .clientStatusEither c a b, r => r.api_client == some c && (r.status == a || r.status == b)
  | .concert c, r => r.concert_id == some c
  | .since bound s?, r => decide (bound ≤ r.created_at) && s?.all (r.status == ·)
  | .byNumber n, r => r.number == some (Int.ofNat n)

/-- Newest first: `created_at`, then `id`, descending. Every query answers in this order, which
    is also one of the orders a query "in no particular order" may answer in. -/
private def newestFirst (key : ρ → String × String) (rows : Array ρ) : Array ρ :=
  rows.qsort fun a b =>
    let (ca, ia) := key a
    let (cb, ib) := key b
    cb < ca || (ca == cb && ib < ia)

private def entriesSelected (q : QueueEntryQuery) (w : World) : Array Store.QueueEntryRow :=
  newestFirst (fun r => (r.created_at, r.id)) (w.queueEntries.filter q.selects)

private def runsNewestFirst (rows : Array Store.ConcertRunRow) : Array Store.ConcertRunRow :=
  newestFirst (fun r => (r.started_at, r.id)) rows

/-- The row a write stores, numbered as the store numbers it (`Store.recordNumberFor`): the number
    on record, else the one the row carries, else the one `recordNumberRows` has for `recordId` as
    a `kind`, handing out the next of `recordNumbers` when it has none. The real store's upsert
    keeps a number already on the row (`Store.saveKeepingNumber`); here the row is read and written
    in one step, so the number on record is that number. -/
private def numbered (w : World) (kind recordId : String) (recorded carried : Option Int)
    (withNumber : Option Int → ρ) : ρ × World :=
  match recorded <|> carried with
  | some n => (withNumber (some n), w)
  | none =>
    match w.recordNumberRows.find? fun (k, i, _) => k == kind && i == recordId with
    | some (_, _, n) => (withNumber (some n), w)
    | none =>
      let n := w.recordNumbers + 1
      (withNumber (some (Int.ofNat n)),
       { w with recordNumbers := n
                recordNumberRows := w.recordNumberRows.push (kind, recordId, Int.ofNat n) })

private def failInterruptedIfAsked : M Unit := do
  if let some msg := (← get).failInterruptedWrites then throw (IO.userError msg)

instance : MonadQueueStore M where
  queueEntryRows q := return entriesSelected q (← get)
  countQueueEntries qs := do
    let w ← get
    return qs.map fun q => (entriesSelected q w).size
  queueEntryPage q skip take := do
    let all := entriesSelected q (← get)
    return (all.extract skip (skip + take), all.size)
  queueEntryEventRows entryId := return (← get).queueEvents.filter (·.entry_id == entryId)
  concertRunRowsWithId id := return (← get).concertRuns.filter (·.id == id)
  concertRunRows := return runsNewestFirst (← get).concertRuns
  concertRunPage bound skip take := do
    let all := runsNewestFirst ((← get).concertRuns.filter fun r => decide (bound ≤ r.started_at))
    return (all.extract skip (skip + take), all.size)
  interruptedEntryIds := return (← get).interrupted.getD #[]
  queueEventRowsAfter after limit := do
    let rows := (← get).queueEvents.filter fun r => decide (r.id.toNat > after)
    return (rows.qsort (·.id.toNat < ·.id.toNat)).extract 0 limit
  latestQueueEventRows n := do
    return ((← get).queueEvents.qsort (·.id.toNat > ·.id.toNat)).extract 0 n
  saveQueueEntryRow row change := modify fun w =>
    let prev := w.queueEntries.find? (·.id == row.id)
    let (row, w) := numbered w "queue_entry" row.id (prev.bind (·.number)) row.number
      fun number => { row with number }
    let entries := match w.queueEntries.findIdx? (·.id == row.id) with
      | some i => w.queueEntries.set! i row
      | none   => w.queueEntries.push row
    let events := match change (prev.map (·.status)) with
      | none => w.queueEvents
      | some t => w.queueEvents.push
          { id := (w.queueEvents.size + 1 : Int), entry_id := row.id
            changed_at := Time.secsToIso8601 w.epoch, status := row.status
            actor := t.actor, reason := t.reason }
    { w with queueEntries := entries, queueEvents := events }
  saveConcertRunRow row := modify fun w =>
    match w.concertRuns.findIdx? (·.id == row.id) with
    | some i => { w with concertRuns := w.concertRuns.set! i row }
    | none   => { w with concertRuns := w.concertRuns.push row }
  appendInterruptedEntryIds ids := do
    failInterruptedIfAsked
    modify fun w => { w with interrupted := some (w.interrupted.getD #[] ++ ids) }
  writeInterruptedEntryIds ids := do
    failInterruptedIfAsked
    modify fun w => { w with interrupted := some ids }
  clearInterruptedEntryIds := modify fun w => { w with interrupted := none }

/-! ### The task records, run states and listener states -/

/-- Insert `row`, or replace the one `key` says is the same. -/
private def upsert [BEq κ] (key : ρ → κ) (rows : Array ρ) (row : ρ) : Array ρ :=
  match rows.findIdx? (key · == key row) with
  | some i => rows.set! i row
  | none   => rows.push row

/-- Whether `q` selects `r`, as its statement's `WHERE` clause does. -/
def _root_.Orchestra.TaskQuery.selects : TaskQuery → Store.TaskRow → Bool
  | .all, _ => true
  | .byId i, r => r.id == i
  | .series n, r => r.series == some n
  | .byNumber n, r => r.number == some (Int.ofNat n)

private def tasksNewestFirst (rows : Array Store.TaskRow) : Array Store.TaskRow :=
  newestFirst (fun r => (r.created_at, r.id)) rows

instance : MonadTaskStore M where
  taskRows q := return tasksNewestFirst ((← get).tasks.filter q.selects)
  recentTaskRows n := return (tasksNewestFirst (← get).tasks).extract 0 n
  countTaskRows := return (← get).tasks.size
  taskPage bound skip take := do
    let all := tasksNewestFirst ((← get).tasks.filter fun r => decide (bound ≤ r.created_at))
    return (all.extract skip (skip + take), all.size)
  seriesRowsNamed name := return (← get).series.filter (·.name == name)
  seriesRows := return (← get).series.qsort (·.name < ·.name)
  saveTaskRow row := modify fun w =>
    let (row, w) := numbered w "task" row.id ((w.tasks.find? (·.id == row.id)).bind (·.number))
      row.number
      fun number => { row with number }
    { w with tasks := upsert (·.id) w.tasks row }
  saveSeriesRow row := modify fun w => { w with series := upsert (·.name) w.series row }

instance : MonadRunStateStore M where
  saveRunStateRow taskId phase attempt state := modify fun w =>
    let row : Store.TaskRunStateRow :=
      { task_id := taskId, updated_at := Time.secsToIso8601 w.epoch, phase
        attempt := attempt, state }
    { w with runStates := upsert (·.task_id) w.runStates row }
  runStateRows taskId := return (← get).runStates.filter (·.task_id == taskId)
  deleteRunStateRow taskId := modify fun w =>
    { w with runStates := w.runStates.filter (·.task_id != taskId) }
  allRunStateRows := return (← get).runStates

private def failListenerIfAsked : M Unit := do
  let n := (← get).failListenerWrites
  if n > 0 then
    modify fun w => { w with failListenerWrites := n - 1 }
    throw (IO.userError "fake store: listener_state write failed")

instance : MonadListenerStore M where
  listenerStateRows name := return (← get).listenerStates.filter (·.name == name)
  saveListenerStateRow row := do
    failListenerIfAsked
    modify fun w => { w with listenerStates := upsert (·.name) w.listenerStates row }
  modifyListenerStateRow name f := do
    failListenerIfAsked
    let prev := (← get).listenerStates.find? (·.name == name)
    modify fun w => { w with listenerStates := upsert (·.name) w.listenerStates (f prev) }
    return prev
  deleteListenerStateRow name := modify fun w =>
    { w with listenerStates := w.listenerStates.filter (·.name != name) }

/-! ### Interactive sessions -/

private def sessionsNewestFirst (rows : Array Store.InteractiveSessionRow) :
    Array Store.InteractiveSessionRow :=
  newestFirst (fun r => (r.created_at, r.id)) rows

/-- Whether `q` selects `r`, as its statement's `WHERE` clause does. -/
def _root_.Orchestra.SessionQuery.selects : SessionQuery → Store.InteractiveSessionRow → Bool
  | .byId i, r => r.id == i
  | .resident n, r => r.resident == some n
  | .residents, r => r.resident.isSome
  | .all, _ => true

private def eventSeq (r : Store.InteractiveEventRow) : Int := r.seq

instance : MonadInteractiveStore M where
  sessionRows q := do
    let rows := (← get).sessions.filter q.selects
    return match q with
      | .residents => rows.qsort (·.resident.getD "" < ·.resident.getD "")
      | _ => sessionsNewestFirst rows
  sessionPage bound skip take := do
    let all := sessionsNewestFirst ((← get).sessions.filter fun r => decide (bound ≤ r.created_at))
    return (all.extract skip (skip + take), all.size)
  saveSessionRow row := modify fun w => { w with sessions := upsert (·.id) w.sessions row }
  saveEventRow row := modify fun w =>
    { w with sessionEvents := upsert (fun r => (r.session_id, eventSeq r)) w.sessionEvents row }
  eventRows id afterSeq atMost := do
    let all := ((← get).sessionEvents.filter fun r => r.session_id == id && eventSeq r > afterSeq)
      |>.qsort (eventSeq · < eventSeq ·)
    return (all.extract 0 atMost, all.size)
  saveSessionTokenRow sessionId revocationId := modify fun w =>
    { w with sessionTokens := upsert (·.revocation_id) w.sessionTokens
               { revocation_id := revocationId, session_id := sessionId
                 recorded_at := Time.secsToIso8601 w.epoch } }
  deleteSessionTokenRow revocationId := modify fun w =>
    { w with sessionTokens := w.sessionTokens.filter (·.revocation_id != revocationId) }
  sessionTokenRows := return (← get).sessionTokens

/-! ### A resident's data -/

private def inboxId (r : Store.ResidentInboxRow) : Int := r.id
private def scheduleId (r : Store.ResidentScheduleRow) : Int := r.id
private def watchId (r : Store.ResidentWatchRow) : Int := r.id

/-- Whether `q` selects `r`, as its statement's `WHERE` clause does. -/
def _root_.Orchestra.InboxQuery.selects : InboxQuery → Store.ResidentInboxRow → Bool
  | .ready resident, r => r.resident == resident && !r.confirmed
  | .byId i, r => inboxId r == Int.ofNat i

/-- Whether `q` selects `r`, as its statement's `WHERE` clause does. -/
def _root_.Orchestra.ScheduleQuery.selects : ScheduleQuery → Store.ResidentScheduleRow → Bool
  | .resident name, r => r.resident == name
  | .enabled, r => r.enabled
  | .disabled, r => !r.enabled

instance : MonadResidentStore M where
  insertInboxRow resident source eventId trusted payload := do
    let w ← get
    let sameKey (r : Store.ResidentInboxRow) :=
      r.resident == resident && r.source == source && r.event_id == eventId
    if w.inbox.any sameKey then return none
    let (n, s, k) := w.residentIds
    set { w with
      residentIds := (n + 1, s, k)
      inbox := w.inbox.push
        { id := (Int.ofNat (n + 1) : Int), resident, source, event_id := eventId, trusted
          received_at := Time.secsToIso8601 w.epoch, payload, sent_in := none, sent_seq := none
          confirmed := false } }
    return some (n + 1)
  inboxRows q := return ((← get).inbox.filter q.selects).qsort (inboxId · < inboxId ·)
  recentInboxRows resident atMost := do
    let all := ((← get).inbox.filter (·.resident == resident)).qsort (inboxId · > inboxId ·)
    return (all.extract 0 atMost, all.size)
  markInboxRowsSent ids turn seq := modify fun w =>
    { w with inbox := w.inbox.map fun r =>
        if ids.any (Int.ofNat · == inboxId r) then
          { r with sent_in := some (Int.ofNat turn), sent_seq := some (Int.ofNat seq) }
        else r }
  confirmInboxRows resident turn := modifyGet fun w =>
    let hit (r : Store.ResidentInboxRow) :=
      r.resident == resident && r.sent_in == some (Int.ofNat turn) && !r.confirmed
    ((w.inbox.filter hit).size,
     { w with inbox := w.inbox.map fun r => if hit r then { r with confirmed := true } else r })
  deleteInboxRows resident := modifyGet fun w =>
    ((w.inbox.filter (·.resident == resident)).size,
     { w with inbox := w.inbox.filter (·.resident != resident) })
  spendRows resident day :=
    return (← get).spend.filter fun r => r.resident == resident && r.day == day
  addSpendRow resident day usd := modify fun w =>
    let before := (w.spend.find? fun r => r.resident == resident && r.day == day).map (·.usd)
      |>.getD 0.0
    { w with spend := upsert (fun r => (r.resident, r.day)) w.spend
               { resident, day, usd := Store.floatColumn (before + usd) } }
  runtimeRows resident := return (← get).residentRuntimes.filter (·.resident == resident)
  saveRuntimeRow row := modify fun w =>
    { w with residentRuntimes := upsert (·.resident) w.residentRuntimes row }
  scheduleRows q := return ((← get).schedules.filter q.selects).qsort (scheduleId · < scheduleId ·)
  addScheduleRow row limit := do
    let w ← get
    let on := (w.schedules.filter fun r => r.resident == row.resident && r.enabled).size
    if on ≥ limit then return .full on
    let (n, s, k) := w.residentIds
    let row := { row with id := (Int.ofNat (s + 1) : Int), created_at := Time.secsToIso8601 w.epoch }
    set { w with residentIds := (n, s + 1, k), schedules := w.schedules.push row }
    return if w.scheduleReadBackFails then .unreadable else .added row
  deleteScheduleRow resident id := modifyGet fun w =>
    let hit (r : Store.ResidentScheduleRow) := r.resident == resident && scheduleId r == Int.ofNat id
    ((w.schedules.filter hit).size, { w with schedules := w.schedules.filter (!hit ·) })
  recordScheduleFire id due next enabled fired := modify fun w =>
    { w with schedules := w.schedules.map fun r =>
        if scheduleId r == Int.ofNat id && r.next_fire == some due then
          { r with next_fire := next, enabled, last_fired := fired.orElse fun _ => r.last_fired }
        else r }
  deleteScheduleRows ids := modify fun w =>
    { w with schedules := w.schedules.filter fun r => !ids.contains (scheduleId r) }
  watchRows resident :=
    return ((← get).watches.filter (·.resident == resident)).qsort (watchId · < watchId ·)
  saveWatchRow resident feed key note expiresAt := do
    let w ← get
    let sameKey (r : Store.ResidentWatchRow) := r.resident == resident && r.feed == feed && r.key == key
    if w.watches.any sameKey then
      let update (r : Store.ResidentWatchRow) :=
        if sameKey r then { r with note, expires_at := expiresAt } else r
      set { w with watches := w.watches.map update }
      return false
    let (n, s, k) := w.residentIds
    set { w with
      residentIds := (n, s, k + 1)
      watches := w.watches.push
        { id := (Int.ofNat (k + 1) : Int), resident, feed, key, note
          created_at := Time.secsToIso8601 w.epoch, expires_at := expiresAt } }
    return true
  deleteWatchRow resident feed key := modifyGet fun w =>
    let sameKey (r : Store.ResidentWatchRow) := r.resident == resident && r.feed == feed && r.key == key
    ((w.watches.filter sameKey).size, { w with watches := w.watches.filter (!sameKey ·) })
  deleteWatchRows ids := modify fun w =>
    { w with watches := w.watches.filter fun r => !ids.contains (watchId r) }

instance : MonadTimeZones M where
  zoneNamed name := do
    let name := name.trimAscii.toString
    if name == "UTC" || name == "Etc/UTC" || name == "Z" then return .ok { TimeZone.Zone.utc with name }
    unless TimeZone.validZoneName name do
      return .error
        s!"'{name}' is not a time zone name (an IANA name such as Europe/Berlin, or UTC)"
    match (← get).zones.find? (·.name == name) with
    | some z => return .ok z
    | none => return .error s!"unknown time zone '{name}' (an IANA name such as Europe/Berlin, or UTC)"

/-! ### kleis and the secrets file -/

private def kleisAnswer (call : KleisCall) : M (Nat × String) := do
  modify fun w => { w with kleisCalls := w.kleisCalls.push call }
  match (← get).kleisAnswers with
  | [] => throw (IO.userError "fake kleis: no answer scripted")
  | a :: rest =>
    modify fun w => { w with kleisAnswers := rest }
    match a with
    | .respond status _ body => return (status, body)
    | .fail msg              => throw (IO.userError msg)

instance : MonadKleis M where
  kleisPost path body := kleisAnswer (.post path ((Json.parse body).toOption.getD (.str body)))
  kleisGet path token := kleisAnswer (.get path token)
  kleisTerms := return (← get).kleisTerms
  kleisBundle ca := do
    if let some msg := (← get).bundleFailure then throw (IO.userError msg)
    modify fun w => { w with kleisBundles := w.kleisBundles.push ca }
    return if ca.isSome then "kleis/ca-bundle-setup.pem" else "kleis/ca-bundle.pem"

instance : MonadSecrets M where
  secretValues := return (← get).secrets

/-! ### The memory directories -/

/-- Where the fake keeps `dir`: the layout of the `IO` instance, relative to the data directory. -/
def memoryPath : MemoryDir → System.FilePath
  | .global => "memory"
  | .project upstream => s!"memory/{MemoryDir.projectName upstream}"
  | .identity name => s!"identities/{name}/memory"

instance : MonadMemoryDirs M where
  ensureMemoryDir dir := do
    if let .identity name := dir then
      if let .error e := Utils.checkConfigName "identity" name then throw (IO.userError e)
    modify fun w => { w with memoryDirs := w.memoryDirs.push dir }
    return memoryPath dir

/-! ### Identities and API clients -/

instance : MonadIdentityStore M where
  identitiesLocation := return "identities"
  identityNames := return ((← get).identities.map (·.1)).toArray
  identityRecord name := do
    let w ← get
    return (w.identities.lookup name).map fun (text, _) =>
      (s!"identities/{name}/identity.json", applySecrets w.secrets text)
  identityAgents name := return ((← get).identities.lookup name).bind (·.2)

instance : MonadApiClientStore M where
  clientNames := return ((← get).clients.map (·.1)).toArray
  clientRecord name := return ((← get).clients.lookup name).map (s!"clients/{name}.json", ·)

/-! ### A listener's GitHub -/

instance : MonadGitHubPoll M where
  gitHubGet repo endpoint := do
    modify fun w => { w with gitHubGets := w.gitHubGets.push (repo, endpoint) }
    let w ← get
    if w.gitHubFailure.isSome then return none
    return w.gitHubPages.lookup endpoint
  reactRocket repo commentId inline := do
    gitHubRequest
    if let some msg := (← get).reactionFailure then throw (IO.userError msg)
    modify fun w => { w with reactions := w.reactions.push (repo, commentId, inline) }


/-! ### The queue daemon's socket -/

instance : MonadDaemonClient M where
  daemonRoundTrip request := do
    modify fun w => { w with daemonRequests := w.daemonRequests.push request }
    modify fun w => { w with
      daemonClaims := []
      queueEntries := w.queueEntries.map fun r =>
        if w.daemonClaims.contains r.id then { r with status := "running" } else r }
    match (← get).daemonAnswers with
    | [] => return .error "fake daemon: connection refused"
    | a :: rest =>
      modify fun w => { w with daemonAnswers := rest }
      return a

end Orchestra.Fake
