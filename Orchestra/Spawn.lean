import Lean.Data.Json
import Orchestra.Config

open Lean (Json FromJson ToJson)

namespace Orchestra

/-! # Queueing a task from inside a task

An agent can put work on orchestra's queue itself, through the `queue_task` MCP tool, and bind
work to it.

Every other tool an agent holds does one bounded thing: `create_pr` opens a pull request against
the repository the task already has. This one hands the agent a *whole task* to configure — which backend runs it, on which model,
holding which tools, against which repository — and each of those is a way to reach further than
the task itself was ever granted. So the tool has no fixed capability at all: everything it may
do is written down in a `SpawnPolicy`, and **the policy is the switch**. A task with no policy is
not offered the tool, and there is no permission label that turns it on without one — a label
would be a second way to enable a tool whose whole safety is that somebody wrote down its bounds.

A policy is configured where the task it applies to is configured: `spawn_policy` on a queue
entry or a task file, or on a listener's `action`. See `docs/queue-task.md`.

## The rules a policy states

The choices a policy bounds — `backend`, `model`, `repo`, `execution_image` and `tools` — all
follow one rule (`node` and `auth_sources` follow a narrower one, below):

> **Omitted means "the same as mine".** A named value must appear in the policy's list for that
> field; an empty list means nothing may be named, so the child inherits and the agent has no
> say at all.

That holds for `backend`, `model`, `repo` and `execution_image` alike, and it is why an empty
policy is still a useful one: it lets a task queue more of *itself* — the same backend, model,
repository and image, with the tools it already holds — and nothing else. The lists widen what
may be named; they never take away what the spawning task already has.

`execution_image` has one leniency the others do not: naming the image the task would inherit
anyway is allowed whether or not it is listed. A client or an agent that always says which image
it wants — because it cannot know whether the default changed — would otherwise be refused for
asking for exactly what it already has. The others keep refusing it, because for them it is
harmless to omit and the list is the only statement of what a request may say; an image is the
one field where "what I have" is a value a caller reasonably wants to make explicit.

`tools` follows the same rule with one wrinkle worth stating out loud: the policy's list may name
tools the spawning task does not hold, and that is deliberate rather than an oversight. A
read-only reviewer queueing a task that can open a pull request is the case the tool
exists for, and the operator writing the policy is the one deciding it.

`node` and `auth_sources` are bounded by `nodes` and `auth_sources` the same way — named means
listed, and an empty list means nothing may be named — but they are never inherited. Omitted
means what it means for a task file that names neither: the configured node selector and the
backend's default account. A pin and an account belong to one piece of work, and a task that
queues another one somewhere else should not drag its own along unasked.

Omitted is allowed unless the policy sets `require_node` (resp. `require_auth_sources`); then a
request that names no node (no auth source) is refused, with the listed values in the refusal.
Allowing alone cannot confine a client: one that names nothing runs wherever the configuration puts
it, on the default account. Requiring is how an operator lets a client queue only onto one node, on
that node's own accounts.

## Two bounds worth stating, because they are not symmetric

`max_budget` is both a ceiling and the default a queued task gets when the agent names none.
`tools` is a ceiling only: omitting it inherits what the queueing task holds, it does not hand
over the policy's whole list. So a policy listing `create_pr` permits an implementor that can
open a pull request; the agent still has to *ask* for it.

## What the agent never chooses

`priority` comes from the policy alone: a queue-wide priority is only meaningful against every
other entry in the queue, and is a way to starve all of them. `read_only` is the policy's too,
but it *inherits* rather than resetting — see the field.

Nor does a spawned task carry a policy of its own: `queue_task` is one level deep, always. That
is what bounds the fan-out to `max_tasks` instead of `max_tasks` to the power of however many
generations the agent felt like — and it is a rule rather than a depth counter because a counter
has to be got right in every path that builds an entry, while "the field is never set" only has
to be got right where entries are built from a spawn. -/

/-- What the agent asked `queue_task` for, before any of it has been checked. -/
structure SpawnRequest where
  prompt   : String
  backend  : Option String := none
  model    : Option String := none
  /-- `none` is "whatever I hold"; `some []` is a task with no optional tools at all, which is a
      thing worth being able to ask for. -/
  tools    : Option (List String) := none
  repo     : Option Repository := none
  budget   : Option Float := none
  /-- Narrowings the queued task's kleis token carries on top of this task's own, which it
      inherits whatever it asks. A task may narrow what it hands on; it may not widen it, and it
      may not name another source (`SpawnContext.kleisSpec`). -/
  kleisNarrow : List String := []
  /-- The image the queued task runs in (`Config.IOTask.executionImage`). Bounded by the policy's
      `images`, like `backend` and `model`: a task's image beats the operator's per-repository pin,
      so an agent that could name any image could move its work off everything the operator
      chose for that repository. -/
  executionImage : Option String := none
  /-- The commit the queued task is checked out at (`Config.CheckoutSpec`). Never inherited, because
      it describes one piece of work: a review of one commit that queues a follow-up
      wants the follow-up on the default branch.

      Not bounded by the policy, but not harmless either. It can only name a commit of the queued
      task's own upstream — `Repo.prepareCheckout` refuses anything the upstream's refs do not
      reach — yet anyone may publish a commit to an upstream as a pull request, and the task's
      hooks run in that commit's tree, where what they run (a `lakefile`, package scripts, a
      toolchain file) is the commit's. That is why a checkout is refused outright on an execution
      backend that runs those hooks on the daemon's machine, unless the operator allows it
      (`ExecutionConfig.checkoutRefusal?`, checked when the task is queued). -/
  checkout : Option CheckoutSpec := none
  /-- The node the queued task's pod is pinned to, by name (`Config.hostnameSelector`). Bounded
      by the policy's `nodes`; never inherited. -/
  node : Option String := none
  /-- The authentication sources the queued task runs on, by label (`QueueEntry.authSources`).
      Every one bounded by the policy's `auth_sources`; never inherited. Empty: the default. -/
  authSources : List String := []
  /-- Whether the queueing side is told when the task ends (`Queue.QueueEntry.notify`): only a
      resident is, by an inbox item. `none` is the default, which is to tell. -/
  notify : Option Bool := none
deriving Repr, Inhabited

/-- What the spawning task itself has, which is what every omitted field inherits. -/
structure SpawnContext where
  backend   : Option String := none
  model     : Option String := none
  /-- Only the upstream is carried: the fork of the queued task is resolved when it is queued,
      even when the repository is inherited, so that one rule decides it everywhere. -/
  repo      : Option Repository := none
  tools     : List String := []
  readOnly  : Bool := false
  /-- The identity the spawning task is running under, which the task it queues inherits.

      Inherited and never named: `SpawnRequest` has no field for it, so an agent can pass its own
      identity on but cannot put on another one. That is the whole of the rule — an identity is
      assigned by configuration (`Orchestra.Identity`), and a policy that let a task choose one
      would be a way to reach a memory the operator gave to somebody else. -/
  identity  : Option String := none
  /-- The source the spawning task's kleis token was derived from, as the queued task carries it
      (`Kleis.Choice.inherited`): the spec's name, or the `{{secret}}` reference of a token —
      never the spawning task's token, which is revoked when that task ends and may be gone
      before the queued one is dispatched. Inherited and never named, like `identity`. -/
  kleisSpec   : Option String := none
  kleisToken  : Option String := none
  /-- Every narrowing the spawning task's token carries. The queued task's token carries them
      too, and whatever the agent adds (`SpawnRequest.kleisNarrow`). -/
  kleisNarrow : List String := []
  /-- The image the spawning task runs in, when it names one — which is what the queued task
      inherits: a review that queues a follow-up review needs the same tools for it. -/
  executionImage : Option String := none
deriving Repr, Inhabited

/-- `Json` has no `Repr` of its own, and `ResolvedSpawn` derives one; the compressed document is
    what a reader of a printed spawn wants to see (as in `Config`). -/
local instance : Repr Json where
  reprPrec j _ := Std.Format.text j.compress

/-- A spawn the policy has approved, in the shape the queue needs it. -/
structure ResolvedSpawn where
  prompt    : String
  backend   : Option String
  model     : Option String
  tools     : List String
  /-- Upstream repository; `none` for a repository-independent task. -/
  repo      : Option Repository
  budget    : Option Float
  priority  : Nat
  readOnly  : Bool
  /-- The identity the queued task runs under: the spawning task's own, always. -/
  identity  : Option String := none
  /-- The queued task's kleis source and narrowings: the spawning task's source, and its
      narrowings followed by the agent's own. -/
  kleisSpec   : Option String := none
  kleisToken  : Option String := none
  kleisNarrow : List String := []
  /-- The image the queued task runs in: the spawning task's own, or one the policy lists. -/
  executionImage : Option String := none
  /-- The commit the queued task is checked out at, as asked for. -/
  checkout : Option CheckoutSpec := none
  /-- The queued task's `node_selector`: the hostname of a node the policy lists, or none. -/
  nodeSelector : Option Lean.Json := none
  /-- The authentication sources it runs on, all listed by the policy; empty for the default. -/
  authSources : List String := []
  /-- How `authSources` are chosen between: never asked for — a request has no field for it —
      and filled in from the backend's `default_auth_mode` by `withDefaultAuthMode`, which needs
      the configuration this pure check does not have. -/
  authMode : Option AuthMode := none
  /-- As asked for (`SpawnRequest.notify`). -/
  notify : Option Bool := none
  /-- Carried through so the enqueuing side can report the ceiling it enforced with the number
      in it, rather than saying "too many" and leaving the agent to guess. -/
  maxTasks  : Nat
  /-- The policy's `repos`, when the request named the repository (`repo` was admitted by them
      rather than inherited): what the enqueuing side checks GitHub's current name for it against
      once more (`ResolvedSpawn.withCanonicalRepo`). -/
  repoPolicy : Option (List RepoPattern) := none
deriving Repr, Inhabited

/-- `r` with the mode its `authSources` are chosen between: the backend's `default_auth_mode`
    (`cfg`'s, for `r.backend`, `claude` when unnamed, as the daemon reads an entry's), when it
    names sources; otherwise unchanged.

    An entry with its own sources and no mode is walked `ordered` (`Usage.resolutionFor`), which
    is right for a task file or a listener: whoever wrote the list could also have written the
    mode, and the order is theirs. A `queue_task` call or an API client's request can name sources
    but has no field for a mode, so its silence is not a choice of `ordered`; read so, it would
    put every task it queues on the list's first account while the operator who set `distribute`
    meant them spread. The mode is written onto the entry at queue time, as what was asked for. -/
def ResolvedSpawn.withDefaultAuthMode (r : ResolvedSpawn) (cfg : AppConfig) : ResolvedSpawn :=
  if r.authSources.isEmpty then r
  else
    let backend := r.backend.getD "claude"
    { r with authMode := (cfg.agentAuthConfigs.find? (·.name == backend)).map (·.defaultAuthMode) }

/-- One field's worth of the inherit-or-name rule, shared by `backend` and `model` so the two
    cannot drift: `none` takes `mine`, and anything named has to be on `allowed`. -/
private def chooseFrom (field : String) (allowed : List String) (mine : Option String)
    (asked : Option String) : Except String (Option String) :=
  match asked with
  | none => .ok mine
  | some a =>
    if allowed.contains a then .ok (some a)
    else if allowed.isEmpty then
      .error s!"this task may not choose the {field} of a task it queues, only inherit its own \
({mine.getD "unset"}); no {field}s are listed in its spawn policy"
    else
      .error s!"{field} '{a}' is not one this task may queue onto; the spawn policy allows \
{String.intercalate ", " allowed}"

/-- What a refusal says a policy list allows: the values, or that there are none. -/
private def listedOrNone (allowed : List String) : String :=
  if allowed.isEmpty then "none (the list is empty)" else String.intercalate ", " allowed

/-- Check `r` against `p` and fill in everything the agent left out. Pure: the queue and
    GitHub are all the caller's business, and this is the part worth testing without them. -/
def SpawnPolicy.resolve (p : SpawnPolicy) (ctx : SpawnContext) (r : SpawnRequest) :
    Except String ResolvedSpawn := do
  if r.prompt.trimAscii.isEmpty then
    .error "'prompt' is empty; a queued task with nothing to say runs an agent against a blank \
instruction"
  let backend ← chooseFrom "backend" p.backends ctx.backend r.backend
  let model   ← chooseFrom "model"   p.models   ctx.model   r.model
  -- Naming the image it would inherit anyway is not a choice, and is allowed unlisted (see the
  -- module docs for why this one field and not the others).
  let executionImage ← if r.executionImage.isSome && r.executionImage == ctx.executionImage
    then .ok ctx.executionImage
    else chooseFrom "image" p.images ctx.executionImage r.executionImage
  let repo ← match r.repo with
    | none => .ok ctx.repo
    | some want =>
      -- Admitted as GitHub compares names; queued under the name without `.git`
      -- (`Repository.withoutGitSuffix`), since everything downstream uses it literally.
      if RepoPattern.admits p.repos want then .ok (some want.withoutGitSuffix)
      else if p.repos.isEmpty then
        .error s!"this task may not choose the repository of a task it queues, only inherit its \
own ({ctx.repo.map (·.toString) |>.getD "none"}); no repositories are listed in its spawn policy"
      else
        .error s!"repository {want} is not one this task may queue onto; the spawn policy \
allows {RepoPattern.describe p.repos}"
  if r.checkout.isSome && repo.isNone then
    .error "'checkout' names a commit of the queued task's repository, and it has none"
  -- Named means listed, and nothing named means none — not this task's (see the module docs).
  let nodeSelector ← match r.node with
    | none =>
      if p.requireNode then
        .error s!"this task must pin a task it queues to a node; its spawn policy sets \
'require_node' and allows {listedOrNone p.nodes}"
      else .ok none
    | some n =>
      if p.nodes.contains n then .ok (some (hostnameSelector n))
      else if p.nodes.isEmpty then
        .error "this task may not pin a task it queues to a node; no nodes are listed in its \
spawn policy"
      else
        .error s!"node '{n}' is not one this task may queue onto; the spawn policy allows \
{String.intercalate ", " p.nodes}"
  let unlisted := r.authSources.filter (!p.authSources.contains ·)
  unless unlisted.isEmpty do
    if p.authSources.isEmpty then
      .error "this task may not choose the auth sources of a task it queues, only leave them to \
the default; no auth_sources are listed in its spawn policy"
    else
      .error s!"auth source(s) {String.intercalate ", " unlisted} are not ones this task may \
queue onto; the spawn policy allows {String.intercalate ", " p.authSources}"
  if p.requireAuthSources && r.authSources.isEmpty then
    .error s!"this task must name the auth sources of a task it queues; its spawn policy sets \
'require_auth_sources' and allows {listedOrNone p.authSources}"
  let tools ← match r.tools with
    | none => .ok ctx.tools
    | some want =>
      -- The spawning task's own tools are grantable without being listed: naming what you
      -- already hold reaches nothing new, and refusing it would make the common case — queue
      -- another one of me — require the operator to list the task's own permissions back to it.
      let ungrantable := want.filter (fun t => !(p.tools.contains t || ctx.tools.contains t))
      if !ungrantable.isEmpty then
        .error s!"this task may not grant {String.intercalate ", " ungrantable} to a task it \
queues; its spawn policy allows {if p.tools.isEmpty then "no tools beyond the ones this task \
holds itself" else String.intercalate ", " p.tools}"
      else .ok want
  let budget ← match r.budget, p.maxBudget with
    | none,   ceiling => .ok ceiling
    -- Closed like every other field, rather than open. A budget is the one thing here that
    -- spends real money, and "the policy said nothing about it" has to mean the agent may not
    -- name one — otherwise the field that bounds *how many* tasks may be queued would sit next
    -- to an unbounded amount each of them may spend.
    | some _, none    =>
      .error "this task may not choose the budget of a task it queues, only inherit orchestra's default; no 'max_budget' is set in its spawn policy"
    | some b, some c  =>
      -- Refused rather than lowered to the ceiling. A task queued at a quarter of the budget its
      -- prompt assumes stops halfway through and looks like a failure; a refusal with the
      -- ceiling in it is something the agent can act on in the same turn.
      if b ≤ c then .ok (some b)
      else .error s!"budget {b} is over the {c} this task may queue"
  return { prompt := r.prompt, backend, model, tools, repo, budget
         , priority := p.priority, readOnly := p.readOnly.getD ctx.readOnly
         , identity := ctx.identity
         , kleisSpec := ctx.kleisSpec, kleisToken := ctx.kleisToken
         , kleisNarrow := (ctx.kleisNarrow ++ r.kleisNarrow).eraseDups
         , executionImage
         , checkout := r.checkout
         , nodeSelector, authSources := r.authSources.eraseDups
         , notify := r.notify
         , maxTasks := p.maxTasks
         , repoPolicy := r.repo.map fun _ => p.repos }

/-- What GitHub answered when asked what a repository is called now
    (`GitHub.canonicalRepository`). -/
inductive CanonicalName where
  /-- Its current name: the `full_name` of a 2xx, after the redirects of a rename or a transfer. -/
  | named (repo : Repository)
  /-- A `404` or a `403`: the PAT asked with cannot see the repository. Not an answer about the
      name. A repository reached only through kleis grants, or a private one of an owner the PAT
      has no access to, answers this however it is spelt. -/
  | notVisible (status : Nat)
  /-- Anything else: GitHub could not be asked, failed, or gave no name. -/
  | unknown
deriving Repr, Inhabited, BEq

/-- `r` once GitHub has said what its named repository is called now (`canonical`): the policy's
    `repos` are checked against that name as well, and the entry is queued under it. `resolve`
    compares names as written, and GitHub answers a renamed or transferred repository's old name
    with the new one, so `!acme/secrets` would not hold against the name `acme/secrets` had before
    a rename, nor `acme/*` keep out a repository moved out of acme.

    When the PAT cannot see the repository (`notVisible`), GitHub has said nothing about its name,
    and refusing would refuse every repository the PAT is not the way to: one reached only through
    kleis grants, a private one of another owner. The name as given is checked against the policy
    instead, exclusions included, and queued as it is; the caller logs that it fell back. A
    rename past the policy is then not seen — what GitHub would show about the name, the PAT is not
    allowed to see. Any other failure (`unknown`) is refused: whether the name is the repository's
    is not known, and asking again later may tell. A repository that was inherited, not named, is
    left as it is. -/
def ResolvedSpawn.withCanonicalRepo (r : ResolvedSpawn) (canonical : CanonicalName) :
    Except String ResolvedSpawn :=
  match r.repo, r.repoPolicy with
  | some asked, some policy =>
    let refused (shown : String) := s!"repository {asked}{shown} is not one this task may queue onto; the spawn policy allows {RepoPattern.describe policy}"
    match canonical with
    | .unknown => .error s!"could not find out from GitHub what repository {asked} is, to check it against the spawn policy"
    | .notVisible _ =>
      if RepoPattern.admits policy asked then .ok r else .error (refused "")
    | .named canon =>
      if RepoPattern.admits policy canon then .ok { r with repo := some canon }
      else .error (refused s!" is {canon} on GitHub, which")
  | _, _ => .ok r

/-- The line logged when `withCanonicalRepo` checks the name as given because GitHub would not
    show the repository to the PAT (`CanonicalName.notVisible`). -/
def CanonicalName.fallbackLine (asked : Repository) (status : Nat) : String :=
  s!"[spawn] GitHub answers {status} for {asked} to the PAT configured for it, so its current \
name cannot be read; checking {asked} against the spawn policy as given"


end Orchestra
