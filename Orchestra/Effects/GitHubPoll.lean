import Orchestra.GitHub

/-!
# Watching GitHub for a listener, as a capability

`MonadGitHubPoll m` is what a polling listener may do on GitHub: read a repository's issues, pull
requests, reviews and comments, ask whether a pull request has merged, and acknowledge a comment
it picked up with a 🚀. It cannot open, merge, label or comment; those are `MonadGitHubPat`'s.

**The credentials are in the instance** (`docs/effects.md`, §7.1), one per repository: a
listener's `repos` can span accounts, so the production instance is `PollT`, a `ReaderT` over
`AppConfig.patFor`, and every operation names the repository whose PAT it is made with. The
generic code says which repository it reads; it cannot choose the token. The daemon runs a poll
with `withPats appConfig.patFor do …`.

Each operation is one `gh` command of the `IO` implementation, moved here unchanged from
`Listener` (`runGhApi`, `reactToComment`) and `GitHub.isPrMerged`.
-/

open Lean (Json)

namespace Orchestra

/-- The PAT to read each repository with: `AppConfig.patFor`. Empty means none, as for
    `GitHubPat`; `gh` then runs with whatever credentials its environment has. -/
structure GitHubPats where
  patFor : Repository → String

/-- Code that polls GitHub: a reader over the PAT per repository. -/
abbrev PollT := ReaderT GitHubPats

/-- Run `x` with `patFor` choosing the PAT for each repository it reads. -/
def withPats (patFor : Repository → String) (x : PollT m α) : m α := x.run { patFor }

/-- Watching GitHub on a listener's behalf. -/
class MonadGitHubPoll (m : Type → Type) where
  /-- `GET endpoint` with `repo`'s PAT, every page: the parsed JSON, or `none` when the answer does
      not parse, which is what a failed request answers. `endpoint` is a path under `repo`
      (`/repos/{repo}/issues?…`). -/
  gitHubGet : (repo : Repository) → (endpoint : String) → m (Option Json)
  /-- React 🚀 to comment `commentId` on `repo` with its PAT; `inline` for a review comment on a
      pull request's diff, otherwise an issue or pull request comment. Throws only when the
      request cannot be made at all; a refused reaction is not an error. -/
  reactRocket : (repo : Repository) → (commentId : Nat) → (inline : Bool) → m Unit
  /-- Whether pull request `number` on `repo` has merged. `false` when it cannot tell. -/
  prMerged : (repo : Repository) → (number : Nat) → m Bool

export MonadGitHubPoll (gitHubGet reactRocket prMerged)

namespace GitHub

/-- `gh api endpoint --paginate` with `ghToken` (none when empty), parsed. Formerly
    `Listener.runGhApi`. -/
private def apiGet (endpoint : String) (ghToken : String) : IO (Option Json) := do
  let env : Array (String × Option String) :=
    if ghToken.isEmpty then #[] else #[("GH_TOKEN", some ghToken)]
  let child ← IO.Process.spawn {
    cmd  := "gh"
    args := #["api", endpoint, "--paginate"]
    env
    stdin  := .null
    stdout := .piped
    stderr := .null
  }
  let out ← child.stdout.readToEnd
  let _   ← child.wait
  return (Json.parse out.trimAscii.toString).toOption

/-- React 🚀 to a comment. Formerly `Listener.reactToComment`. -/
private def reactToComment (repo : String) (commentId : Nat) (ghToken : String)
    (inline : Bool := false) : IO Unit := do
  let env : Array (String × Option String) :=
    if ghToken.isEmpty then #[] else #[("GH_TOKEN", some ghToken)]
  let resource := if inline then "pulls" else "issues"
  let child ← IO.Process.spawn {
    cmd  := "gh"
    args := #["api", "--method", "POST",
              s!"/repos/{repo}/{resource}/comments/{commentId}/reactions",
              "-f", "content=rocket"]
    env
    stdin  := .null
    stdout := .null
    stderr := .null
  }
  let _ ← child.wait

/-- The three `gh` commands behind `MonadGitHubPoll`, each taking the token to run with. -/
structure PollCommands (m : Type → Type) where
  /-- `apiGet`. -/
  get : (endpoint token : String) → m (Option Json)
  /-- `reactToComment`. -/
  react : (repo : String) → (commentId : Nat) → (token : String) → (inline : Bool) → m Unit
  /-- `isPrMerged`. -/
  merged : (token : String) → (repo : Repository) → (number : Nat) → m Bool

/-- `MonadGitHubPoll` on `PollT m` over `cmds`: each operation runs with the PAT `PollT`'s reader
    has for its repository. The `IO` instance is this over the `gh` commands; a test passes
    commands that record the token they were handed. -/
@[reducible] def PollCommands.instPoll [Monad m] (cmds : PollCommands m) : MonadGitHubPoll (PollT m) where
  gitHubGet repo endpoint := do cmds.get endpoint ((← read).patFor repo)
  reactRocket repo commentId inline := do
    cmds.react repo.toString commentId ((← read).patFor repo) inline
  prMerged repo number := do cmds.merged ((← read).patFor repo) repo number

instance [Monad m] [MonadLiftT IO m] : MonadGitHubPoll (PollT m) :=
  PollCommands.instPoll
    { get := fun e t => apiGet e t
      react := fun r c t i => reactToComment r c t i
      merged := fun t r n => isPrMerged t r n }

end GitHub

instance (priority := low) (m n) [MonadLift m n] [MonadGitHubPoll m] : MonadGitHubPoll n where
  gitHubGet r e := liftM (gitHubGet r e : m (Option Json))
  reactRocket r c i := liftM (reactRocket r c i : m Unit)
  prMerged r n := liftM (prMerged r n : m Bool)

end Orchestra
