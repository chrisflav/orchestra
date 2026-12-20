import Orchestra.GitHub

/-!
# Watching GitHub for a listener, as a capability

`MonadGitHubPoll m` is what a polling listener may do on GitHub: read a repository's issues, pull
requests, reviews and comments, acknowledge a comment
it picked up with a 🚀, and learn which account the PAT belongs to. It cannot open, merge, label or comment; those are `MonadGitHubPat`'s.

**The credentials are in the instance** (`docs/effects.md`, §7.1), one per repository: a
listener's `repos` can span accounts, so the production instance is `PollT`, a `ReaderT` over
`AppConfig.patFor`, and every operation names the repository whose PAT it is made with. The
generic code says which repository it reads; it cannot choose the token. The daemon runs a poll
with `withPats appConfig.patFor do …`.

Each operation is one `gh` command of the `IO` implementation, moved here unchanged from
`Listener` (`runGhApi`, `reactToComment`).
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
  /-- The login of the account `repo`'s PAT belongs to, which agents post as; `none` when it cannot
      be told. A listener does not take what this account wrote as a trigger unless its
      `authorized_users` names it (`Listener.isAuthorizedAuthor`). -/
  patLogin : (repo : Repository) → m (Option String)

export MonadGitHubPoll (gitHubGet reactRocket patLogin)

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

/-- The login each token answered `GET /user` with, so that it is asked once per process. -/
initialize tokenLogins : IO.Ref (List (String × String)) ← IO.mkRef []

/-- When (`IO.monoMsNow`) `GET /user` last failed for each token, so that a failure is not asked
    again on every poll of every repository. -/
initialize tokenLoginFailures : IO.Ref (List (String × Nat)) ← IO.mkRef []

/-- The tokens a failed `GET /user` has been reported for, so that it is reported once. -/
initialize tokenLoginWarned : IO.Ref (List String) ← IO.mkRef []

/-- How long a failed `GET /user` is remembered before it is asked again, in milliseconds. -/
def tokenLoginRetryMs : Nat := 10 * 60 * 1000

/-- The memory behind `tokenLogin`: the logins learnt, when (`IO.monoMsNow`) `GET /user` last
    failed for each token, and the tokens a failure has been reported for. -/
structure TokenLoginCache where
  logins   : IO.Ref (List (String × String))
  failures : IO.Ref (List (String × Nat))
  warned   : IO.Ref (List String)

/-- `tokenLogin` with its memory, its clock, the `GET /user` itself and the warning passed in, so
    that a test can drive it. A login once learnt is remembered; a failure for `tokenLoginRetryMs`,
    and the first one for a token is reported with `warn`: until the login is known, that account
    is not told apart from any other author. -/
def tokenLoginWith (cache : TokenLoginCache) (now : IO Nat) (fetch : String → IO (Option String))
    (warn : String → IO Unit) (ghToken : String) : IO (Option String) := do
  if let some l := (← cache.logins.get).lookup ghToken then return some l
  let now ← now
  if let some t := (← cache.failures.get).lookup ghToken then
    if now < t + tokenLoginRetryMs then return none
  match ← fetch ghToken with
  | some login =>
    cache.failures.modify (·.filter (·.1 != ghToken))
    cache.logins.modify ((ghToken, login) :: ·)
    return some login
  | none =>
    cache.failures.modify fun fs => (ghToken, now) :: fs.filter (·.1 != ghToken)
    unless (← cache.warned.get).contains ghToken do
      cache.warned.modify (ghToken :: ·)
      warn "[listener] warning: could not learn which account a PAT belongs to \
        (`gh api user` failed); until it can, a listener with authorized_users = \"*\" takes \
        that account's comments as triggers too. Asking again every ten minutes."
    return none

/-- `GET /user` with `ghToken` (`gh`'s own credentials when empty): the login, or `none` when `gh`
    cannot tell. -/
private def fetchTokenLogin (ghToken : String) : IO (Option String) := do
  let env : Array (String × Option String) :=
    if ghToken.isEmpty then #[] else #[("GH_TOKEN", some ghToken)]
  let out? ← try
      some <$> IO.Process.output { cmd := "gh", args := #["api", "user", "-q", ".login"], env,
                                   stdin := .null }
    catch _ => pure none
  let login := out?.map (·.stdout.trimAscii.toString) |>.getD ""
  if out?.all (·.exitCode != 0) || login.isEmpty then return none
  return some login

/-- The login `ghToken` (`gh`'s own credentials when empty) belongs to, or `none` when `gh` cannot
    tell (`tokenLoginWith`). -/
private def tokenLogin (ghToken : String) : IO (Option String) :=
  tokenLoginWith { logins := tokenLogins, failures := tokenLoginFailures, warned := tokenLoginWarned }
    IO.monoMsNow fetchTokenLogin IO.eprintln ghToken

/-- The `gh` commands behind `MonadGitHubPoll`, each taking the token to run with. -/
structure PollCommands (m : Type → Type) where
  /-- `apiGet`. -/
  get : (endpoint token : String) → m (Option Json)
  /-- `reactToComment`. -/
  react : (repo : String) → (commentId : Nat) → (token : String) → (inline : Bool) → m Unit
  /-- `tokenLogin`. -/
  login : (token : String) → m (Option String)

/-- `MonadGitHubPoll` on `PollT m` over `cmds`: each operation runs with the PAT `PollT`'s reader
    has for its repository. The `IO` instance is this over the `gh` commands; a test passes
    commands that record the token they were handed. -/
@[reducible] def PollCommands.instPoll [Monad m] (cmds : PollCommands m) : MonadGitHubPoll (PollT m) where
  gitHubGet repo endpoint := do cmds.get endpoint ((← read).patFor repo)
  reactRocket repo commentId inline := do
    cmds.react repo.toString commentId ((← read).patFor repo) inline
  patLogin repo := do cmds.login ((← read).patFor repo)

instance [Monad m] [MonadLiftT IO m] : MonadGitHubPoll (PollT m) :=
  PollCommands.instPoll
    { get := fun e t => apiGet e t
      react := fun r c t i => reactToComment r c t i
      login := fun t => tokenLogin t }

end GitHub

instance (priority := low) (m n) [MonadLift m n] [MonadGitHubPoll m] : MonadGitHubPoll n where
  gitHubGet r e := liftM (gitHubGet r e : m (Option Json))
  reactRocket r c i := liftM (reactRocket r c i : m Unit)
  patLogin r := liftM (patLogin r : m (Option String))

end Orchestra
