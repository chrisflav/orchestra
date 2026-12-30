import Orchestra.GitHub

/-!
# The GitHub App's private key, as a capability

`MonadGitHubApp m` is the right to act as orchestra's GitHub App: sign a JWT with the App's
private key and exchange it for installation tokens. The MCP server uses that to hand a task a
fresh token (`refresh_token`), to open a pull request on the task's fork that is attributed to the
App (`create_pr` with `target="fork"`), and to create a repository in the configured organisation
(`create_repository`).

As for the PAT (`Orchestra.Effects.GitHubPat`), the credential is in the instance
(`docs/effects.md`, §7.1). In production it is `AppT`, a `ReaderT` over the App id and the key
path, and the server runs the generic tool code with `withApp appId keyPath do …`. Which
installation to mint from is an argument: it is a choice made by the caller, not a credential.

Each operation's `IO` implementation is the sequence of `GitHub` calls the server made inline
before: `createJWT`, then `createInstallationToken`, then (for a pull request) the `gh` command.
Every operation throws `IO.Error` when a step fails.

The same credential decides where a task pushes (`GitHub.resolveFork`): whether the App can push
to a repository, and forking it into the configured organisation when it cannot. Those are
`canPush` and `forkInto`, with `GitHub.probeWriteAccessRetrying` and `GitHub.forkRepo` as their
`IO` implementations, and the process's memory of resolutions already reached
(`rememberedFork`, `rememberFork`), which was a global `IO.Ref` beside them and still is. The
same credential mints the token a task runs with (`installationFor`), from the installation
`TaskRunner` looks up for it (`InstallationLookup`).
-/

namespace Orchestra

/-- The GitHub App credential: its id and the path of its private key. -/
structure GitHubApp where
  appId : Nat
  privateKeyPath : String
  /-- The personal access token to create a fork of a repository with when the App cannot
      (`GitHub.forkRepo`): an installation token reaches only its own installation's
      repositories, so forking one the App is not installed on into `default_organization` needs
      a user who can read it and create repositories there. Empty when there is none. -/
  forkPat : Repository → String := fun _ => ""

/-- Code that holds the App credential: a reader over it. -/
abbrev AppT := ReaderT GitHubApp

/-- Run `x` as the GitHub App `appId` with the private key at `privateKeyPath`, creating forks
    the App cannot with `forkPat` (`GitHubApp.forkPat`). -/
def withApp (appId : Nat) (privateKeyPath : String) (x : AppT m α)
    (forkPat : Repository → String := fun _ => "") : m α :=
  x.run { appId, privateKeyPath, forkPat }

/-- Which of the App's installations a task's token is minted from. Chosen by
    `TaskRunner.TaskGitHubAuth.lookup`. -/
inductive InstallationLookup where
  /-- The configured `installation_id`, asked about nothing. -/
  | configured (id : Nat)
  /-- The installation on a repository's owner, which may not exist. -/
  | owner (login : String)
  /-- The installation on the configured organisation, which must. -/
  | organisation (org : String)
  /-- None to look up. -/
  | noLookup
deriving DecidableEq, Repr

/-- What an installation token is narrowed to: the repositories of the installation it reaches, by
    name, and the permissions it carries (`("contents", "read")`). -/
structure TokenScope where
  repositories : List String
  permissions : List (String × String)
deriving DecidableEq, Repr, Inhabited

/-- The scope of a read-only task's token: its fork, and reading its contents. GitHub adds
    `metadata: read`, which every token has. -/
def TokenScope.readContents (fork : Repository) : TokenScope :=
  { repositories := [fork.name], permissions := [("contents", "read")] }

/-- Acting on GitHub as orchestra's GitHub App. -/
class MonadGitHubApp (m : Type → Type) where
  /-- A fresh installation token for `installationId`. Valid for an hour. -/
  installationToken : (installationId : Nat) → m String
  /-- A fresh installation token for `installationId`, narrowed to `scope`. Valid for an hour. -/
  scopedInstallationToken : (installationId : Nat) → (scope : TokenScope) → m String
  /-- Open a pull request within `repo` (`head` a bare branch name), authenticated by a fresh
      token of `installationId`, so it is attributed to the App. Labels `repo` lacks are created
      first. Returns `gh`'s output, the pull request's URL. -/
  openPullRequestAsApp : (installationId : Nat) → (repo : Repository) →
    (head base title body : String) → (labels : List String) → m String
  /-- Create a repository in `org` through the organisation's own installation. Returns the
      repository GitHub made and a push token narrowed to it, or why none could be minted. See
      `GitHub.createRepoInOrg`. -/
  createRepository : (org name description : String) → (isPrivate autoInit : Bool) →
    m (Repository × Except String String)
  /-- Whether the App can push to `target`: `some true` or `some false` when GitHub said so, `none`
      when it could not be asked, after retrying (`GitHub.probeWriteAccessRetrying`). Never
      throws. -/
  canPush : (target : Repository) → m (Option Bool)
  /-- Fork `target` into organisation `org` through `org`'s own installation, reusing a fork that
      is already there, and answer the fork GitHub names (`GitHub.forkRepo`). Throws when there is
      no such fork and none can be made. -/
  forkInto : (target : Repository) → (org : String) → m Repository
  /-- The repository a task for `target` was resolved to push to earlier in this process, if
      any (`GitHub.forkResolutions`). -/
  rememberedFork : (target : Repository) → m (Option Repository)
  /-- Remember for the rest of the process that a task for `target` pushes to `fork`. -/
  rememberFork : (target fork : Repository) → m Unit
  /-- The installation `lookup` names, with a fresh token of it: `none` when it names none, or an
      owner the App is not installed on. Throws when the organisation it names has no
      installation, and when GitHub cannot be asked. The App's key is used in every case, `.noLookup`
      included, so a key that cannot sign fails a task here whatever it looks up. -/
  installationFor : (lookup : InstallationLookup) → m (Option (Nat × String))
  /-- Whether the App is installed on `login`, asked without minting a token of the installation:
      `false` when GitHub says it is not. Throws when GitHub cannot be asked. -/
  isInstalledOn : (login : String) → m Bool
  /-- What GitHub calls `target` now, redirects for a rename or a transfer followed
      (`GitHub.canonicalRepositoryFor`, asked with the PAT configured for it and then with the
      App's installation on the owner): `notVisible` when neither can see it, `unknown` when that
      cannot be found out. -/
  canonicalName : (target : Repository) → m CanonicalName

export MonadGitHubApp (installationToken scopedInstallationToken openPullRequestAsApp createRepository canPush forkInto
  rememberedFork rememberFork installationFor isInstalledOn canonicalName)

/-- Fork resolutions already reached in this process, as `(target, fork)` pairs.

    Resolving costs a JWT (four subprocesses) plus up to three HTTPS round trips, and
    a task queued against a target pays it on *every* dispatch — including the ordinary case where the
    App can push to the target and the answer is "itself". Whether the App can push to a given
    repository does not change over a daemon's lifetime in any way worth chasing, so the answer is
    kept.

    Only successes are cached, deliberately: a target that could not be resolved because GitHub was
    briefly unreachable must be retried on the next dispatch rather than being written off for the
    life of the process. Racing writers can duplicate a probe, which costs a redundant round trip
    and an idempotent fork request — cheaper than holding a lock across the network call. -/
initialize GitHub.forkResolutions : IO.Ref (Array (Repository × Repository)) ← IO.mkRef #[]

instance [Monad m] [MonadLiftT IO m] : MonadGitHubApp (AppT m) where
  installationToken installationId := do
    let app ← read
    let jwt ← GitHub.createJWT app.appId app.privateKeyPath
    GitHub.createInstallationToken jwt installationId
  scopedInstallationToken installationId scope := do
    let app ← read
    let jwt ← GitHub.createJWT app.appId app.privateKeyPath
    GitHub.createInstallationToken jwt installationId scope.repositories scope.permissions
  openPullRequestAsApp installationId repo head base title body labels := do
    let app ← read
    let jwt ← GitHub.createJWT app.appId app.privateKeyPath
    let token ← GitHub.createInstallationToken jwt installationId
    GitHub.createPullRequestOnRepo token repo head base title body labels
  createRepository org name description isPrivate autoInit := do
    let app ← read
    GitHub.createRepoInOrg app.appId app.privateKeyPath org name description isPrivate autoInit
  canPush target := do
    let app ← read
    GitHub.probeWriteAccessRetrying app.appId app.privateKeyPath target
  forkInto target org := do
    let app ← read
    GitHub.forkRepo app.appId app.privateKeyPath target org (pat := app.forkPat target)
  rememberedFork target := do
    return (← (GitHub.forkResolutions.get : IO _)).find? (·.1 == target) |>.map (·.2)
  rememberFork target fork := (GitHub.forkResolutions.modify (·.push (target, fork)) : IO Unit)
  installationFor lookup := do
    let app ← read
    let jwt ← GitHub.createJWT app.appId app.privateKeyPath
    let installationId : Option Nat ← match lookup with
      | .configured id => pure (some id)
      -- "Not installed" is an answer here, not an error: `TaskGitHubAuth.decide` says what it
      -- means for the task. A lookup that fails for any other reason still throws.
      | .owner login => GitHub.getInstallationId? jwt login
      | .organisation org => some <$> GitHub.getInstallationId jwt org
      | .noLookup => pure none
    match installationId with
    | some id => pure (some (id, ← GitHub.createInstallationToken jwt id))
    | none    => pure none
  isInstalledOn login := do
    let app ← read
    let jwt ← GitHub.createJWT app.appId app.privateKeyPath
    Option.isSome <$> GitHub.getInstallationId? jwt login
  canonicalName target := do
    let app ← read
    GitHub.canonicalRepositoryFor (app.forkPat target) app.appId app.privateKeyPath target

instance (priority := low) (m n) [MonadLift m n] [MonadGitHubApp m] : MonadGitHubApp n where
  installationToken i := liftM (installationToken i : m String)
  scopedInstallationToken i s := liftM (scopedInstallationToken i s : m String)
  openPullRequestAsApp i r h b t bd l := liftM (openPullRequestAsApp i r h b t bd l : m String)
  createRepository o n d p a :=
    liftM (createRepository o n d p a : m (Repository × Except String String))
  canPush t := liftM (canPush t : m (Option Bool))
  forkInto t o := liftM (forkInto t o : m Repository)
  rememberedFork t := liftM (rememberedFork t : m (Option Repository))
  rememberFork t f := liftM (rememberFork t f : m Unit)
  installationFor l := liftM (installationFor l : m (Option (Nat × String)))
  isInstalledOn l := liftM (isInstalledOn l : m Bool)
  canonicalName t := liftM (canonicalName t : m CanonicalName)

end Orchestra
