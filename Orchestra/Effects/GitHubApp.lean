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

Fork resolution and the checkout's installation fallback (`GitHub.resolveFork`, `forkRepo`,
`probeWriteAccess`) use the same credential but belong to `TaskRunner`'s preparation of a task,
which is a later phase.
-/

namespace Orchestra

/-- The GitHub App credential: its id and the path of its private key. -/
structure GitHubApp where
  appId : Nat
  privateKeyPath : String

/-- Code that holds the App credential: a reader over it. -/
abbrev AppT := ReaderT GitHubApp

/-- Run `x` as the GitHub App `appId` with the private key at `privateKeyPath`. -/
def withApp (appId : Nat) (privateKeyPath : String) (x : AppT m α) : m α :=
  x.run { appId, privateKeyPath }

/-- Acting on GitHub as orchestra's GitHub App. -/
class MonadGitHubApp (m : Type → Type) where
  /-- A fresh installation token for `installationId`. Valid for an hour. -/
  installationToken : (installationId : Nat) → m String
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

export MonadGitHubApp (installationToken openPullRequestAsApp createRepository)

instance [Monad m] [MonadLiftT IO m] : MonadGitHubApp (AppT m) where
  installationToken installationId := do
    let app ← read
    let jwt ← GitHub.createJWT app.appId app.privateKeyPath
    GitHub.createInstallationToken jwt installationId
  openPullRequestAsApp installationId repo head base title body labels := do
    let app ← read
    let jwt ← GitHub.createJWT app.appId app.privateKeyPath
    let token ← GitHub.createInstallationToken jwt installationId
    GitHub.createPullRequestOnRepo token repo head base title body labels
  createRepository org name description isPrivate autoInit := do
    let app ← read
    GitHub.createRepoInOrg app.appId app.privateKeyPath org name description isPrivate autoInit

instance (priority := low) (m n) [MonadLift m n] [MonadGitHubApp m] : MonadGitHubApp n where
  installationToken i := liftM (installationToken i : m String)
  openPullRequestAsApp i r h b t bd l := liftM (openPullRequestAsApp i r h b t bd l : m String)
  createRepository o n d p a :=
    liftM (createRepository o n d p a : m (Repository × Except String String))

end Orchestra
