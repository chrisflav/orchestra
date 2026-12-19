import Orchestra.Effects.GitHubApp
import Orchestra.Effects.Logger

/-!
# Where a task pushes

A task that writes needs a repository the GitHub App can push to. When the App can push to the
task's target, that is the target itself; otherwise it is a fork of the target in the configured
`default_organization`. `GitHub.resolveForkWith` is that decision, generic over the App's
capability (`MonadGitHubApp`) and the log, so it runs against a fake GitHub in the tests;
`GitHub.resolveFork` is the daemon's `IO` entry, with the App credential from the configuration.
-/

namespace Orchestra.GitHub

/-- Resolve which repository a task with `target` as its upstream / pull-request destination
    should push to, or `none` when it cannot be dispatched. A resolution already reached in this
    process is reused (`rememberedFork`); otherwise:

    - the App can push to `target` → `some target` (work on it directly, no fork).
    - cannot push, `defaultOrganization` set → fork it into that org and return the fork.
    - cannot push, no `defaultOrganization` → `none` (nothing to fork into).
    - `canPush` could not tell → `none`.

    Only successes are remembered. Never throws: a fork that fails is logged and yields `none` like
    the other skip cases, so the caller has a single "cannot dispatch" branch to handle. Every
    branch logs its reason, so `[fork]` is one stream to go looking in. -/
def resolveForkWith [Monad m] [MonadExceptOf IO.Error m] [MonadGitHubApp m] [MonadLogger m]
    (defaultOrganization : Option String) (target : Repository) : m (Option Repository) := do
  if let some fork ← rememberedFork target then
    return some fork
  let resolved ← match ← canPush target with
    | some true =>
      pure (some target)
    | some false =>
      match defaultOrganization with
      | some org =>
        try
          logLine s!"[fork] the GitHub App cannot push to {target}; forking into '{org}'"
          let fork ← forkInto target org
          logLine s!"[fork] using fork {fork} (upstream {target})"
          pure (some fork)
        catch e : IO.Error =>
          logLine s!"[fork] could not fork {target} into '{org}': {e}; skipping"
          pure none
      | none =>
        logLine s!"[fork] the GitHub App cannot push to {target} and no default_organization \
          is configured to fork into; skipping"
        pure none
    | none =>
      logLine s!"[fork] could not determine whether the GitHub App can push to {target} after \
        retrying; skipping"
      pure none
  if let some fork := resolved then
    rememberFork target fork
  return resolved

/-- `resolveForkWith` as the App configured in `appConfig`, with its `default_organization`,
    creating a fork the App cannot with the repository's PAT (`AppConfig.patFor`). -/
def resolveFork (appConfig : AppConfig) (target : Repository) : IO (Option Repository) :=
  withApp appConfig.appId appConfig.privateKeyPath (forkPat := appConfig.patFor) <|
    resolveForkWith appConfig.defaultOrganization target

end Orchestra.GitHub
