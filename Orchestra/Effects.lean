import Orchestra.Effects.ApiClientStore
import Orchestra.Effects.Clock
import Orchestra.Effects.Config
import Orchestra.Effects.DaemonClient
import Orchestra.Effects.Git
import Orchestra.Effects.GitHubApp
import Orchestra.Effects.GitHubPat
import Orchestra.Effects.GitHubPoll
import Orchestra.Effects.IdentityStore
import Orchestra.Effects.IdGen
import Orchestra.Effects.InteractiveStore
import Orchestra.Effects.Kleis
import Orchestra.Effects.ListenerStore
import Orchestra.Effects.Logger
import Orchestra.Effects.MemoryDirs
import Orchestra.Effects.Process
import Orchestra.Effects.QueueStore
import Orchestra.Effects.ResidentStore
import Orchestra.Effects.RunStateStore
import Orchestra.Effects.Sandbox
import Orchestra.Effects.Secrets
import Orchestra.Effects.TaskStore
import Orchestra.Effects.TimeZones
import Orchestra.Effects.UsageProbe
import Orchestra.Effects.UsageStore
import Orchestra.Effects.Workspace

/-!
# Capability classes

The effects orchestra's functions need, each as a small typeclass with an `IO` instance that
behaves exactly as the code it was extracted from. Code written against these runs in `IO` in
production and in a fake world in the tests. The design, the families still to come and the
migration plan are in `docs/effects.md`.
-/
