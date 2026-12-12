import Orchestra.Config
import Orchestra.Utils.Http

/-!
# kleis's issuer endpoint, as a capability

`MonadKleis m` is the right to talk to the configured kleis: to POST to its own endpoints
(`/.kleis/v1/tokens`, `/derive`, `/revoke`) with orchestra's issuer credential, which mints and
revokes the tokens tasks run with, and to GET what kleis says about a token it issued (`/setup`,
`/card`) as that token's bearer.

As for the GitHub App (`Orchestra.Effects.GitHubApp`), the credential is in the instance
(`docs/effects.md`, §7.1). In production it is `KleisT`, a `ReaderT` over the `KleisConfig`, and
the `IO` entry points in `Orchestra.Kleis` run the generic code with `withKleis cfg do …`. There
is no `MonadKleis IO` instance.

The operations are kleis's endpoints, one request each, answering the status and the body.
Building the requests and reading the answers, refusals included, is `Orchestra.Kleis`'s generic
code, so a fake kleis runs it instead of replacing it. The `IO` implementation is the code
`Kleis` had inline before: `curl` straight to kleis, never through a proxy, with the issuer
credential read each time (`issuerCredential`).
-/

namespace Orchestra

/-- What shapes a request to kleis besides its subject: the grants a legacy mint asks for and the
    TTL a token gets unless its caller says otherwise. They are configuration (§3.4 of
    `docs/effects.md`), but they are read from the kleis being talked to (`kleisTerms`), so generic
    code cannot shape a request by one configuration and send it to another. -/
structure KleisTerms where
  grants : List String
  ttl : String
deriving Repr, Inhabited

/-- `cfg`'s grants and TTL. -/
def KleisConfig.terms (cfg : KleisConfig) : KleisTerms :=
  { grants := cfg.grants, ttl := cfg.ttl }

/-- Code that holds the kleis issuer credential: a reader over kleis's configuration. -/
abbrev KleisT := ReaderT KleisConfig

/-- Run `x` against the kleis configured by `cfg`, with its issuer credential. -/
def withKleis (cfg : KleisConfig) (x : KleisT m α) : m α :=
  x.run cfg

/-- Talking to kleis. -/
class MonadKleis (m : Type → Type) where
  /-- POST `body` (JSON) to kleis's endpoint `path` with the issuer credential. Answers the
      status and the body, whatever the status; throws when no answer arrived, or the issuer
      credential cannot be read. -/
  kleisPost : (path body : String) → m (Nat × String)
  /-- GET kleis's endpoint `path` as the bearer of `token`, a token kleis issued. Answers the
      status and the body, whatever the status; throws when no answer arrived. -/
  kleisGet : (path token : String) → m (Nat × String)
  /-- The grants and the TTL configured for this kleis. -/
  kleisTerms : m KleisTerms

export MonadKleis (kleisPost kleisGet kleisTerms)

namespace Kleis

/-- `url` without a trailing slash: what the requests below go to, and what `Orchestra.Kleis`
    takes the proxy's address and the CA from. -/
def base (cfg : KleisConfig) : String :=
  if cfg.url.endsWith "/" then (cfg.url.dropEnd 1).toString else cfg.url

/-- The issuer credential: from {name}`KleisConfig.issuerTokenFile` when there is one, read each
    time so a credential kleisd renewed there is picked up without a restart. -/
def issuerCredential (cfg : KleisConfig) : IO String := do
  match cfg.issuerTokenFile with
  | some f =>
    let text := (← IO.FS.readFile f).trimAscii.toString
    if text.isEmpty then throw (.userError s!"kleis's issuer credential file {f} is empty")
    return text
  | none => return cfg.issuerToken

/-- POST to one of kleis's own endpoints with the issuer credential. Directly, never through a
    proxy: the daemon's environment may have one set, and this request is to the proxy itself. -/
private def postAdmin (cfg : KleisConfig) (path body : String) : IO (Nat × String) := do
  -- The body on stdin with the credential, never in argv: a derive from a token carries that
  -- token, and `/proc/<pid>/cmdline` is readable by everyone on the host (`Http.dataConfig`).
  let (status, _, out) ← Utils.Http.curlFull
    #["--noproxy", "*", "-X", "POST", "-H", "Content-Type: application/json",
      s!"{base cfg}{path}"]
    (bearer := some (← issuerCredential cfg)) (data := some body)
  return (status, out)

/-- GET one of kleis's own endpoints as the bearer of `token`. Directly, never through a proxy,
    as `postAdmin` does. -/
private def getAsBearer (cfg : KleisConfig) (path token : String) : IO (Nat × String) := do
  let (status, _, out) ← Utils.Http.curlFull #["--noproxy", "*", s!"{base cfg}{path}"]
    (bearer := some token)
  return (status, out)

end Kleis

instance [Monad m] [MonadLiftT IO m] : MonadKleis (KleisT m) where
  kleisPost path body := do Kleis.postAdmin (← read) path body
  kleisGet path token := do Kleis.getAsBearer (← read) path token
  kleisTerms := return (← read).terms

instance (priority := low) (m n) [MonadLift m n] [MonadKleis m] : MonadKleis n where
  kleisPost p b := liftM (kleisPost p b : m (Nat × String))
  kleisGet p t := liftM (kleisGet p t : m (Nat × String))
  kleisTerms := liftM (kleisTerms : m KleisTerms)

end Orchestra
