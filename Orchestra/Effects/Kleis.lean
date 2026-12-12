import Lean.Data.Json
import Orchestra.Config
import Orchestra.Dirs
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

The operations are kleis's endpoints, one request each, answering the status and the body, and the
CA bundle a sandbox behind kleis trusts, which is kleis's CA with the system's roots.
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
  /-- The CA bundle a sandbox behind this kleis trusts: the system's roots and `ca`, the CA a
      derived token's setup names, or without one kleis's own (`ca_file`, else kleis's `/ca`
      with the issuer credential). Written under `<data>/kleis` once per content (`bundleOf`).
      Throws when kleis's CA cannot be read or the bundle cannot be written. -/
  kleisBundle : (ca : Option String) → m System.FilePath

export MonadKleis (kleisPost kleisGet kleisTerms kleisBundle)

namespace Kleis

/-- `url` without a trailing slash: what the requests below go to, and what `Orchestra.Kleis`
    takes the proxy's address and the CA from. -/
def base (cfg : KleisConfig) : String :=
  if cfg.url.endsWith "/" then (cfg.url.dropEnd 1).toString else cfg.url

/-- The issuer credential, given the text of {name}`KleisConfig.issuerTokenFile` when there is
    one (`fileText`): that text trimmed, refused when it is empty; else the configured token. -/
def issuerCredentialOf (cfg : KleisConfig) (fileText : Option String) : Except String String :=
  match cfg.issuerTokenFile, fileText with
  | some f, some raw =>
    let text := raw.trimAscii.toString
    if text.isEmpty then .error s!"kleis's issuer credential file {f} is empty" else .ok text
  | _, _ => .ok cfg.issuerToken

/-- The issuer credential: from {name}`KleisConfig.issuerTokenFile` when there is one, read each
    time so a credential kleisd renewed there is picked up without a restart. Private, as the
    requests that send it are: nothing outside this module reaches kleis around `MonadKleis`. -/
private def issuerCredential (cfg : KleisConfig) : IO String := do
  match issuerCredentialOf cfg (← cfg.issuerTokenFile.mapM IO.FS.readFile) with
  | .ok text => return text
  | .error e => throw (.userError e)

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

/-- The error kleis put in its answer, or the answer itself. -/
def errorOf (body : String) : String :=
  match Lean.Json.parse body >>= (·.getObjValAs? String "error") with
  | .ok e => e
  | .error _ => body.trimAscii.toString


/-- Where the system's CA bundle is, on the machines orchestra runs on. -/
private def systemBundle? : IO (Option System.FilePath) := do
  let fromEnv := (← IO.getEnv "NIX_SSL_CERT_FILE").toList ++ (← IO.getEnv "SSL_CERT_FILE").toList
  let candidates := fromEnv ++
    ["/etc/ssl/certs/ca-certificates.crt", "/etc/ssl/certs/ca-bundle.crt",
     "/etc/pki/tls/certs/ca-bundle.crt", "/etc/ssl/cert.pem"]
  for c in candidates do
    if ← System.FilePath.pathExists c then return some c
  return none

/-- The kleis CA, from `ca_file` or from the daemon. -/
private def caPem (cfg : KleisConfig) : IO String := do
  match cfg.caFile with
  | some f => IO.FS.readFile f
  | none =>
    let (status, _, out) ← Utils.Http.curlFull #["--noproxy", "*", s!"{base cfg}/.kleis/v1/ca"]
      (bearer := some (← issuerCredential cfg))
    if status != 200 then
      throw (.userError s!"could not fetch kleis's CA ({status}): {errorOf out}")
    return out

/-- A CA bundle for the sandbox: the system's roots and kleis's CA.

    Both, not kleis's alone. `SSL_CERT_FILE` *replaces* a program's trust store rather than adding
    to it, and not everything goes through the proxy: a host in `NO_PROXY`, or one the proxy lets
    through untouched, presents its real certificate, which only the system roots verify. Written
    once per content into orchestra's data directory, under a name derived from it. -/
private def bundleOf (kleisCa : String) : IO System.FilePath := do
  let system ← match ← systemBundle? with
    | some p => IO.FS.readFile p
    | none => do
      IO.eprintln "  [kleis] warning: no system CA bundle found; the sandbox will trust only kleis"
      pure ""
  -- Not twice: a daemon whose own trust store already holds kleis's CA keeps it as it is.
  let already := (system.splitOn kleisCa.trimAscii.toString).length > 1
  let contents := if already then system
    else system ++ (if system.endsWith "\n" || system.isEmpty then "" else "\n") ++ kleisCa
  let dir := (← Dirs.dataBase) / "kleis"
  IO.FS.createDirAll dir
  -- Named by its contents and never replaced: a sandbox is granted the file it was started with,
  -- and on landrun that grant is on the file itself, so replacing it under a running task would
  -- take its trust store away mid-run. A changed bundle — kleis's CA rotated, the system's roots
  -- updated — is a new file for the tasks that start after it.
  let digest := String.ofList ((toString (hash contents).toNat).toList.take 20)
  let path := dir / s!"ca-bundle-{digest}.pem"
  if !(← path.pathExists) then
    let tmp := dir / s!"ca-bundle-{digest}.pem.{← IO.monoNanosNow}"
    IO.FS.writeFile tmp contents
    IO.FS.rename tmp path
  return path

/-- `bundleOf` kleis's CA as `ca_file` or the daemon gives it: the bundle for the legacy path, and
    for a session opened before a token exists. -/
private def caBundle (cfg : KleisConfig) : IO System.FilePath := do
  bundleOf (← caPem cfg)

end Kleis

instance [Monad m] [MonadLiftT IO m] : MonadKleis (KleisT m) where
  kleisPost path body := do Kleis.postAdmin (← read) path body
  kleisGet path token := do Kleis.getAsBearer (← read) path token
  kleisTerms := return (← read).terms
  kleisBundle
    | some pem => Kleis.bundleOf pem
    | none => do Kleis.caBundle (← read)

instance (priority := low) (m n) [MonadLift m n] [MonadKleis m] : MonadKleis n where
  kleisPost p b := liftM (kleisPost p b : m (Nat × String))
  kleisGet p t := liftM (kleisGet p t : m (Nat × String))
  kleisTerms := liftM (kleisTerms : m KleisTerms)
  kleisBundle ca := liftM (kleisBundle ca : m System.FilePath)

end Orchestra
