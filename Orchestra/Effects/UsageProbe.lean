import Orchestra.Utils.Http

/-!
# The usage probe, as a capability

`MonadUsageProbe m` is the right to spend one agent authentication source's OAuth token on a
request to the model provider: the `max_tokens: 1` inference call `Usage.fetchUtilization` reads
the rate-limit headers off. It is deliberately not a general "HTTP" class. What a request can do
is decided by the credential it carries, and a function that may poll a subscription has no
business holding the GitHub PAT; see "split by authority" in `docs/effects.md`.

The `IO` instance is `Utils.Http.postBearerFull`, which throws on a transport failure (curl could
not connect, wrote no status). A test instance answers from a script and records what was sent,
so a test can count the requests a code path spent.
-/

namespace Orchestra

/-- One HTTP response: status, headers (lower-cased names), body. -/
abbrev HttpResponse := Nat × Array (String × String) × String

/-- POSTing a request authenticated by an agent source's bearer token. -/
class MonadUsageProbe (m : Type → Type) where
  /-- POST `body` to `url` with `Authorization: Bearer token` and the given extra header lines.
      Throws when no response arrived at all; any response, whatever its status, is returned. -/
  postProbe : (url token body : String) → (extraHeaders : Array String) → m HttpResponse

export MonadUsageProbe (postProbe)

instance : MonadUsageProbe IO where
  postProbe url token body extraHeaders :=
    Utils.Http.postBearerFull url token body (extraHeaders := extraHeaders)

instance (priority := low) (m n) [MonadLift m n] [MonadUsageProbe m] : MonadUsageProbe n where
  postProbe u t b h := liftM (postProbe u t b h : m HttpResponse)

end Orchestra
