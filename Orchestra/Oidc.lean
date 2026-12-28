import Lean.Data.Json
import Orchestra.Secret
import Orchestra.Utils.Http

open Lean (Json)

/-!
# Logging in to the dashboard with an OpenID Connect provider

The dashboard's own credential is one shared password (`Orchestra.Secret`). That suits one
operator on one host, and it stays exactly as it is. This module adds a second way to obtain the
*same* session: send the browser to an OpenID Connect provider (Keycloak, Authentik, Dex,
Google, GitLab, …), let the person prove who they are there, and issue the session cookie when
the provider vouches for someone on an allowlist. Nothing downstream of the session changes: a
session obtained this way is indistinguishable from one obtained with the password, and the
`Authorization: Bearer <password>` path for scripts and the CLI is untouched.

It is off unless configured. With no issuer set, no route below answers anything but a `404`
and the login page shows the password form alone.

## The flow

The authorization code flow, with every protection the specifications recommend for a
confidential web client, because each one closes a different hole:

  * **`state`** ties the callback to a login *this server* started. The value is 256 random bits,
    kept server-side (`Pending`) and single-use, and it is also put in a cookie on the browser
    that started the flow (see *Cookies* in `Orchestra.Dashboard`). Both must agree. The
    server-side copy alone would accept a callback carrying the attacker's own `state` and `code`
    — a link that logs the victim in as the attacker, which is *login CSRF*. The cookie is what
    proves the browser finishing the flow is the one that began it.
  * **`nonce`** ties the ID token to that same login. It goes out in the authorization request
    and must come back inside the token, so a token minted for some other login — replayed, or
    injected by whoever controls the redirect — is refused.
  * **PKCE (S256)** ties the code to the verifier only this server holds. An authorization code
    travels through the browser, its history and possibly its extensions; on its own it is worth
    nothing to anyone who intercepts it, because redeeming it needs `code_verifier`, which never
    leaves this process. OAuth 2.1 makes PKCE mandatory for every client, confidential ones too.

The provider's endpoints come from `<issuer>/.well-known/openid-configuration`, fetched on the
first login and cached (`Runtime`). Its `issuer` must equal the configured one exactly (OIDC
Discovery §4.3), or a document served from the right host could still speak for another issuer.

## Why the ID token's signature is not checked

OIDC Core §3.1.3.7, step 6: "If the ID Token is received via direct communication between the
Client and the Token Endpoint (which it is in this flow), the TLS server validation MAY be used to
validate the issuer in place of checking the token signature."

That is the case here, and it is the choice made. The ID token is never taken from the browser:
it arrives in the body of a `POST` this server made itself to the token endpoint, over HTTPS,
with curl verifying the certificate (no `-k` anywhere), with no redirects followed, and to a URL
taken from a discovery document fetched the same way from the configured issuer. Whoever could
forge that response could equally have forged the JWKS a signature check would be made against.
Verifying RS256/ES256 here would mean an RSA and an elliptic-curve implementation in Lean or a
dependency on an external binary for every login, and a JWKS cache with key rotation — a large
surface to get wrong, defending against nothing the TLS connection does not already rule out.

What that choice requires is enforced rather than assumed: the issuer, and every endpoint
discovery names, must be `https://` (`isTrustedUrl`). The one exception is a provider on the
loopback interface, which is how a development provider runs and which no network attacker can
sit between. The claims are still checked (`validateClaims`): `iss`, `aud`/`azp`, `exp` and
`nonce`. TLS says the token came from the provider; the claims say it was minted for this client,
for this login, and is still current.

If the ID token ever has to be accepted from anywhere *other* than the token endpoint — the
implicit or hybrid flows, a token pasted by a script — this argument no longer holds, and the
signature has to be verified.

## Who may log in

Being able to authenticate at the provider is not the same as being allowed in: a Google or
GitLab.com issuer would otherwise admit every account in the world. So an allowlist is required
whenever OIDC is configured, and a person is admitted only if one of its entries matches:

  * `sub:<id>` — the provider's stable identifier for the account. The strongest form: it never
    changes and is never reassigned.
  * `email:<address>` — matched case-insensitively, and only when the token says
    `email_verified: true`. An unverified address is a string the user typed into the provider.
  * `group:<name>` — a value of the groups claim (`groups` by default, `--oidc-groups-claim` to
    rename it). The provider has to be configured to put it in the ID token; this module does not
    call the userinfo endpoint. Some providers do so only when the `groups` scope is requested,
    which is why the default scopes include it whenever there is a `group:` entry
    (`defaultScopes`).
-/

namespace Orchestra.Oidc

open Orchestra.Secret (constantTimeEq randomHex)

/-! ## Encodings

PKCE needs SHA-256 and base64url, reading the ID token needs base64url decoding, and the token
request is a form body. None of these is in the Lean standard library. They are small, and pinned
against published test vectors in `OrchestraTest.Oidc`, which is a better trade than spawning
`openssl` once per login. -/

private def sha256K : Array UInt32 := #[
  0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
  0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
  0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
  0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
  0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
  0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
  0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
  0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2]

private def rotr (x : UInt32) (n : UInt32) : UInt32 := (x >>> n) ||| (x <<< (32 - n))

/-- SHA-256 (FIPS 180-4) of a byte string. -/
def sha256 (msg : ByteArray) : ByteArray := Id.run do
  let bitLen := msg.size * 8
  let mut m := msg.push 0x80
  -- Pad with zeros to 56 mod 64, leaving room for the 64-bit length.
  let zeros := (64 + 56 - m.size % 64) % 64
  for _ in [0:zeros] do
    m := m.push 0
  for i in [0:8] do
    m := m.push ((bitLen >>> (8 * (7 - i))) % 256).toUInt8
  let mut h : Array UInt32 :=
    #[0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19]
  for chunk in [0:m.size / 64] do
    let mut w : Array UInt32 := Array.mkEmpty 64
    for t in [0:16] do
      let b := chunk * 64 + t * 4
      w := w.push ((m[b]!.toUInt32 <<< 24) ||| (m[b+1]!.toUInt32 <<< 16) |||
        (m[b+2]!.toUInt32 <<< 8) ||| m[b+3]!.toUInt32)
    for t in [16:64] do
      let s0 := rotr w[t-15]! 7 ^^^ rotr w[t-15]! 18 ^^^ (w[t-15]! >>> 3)
      let s1 := rotr w[t-2]! 17 ^^^ rotr w[t-2]! 19 ^^^ (w[t-2]! >>> 10)
      w := w.push (w[t-16]! + s0 + w[t-7]! + s1)
    let mut a := h[0]!
    let mut b := h[1]!
    let mut c := h[2]!
    let mut d := h[3]!
    let mut e := h[4]!
    let mut f := h[5]!
    let mut g := h[6]!
    let mut hh := h[7]!
    for t in [0:64] do
      let bigS1 := rotr e 6 ^^^ rotr e 11 ^^^ rotr e 25
      let ch := (e &&& f) ^^^ (~~~e &&& g)
      let temp1 := hh + bigS1 + ch + sha256K[t]! + w[t]!
      let bigS0 := rotr a 2 ^^^ rotr a 13 ^^^ rotr a 22
      let maj := (a &&& b) ^^^ (a &&& c) ^^^ (b &&& c)
      let temp2 := bigS0 + maj
      hh := g
      g := f
      f := e
      e := d + temp1
      d := c
      c := b
      b := a
      a := temp1 + temp2
    h := #[h[0]! + a, h[1]! + b, h[2]! + c, h[3]! + d,
           h[4]! + e, h[5]! + f, h[6]! + g, h[7]! + hh]
  let mut out := ByteArray.empty
  for word in h do
    out := out.push (word >>> 24).toUInt8 |>.push (word >>> 16).toUInt8
      |>.push (word >>> 8).toUInt8 |>.push word.toUInt8
  return out

private def base64Std : Array Char :=
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/".toList.toArray

private def base64Url : Array Char :=
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_".toList.toArray

/-- Base64, either the standard alphabet with `=` padding (RFC 4648 §4, for HTTP Basic) or the
    URL-safe one without padding (§5, which is what JWTs and PKCE use). -/
def base64Encode (bytes : ByteArray) (url : Bool := false) : String := Id.run do
  let alphabet := if url then base64Url else base64Std
  let mut out := ""
  let mut i := 0
  while i < bytes.size do
    let b0 := bytes[i]!.toNat
    let b1 := if i + 1 < bytes.size then bytes[i+1]!.toNat else 0
    let b2 := if i + 2 < bytes.size then bytes[i+2]!.toNat else 0
    let n := (b0 <<< 16) ||| (b1 <<< 8) ||| b2
    out := out.push alphabet[(n >>> 18) &&& 63]!
    out := out.push alphabet[(n >>> 12) &&& 63]!
    if i + 1 < bytes.size then out := out.push alphabet[(n >>> 6) &&& 63]!
    else if !url then out := out.push '='
    if i + 2 < bytes.size then out := out.push alphabet[n &&& 63]!
    else if !url then out := out.push '='
    i := i + 3
  return out

private def base64UrlValue? (c : Char) : Option Nat :=
  if 'A' ≤ c && c ≤ 'Z' then some (c.toNat - 'A'.toNat)
  else if 'a' ≤ c && c ≤ 'z' then some (c.toNat - 'a'.toNat + 26)
  else if '0' ≤ c && c ≤ '9' then some (c.toNat - '0'.toNat + 52)
  else if c == '-' then some 62
  else if c == '_' then some 63
  else none

/-- Decode base64url, with or without padding. `none` for anything that is not — a JWT segment
    that fails to decode is a malformed token, not something to guess at. -/
def base64UrlDecode (s : String) : Option ByteArray := do
  let chars := (s.toList.reverse.dropWhile (· == '=')).reverse
  -- One leftover character carries six bits, which is not a whole byte of anything.
  if chars.length % 4 == 1 then failure
  let vals ← chars.mapM base64UrlValue?
  let mut out := ByteArray.empty
  let mut acc := 0
  let mut bits := 0
  for v in vals do
    acc := ((acc <<< 6) ||| v) &&& 0xffffff
    bits := bits + 6
    if bits ≥ 8 then
      bits := bits - 8
      out := out.push ((acc >>> bits) &&& 0xff).toUInt8
  return out

private def hexUpper : Array Char := "0123456789ABCDEF".toList.toArray

/-- Percent-encode everything but RFC 3986's unreserved characters, byte by byte over UTF-8.

    Stricter than either a query string or a form body needs, which is the point: one encoder
    that is correct for both, rather than two that each know which characters their context
    happens to tolerate. -/
def formEncode (s : String) : String :=
  s.toUTF8.foldl (init := "") fun acc b =>
    let c := Char.ofNat b.toNat
    if b < 0x80 && (c.isAlphanum || c == '-' || c == '.' || c == '_' || c == '~') then acc.push c
    else acc.push '%' |>.push hexUpper[(b >>> 4).toNat]! |>.push hexUpper[(b &&& 15).toNat]!

/-- `k=v&k=v`, each side `formEncode`d. -/
def encodeParams (params : List (String × String)) : String :=
  "&".intercalate (params.map fun (k, v) => s!"{formEncode k}={formEncode v}")

/-- The PKCE `code_challenge` for a verifier: `BASE64URL(SHA256(ASCII(verifier)))`, RFC 7636 §4.2. -/
def pkceChallenge (verifier : String) : String :=
  base64Encode (sha256 verifier.toUTF8) (url := true)

/-! ## Configuration -/

/-- Who may log in. See the module docs for what each kind of entry means. -/
structure Allowlist where
  subjects : Array String := #[]
  /-- Lowercased: an address is matched case-insensitively. -/
  emails   : Array String := #[]
  groups   : Array String := #[]
deriving Repr, BEq, Inhabited

def Allowlist.isEmpty (a : Allowlist) : Bool :=
  a.subjects.isEmpty && a.emails.isEmpty && a.groups.isEmpty

/-- Parse `--oidc-allow`: entries separated by commas or newlines, each `sub:`, `email:` or
    `group:` and a value. Spaces inside a value are kept (a group may well be called
    "Orchestra Admins"); spaces around an entry are not.

    An entry this does not understand is an error rather than skipped. This list is the only
    thing standing between the provider's whole user base and the dashboard, and a typo that
    silently dropped an entry — or, worse, a misspelt kind that was read as something broader —
    is the wrong way for it to fail. -/
def parseAllowlist (raw : String) : Except String Allowlist := do
  let entries := ((raw.splitOn "\n").flatMap (·.splitOn ",")).map (·.trimAscii.toString)
    |>.filter (!·.isEmpty)
  let mut out : Allowlist := {}
  for e in entries do
    match e.splitOn ":" with
    | kind :: rest@(_ :: _) =>
      let value := (":".intercalate rest).trimAscii.toString
      if value.isEmpty then throw s!"allowlist entry '{e}' has no value after '{kind}:'"
      match kind.trimAscii.toString.toLower with
      | "sub"   => out := { out with subjects := out.subjects.push value }
      | "email" => out := { out with emails := out.emails.push value.toLower }
      | "group" => out := { out with groups := out.groups.push value }
      | other   =>
        throw s!"allowlist entry '{e}': unknown kind '{other}' (expected sub:, email: or group:)"
    | _ => throw s!"allowlist entry '{e}' must be written sub:<id>, email:<address> or group:<name>"
  return out

/-- A configured provider. Built only by `Config.ofSettings`, which checks every field. -/
structure Config where
  /-- Exactly as configured: it is compared verbatim with discovery's `issuer` and the token's
      `iss`, and a trailing slash is part of an issuer identifier. -/
  issuer       : String
  clientId     : String
  /-- `none` for a public client, which authenticates to the token endpoint by PKCE alone. -/
  clientSecret : Option String := none
  /-- Where the dashboard is reached from a browser, without a trailing slash. The redirect URI
      is built from it, so it has to be what the provider has registered, character for
      character. -/
  publicUrl    : String
  scopes       : Array String := #["openid", "email", "profile"]
  /-- What the login button calls the provider: "Log in with <displayName>". -/
  displayName  : String := "single sign-on"
  allow        : Allowlist
  groupsClaim  : String := "groups"

/-- `Repr` without the client secret, so that a config printed in a test failure or a debug line
    never carries it. -/
instance : Repr Config where
  reprPrec c _ := s!"Oidc.Config(issuer := {c.issuer}, clientId := {c.clientId}, \
clientSecret := {if c.clientSecret.isSome then "<set>" else "none"}, publicUrl := {c.publicUrl}, \
scopes := {c.scopes}, displayName := {c.displayName}, allow := {repr c.allow}, \
groupsClaim := {c.groupsClaim})"

/-- The redirect URI registered with the provider: the callback under the public URL. -/
def Config.redirectUri (c : Config) : String := c.publicUrl ++ "/api/oidc/callback"

/-- The authority part of an absolute `http(s)` URL — `host[:port]` — or `none`. -/
private def authorityOf (url : String) : Option String :=
  let rest? := if url.startsWith "https://" then some (url.drop 8).toString
    else if url.startsWith "http://" then some (url.drop 7).toString else none
  rest?.bind fun rest =>
    let auth := (rest.splitOn "/").headD ""
    let auth := (auth.splitOn "?").headD ""
    let auth := (auth.splitOn "#").headD ""
    if auth.isEmpty || auth.contains '@' then none else some auth

/-- Whether `url` names the loopback interface, where plain HTTP has no one to be intercepted by. -/
private def isLoopback (url : String) : Bool :=
  match authorityOf url with
  | none => false
  | some auth =>
    let host := if auth.startsWith "[" then ((auth.splitOn "]").headD "") ++ "]"
      else (auth.splitOn ":").headD ""
    host == "localhost" || host == "127.0.0.1" || host == "[::1]"

/-- Printable ASCII only. A URL from a discovery document ends up in a `Location` header, and a
    space or a line break there is at best an unusable redirect and at worst a header injection. -/
def isPlainUrl (url : String) : Bool :=
  url.all fun c => c.toNat > 0x20 && c.toNat < 0x7f

/-- Whether a provider URL may be trusted to authenticate the ID token: `https://`, or plain HTTP
    to the loopback interface. This is the condition the module docs' argument for skipping the
    signature check rests on, so it is applied to the issuer at start-up and to every endpoint
    discovery names. Userinfo in the URL (`user@host`) is refused outright: it is the classic way
    to make a URL read as one host and connect to another. -/
def isTrustedUrl (url : String) : Bool :=
  (authorityOf url).isSome && isPlainUrl url &&
    (url.startsWith "https://" || (url.startsWith "http://" && isLoopback url))

/-- The `--proto` argument curl is held to for a request to a provider URL: `=https`, except
    `=http` for the loopback exception `isTrustedUrl` makes.

    `isTrustedUrl` has already judged the URL as a string; this makes curl enforce the same thing
    on the connection it actually opens. The two can disagree — curl guesses a scheme for a URL
    without one, and speaks `file:`, `ftp:` and a dozen more — and when they do, the request should
    fail rather than go out over something that is not TLS, because TLS is what the module docs'
    argument for trusting the token endpoint's answer rests on. -/
def curlProtoArgs (url : String) : Array String :=
  if url.startsWith "http://" && isLoopback url then #["--proto", "=http"]
  else #["--proto", "=https"]

/-- The raw settings, as found in flags and the environment. Blank counts as absent, because
    `${VAR:-}` in a compose file sets a variable to the empty string. -/
structure Settings where
  issuer       : Option String := none
  clientId     : Option String := none
  clientSecret : Option String := none
  publicUrl    : Option String := none
  scopes       : Option String := none
  name         : Option String := none
  allow        : Option String := none
  groupsClaim  : Option String := none

private def nonBlank (s : Option String) : Option String :=
  s.bind fun v => let v := v.trimAscii.toString; if v.isEmpty then none else some v

private def stripTrailingSlashes (s : String) : String :=
  String.ofList (s.toList.reverse.dropWhile (· == '/')).reverse

/-- The scopes requested when `--oidc-scopes` is not given: `openid email profile`, and `groups`
    as well when the allowlist has a `group:` entry.

    Some providers put the groups claim in the ID token only when the `groups` scope asked for it
    (pyle does exactly that), so without it every `group:` entry would quietly never match and a
    person who should be let in would be told they are not on the allowlist. A provider that
    knows no such scope ignores it, as OAuth allows (RFC 6749 §3.3); one that refuses it instead
    is the case `--oidc-scopes` is for. -/
def defaultScopes (allow : Allowlist) : List String :=
  ["openid", "email", "profile"] ++ (if allow.groups.isEmpty then [] else ["groups"])

/-- Check the settings and build a `Config`, `none` when OIDC is simply not configured.

    Not configured means *nothing* was given. Anything given without an issuer is an error rather
    than a quiet "off": an operator who set an allowlist and a client id and mistyped the issuer
    variable meant to turn this on, and finding out from a login page with no button is worse than
    finding out from the start-up error. -/
def Config.ofSettings (s : Settings) : Except String (Option Config) := do
  let issuer := nonBlank s.issuer
  let clientId := nonBlank s.clientId
  let secret := nonBlank s.clientSecret
  let publicUrl := nonBlank s.publicUrl
  let scopes := nonBlank s.scopes
  let name := nonBlank s.name
  let allow := nonBlank s.allow
  let groupsClaim := nonBlank s.groupsClaim
  let oidcGiven := clientId.isSome || secret.isSome || scopes.isSome || name.isSome ||
    allow.isSome || groupsClaim.isSome
  let some issuer := issuer
    | if oidcGiven then throw "OIDC: settings were given but no issuer (--oidc-issuer / \
$ORCHESTRA_OIDC_ISSUER)" else return none
  unless isTrustedUrl issuer do
    throw s!"OIDC: the issuer must be an https:// URL (plain http only to localhost), got '{issuer}'"
  if issuer.contains '?' || issuer.contains '#' then
    throw s!"OIDC: the issuer may not carry a query or fragment, got '{issuer}'"
  let some clientId := clientId
    | throw "OIDC: no client id (--oidc-client-id / $ORCHESTRA_OIDC_CLIENT_ID)"
  let some publicUrl := publicUrl
    | throw "OIDC: no public URL (--public-url / $ORCHESTRA_PUBLIC_URL); the redirect URI \
is built from it"
  let publicUrl := stripTrailingSlashes publicUrl
  unless (authorityOf publicUrl).isSome do
    throw s!"OIDC: the public URL must be an absolute http:// or https:// URL, got '{publicUrl}'"
  if publicUrl.contains '?' || publicUrl.contains '#' then
    throw s!"OIDC: the public URL may not carry a query or fragment, got '{publicUrl}'"
  let some allowRaw := allow
    | throw "OIDC: no allowlist (--oidc-allow / $ORCHESTRA_OIDC_ALLOW). Without one, every \
account the provider has could log in; list who may, as sub:<id>, email:<address> or group:<name>"
  let allow ← parseAllowlist allowRaw |>.mapError (s!"OIDC: " ++ ·)
  if allow.isEmpty then throw "OIDC: the allowlist is empty"
  let scopeList := match scopes with
    | some given => (given.splitOn " ").filter (!·.isEmpty)
    | none => defaultScopes allow
  -- `openid` is what makes this an OpenID Connect request at all: without it the provider is
  -- free to answer as plain OAuth, with no ID token to check.
  let scopeList := if scopeList.contains "openid" then scopeList else "openid" :: scopeList
  return some {
    issuer, clientId, clientSecret := secret, publicUrl, scopes := scopeList.toArray,
    displayName := name.getD "single sign-on", allow,
    groupsClaim := groupsClaim.getD "groups" }

/-- What is configured but probably not what was meant, for the start-up log. Not errors: each
    can be right for some provider.

    Today that is one thing: `group:` entries with scopes, given explicitly, that leave out
    `groups`. The defaults add it (`defaultScopes`), but an explicit list is taken as written, and
    with a provider that releases the claim only on request no `group:` entry would ever match.
    Keycloak and others put groups in the token through a mapper instead, without any scope, and
    for them the warning is noise the operator can read past. -/
def Config.warnings (cfg : Config) : Array String :=
  if !cfg.allow.groups.isEmpty && !cfg.scopes.contains "groups" then
    let scopes := " ".intercalate cfg.scopes.toList
    #[s!"OIDC: the allowlist has group: entries, but the scopes requested ('{scopes}') do not \
include 'groups'. A provider that releases the '{cfg.groupsClaim}' claim only when that scope is \
requested (pyle does) will never match a group: entry; add 'groups' to --oidc-scopes / \
$ORCHESTRA_OIDC_SCOPES."]
  else #[]

/-- The env vars, beside the flags that take precedence over them. There is no flag for the
    client secret: `argv` is world-readable in `/proc`. -/
def envIssuer           : String := "ORCHESTRA_OIDC_ISSUER"
def envClientId         : String := "ORCHESTRA_OIDC_CLIENT_ID"
def envClientSecret     : String := "ORCHESTRA_OIDC_CLIENT_SECRET"
def envClientSecretFile : String := "ORCHESTRA_OIDC_CLIENT_SECRET_FILE"
def envPublicUrl        : String := "ORCHESTRA_PUBLIC_URL"
def envScopes           : String := "ORCHESTRA_OIDC_SCOPES"
def envName             : String := "ORCHESTRA_OIDC_NAME"
def envAllow            : String := "ORCHESTRA_OIDC_ALLOW"
def envGroupsClaim      : String := "ORCHESTRA_OIDC_GROUPS_CLAIM"

/-- Gather `Settings` from flags (by their long name, without `--`) and the environment, reading
    the client secret from a file when one is named. -/
def resolveSettings (flag : String → Option String) : IO Settings := do
  let pick (flagName env : String) : IO (Option String) := do
    if let some v := nonBlank (flag flagName) then return some v
    return nonBlank (← IO.getEnv env)
  let secretFile ← pick "oidc-client-secret-file" envClientSecretFile
  let secretEnv := nonBlank (← IO.getEnv envClientSecret)
  let clientSecret ← match secretFile, secretEnv with
    | some _, some _ =>
      throw (.userError s!"OIDC: the client secret is given both as a file and in \
${envClientSecret}; give one")
    | some path, none =>
      try pure (nonBlank (some (← IO.FS.readFile path)))
      catch e => throw (.userError s!"OIDC: cannot read the client secret file '{path}': {e}")
    | none, s => pure s
  return {
    issuer := ← pick "oidc-issuer" envIssuer
    clientId := ← pick "oidc-client-id" envClientId
    clientSecret
    publicUrl := ← pick "public-url" envPublicUrl
    scopes := ← pick "oidc-scopes" envScopes
    name := ← pick "oidc-name" envName
    allow := ← pick "oidc-allow" envAllow
    groupsClaim := ← pick "oidc-groups-claim" envGroupsClaim }

/-! ## Discovery -/

/-- What this module needs from a provider's discovery document. -/
structure Provider where
  authorizationEndpoint : String
  tokenEndpoint         : String
  /-- `token_endpoint_auth_methods_supported`; empty when the document leaves it out, which per
      OIDC Discovery §3 means `client_secret_basic`. -/
  authMethods           : Array String := #[]
deriving Repr

/-- Read a discovery document, refusing one that speaks for another issuer or names an endpoint
    that could not be trusted to authenticate the token (`isTrustedUrl`). -/
def parseDiscovery (cfg : Config) (doc : Json) : Except String Provider := do
  let str (k : String) : Except String String :=
    (doc.getObjValAs? String k).mapError fun _ => s!"the discovery document has no '{k}'"
  let issuer ← str "issuer"
  unless issuer == cfg.issuer do
    throw s!"the discovery document is for issuer '{issuer}', not the configured '{cfg.issuer}'"
  let authorizationEndpoint ← str "authorization_endpoint"
  let tokenEndpoint ← str "token_endpoint"
  for (k, url) in [("authorization_endpoint", authorizationEndpoint),
                   ("token_endpoint", tokenEndpoint)] do
    unless isTrustedUrl url do throw s!"the discovery document's {k} is not https: '{url}'"
  let authMethods := match doc.getObjValAs? (Array String) "token_endpoint_auth_methods_supported" with
    | .ok ms => ms
    | .error _ => #[]
  return { authorizationEndpoint, tokenEndpoint, authMethods }

/-- `<issuer>/.well-known/openid-configuration`. A trailing slash on the issuer is dropped before
    the path is appended (OIDC Discovery §4), and kept everywhere the issuer is compared. -/
def discoveryUrl (cfg : Config) : String :=
  stripTrailingSlashes cfg.issuer ++ "/.well-known/openid-configuration"

/-- Fetch and check the discovery document. -/
def fetchProvider (cfg : Config) : IO Provider := do
  let (status, _, body) ← Utils.Http.curlFull
    (curlProtoArgs (discoveryUrl cfg) ++ #["-H", "Accept: application/json", discoveryUrl cfg])
    (maxTime := 15)
  unless status == 200 do
    throw (.userError s!"OIDC discovery at {discoveryUrl cfg} answered {status}")
  let doc ← IO.ofExcept (Json.parse body |>.mapError (s!"OIDC discovery: not JSON: " ++ ·))
  IO.ofExcept (parseDiscovery cfg doc |>.mapError ("OIDC discovery: " ++ ·))

/-! ## The flow in progress -/

/-- One login that has been sent to the provider and not yet come back. Held in memory, like the
    sessions it turns into. -/
structure Pending where
  state    : String
  nonce    : String
  verifier : String
  /-- Epoch second after which the callback is refused. -/
  expires  : Int
deriving Repr, BEq

/-- How long a person has at the provider's login page. Long enough to find a second factor;
    short enough that an abandoned flow does not linger. -/
def pendingTtlSeconds : Nat := 600

/-- The most logins in flight at once. The route that starts one needs no credential, so without
    a bound anyone who can reach the port could grow this without limit; at the bound the oldest
    is dropped, which costs at most a restarted login. -/
def maxPending : Nat := 256

/-- Mint a fresh flow: 256 random bits each for `state`, `nonce` and the PKCE verifier. The
    verifier is 64 hex digits, inside RFC 7636's 43–128 unreserved characters. -/
def newPending (now : Int) : IO Pending := do
  return { state := ← randomHex 32, nonce := ← randomHex 32, verifier := ← randomHex 32,
           expires := now + pendingTtlSeconds }

/-- Add a flow to the store, pruning expired ones and dropping the oldest past `maxPending`. -/
def addPending (store : Array Pending) (p : Pending) (now : Int) : Array Pending :=
  let live := (store.filter (·.expires > now)).push p
  if live.size > maxPending then live.extract (live.size - maxPending) live.size else live

/-- Remove the flow `state` names and return it, if it is there and still current. Whatever
    happens next, it is gone from the store: a `state` is good for one callback, so a replayed one
    finds nothing. -/
def takePending (store : Array Pending) (state : String) (now : Int) :
    Option Pending × Array Pending :=
  let found := store.find? fun p => constantTimeEq p.state state
  let rest := store.filter fun p => p.expires > now && !constantTimeEq p.state state
  (found.filter (·.expires > now), rest)

/-- The URL the browser is sent to. -/
def authorizationUrl (cfg : Config) (prov : Provider) (p : Pending) : String :=
  let params := encodeParams [
    ("response_type", "code"),
    ("client_id", cfg.clientId),
    ("redirect_uri", cfg.redirectUri),
    ("scope", " ".intercalate cfg.scopes.toList),
    ("state", p.state),
    ("nonce", p.nonce),
    ("code_challenge", pkceChallenge p.verifier),
    ("code_challenge_method", "S256")]
  let sep := if prov.authorizationEndpoint.contains '?' then "&" else "?"
  prov.authorizationEndpoint ++ sep ++ params

/-! ## Redeeming the code -/

/-- How the client secret is presented to the token endpoint. -/
inductive ClientAuth where
  /-- No secret: a public client, held to PKCE alone. -/
  | none
  /-- `client_secret_post`: the secret in the form body. -/
  | post
  /-- `client_secret_basic`: HTTP Basic, the method discovery defaults to. -/
  | basic
deriving Repr, BEq, DecidableEq

/-- `client_secret_post` when the provider advertises it, since it needs no second encoding layer;
    otherwise Basic, which is what an absent list means. -/
def clientAuthFor (cfg : Config) (prov : Provider) : ClientAuth :=
  if cfg.clientSecret.isNone then .none
  else if prov.authMethods.contains "client_secret_post" then .post
  else .basic

/-- The token request's form body. Carries the secret under `client_secret_post`, so it is
    handed to curl over stdin, never as an argument. -/
def tokenRequestBody (cfg : Config) (auth : ClientAuth) (code verifier : String) : String :=
  encodeParams <| [
    ("grant_type", "authorization_code"),
    ("code", code),
    ("redirect_uri", cfg.redirectUri),
    ("client_id", cfg.clientId),
    ("code_verifier", verifier)] ++
    (match auth, cfg.clientSecret with
     | .post, some s => [("client_secret", s)]
     | _, _ => [])

/-- The `Authorization: Basic` value for `client_secret_basic`. RFC 6749 §2.3.1 has both halves
    form-encoded before they are joined, which is what keeps a `:` in a secret from being read as
    the separator. -/
def basicAuthorization (clientId secret : String) : String :=
  "Basic " ++ base64Encode s!"{formEncode clientId}:{formEncode secret}".toUTF8

/-- Redeem the code at the token endpoint and return the raw ID token.

    The response is taken at its word only because of where it came from: this process's own
    HTTPS connection to the endpoint discovery named. See the module docs. -/
def exchangeCode (cfg : Config) (prov : Provider) (code verifier : String) : IO String := do
  let auth := clientAuthFor cfg prov
  let extra := match auth, cfg.clientSecret with
    | .basic, some s =>
      s!"header = \"Authorization: {Utils.Http.configEscape (basicAuthorization cfg.clientId s)}\"\n"
    | _, _ => ""
  let (status, _, body) ← Utils.Http.curlFull
    (curlProtoArgs prov.tokenEndpoint ++ #["-H", "Accept: application/json",
      "-H", "Content-Type: application/x-www-form-urlencoded", prov.tokenEndpoint])
    (maxTime := 15) (data := some (tokenRequestBody cfg auth code verifier)) (extraConfig := extra)
  -- The body of a refusal is the provider's sentence about what was wrong (`invalid_grant`, a
  -- redirect URI mismatch), and it carries nothing secret: it is worth the operator's log.
  unless status == 200 do
    throw (.userError s!"the token endpoint answered {status}: {body.trimAscii}")
  let j ← IO.ofExcept (Json.parse body |>.mapError (s!"the token response is not JSON: " ++ ·))
  match j.getObjValAs? String "id_token" with
  | .ok t => return t
  | .error _ => throw (.userError "the token response carries no id_token (is 'openid' among \
the scopes the client may request?)")

/-! ## The ID token -/

/-- The payload of a compact JWS, as JSON. The signature segment is not looked at; see the
    module docs for why that is sound here and nowhere else. -/
def decodeJwtPayload (token : String) : Except String Json := do
  let parts := token.splitOn "."
  unless parts.length == 3 do throw "the ID token is not a JWT (expected three dot-separated parts)"
  let some bytes := base64UrlDecode parts[1]! | throw "the ID token's payload is not base64url"
  let some text := String.fromUTF8? bytes | throw "the ID token's payload is not UTF-8"
  Json.parse text

/-- Who the provider says logged in. -/
structure Identity where
  sub           : String
  email         : Option String := none
  emailVerified : Bool := false
  groups        : Array String := #[]
  name          : Option String := none
deriving Repr, BEq

/-- How far a clock may disagree with the provider's before `exp` is enforced against it. -/
def clockSkewSeconds : Int := 60

/-- A NumericDate (RFC 7519 §2): seconds, possibly fractional. Floored. -/
private def numericDate? (j : Json) : Option Int :=
  match j with
  | .num n =>
    let scale : Int := (10 : Int) ^ n.exponent
    some (if n.mantissa ≥ 0 then n.mantissa / scale else -((-n.mantissa + scale - 1) / scale))
  | _ => none

/-- Check an ID token's claims against the login that asked for it (OIDC Core §3.1.3.7), and
    read out who it is for.

      * `iss` must be the configured issuer, exactly.
      * `aud` must contain the client id. When there is more than one audience `azp` must be
        present, and whenever `azp` is present it must be the client id: a token minted for
        another client of the same provider is not a login to this one.
      * `exp` must be in the future, give or take `clockSkewSeconds`.
      * `nonce` must be the one this flow sent.

    `email_verified` is accepted as the boolean the spec says and also as the string `"true"`,
    which some providers send; anything else is "not verified". -/
def validateClaims (cfg : Config) (nonce : String) (now : Int) (claims : Json) :
    Except String Identity := do
  let str (k : String) : Option String := (claims.getObjValAs? String k).toOption
  let some iss := str "iss" | throw "the ID token has no 'iss'"
  unless iss == cfg.issuer do throw s!"the ID token was issued by '{iss}', not '{cfg.issuer}'"
  let auds : Array String ← match claims.getObjVal? "aud" with
    | .ok (.str a) => pure #[a]
    | .ok (.arr as) => as.mapM fun a => match a with
      | .str s => pure s
      | _ => throw "the ID token's 'aud' holds something that is not a string"
    | _ => throw "the ID token has no 'aud'"
  unless auds.contains cfg.clientId do
    throw s!"the ID token is for {auds}, not this client"
  match str "azp" with
  | some azp => unless azp == cfg.clientId do
      throw s!"the ID token was issued to '{azp}', not this client"
  | none => if auds.size > 1 then throw "the ID token has several audiences and no 'azp'"
  let some exp := (claims.getObjVal? "exp").toOption.bind numericDate?
    | throw "the ID token has no 'exp'"
  unless now < exp + clockSkewSeconds do throw "the ID token has expired"
  let some got := str "nonce" | throw "the ID token carries no 'nonce'"
  unless constantTimeEq got nonce do throw "the ID token's 'nonce' is not this login's"
  let some sub := str "sub" | throw "the ID token has no 'sub'"
  if sub.isEmpty then throw "the ID token's 'sub' is empty"
  let emailVerified := match claims.getObjVal? "email_verified" with
    | .ok (.bool b) => b
    | .ok (.str s) => s == "true"
    | _ => false
  let groups := match claims.getObjVal? cfg.groupsClaim with
    | .ok (.arr gs) => gs.filterMap fun g => match g with | .str s => some s | _ => none
    | .ok (.str g) => #[g]
    | _ => #[]
  return { sub, email := str "email", emailVerified, groups,
           name := (str "preferred_username").orElse fun _ => str "email" }

/-- Whether an identity is on the allowlist. -/
def Allowlist.admits (a : Allowlist) (id : Identity) : Bool :=
  a.subjects.contains id.sub ||
  (id.emailVerified && id.email.any fun e => a.emails.contains e.toLower) ||
  id.groups.any a.groups.contains

/-- The callback once the code is in hand: redeem it, read the token and check its claims.
    The allowlist is applied by the caller, which answers a person who is not on it differently
    from a login that failed. Any failure is thrown, with a message for the operator's log. -/
def redeem (cfg : Config) (prov : Provider) (p : Pending) (code : String) (now : Int) :
    IO Identity := do
  let token ← exchangeCode cfg prov code p.verifier
  let claims ← IO.ofExcept (decodeJwtPayload token)
  IO.ofExcept (validateClaims cfg p.nonce now claims)

/-- An identity as the operator's log says it. -/
def Identity.describe (id : Identity) : String :=
  let email := match id.email with
    | some e => s!", email={e}{if id.emailVerified then "" else " (unverified)"}"
    | none => ""
  let groups := if id.groups.isEmpty then "" else s!", groups={id.groups.toList}"
  s!"sub={id.sub}{email}{groups}"

/-! ## Starting a login, under load

`GET /api/oidc/login` needs no credential — it is how one is obtained — and each request does two
things that cost something: it adds a flow to a store bounded at `maxPending`, which drops the
oldest when full, and it may fetch the discovery document. Unchecked, the first lets anyone who can
reach the port push other people's logins out of the store faster than they can come back from the
provider, and the second turns each request into a fifteen-second `curl` while the provider is
down. A per-address rate limit answers the first, and remembering a failed discovery for a little
while answers the second. -/

/-- How many logins one client address may start per `loginRateWindowSeconds`.

    A person needs one, or a few after a mistyped password at the provider. At this rate one
    address can hold at most `loginRateLimit * pendingTtlSeconds / loginRateWindowSeconds` = 100
    flows at a time, under half of `maxPending`: evicting someone else's login takes several
    addresses, not one loop. -/
def loginRateLimit : Nat := 10

def loginRateWindowSeconds : Int := 60

/-- The most addresses tracked at once. The table is filled by uncredentialed requests too, so it
    is bounded for the reason `maxPending` is; at the bound the oldest window is forgotten, which
    at worst lets that address start a few more logins early. -/
def maxRateKeys : Nat := 4096

/-- Logins one address has started in the current window. -/
structure RateWindow where
  key   : String
  /-- Epoch second the window opened; it closes `loginRateWindowSeconds` later. -/
  start : Int
  count : Nat
deriving Repr, BEq, Inhabited

/-- Count a login started by `key` at `now`: `true` with the updated table if it is allowed,
    `false` (and the table, pruned) if `key` has used up its window.

    A fixed window rather than a sliding one: at a window's edge an address can get in two
    windows' worth in quick succession, which still leaves the bound in `loginRateLimit` far from
    `maxPending`, and in exchange there is one counter per address instead of a timestamp per
    login. -/
def rateLimitAllow (table : Array RateWindow) (key : String) (now : Int) :
    Bool × Array RateWindow :=
  let live := table.filter (·.start + loginRateWindowSeconds > now)
  match live.findIdx? (·.key == key) with
  | some i =>
    let w := live[i]!
    if w.count ≥ loginRateLimit then (false, live)
    else (true, live.set! i { w with count := w.count + 1 })
  | none =>
    -- Windows are appended as they open, so the front of the table is the oldest.
    let live := live.push { key, start := now, count := 1 }
    (true, if live.size > maxRateKeys then live.extract (live.size - maxRateKeys) live.size
           else live)

/-- Whether `key` has used up its window in `table` at `now`, without counting anything. -/
def rateLimitExhausted (table : Array RateWindow) (key : String) (now : Int) : Bool :=
  table.any fun w => w.key == key && w.start + loginRateWindowSeconds > now && w.count ≥ loginRateLimit

/-- A dotted IPv4 address as a number, or `none`. -/
private def ipv4ToNat? (addr : String) : Option Nat :=
  match (addr.splitOn ".").mapM String.toNat? with
  | some [a, b, c, d] =>
    if a < 256 && b < 256 && c < 256 && d < 256 then some (((a * 256 + b) * 256 + c) * 256 + d)
    else none
  | _ => none

/-- `addr` with an IPv4-mapped IPv6 address (`::ffff:a.b.c.d`, as a dual-stack socket reports an
    IPv4 peer) written as the IPv4 address it is; anything else unchanged. -/
def unmapIpv4 (addr : String) : String :=
  let lower := addr.toLower
  let prefix_ := "::ffff:"
  if lower.startsWith prefix_ then
    let rest := (lower.drop prefix_.length).toString
    if (ipv4ToNat? rest).isSome then rest else addr
  else addr

/-- Whether `addr` is matched by the trusted-proxy entry `entry`: the same address, or, for an
    IPv4 `a.b.c.d/n`, one inside that network. An IPv4-mapped IPv6 address on either side is taken
    as the IPv4 address it maps (`unmapIpv4`). -/
def proxyEntryMatches (entry addr : String) : Bool :=
  let entry := unmapIpv4 entry
  let addr := unmapIpv4 addr
  match entry.splitOn "/" with
  | [net, bits] =>
    match ipv4ToNat? net, bits.toNat?, ipv4ToNat? addr with
    | some n, some k, some a =>
      k ≤ 32 && a / 2 ^ (32 - k) == n / 2 ^ (32 - k)
    | _, _, _ => false
  | _ => entry == addr

/-- Parse `--trusted-proxy`: addresses or IPv4 networks (`a.b.c.d/n`), separated by commas or
    whitespace. -/
def parseTrustedProxies (s : String) : List String :=
  ((s.map fun c => if c.isWhitespace then ',' else c).splitOn ",").filter (!·.isEmpty)

/-- The address a login is counted against: the connection's peer — unless the peer is one of the
    `trusted` proxies (`--trusted-proxy`), which speaks for everyone behind it, so that one shared
    count would let a single flood lock every person out. Then the address that proxy saw is used:
    the *last* entry of `X-Forwarded-For`, which is the one the proxy appended. Earlier entries are
    whatever the client chose to send and are ignored.

    A peer that is not listed has its header ignored, whatever its address: the header is the
    client's to write, and honouring it from anyone would let every client pick its own key and so
    escape the limit. Nothing is trusted by default. -/
def clientKey (peer : Option String) (forwardedFor : Option String)
    (trusted : List String := []) : String :=
  let peer := peer.getD "unknown"
  if !trusted.any (proxyEntryMatches · peer) then peer
  else
    let last := forwardedFor.bind fun h =>
      ((h.splitOn ",").map (·.trimAscii.toString)).getLast?.filter (!·.isEmpty)
    last.getD peer

/-! ## Runtime state -/

/-- How long a fetched discovery document is reused. Providers rotate endpoints rarely; an hour
    means a change is picked up the same day without a fetch per login. -/
def discoveryTtlSeconds : Int := 3600

/-- How long a failed discovery is remembered. Each attempt can take `fetchProvider`'s fifteen
    seconds against a provider that does not answer, and the route that triggers it needs no
    credential; for this long every login is told "unavailable" at once instead. Short enough
    that a provider back from a restart is noticed before anyone gives up on it. -/
def discoveryFailureTtlSeconds : Int := 30

/-- The provider as the server holds it: its configuration, the discovery document once fetched
    (or the last failure to fetch it), the logins in flight and the per-address counts of logins
    started. -/
structure Runtime where
  cfg      : Config
  provider : IO.Ref (Option (Provider × Int))
  /-- The message of the last failed discovery and when it failed. -/
  failure  : IO.Ref (Option (String × Int))
  pending  : IO.Ref (Array Pending)
  starts   : IO.Ref (Array RateWindow)

def Runtime.new (cfg : Config) : IO Runtime := do
  return { cfg, provider := ← IO.mkRef none, failure := ← IO.mkRef none,
           pending := ← IO.mkRef #[], starts := ← IO.mkRef #[] }

/-- The provider's endpoints, from the cache or freshly fetched. A failed fetch is remembered for
    `discoveryFailureTtlSeconds` and rethrown without a new attempt until then; after that, the
    next login tries again. `fetch` is there for the tests. -/
def Runtime.getProvider (rt : Runtime) (now : Int)
    (fetch : Config → IO Provider := fetchProvider) : IO Provider := do
  if let some (p, fetched) ← rt.provider.get then
    if now < fetched + discoveryTtlSeconds then return p
  if let some (msg, failed) ← rt.failure.get then
    if now < failed + discoveryFailureTtlSeconds then
      throw (.userError s!"{msg} (cached; retried {failed + discoveryFailureTtlSeconds - now}s \
from now)")
  try
    let p ← fetch rt.cfg
    rt.provider.set (some (p, now))
    rt.failure.set none
    return p
  catch e =>
    rt.failure.set (some (toString e, now))
    throw e

/-- Count a login started from `key` against its limit; `false` when it is over. -/
def Runtime.allowStart (rt : Runtime) (key : String) (now : Int) : IO Bool :=
  rt.starts.modifyGet (rateLimitAllow · key now)

end Orchestra.Oidc
