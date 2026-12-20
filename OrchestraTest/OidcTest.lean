import OrchestraTest.TestM
import Orchestra

open Lean (Json)
open Orchestra
open Orchestra.Oidc

namespace OrchestraTest.Oidc

/-!
# Logging in through an OpenID Connect provider

Everything here runs without a provider: the encodings PKCE and the ID token need, reading the
configuration, the store of logins in flight, the requests the server builds, and every check an
ID token has to pass before it turns into a session. The one part left out is the two HTTPS
requests themselves, which are `Utils.Http.curlFull` and nothing of this module's.
-/

private def hex (b : ByteArray) : String :=
  String.join (b.toList.map fun x =>
    let d := "0123456789abcdef".toList.toArray
    String.ofList [d[x.toNat >>> 4]!, d[x.toNat &&& 15]!])

private def contains (s sub : String) : Bool := (s.splitOn sub).length > 1

private def sha256Hex (s : String) : String := hex (sha256 s.toUTF8)

/-! ## Encodings -/

@[test]
def sha256_matchesPublishedVectors : Test := do
  TestM.assertEqual (sha256Hex "")
    "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
  TestM.assertEqual (sha256Hex "abc")
    "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
  TestM.assertEqual (sha256Hex "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq")
    "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"
    (msg := "the two-block vector from FIPS 180-2")
  -- The lengths either side of the padding boundary, where an off-by-one in the padding lands.
  let a (n : Nat) := String.ofList (List.replicate n 'a')
  TestM.assertEqual (sha256Hex (a 55))
    "9f4390f8d30c2dd92ec9f095b65e2b9ae9b0a925a5258e241c9f1e910f734318" (msg := "55 bytes: one block")
  TestM.assertEqual (sha256Hex (a 56))
    "b35439a4ac6f0948b6d6f9e3c6af0f5f590ce20f1bde7090ef7970686ec6738a" (msg := "56 bytes: two blocks")
  TestM.assertEqual (sha256Hex (a 64))
    "ffe054fe7ae0cb6dc65c3af9b61d5209f439851db43d0ba5997337df154668eb" (msg := "exactly one block")
  TestM.assertEqual (sha256Hex (a 119))
    "31eba51c313a5c08226adf18d4a359cfdfd8d2e816b13f4af952f7ea6584dcfb"
  TestM.assertEqual (sha256Hex "pässwörd")
    "46970bef70aced8123f0d5d094717e2a5cd412041e03b26376049fe65b2834a4"
    (msg := "hashed as UTF-8 bytes")

@[test]
def base64_matchesRfc4648 : Test := do
  -- RFC 4648 §10.
  for (plain, enc) in [("", ""), ("f", "Zg=="), ("fo", "Zm8="), ("foo", "Zm9v"),
                       ("foob", "Zm9vYg=="), ("fooba", "Zm9vYmE="), ("foobar", "Zm9vYmFy")] do
    TestM.assertEqual (base64Encode plain.toUTF8) enc (msg := s!"base64 of '{plain}'")
    TestM.assertEqual (base64Encode plain.toUTF8 (url := true)) (enc.replace "=" "")
      (msg := s!"base64url of '{plain}' carries no padding")
    TestM.assertEqual ((base64UrlDecode enc).map hex) (some (hex plain.toUTF8))
      (msg := s!"decoding '{enc}' with its padding")
    TestM.assertEqual ((base64UrlDecode (enc.replace "=" "")).map hex) (some (hex plain.toUTF8))
      (msg := s!"decoding '{enc}' without it")
  -- The two characters where the alphabets differ.
  let bytes := ByteArray.mk #[0xfb, 0xff, 0xbf]
  TestM.assertEqual (base64Encode bytes) "+/+/"
  TestM.assertEqual (base64Encode bytes (url := true)) "-_-_"
  TestM.assertEqual ((base64UrlDecode "-_-_").map hex) (some (hex bytes))
  TestM.assertEqual ((base64UrlDecode "+/+/").map hex) none
    (msg := "the standard alphabet is not base64url")
  TestM.assertEqual ((base64UrlDecode "abcde").map hex) none
    (msg := "a length that leaves six spare bits is not an encoding of anything")

@[test]
def formEncode_leavesOnlyUnreservedCharacters : Test := do
  TestM.assertEqual (formEncode "AZaz09-._~") "AZaz09-._~"
  TestM.assertEqual (formEncode "a b&c=d+e/f?g#h") "a%20b%26c%3Dd%2Be%2Ff%3Fg%23h"
  TestM.assertEqual (formEncode "é") "%C3%A9" (msg := "encoded byte by byte over UTF-8")
  TestM.assertEqual (encodeParams [("a", "1 2"), ("b&", "x")]) "a=1%202&b%26=x"

@[test]
def pkceChallenge_matchesRfc7636 : Test := do
  -- RFC 7636, Appendix B.
  TestM.assertEqual (pkceChallenge "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk")
    "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM"

/-! ## Configuration -/

private def fullSettings : Settings := {
  issuer := some "https://id.example.com/realms/main"
  clientId := some "orchestra"
  clientSecret := some "s3cret"
  publicUrl := some "https://orchestra.example.com/"
  allow := some "email:Alice@Example.com, sub:1234, group:Orchestra Admins" }

private def configOf (s : Settings) : Except String (Option Config) := Config.ofSettings s

private def expectConfig (s : Settings) (what : String) : TestM (Option Config) := do
  match configOf s with
  | .ok (some c) => return some c
  | .ok none => TestM.fail s!"{what}: OIDC came out disabled"; return none
  | .error e => TestM.fail s!"{what}: rejected: {e}"; return none

private def expectRejected (s : Settings) (what : String) (mentions : String) : Test := do
  match configOf s with
  | .error e =>
    TestM.assert ((e.splitOn mentions).length > 1)
      (msg := s!"{what}: the error should mention '{mentions}', got: {e}")
  | .ok _ => TestM.fail s!"{what}: accepted, but should have been refused"

private def config! : Config :=
  match configOf fullSettings with
  | .ok (some c) => c
  -- Unreachable while `fullSettings` parses, which `config_readsEveryField` checks.
  | _ => { issuer := "", clientId := "", publicUrl := "", allow := {} }

@[test]
def config_absentMeansOff : Test := do
  match configOf {} with
  | .ok none => pure ()
  | _ => TestM.fail "no settings at all must leave OIDC off, exactly as before"
  -- A compose file's `${VAR:-}` sets a variable to the empty string, and that is not a setting.
  match configOf { issuer := some "", clientId := some "  ", allow := some "" } with
  | .ok none => pure ()
  | _ => TestM.fail "blank settings are absent settings"

@[test]
def config_readsEveryField : Test := do
  let some c ← expectConfig fullSettings "the full settings" | return
  TestM.assertEqual c.issuer "https://id.example.com/realms/main"
  TestM.assertEqual c.clientId "orchestra"
  TestM.assertEqual c.clientSecret (some "s3cret")
  TestM.assertEqual c.publicUrl "https://orchestra.example.com"
    (msg := "the trailing slash goes, so the redirect URI has exactly one")
  TestM.assertEqual c.redirectUri "https://orchestra.example.com/api/oidc/callback"
  TestM.assertEqual c.scopes #["openid", "email", "profile", "groups"]
    (msg := "the default scopes, with groups because the allowlist has a group: entry")
  TestM.assertEqual c.displayName "single sign-on"
  TestM.assertEqual c.groupsClaim "groups"
  TestM.assertEqual c.allow.emails #["alice@example.com"] (msg := "emails are lowercased")
  TestM.assertEqual c.allow.subjects #["1234"]
  TestM.assertEqual c.allow.groups #["Orchestra Admins"] (msg := "a space inside a value stays")
  TestM.assert (!contains (reprStr c) "s3cret")
    (msg := "the client secret never appears in a printed config")

@[test]
def config_scopesAlwaysIncludeOpenid : Test := do
  let some c ← expectConfig { fullSettings with scopes := some "email groups" } "custom scopes"
    | return
  TestM.assertEqual c.scopes #["openid", "email", "groups"]
    (msg := "without openid the provider would answer as plain OAuth, with no ID token")
  let some c ← expectConfig { fullSettings with scopes := some "profile openid" } "openid given"
    | return
  TestM.assertEqual c.scopes #["profile", "openid"] (msg := "not added twice")

@[test]
def config_requestsGroupsOnlyWhenNeededAndNotOverridden : Test := do
  let some c ← expectConfig { fullSettings with allow := some "email:a@b.c, sub:1" }
    "no group: entries" | return
  TestM.assertEqual c.scopes #["openid", "email", "profile"]
    (msg := "no group: entry, so no groups scope to ask for")
  TestM.assertEqual c.warnings #[] (msg := "and nothing to warn about")
  let some c ← expectConfig fullSettings "a group: entry, default scopes" | return
  TestM.assert (c.scopes.contains "groups")
    (msg := "pyle releases the groups claim only when the groups scope is requested")
  TestM.assertEqual c.warnings #[] (msg := "the defaults already ask for it")
  -- An explicit list is taken as written: the operator may know their provider rejects it.
  let some c ← expectConfig { fullSettings with scopes := some "openid profile" }
    "explicit scopes without groups" | return
  TestM.assertEqual c.scopes #["openid", "profile"] (msg := "not added behind the operator's back")
  TestM.assertEqual c.warnings.size 1 (msg := "but a group: entry with no groups scope is warned of")
  TestM.assert (c.warnings.any (contains · "groups"))
  let some c ← expectConfig { fullSettings with scopes := some "openid profile groups" }
    "the pyle scopes" | return
  TestM.assertEqual c.warnings #[]
  let some c ← expectConfig
    { fullSettings with scopes := some "openid profile", allow := some "sub:1" }
    "explicit scopes, no group: entries" | return
  TestM.assertEqual c.warnings #[] (msg := "without group: entries the groups claim is not needed")

@[test]
def config_refusesWhatCannotBeSafe : Test := do
  expectRejected { fullSettings with issuer := none } "settings but no issuer" "issuer"
  expectRejected { fullSettings with issuer := some "http://id.example.com" }
    "a plain-http issuer" "https"
  expectRejected { fullSettings with issuer := some "https://evil@id.example.com" }
    "userinfo in the issuer" "https"
  expectRejected { fullSettings with clientId := none } "no client id" "client id"
  expectRejected { fullSettings with publicUrl := none } "no public URL" "public URL"
  expectRejected { fullSettings with publicUrl := some "orchestra.example.com" }
    "a public URL that is not absolute" "public URL"
  expectRejected { fullSettings with allow := none } "no allowlist" "allowlist"
  expectRejected { fullSettings with allow := some "admin" } "an entry with no kind" "admin"
  expectRejected { fullSettings with allow := some "mail:a@b.c" } "a misspelt kind" "mail"
  expectRejected { fullSettings with allow := some "email:" } "an entry with no value" "email"
  -- A development provider on the loopback interface is the one place plain HTTP is allowed.
  let some _ ← expectConfig { fullSettings with issuer := some "http://localhost:5556/dex" }
    "a loopback issuer" | return
  -- No client secret is a public client, held to PKCE alone.
  let some c ← expectConfig { fullSettings with clientSecret := none } "no secret" | return
  TestM.assertEqual c.clientSecret none

@[test]
def isTrustedUrl_isHttpsOrLoopback : Test := do
  TestM.assert (isTrustedUrl "https://id.example.com/token")
  TestM.assert (isTrustedUrl "http://127.0.0.1:8080/token")
  TestM.assert (isTrustedUrl "http://[::1]:8080/token")
  TestM.assert (!isTrustedUrl "http://id.example.com/token")
  TestM.assert (!isTrustedUrl "http://localhost.evil.example/token")
    (msg := "a host that merely starts with localhost is not the loopback interface")
  TestM.assert (!isTrustedUrl "https://id.example.com/to ken")
    (msg := "a space would break the Location header the URL ends up in")
  TestM.assert (!isTrustedUrl "ftp://id.example.com/")
  TestM.assert (!isTrustedUrl "https://")

@[test]
def curlProtoArgs_holdsCurlToTls : Test := do
  TestM.assertEqual (curlProtoArgs "https://id.example.com/token") #["--proto", "=https"]
  TestM.assertEqual (curlProtoArgs "http://localhost:5556/dex/token") #["--proto", "=http"]
    (msg := "the loopback exception isTrustedUrl makes still works")
  TestM.assertEqual (curlProtoArgs "http://[::1]:8080/token") #["--proto", "=http"]
  TestM.assertEqual (curlProtoArgs "http://id.example.com/token") #["--proto", "=https"]
    (msg := "plain http anywhere else is refused by curl itself")
  TestM.assertEqual (curlProtoArgs "id.example.com/token") #["--proto", "=https"]
    (msg := "a URL without a scheme is not let through as whatever curl guesses")

/-! ## Discovery -/

private def discoveryDoc (issuer : String := "https://id.example.com/realms/main")
    (token : String := "https://id.example.com/realms/main/token") : Json :=
  Json.mkObj [("issuer", issuer),
              ("authorization_endpoint", "https://id.example.com/realms/main/auth"),
              ("token_endpoint", token),
              ("token_endpoint_auth_methods_supported",
                Json.arr #["client_secret_basic", "client_secret_post"])]

@[test]
def discovery_mustSpeakForTheConfiguredIssuer : Test := do
  match parseDiscovery config! (discoveryDoc) with
  | .ok p =>
    TestM.assertEqual p.tokenEndpoint "https://id.example.com/realms/main/token"
    TestM.assertEqual p.authMethods #["client_secret_basic", "client_secret_post"]
  | .error e => TestM.fail s!"a good document was refused: {e}"
  TestM.assert (parseDiscovery config! (discoveryDoc (issuer := "https://id.example.com/realms/other"))
    |>.toOption |>.isNone) (msg := "a document for another issuer")
  TestM.assert (parseDiscovery config! (discoveryDoc (issuer := "https://id.example.com/realms/main/"))
    |>.toOption |>.isNone) (msg := "a trailing slash makes a different issuer")
  TestM.assert (parseDiscovery config! (discoveryDoc (token := "http://id.example.com/token"))
    |>.toOption |>.isNone)
    (msg := "a token endpoint without TLS, which the whole argument for trusting the token rests on")
  TestM.assertEqual (discoveryUrl config!)
    "https://id.example.com/realms/main/.well-known/openid-configuration"
  TestM.assertEqual (discoveryUrl { config! with issuer := "https://tenant.example.com/" })
    "https://tenant.example.com/.well-known/openid-configuration"

/-! ## Logins in flight -/

private def pending (state : String) (expires : Int) : Pending :=
  { state, nonce := s!"n-{state}", verifier := s!"v-{state}", expires }

@[test]
def takePending_isSingleUse : Test := do
  let store := #[pending "aaa" 1000, pending "bbb" 1000]
  let (found, rest) := takePending store "aaa" 500
  TestM.assertEqual (found.map (·.nonce)) (some "n-aaa")
  TestM.assertEqual (rest.map (·.state)) #["bbb"]
  let (again, _) := takePending rest "aaa" 500
  TestM.assertEqual (again.map (·.state)) none (msg := "a state is good for one callback")
  let (unknown, kept) := takePending store "ccc" 500
  TestM.assertEqual (unknown.map (·.state)) none
  TestM.assertEqual kept.size 2 (msg := "an unknown state takes nothing with it")

@[test]
def takePending_refusesAnExpiredFlow : Test := do
  let (found, rest) := takePending #[pending "aaa" 1000] "aaa" 1000
  TestM.assertEqual (found.map (·.state)) none (msg := "expired at its own expiry second")
  TestM.assertEqual rest.size 0 (msg := "and it is gone, not left to be tried again")

@[test]
def addPending_prunesAndIsBounded : Test := do
  let store := addPending #[pending "old" 100, pending "live" 1000] (pending "new" 1600) 500
  TestM.assertEqual (store.map (·.state)) #["live", "new"] (msg := "expired flows are pruned")
  -- The route that adds to this needs no credential, so it has to stop growing somewhere.
  let mut s : Array Pending := #[]
  for i in [0:maxPending + 10] do
    s := addPending s (pending (toString i) 10000) 0
  TestM.assertEqual s.size maxPending
  TestM.assertEqual (s[0]?.map (·.state)) (some "10") (msg := "the oldest go first")

@[test]
def newPending_isRandomAndLongEnough : Test := do
  let a ← newPending 0
  let b ← newPending 0
  TestM.assert (a.state != b.state && a.nonce != b.nonce && a.verifier != b.verifier)
  TestM.assert (a.state != a.nonce && a.nonce != a.verifier)
    (msg := "three independent values, not one used three times")
  TestM.assert (a.verifier.length ≥ 43 && a.verifier.length ≤ 128)
    (msg := "RFC 7636 wants a verifier of 43 to 128 characters")
  TestM.assertEqual a.expires (pendingTtlSeconds : Int)

/-! ## Requests -/

private def provider : Provider :=
  { authorizationEndpoint := "https://id.example.com/auth",
    tokenEndpoint := "https://id.example.com/token",
    authMethods := #["client_secret_post"] }

@[test]
def authorizationUrl_carriesEveryProtection : Test := do
  let p := pending "st4te" 1000
  let url := authorizationUrl config! provider p
  TestM.assert (url.startsWith "https://id.example.com/auth?")
  for part in ["response_type=code", "client_id=orchestra",
               "redirect_uri=https%3A%2F%2Forchestra.example.com%2Fapi%2Foidc%2Fcallback",
               "scope=openid%20email%20profile", "state=st4te", "nonce=n-st4te",
               s!"code_challenge={pkceChallenge "v-st4te"}", "code_challenge_method=S256"] do
    TestM.assert (contains url part) (msg := s!"the authorization URL lacks {part}: {url}")
  TestM.assert (!contains url "v-st4te") (msg := "the verifier itself never leaves the server")
  let url := authorizationUrl config! { provider with
    authorizationEndpoint := "https://id.example.com/auth?tenant=x" } p
  TestM.assert (url.startsWith "https://id.example.com/auth?tenant=x&response_type=code")
    (msg := "an endpoint that already has a query is appended to")

@[test]
def tokenRequest_sendsTheSecretOnlyWhereAsked : Test := do
  TestM.assertEqual (clientAuthFor config! provider) .post
  TestM.assertEqual (clientAuthFor config! { provider with authMethods := #[] }) .basic
    (msg := "an absent list means client_secret_basic")
  TestM.assertEqual (clientAuthFor { config! with clientSecret := none } provider) .none
  let post := tokenRequestBody config! .post "c0de" "v3r"
  for part in ["grant_type=authorization_code", "code=c0de", "code_verifier=v3r",
               "client_id=orchestra", "client_secret=s3cret",
               "redirect_uri=https%3A%2F%2Forchestra.example.com%2Fapi%2Foidc%2Fcallback"] do
    TestM.assert (contains post part) (msg := s!"the token request lacks {part}")
  TestM.assert (!contains (tokenRequestBody config! .basic "c0de" "v3r") "s3cret")
    (msg := "under Basic the secret is in the header, not the body")
  TestM.assert (!contains (tokenRequestBody config! .none "c0de" "v3r") "client_secret")
  -- RFC 6749 §2.3.1: both halves form-encoded, so a ':' in either cannot move the separator.
  TestM.assertEqual (basicAuthorization "orchestra:web" "s/cr:t")
    "Basic b3JjaGVzdHJhJTNBd2ViOnMlMkZjciUzQXQ="

/-! ## The ID token -/

private def jwtOf (claims : Json) : String :=
  let enc (j : Json) := base64Encode j.compress.toUTF8 (url := true)
  s!"{enc (Json.mkObj [("alg", "RS256"), ("typ", "JWT")])}.{enc claims}.c2lnbmF0dXJl"

private def now : Int := 1_800_000_000

private def goodClaims : List (String × Json) := [
  ("iss", "https://id.example.com/realms/main"),
  ("aud", "orchestra"),
  ("sub", "1234"),
  ("exp", Json.num ((now + 300 : Int) : Lean.JsonNumber)),
  ("iat", Json.num (now : Lean.JsonNumber)),
  ("nonce", "n-st4te"),
  ("email", "Alice@Example.com"),
  ("email_verified", true),
  ("groups", Json.arr #["staff", "Orchestra Admins"])]

private def claimsWith (changes : List (String × Json)) (drop : List String := []) : Json :=
  let kept := goodClaims.filter fun (k, _) => !drop.contains k && !changes.any (·.1 == k)
  Json.mkObj (kept ++ changes)

private def check (claims : Json) : Except String Identity :=
  validateClaims config! "n-st4te" now claims

private def expectRefused (claims : Json) (what : String) : Test :=
  match check claims with
  | .ok _ => TestM.fail s!"{what}: accepted, but should have been refused"
  | .error _ => pure ()

@[test]
def decodeJwtPayload_readsTheMiddleSegment : Test := do
  match decodeJwtPayload (jwtOf (claimsWith [])) with
  | .ok j => TestM.assertEqual (j.getObjValAs? String "sub" |>.toOption) (some "1234")
  | .error e => TestM.fail s!"a well-formed token was refused: {e}"
  TestM.assert (decodeJwtPayload "only.two" |>.toOption |>.isNone)
  TestM.assert (decodeJwtPayload "a.!!!.c" |>.toOption |>.isNone)
  TestM.assert (decodeJwtPayload s!"a.{base64Encode "not json".toUTF8 (url := true)}.c"
    |>.toOption |>.isNone)

@[test]
def validateClaims_acceptsAGoodToken : Test := do
  match check (claimsWith []) with
  | .error e => TestM.fail s!"a good token was refused: {e}"
  | .ok id =>
    TestM.assertEqual id.sub "1234"
    TestM.assertEqual id.email (some "Alice@Example.com")
    TestM.assert id.emailVerified
    TestM.assertEqual id.groups #["staff", "Orchestra Admins"]
  -- `aud` may be an array; with one entry, `azp` is optional.
  match check (claimsWith [("aud", Json.arr #["orchestra"])]) with
  | .ok _ => pure ()
  | .error e => TestM.fail s!"a one-element aud array was refused: {e}"
  match check (claimsWith [("aud", Json.arr #["orchestra", "other"]), ("azp", "orchestra")]) with
  | .ok _ => pure ()
  | .error e => TestM.fail s!"several audiences with azp naming this client were refused: {e}"
  -- An `exp` a little in the past is clock skew, not an expired token.
  match check (claimsWith [("exp", Json.num ((now - 30 : Int) : Lean.JsonNumber))]) with
  | .ok _ => pure ()
  | .error e => TestM.fail s!"an exp inside the skew allowance was refused: {e}"

@[test]
def validateClaims_refusesEveryMismatch : Test := do
  expectRefused (claimsWith [("iss", "https://id.example.com/realms/other")]) "another issuer"
  expectRefused (claimsWith [] (drop := ["iss"])) "no issuer"
  expectRefused (claimsWith [("aud", "someone-else")]) "another audience"
  expectRefused (claimsWith [] (drop := ["aud"])) "no audience"
  expectRefused (claimsWith [("aud", Json.arr #["orchestra", "other"])])
    "several audiences and no azp"
  expectRefused (claimsWith [("azp", "someone-else")]) "an azp naming another client"
  expectRefused (claimsWith [("exp", Json.num ((now - 120 : Int) : Lean.JsonNumber))]) "expired"
  expectRefused (claimsWith [] (drop := ["exp"])) "no expiry"
  expectRefused (claimsWith [("nonce", "n-other")]) "another login's nonce"
  expectRefused (claimsWith [] (drop := ["nonce"])) "no nonce"
  expectRefused (claimsWith [("sub", "")]) "an empty subject"
  expectRefused (claimsWith [] (drop := ["sub"])) "no subject"

@[test]
def validateClaims_readsEmailVerifiedStrictly : Test := do
  let verified (v : Json) : Bool :=
    (check (claimsWith [("email_verified", v)])).toOption.any (·.emailVerified)
  TestM.assert (verified true)
  TestM.assert (verified "true") (msg := "some providers send the string")
  TestM.assert (!verified false)
  TestM.assert (!verified "false")
  TestM.assert (!verified "yes") (msg := "anything else is not verified")
  TestM.assert (!(check (claimsWith [] (drop := ["email_verified"]))).toOption.any (·.emailVerified))
    (msg := "absent is not verified")

@[test]
def validateClaims_readsTheConfiguredGroupsClaim : Test := do
  let cfg := { config! with groupsClaim := "roles" }
  let id := validateClaims cfg "n-st4te" now (claimsWith [("roles", "orchestra")])
  TestM.assertEqual (id.toOption.map (·.groups)) (some #["orchestra"])
    (msg := "a single string is one group")

/-! ## The allowlist -/

@[test]
def allowlist_admitsOnlyWhatItNames : Test := do
  let allow := config!.allow
  let base : Identity := { sub := "9999" }
  TestM.assert (allow.admits { base with sub := "1234" }) (msg := "by subject")
  TestM.assert (!allow.admits base) (msg := "nobody in particular")
  TestM.assert (allow.admits { base with email := some "ALICE@example.com", emailVerified := true })
    (msg := "by verified email, case-insensitively")
  TestM.assert (!allow.admits { base with email := some "alice@example.com", emailVerified := false })
    (msg := "an unverified address is only a string the user typed")
  TestM.assert (allow.admits { base with groups := #["Orchestra Admins"] }) (msg := "by group")
  TestM.assert (!allow.admits { base with groups := #["orchestra admins"] })
    (msg := "group names are matched exactly")
  TestM.assert (!allow.admits { base with sub := "alice@example.com" })
    (msg := "an email entry does not match a subject that happens to look like one")

/-! ## Starting a login, under load -/

@[test]
def rateLimit_capsEachAddressPerWindow : Test := do
  let mut t : Array RateWindow := #[]
  for i in [0:loginRateLimit] do
    let (ok, t') := rateLimitAllow t "203.0.113.7" 1000
    TestM.assert ok (msg := s!"login {i + 1} of {loginRateLimit} is allowed")
    t := t'
  let (ok, t1) := rateLimitAllow t "203.0.113.7" 1001
  TestM.assert (!ok) (msg := "one more in the same window is refused")
  let (ok, t2) := rateLimitAllow t1 "198.51.100.1" 1001
  TestM.assert ok (msg := "another address has its own count")
  let (ok, _) := rateLimitAllow t2 "203.0.113.7" (1000 + loginRateWindowSeconds)
  TestM.assert ok (msg := "a new window starts a new count")
  TestM.assert (loginRateLimit * pendingTtlSeconds / loginRateWindowSeconds.toNat < maxPending)
    (msg := "one address alone cannot fill the pending store")

@[test]
def rateLimit_tableIsBounded : Test := do
  let mut t : Array RateWindow := #[]
  for i in [0:maxRateKeys + 10] do
    t := (rateLimitAllow t (toString i) 0).2
  TestM.assertEqual t.size maxRateKeys
  TestM.assertEqual (t[0]?.map (·.key)) (some "10") (msg := "the oldest windows go first")
  let (_, later) := rateLimitAllow t "x" loginRateWindowSeconds
  TestM.assertEqual (later.map (·.key)) #["x"] (msg := "closed windows are pruned")

@[test]
def clientKey_seesThroughAProxyOnly : Test := do
  let trusted := ["127.0.0.1", "172.17.0.0/16"]
  TestM.assertEqual (clientKey (some "203.0.113.7") (some "1.2.3.4") trusted) "203.0.113.7"
    (msg := "an untrusted peer is the client; its X-Forwarded-For is its own invention")
  TestM.assertEqual (clientKey (some "127.0.0.1") (some "1.2.3.4, 198.51.100.9") trusted)
    "198.51.100.9" (msg := "behind a trusted proxy, the address the proxy appended — the last one")
  TestM.assertEqual (clientKey (some "172.17.0.1") (some "198.51.100.9") trusted) "198.51.100.9"
    (msg := "a trusted network matches by prefix")
  TestM.assertEqual (clientKey (some "172.17.0.1") none trusted) "172.17.0.1"
    (msg := "a trusted peer with no header is counted as itself")
  TestM.assertEqual (clientKey (some "172.18.0.1") (some "1.2.3.4") trusted) "172.18.0.1"
    (msg := "outside the trusted network")
  TestM.assertEqual (clientKey (some "::ffff:172.17.0.1") (some "198.51.100.9") trusted)
    "198.51.100.9" (msg := "an IPv4-mapped IPv6 peer matches as the IPv4 address it maps")
  TestM.assertEqual (clientKey (some "::FFFF:127.0.0.1") (some "198.51.100.9") trusted)
    "198.51.100.9"
  TestM.assertEqual (clientKey (some "::ffff:172.18.0.1") (some "1.2.3.4") trusted)
    "::ffff:172.18.0.1"
  TestM.assertEqual (clientKey none none) "unknown"

/-- Nothing is trusted by default: a loopback or private peer is no longer taken to be a proxy,
    so a client that connects directly cannot pick its own key by sending the header. -/
@[test]
def clientKey_trustsNoProxyByDefault : Test := do
  TestM.assertEqual (clientKey (some "127.0.0.1") (some "1.2.3.4")) "127.0.0.1"
  TestM.assertEqual (clientKey (some "10.0.0.2") (some "1.2.3.4")) "10.0.0.2"
  TestM.assertEqual (clientKey (some "192.168.1.5") (some "1.2.3.4")) "192.168.1.5"

@[test]
def parseTrustedProxies_splitsOnCommasAndSpaces : Test := do
  TestM.assertEqual (parseTrustedProxies " 127.0.0.1, 10.0.0.0/8\n::1 ")
    ["127.0.0.1", "10.0.0.0/8", "::1"]
  TestM.assert (proxyEntryMatches "10.0.0.0/8" "10.255.1.2") (msg := "inside /8")
  TestM.assert (!proxyEntryMatches "10.0.0.0/8" "11.0.0.1") (msg := "outside /8")
  TestM.assert (proxyEntryMatches "::1" "::1") (msg := "an exact address")
  TestM.assert (!proxyEntryMatches "10.0.0.0/33" "10.0.0.1") (msg := "a prefix past 32 matches nothing")

private def failingFetch (calls : IO.Ref Nat) (_ : Config) : IO Provider := do
  calls.modify (· + 1)
  throw (.userError "OIDC discovery at https://id.example.com answered 502")

@[test]
def getProvider_remembersAFailureBriefly : Test := do
  let rt ← Runtime.new config!
  let calls ← IO.mkRef 0
  let attempt (now : Int) (fetch : Config → IO Provider) : IO Bool := do
    try discard <| rt.getProvider now fetch; return true catch _ => return false
  TestM.assert (!(← attempt 1000 (failingFetch calls)))
  TestM.assert (!(← attempt (1000 + discoveryFailureTtlSeconds - 1) (failingFetch calls)))
  TestM.assertEqual (← calls.get) 1
    (msg := "a failure is not retried at once: each attempt can be a fifteen-second curl")
  TestM.assert (!(← attempt (1000 + discoveryFailureTtlSeconds) (failingFetch calls)))
  TestM.assertEqual (← calls.get) 2 (msg := "and is retried once it is old enough")
  let later := 1000 + 2 * discoveryFailureTtlSeconds
  TestM.assert (← attempt later fun _ => calls.modify (· + 1) *> pure provider)
    (msg := "a provider back up is found")
  TestM.assert (← attempt (later + 1) (failingFetch calls))
    (msg := "and then served from the cache")
  TestM.assertEqual (← calls.get) 3

/-! ## The routes -/

@[test]
def oidcRoutes_arePublicAndOutsideTheVersionPrefix : Test := do
  for path in ["/api/oidc/login", "/api/oidc/callback"] do
    TestM.assert (Dashboard.publicPaths.contains path)
      (msg := s!"{path} is how a credential is obtained, so it cannot require one")
  TestM.assert (Dashboard.oidcFlowCookieName != Dashboard.sessionCookieName)
    (msg := "the Lax flow cookie must never be mistaken for the Strict session")

end OrchestraTest.Oidc
