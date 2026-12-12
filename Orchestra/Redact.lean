import Orchestra.Config

/-!
# Taking credentials out of what a client is shown

A task's log is the agent's whole run: every command it ran and everything those commands
printed. An agent that runs `env`, or `git remote -v` on a remote with a token in it, or a script
that echoes its configuration, writes the credentials orchestra handed it into its own trace. The
log was only ever the operator's to read, who holds those credentials anyway. An API client
following its task's log (`GET /api/v1/queue/{id}/log`) is not, so everything it is shown goes
through `redact` first.

Two passes:

* **Values.** The exact secrets orchestra injects, wherever they appear: the agent's API key or
  OAuth token, the GitHub token, the MCP secret, the kleis token inside the proxy URL. The task's
  own are taken out when the log is written (`Sandbox.launchAgent`), since nothing that reads the
  log later knows them; the configured ones (`configSecrets`) when it is read.
* **Shapes.** What a credential looks like, for what neither pass knew the value of: a log written
  before the first pass existed, a token the agent minted itself. GitHub's and Anthropic's token
  prefixes, JWTs, the password in a URL's user information (which is where the kleis token sits:
  `http://orchestra:<token>@proxy`), `Bearer …` and the value of a credential header
  (`Authorization: token …`, `X-Api-Key: …`), the value of an assignment or a JSON key whose name
  says it is a secret — bare, quoted or escaped (`GH_TOKEN=…`, `export KLEIS_TOKEN="…"`,
  `FOO_TOKEN='…'`, `"GEMINI_API_KEY":"…"`, `\"X-Api-Key\": \"…\"` inside a JSON string) — and the
  password of `curl -u user:password` and of a netrc `login … password …`.

Both work on the text of a JSON line and replace only whole characters other than a quote or a
backslash, or — between two quotes — whole characters and whole escapes, so a line that parsed
before still parses after.
-/

namespace Orchestra.Redact

/-- What a credential is replaced with. -/
def marker : String := "[REDACTED]"

/-- Values shorter than this are not scrubbed by value: a short value is more likely to occur in
    ordinary text by accident than to be a secret, and real tokens are much longer. -/
def minSecretLength : Nat := 8

/-- Whether an environment variable's name says its value is a credential. -/
def looksSecretName (name : String) : Bool :=
  let n := name.toUpper
  let has (s : String) := (n.splitOn s).length > 1
  has "TOKEN" || has "SECRET" || has "PASSWORD" || has "PASSWD" || has "CREDENTIAL" ||
    has "API_KEY" || has "APIKEY" || has "PRIVATE_KEY" || has "ACCESS_KEY" ||
    n.endsWith "_KEY" || n.endsWith "_AUTH" || n.endsWith "PROXY" || n == "AUTHORIZATION"

/-- The values in `env` to scrub by value: those whose name looks secret, and long enough to be
    worth it. A proxy URL contributes the password in its user information as well, which is
    where the kleis token is. -/
def secretsOfEnv (env : Array (String × String)) : List String := Id.run do
  let mut out : List String := []
  for (name, value) in env do
    unless looksSecretName name do continue
    if value.length ≥ minSecretLength then out := value :: out
    -- `scheme://user:password@host`: the password alone, so it is caught wherever it appears.
    if let [_, rest] := value.splitOn "://" then
      if let host :: _ := rest.splitOn "@" then
        if let [_, pw] := host.splitOn ":" then
          if pw.length ≥ minSecretLength then out := pw :: out
  return out.eraseDups

/-- Every credential a run is handed, to scrub by value from what it writes: the GitHub token, the
    MCP secret, and the secret-named values of the run's whole environment (`secretsOfEnv`) — the
    agent backend's own (`AgentDef.setupMcp`, which is where `GEMINI_API_KEY` comes in), the
    caller's authentication variables, and kleis's. -/
def runSecrets (ghToken : String) (mcpToken : Option String) (env : Array (String × String)) :
    List String :=
  (([ghToken] ++ mcpToken.toList).filter (·.length ≥ minSecretLength) ++ secretsOfEnv env).eraseDups

/-- The credentials an orchestra configuration holds, to scrub by value from what a client reads. -/
def configSecrets (cfg : AppConfig) : List String :=
  let fromSources := cfg.agentAuthConfigs.toList.flatMap fun a =>
    a.authSources.toList.map fun s => match s.kind with
      | .oauthToken t => t
      | .apiKey k _   => k
  let opts := [cfg.claudeToken, cfg.anthropicApiKey, cfg.anthropicAuthToken,
               cfg.kleis.map (·.issuerToken)].filterMap id
  ([cfg.pat] ++ cfg.patEntries.toList.map (·.token) ++ opts ++ fromSources).filter
    (·.length ≥ minSecretLength) |>.eraseDups

/-- Replace every occurrence of each of `secrets` in `s`. Longest first, so a secret that
    contains another is replaced whole. -/
def scrubValues (secrets : List String) (s : String) : String :=
  let secrets := (secrets.filter (·.length ≥ minSecretLength)).mergeSort (·.length ≥ ·.length)
  secrets.foldl (init := s) fun acc v => if (acc.splitOn v).length > 1 then acc.replace v marker else acc

/-! ## Shapes -/

private def isWordChar (c : Char) : Bool := c.isAlphanum || c == '_'
private def isB64Char (c : Char) : Bool := c.isAlphanum || c == '-' || c == '_'
private def isJwtChar (c : Char) : Bool := isB64Char c || c == '.'
private def isBearerChar (c : Char) : Bool :=
  c.isAlphanum || c == '-' || c == '.' || c == '_' || c == '~' || c == '+' || c == '/' || c == '='
/-- What an unquoted value in `NAME=value` runs over: up to whitespace, a quote, a backslash (an
    escape in the JSON line), or shell punctuation. -/
private def isValueChar (c : Char) : Bool :=
  !(c.isWhitespace || c == '"' || c == '\'' || c == '\\' || c == '`' || c == ';' || c == '&' ||
    c == '|' || c == ')' || c == ',' || c == '}' || c == '<' || c == '>')
/-- What the user and password of a URL's user information run over. -/
private def isUserInfoChar (c : Char) : Bool :=
  !(c.isWhitespace || c == '"' || c == '\'' || c == '\\' || c == '/' || c == '@' || c == ':' ||
    c == '<' || c == '>' || c == '`')
/-- What a JSON key or an HTTP header name runs over. -/
private def isKeyChar (c : Char) : Bool := c.isAlphanum || c == '_' || c == '-' || c == '.'
/-- What a bare credential after a header name, `-u user:` or netrc's `password` runs over. -/
private def isBareChar (c : Char) : Bool :=
  !(c.isWhitespace || c == '"' || c == '\'' || c == '\\' || c == '`' || c == ',' || c == ';')

/-- Token prefixes whose tail, when long enough, is a credential. -/
private def tokenPrefixes : List String :=
  ["github_pat_", "ghp_", "gho_", "ghu_", "ghs_", "ghr_", "sk-ant-", "xoxb-", "xoxp-", "glpat-",
   "AIza"]

/-- HTTP headers whose value is a credential, lower case. `Authorization` and
    `Proxy-Authorization` carry a scheme first (`Basic`, `token`, ...), which is kept. -/
private def secretHeaders : List String :=
  ["authorization", "proxy-authorization", "x-api-key", "api-key", "x-goog-api-key",
   "x-auth-token", "private-token", "x-access-token", "x-kleis-token"]

/-- The schemes an `Authorization` value starts with, lower case. -/
private def authSchemes : List String := ["bearer", "basic", "token", "digest", "bot"]

/-- A quoted value longer than this is not taken for one: the closing quote is too far away to be
    the one that closes it. -/
private def maxQuotedValue : Nat := 8192

/-- The index past the run of characters satisfying `p` that starts at `i`. -/
private def spanFrom (cs : Array Char) (p : Char → Bool) (i : Nat) : Nat := Id.run do
  let mut j := i
  while h : j < cs.size do
    if p cs[j] then j := j + 1 else break
  return j

private def startsAt (cs : Array Char) (i : Nat) (pre : String) : Bool :=
  let ps := pre.toList
  i + ps.length ≤ cs.size && (List.range ps.length).all fun k => cs[i + k]! == ps[k]!

private def slice (cs : Array Char) (i j : Nat) : String := String.ofList (cs.extract i j).toList

/-- The quote at `i`, if there is one: `"`, an escaped `\"` (a quote inside a JSON string, as
    every command's output in the log is), or `'`. -/
private def quoteAt (cs : Array Char) (i : Nat) : Option String :=
  if startsAt cs i "\\\"" then some "\\\""
  else if startsAt cs i "\"" then some "\""
  else if startsAt cs i "'" then some "'"
  else none

/-- Where the value quoted with `q` that starts at `i` ends: the index of the closing `q`. An
    escape (`\x`) is stepped over whole, so what lies between is whole characters and whole
    escapes, and replacing it keeps a JSON line JSON. `none` when the line ends first — a real
    newline or an escaped `\n` — or the value would be implausibly long. -/
private def closingQuote (cs : Array Char) (q : String) (i : Nat) : Option Nat := Id.run do
  let mut j := i
  while h : j < cs.size do
    if j > i + maxQuotedValue then return none
    if startsAt cs j q then return some j
    let c := cs[j]!
    if c == '\n' then return none
    if c == '\\' then
      if startsAt cs (j + 1) "n" then return none
      j := j + 2
    else j := j + 1
  return none

/-- Whether a key names a credential, as `looksSecretName` does for an environment variable:
    `X-Api-Key`, `client.secret` and `GEMINI_API_KEY` alike. -/
private def looksSecretKey (key : String) : Bool :=
  let n := key.map fun c => if c == '-' || c == '.' then '_' else c
  looksSecretName n || (n.toUpper.splitOn "AUTHORIZATION").length > 1 ||
    (n.toUpper.splitOn "PRIVATEKEY").length > 1 || n.toUpper == "AUTH"

/-- Whether the word ending just before `i` (blanks and line breaks between) is the value of a
    netrc `login`: `machine h login u password p`, on one line or several. -/
private def afterNetrcLogin (cs : Array Char) (i : Nat) : Bool := Id.run do
  let mut k := i
  -- Back over blanks, line breaks and escaped ones (`\n` in a JSON line).
  while k > 0 do
    let c := cs[k - 1]!
    if c == ' ' || c == '\t' || c == '\n' || c == '\r' then k := k - 1
    else if k ≥ 2 && cs[k - 2]! == '\\' && (c == 'n' || c == 't' || c == 'r') then k := k - 2
    else break
  -- Back over the login's value.
  let valueEnd := k
  while k > 0 && isBareChar cs[k - 1]! do k := k - 1
  if k == valueEnd then return false
  while k > 0 && (cs[k - 1]! == ' ' || cs[k - 1]! == '\t') do k := k - 1
  return k ≥ 5 && slice cs (k - 5) k == "login" && (k == 5 || !isWordChar cs[k - 6]!)

/-- Take credential-shaped text out of `s`: see the module docstring. -/
def scrubPatterns (s : String) : String := Id.run do
  let cs := s.toList.toArray
  let mut out := ""
  let mut i := 0
  -- Whether the character before `i` continues a word, so a prefix inside a longer word is not
  -- taken for a token's start.
  let mut prevWord := false
  let mut fuel := cs.size + 1
  while i < cs.size && fuel > 0 do
    fuel := fuel - 1
    let c := cs[i]!
    -- `"KEY": "value"`, `\"KEY\":\"value\"` inside a JSON string, `'KEY': 'value'`: a JSON (or
    -- Python, or YAML) key whose name says the value is a credential — an MCP configuration, a
    -- `curl -H` header map, a settings file the agent printed.
    if let some q := quoteAt cs i then
      let ks := i + q.length
      let ke := spanFrom cs isKeyChar ks
      if ke > ks && startsAt cs ke q && looksSecretKey (slice cs ks ke) then
        let p := spanFrom cs (· == ' ') (ke + q.length)
        if p < cs.size && (cs[p]! == ':' || cs[p]! == '=') then
          let vs := spanFrom cs (· == ' ') (p + 1)
          if startsAt cs vs q then
            if let some ve := closingQuote cs q (vs + q.length) then
              if ve > vs + q.length && slice cs (vs + q.length) ve != marker then
                out := out ++ slice cs i (vs + q.length) ++ marker ++ q
                i := ve + q.length
                prevWord := false
                continue
    -- An escape in the JSON line (`\n`, `\"`) is copied whole, and does not continue a word:
    -- `\nGH_TOKEN=…` is a new line starting with the name.
    if c == '\\' && i + 1 < cs.size then
      out := out.push c |>.push cs[i + 1]!
      i := i + 2
      prevWord := false
      continue
    if !prevWord then
      -- A token by its prefix.
      if let some pre := tokenPrefixes.find? (startsAt cs i ·) then
        let j := spanFrom cs isB64Char (i + pre.length)
        if j - (i + pre.length) ≥ 16 then
          out := out ++ pre ++ marker
          i := j
          prevWord := true
          continue
      -- A JWT: three base64url segments, the first a JSON object (`eyJ`).
      if startsAt cs i "eyJ" then
        let j := spanFrom cs isJwtChar i
        let seg := slice cs i j
        if j - i ≥ 30 && (seg.splitOn ".").length ≥ 3 then
          out := out ++ marker
          i := j
          prevWord := true
          continue
      -- `Bearer <token>`, wherever it is. As written in a header, capitalised: "bearer" in
      -- prose is a word, not a scheme. `Basic` and `token` only after a header name (below).
      if startsAt cs i "Bearer " then
        let start := i + "Bearer ".length
        let j := spanFrom cs isBearerChar start
        if j - start ≥ minSecretLength then
          out := out ++ "Bearer " ++ marker
          i := j
          prevWord := true
          continue
      -- `-u user:password` / `--user user:password`, as `curl` takes them.
      if c == '-' then
        let flag := if startsAt cs i "--user" then some "--user"
          else if startsAt cs i "-u" then some "-u" else none
        if let some f := flag then
          let a := i + f.length
          if a < cs.size && (cs[a]! == ' ' || cs[a]! == '=') then
            let u0 := spanFrom cs (· == ' ') (a + 1)
            let q := quoteAt cs u0
            let us := u0 + (q.map (·.length)).getD 0
            let ue := spanFrom cs (fun c => isBareChar c && c != ':') us
            if ue > us && ue < cs.size && cs[ue]! == ':' then
              let pe := match q with
                | some q => (closingQuote cs q (ue + 1)).getD (ue + 1)
                | none => spanFrom cs isBareChar (ue + 1)
              if pe > ue + 1 then
                out := out ++ slice cs i (ue + 1) ++ marker
                i := pe
                prevWord := false
                continue
      if isWordChar c then
        -- `Authorization: token …`, `X-Api-Key: …`: a header whose value is a credential. The
        -- scheme an `Authorization` value starts with is kept, the credential after it is not.
        let he := spanFrom cs isKeyChar i
        let hname := slice cs i he
        if he < cs.size && cs[he]! == ':' && secretHeaders.contains hname.toLower then
          let vs := spanFrom cs (· == ' ') (he + 1)
          if vs > he + 1 then
            let first := spanFrom cs isBareChar vs
            let scheme := slice cs vs first
            let (keep, cred) :=
              if authSchemes.contains scheme.toLower && startsAt cs first " " then
                (first + 1, first + 1)
              else (vs, vs)
            let ce := spanFrom cs isBareChar cred
            if ce > cred && slice cs cred ce != marker then
              out := out ++ slice cs i keep ++ marker
              i := ce
              prevWord := true
              continue
        let j := spanFrom cs isWordChar i
        let name := slice cs i j
        -- `NAME=value`, `NAME="value"`, `NAME='value'` (and `NAME=\"value\"` inside a JSON
        -- string) where the name says it is a secret; `export NAME=…` the same.
        if j < cs.size && cs[j]! == '=' && !(j + 1 < cs.size && cs[j + 1]! == '=') &&
            looksSecretName name then
          if let some q := quoteAt cs (j + 1) then
            let vs := j + 1 + q.length
            if let some ve := closingQuote cs q vs then
              if ve > vs && slice cs vs ve != marker then
                out := out ++ name ++ "=" ++ q ++ marker ++ q
                i := ve + q.length
                prevWord := false
                continue
          else
            let k := spanFrom cs isValueChar (j + 1)
            if k > j + 1 && slice cs (j + 1) k != marker then
              out := out ++ name ++ "=" ++ marker
              i := k
              prevWord := true
              continue
        -- `NAME: "value"`, as YAML writes a secret: quoted only, since `Token: …` unquoted is as
        -- likely prose.
        if j < cs.size && cs[j]! == ':' && looksSecretName name then
          let vs := spanFrom cs (· == ' ') (j + 1)
          if vs > j + 1 then
            if let some q := quoteAt cs vs then
              if let some ve := closingQuote cs q (vs + q.length) then
                if ve > vs + q.length && slice cs (vs + q.length) ve != marker then
                  out := out ++ slice cs i (vs + q.length) ++ marker ++ q
                  i := ve + q.length
                  prevWord := false
                  continue
        -- netrc: `login u password p`, the password after a login.
        if (name == "password" || name == "passwd") && j < cs.size &&
            (cs[j]! == ' ' || cs[j]! == '\t') && afterNetrcLogin cs i then
          let vs := spanFrom cs (fun c => c == ' ' || c == '\t') j
          let ve := spanFrom cs isBareChar vs
          if ve > vs && slice cs vs ve != marker then
            out := out ++ slice cs i vs ++ marker
            i := ve
            prevWord := true
            continue
        out := out ++ name
        i := j
        prevWord := true
        continue
    -- `scheme://user:password@`: the password goes.
    if c == ':' && startsAt cs i "://" then
      let u := spanFrom cs isUserInfoChar (i + 3)
      if u < cs.size && cs[u]! == ':' then
        let p := spanFrom cs isUserInfoChar (u + 1)
        if p < cs.size && cs[p]! == '@' && p > u + 1 then
          out := out ++ slice cs i (u + 1) ++ marker ++ "@"
          i := p + 1
          prevWord := false
          continue
    out := out.push c
    prevWord := isWordChar c
    i := i + 1
  return out

/-- Both passes: `secrets` by value, then credential shapes. -/
def redact (secrets : List String) (s : String) : String :=
  scrubPatterns (scrubValues secrets s)

end Orchestra.Redact
