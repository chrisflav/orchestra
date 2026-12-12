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
  `http://orchestra:<token>@proxy`), `Authorization: Bearer …`, and the value of an environment
  assignment whose name says it is a secret (`GH_TOKEN=…`, `ANTHROPIC_API_KEY=…`).

Both work on the text of a JSON line and replace only characters that cannot be a quote or a
backslash, so a line that parsed before still parses after.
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

/-- Token prefixes whose tail, when long enough, is a credential. -/
private def tokenPrefixes : List String :=
  ["github_pat_", "ghp_", "gho_", "ghu_", "ghs_", "ghr_", "sk-ant-", "xoxb-", "xoxp-", "glpat-"]

/-- The index past the run of characters satisfying `p` that starts at `i`. -/
private def spanFrom (cs : Array Char) (p : Char → Bool) (i : Nat) : Nat := Id.run do
  let mut j := i
  while h : j < cs.size do
    if p cs[j] then j := j + 1 else break
  return j

private def startsAt (cs : Array Char) (i : Nat) (pre : String) : Bool :=
  let ps := pre.toList
  i + ps.length ≤ cs.size && (List.range ps.length).all fun k => cs[i + k]! == ps[k]!

private def startsAtCI (cs : Array Char) (i : Nat) (pre : String) : Bool :=
  let ps := pre.toList
  i + ps.length ≤ cs.size &&
    (List.range ps.length).all fun k => (cs[i + k]!).toLower == (ps[k]!).toLower

private def slice (cs : Array Char) (i j : Nat) : String := String.ofList (cs.extract i j).toList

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
      -- `Bearer <token>` / `token <token>`, as an `Authorization` header carries one.
      let scheme := ["Bearer ", "Basic ", "token "].find? (startsAtCI cs i ·)
      if let some sch := scheme then
        let start := i + sch.length
        let j := spanFrom cs (if sch == "token " then isB64Char else isBearerChar) start
        let minLen := if sch == "token " then 20 else minSecretLength
        if j - start ≥ minLen then
          out := out ++ slice cs i start ++ marker
          i := j
          prevWord := true
          continue
      -- `NAME=value` where the name says it is a secret.
      if isWordChar c then
        let j := spanFrom cs isWordChar i
        let name := slice cs i j
        if j < cs.size && cs[j]! == '=' && !(j + 1 < cs.size && cs[j + 1]! == '=') &&
            looksSecretName name then
          let k := spanFrom cs isValueChar (j + 1)
          if k > j + 1 && slice cs (j + 1) k != marker then
            out := out ++ name ++ "=" ++ marker
            i := k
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
