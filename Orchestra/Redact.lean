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
  `http://orchestra:<token>@proxy`) or a token as its user (`https://<token>@host`), `Bearer …`
  and the value of a credential header (`Authorization: token …`, `X-Api-Key: …`,
  `X-Api-Key:…`), the value of an assignment or a JSON key whose name says it is a secret —
  bare, quoted or escaped, with or without blanks around the `=` or `:` (`GH_TOKEN=…`,
  `api_key = "…"`, `export KLEIS_TOKEN="…"`, `FOO_TOKEN='…'`, `"GEMINI_API_KEY":"…"`, `\"X-Api-Key\": \"…\"` inside a JSON string, `\\\"…\\\"` a level
  further in) — the password of `curl -u user:password` (`-uuser:password`, `--user`), the
  argument of a long option naming a credential (`--password x`, `--token=x`), MySQL's attached
  `-psecret`, and the password of a netrc `login … password …`.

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
    a.authSources.toList.filterMap fun s => match s.kind with
      | .oauthToken t => some t
      | .apiKey k _   => some k
      -- A path; the tokens behind it are a run's own (`RunCredential.secrets`).
      | .googleSignin _ _ => none
  let opts := [cfg.claudeToken, cfg.anthropicApiKey, cfg.anthropicAuthToken,
               cfg.kleis.map (·.issuerToken)].filterMap id
  ([cfg.pat] ++ cfg.patEntries.toList.map (·.token) ++ opts ++ fromSources).filter
    (·.length ≥ minSecretLength) |>.eraseDups

/-- Replace every occurrence of each of `secrets` in `s`. Longest first, so a secret that
    contains another is replaced whole. -/
def scrubValues (secrets : List String) (s : String) : String :=
  let secrets := (secrets.filter (·.length ≥ minSecretLength)).mergeSort (·.length ≥ ·.length)
  secrets.foldl (init := s) fun acc v => if (acc.splitOn v).length > 1 then acc.replace v marker else acc

/-- `scrubValues` over every string in `j`, keys left as they are. -/
partial def scrubJson (secrets : List String) : Lean.Json → Lean.Json
  | .str s   => .str (scrubValues secrets s)
  | .arr xs  => .arr (xs.map (scrubJson secrets))
  | .obj kvs => .obj (kvs.map fun _ v => scrubJson secrets v)
  | j        => j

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
/-- What the user and password of a URL's user information run over. A `:` is the separator
    between them, and also allowed in the password. -/
private def isUserInfoChar (c : Char) : Bool :=
  !(c.isWhitespace || c == '"' || c == '\'' || c == '\\' || c == '/' || c == '@' ||
    c == '<' || c == '>' || c == '`')
/-- What a JSON key, an HTTP header name or a long option's name runs over. -/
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

/-- The MySQL clients, whose `-p` takes the password attached (`-psecret`). -/
private def mysqlCommands : List String :=
  ["mysql", "mysqldump", "mysqladmin", "mysqlimport", "mysqlshow", "mysqlcheck", "mariadb",
   "mariadb-dump", "mariadb-admin"]

/-- A quoted value longer than this is not taken for one: the closing quote is too far away to be
    the one that closes it. -/
private def maxQuotedValue : Nat := 8192

/-- A header name, a key or an option name longer than this is not looked at: none of the ones
    that matter come near it, and a bound here is what keeps a long run of `a.a.a.…` from being
    re-read word by word. -/
private def maxName : Nat := 64

/-- A user name (`-u user:password`) longer than this is not taken for one. -/
private def maxUser : Nat := 256

/-- The index past the run of characters satisfying `p` that starts at `i`. -/
private def spanFrom (cs : Array Char) (p : Char → Bool) (i : Nat) : Nat := Id.run do
  let mut j := i
  while h : j < cs.size do
    if p cs[j] then j := j + 1 else break
  return j

/-- `spanFrom`, but reading at most `cap + 1` characters: a result past `i + cap` says only that
    the run is longer than `cap`. -/
private def spanCapped (cs : Array Char) (p : Char → Bool) (i cap : Nat) : Nat := Id.run do
  let mut j := i
  while j < cs.size do
    if j > i + cap then break
    if p cs[j]! then j := j + 1 else break
  return j

private def startsAt (cs : Array Char) (i : Nat) (pre : String) : Bool := Id.run do
  -- The first character first: this is asked at nearly every position, and nearly always no.
  if h : i < cs.size then
    if cs[i] != pre.front then return false
  else return pre.isEmpty
  let mut k := i
  for c in pre.toList do
    if h : k < cs.size then
      if cs[k] != c then return false
      k := k + 1
    else return false
  return true

private def slice (cs : Array Char) (i j : Nat) : String := String.ofList (cs.extract i j).toList

/-- The quote at `i`, if there is one: `"`; a quote escaped once (`\"`, a quote inside a JSON
    string, as every command's output in the log is) or more (`\\\"`, a JSON document printed
    inside a tool result); or `'`. -/
private def quoteAt (cs : Array Char) (i : Nat) : Option String :=
  if i ≥ cs.size || (cs[i]! != '\'' && cs[i]! != '"' && cs[i]! != '\\') then none
  else if startsAt cs i "'" then some "'"
  else
    let b := spanCapped cs (· == '\\') i 15
    -- An odd number of backslashes escapes the quote; an even number is escaped backslashes,
    -- and the quote after them closes a string rather than opening one.
    if (b == i || (b - i) % 2 == 1) && b - i ≤ 15 && startsAt cs b "\"" then
      some (slice cs i (b + 1))
    else none

/-- Past the blanks starting at `i`: spaces, tabs and line breaks, and the escaped ones of a JSON
    line (`\n`, `\t`, `\r`) — what lies between a key and its value in a pretty-printed document. -/
private def skipBlanks (cs : Array Char) (i : Nat) : Nat := Id.run do
  let mut j := i
  while h : j < cs.size do
    let c := cs[j]
    if c == ' ' || c == '\t' || c == '\n' || c == '\r' then j := j + 1
    else if c == '\\' && j + 1 < cs.size &&
        (cs[j + 1]! == 'n' || cs[j + 1]! == 't' || cs[j + 1]! == 'r') then j := j + 2
    else break
  return j

/-- Past the spaces and tabs starting at `i`. -/
private def skipSpaces (cs : Array Char) (i : Nat) : Nat :=
  spanFrom cs (fun c => c == ' ' || c == '\t') i

/-- Where the value quoted with `q` that starts at `i` ends: the index of the closing `q`. An
    escape (`\x`) is stepped over whole, so what lies between is whole characters and whole
    escapes, and replacing it keeps a JSON line JSON. `none` when the line ends first — a real
    newline or an escaped `\n` — or the value would be implausibly long. -/
private def closingQuote (cs : Array Char) (q : String) (i : Nat) : Option Nat := Id.run do
  let mut j := i
  while j < cs.size do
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

/-- Whether a long option names a credential it takes as its argument: `--password`, `--token`,
    `--api-key`, but not `--password-stdin` or `--token-file`, whose argument is not one. -/
private def looksSecretOption (name : String) : Bool :=
  let n := name.toLower
  looksSecretKey name &&
    !(["-stdin", "-file", "-path", "-env", "-cmd", "-command", "-helper", "-type"].any
      fun (e : String) => n.endsWith e)

/-- Whether a URL's user, with no password after it, is a token: long and with a digit in it.
    `git` and `x-access-token` are not; `https://<token>@github.com` is. -/
private def looksTokenUser (cs : Array Char) (i j : Nat) : Bool :=
  j ≥ i + 20 && (List.range (j - i)).any fun k => cs[i + k]!.isDigit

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

/-- The value of an option starting at `vs`: quoted (to its closing quote) or bare, and not
    another option. The end of what is replaced, and the quote to put back after the marker. -/
private def optionValue (cs : Array Char) (vs : Nat) : Option (Nat × Nat × String) :=
  match quoteAt cs vs with
  | some q =>
    match closingQuote cs q (vs + q.length) with
    | some ve => if ve > vs + q.length then some (vs + q.length, ve + q.length, q) else none
    | none => none
  | none =>
    -- Refused before the run is read, not after: a refusal consumes nothing, and the next
    -- option inside the run (`--api-key=$--api-key=$…`) would read it again.
    if vs ≥ cs.size || cs[vs]! == '-' || cs[vs]! == '$' then none
    else
      let ve := spanFrom cs isBareChar vs
      if ve > vs then some (vs, ve, "") else none

/-- Take credential-shaped text out of `s`: see the module docstring.

    One pass, left to right, and linear in the length of `s`: every look ahead either consumes
    what it read, is bounded by a constant (`maxName`, and `maxQuotedValue` for a quote that does
    not close, which a later quote of the same kind would have closed), or is remembered (a run
    of JWT characters that is not one, a `-u` user's run), so no character is re-read more than a
    bounded number of times however the line is built. -/
def scrubPatterns (s : String) : String := Id.run do
  let cs := s.toList.toArray
  let mut out := ""
  let mut i := 0
  -- Whether the character before `i` continues a word, so a prefix inside a longer word is not
  -- taken for a token's start.
  let mut prevWord := false
  -- The end of the last run of JWT characters that was not a JWT: any `eyJ` inside it starts a
  -- shorter run with fewer dots, which is not one either.
  let mut notJwtBefore := 0
  -- The last `-u user` run read, by start and end: a later start inside it ends there too.
  let mut userRun : Nat × Nat := (0, 0)
  -- Whether this command line is a MySQL client's, whose `-p` takes the password attached.
  let mut mysqlLine := false
  let mut fuel := cs.size + 1
  while i < cs.size && fuel > 0 do
    fuel := fuel - 1
    let c := cs[i]!
    -- `"KEY": "value"`, `\"KEY\":\"value\"` inside a JSON string (or `\\\"KEY\\\"…` a level
    -- further in), `'KEY': 'value'`: a JSON (or Python, or YAML) key whose name says the value is
    -- a credential — an MCP configuration, a `curl -H` header map, a settings file the agent
    -- printed. Blanks and line breaks may sit on either side of the `:`.
    if let some q := quoteAt cs i then
      let ks := i + q.length
      let ke := spanCapped cs isKeyChar ks maxName
      if ke > ks && ke ≤ ks + maxName && startsAt cs ke q && looksSecretKey (slice cs ks ke) then
        let p := skipBlanks cs (ke + q.length)
        if p < cs.size && (cs[p]! == ':' || cs[p]! == '=') then
          let vs := skipBlanks cs (p + 1)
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
      if cs[i + 1]! == 'n' then mysqlLine := false
      out := out.push c |>.push cs[i + 1]!
      i := i + 2
      prevWord := false
      continue
    if c == '\n' || c == ';' || c == '|' || c == '&' then mysqlLine := false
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
      if i ≥ notJwtBefore && startsAt cs i "eyJ" then
        let j := spanFrom cs isJwtChar i
        let dots := (List.range (j - i)).foldl (fun n k => if cs[i + k]! == '.' then n + 1 else n) 0
        if j - i ≥ 30 && dots ≥ 2 then
          out := out ++ marker
          i := j
          prevWord := true
          continue
        notJwtBefore := j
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
      if c == '-' then
        -- `-u user:password`, `--user user:password`, `-uuser:password` (and `-U`,
        -- `--proxy-user`), as `curl` takes them.
        let flag := ["--proxy-user", "--user", "-u", "-U"].find? (startsAt cs i ·)
        if let some f := flag then
          let a := i + f.length
          let attached := f.length == 2 && a < cs.size && isBareChar cs[a]! && cs[a]! != '='
          if a < cs.size && (cs[a]! == ' ' || cs[a]! == '=' || attached) then
            let u0 := if attached then a else skipSpaces cs (a + 1)
            let q := quoteAt cs u0
            let us := u0 + (q.map (·.length)).getD 0
            -- Read to its end once, however long: a later start inside the same run ends there
            -- too, so `-u=-u=-u=…` is not re-read from every `-u`.
            let ue :=
              if userRun.1 ≤ us && us < userRun.2 then userRun.2
              else spanFrom cs (fun c => isBareChar c && c != ':') us
            userRun := (us, ue)
            if ue > us && ue ≤ us + maxUser && ue < cs.size && cs[ue]! == ':' then
              let pe := match q with
                | some q => (closingQuote cs q (ue + 1)).getD (ue + 1)
                | none => spanFrom cs isBareChar (ue + 1)
              if pe > ue + 1 && slice cs (ue + 1) pe != marker then
                out := out ++ slice cs i (ue + 1) ++ marker
                i := pe
                prevWord := false
                continue
        -- `--password x`, `--token=x`, `--api-key "x"`: a long option naming a credential.
        if startsAt cs i "--" then
          let ne := spanCapped cs isKeyChar (i + 2) maxName
          if ne > i + 2 && ne ≤ i + 2 + maxName && ne < cs.size &&
              (cs[ne]! == ' ' || cs[ne]! == '=') && looksSecretOption (slice cs (i + 2) ne) then
            let vs := if cs[ne]! == '=' then ne + 1 else skipSpaces cs ne
            if let some (cs0, ce, q) := optionValue cs vs then
              if slice cs cs0 (ce - q.length) != marker then
                out := out ++ slice cs i cs0 ++ marker ++ q
                i := ce
                prevWord := false
                continue
        -- `mysql -psecret`: attached, as MySQL takes it (`-p secret` prompts, and `secret` is
        -- the database). Only on a MySQL client's command line: `-p` means a port, a parent
        -- directory or a proxy to every other command.
        if mysqlLine && startsAt cs i "-p" then
          if let some (cs0, ce, q) := optionValue cs (i + 2) then
            if slice cs cs0 (ce - q.length) != marker then
              out := out ++ slice cs i cs0 ++ marker ++ q
              i := ce
              prevWord := false
              continue
      if isWordChar c then
        -- `Authorization: token …`, `X-Api-Key: …`, `X-Api-Key:…`: a header whose value is a
        -- credential. The scheme an `Authorization` value starts with is kept, the credential
        -- after it is not. The name is read only so far: no header that matters is longer.
        let he := spanCapped cs isKeyChar i maxName
        if he ≤ i + maxName && he < cs.size && cs[he]! == ':' &&
            !startsAt cs he "://" && secretHeaders.contains (slice cs i he).toLower then
          let vs := skipSpaces cs (he + 1)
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
        if mysqlCommands.contains name then mysqlLine := true
        -- `NAME=value`, `NAME="value"`, `NAME='value'` (and `NAME=\"value\"` inside a JSON
        -- string) where the name says it is a secret; `export NAME=…` the same; and with
        -- spaces around the `=`, as Python, TOML and ini files write it.
        let eq := skipSpaces cs j
        if eq < cs.size && cs[eq]! == '=' && !(eq + 1 < cs.size && cs[eq + 1]! == '=') &&
            looksSecretName name then
          let vs := skipSpaces cs (eq + 1)
          let spaced := eq > j || vs > eq + 1
          if let some q := quoteAt cs vs then
            let qs := vs + q.length
            if let some ve := closingQuote cs q qs then
              if ve > qs && slice cs qs ve != marker then
                out := out ++ slice cs i qs ++ marker ++ q
                i := ve + q.length
                prevWord := false
                continue
          else if !spaced then
            let k := spanFrom cs isValueChar (j + 1)
            if k > j + 1 && slice cs (j + 1) k != marker then
              out := out ++ name ++ "=" ++ marker
              i := k
              prevWord := true
              continue
          else
            -- Spaced and unquoted is code as often as configuration: a call or an index
            -- (`password = getpass()`, `token = env["X"]`) or a number (`max_tokens = 4096`)
            -- is not a credential.
            let k := spanFrom cs isBearerChar vs
            let call := k < cs.size && (cs[k]! == '(' || cs[k]! == '[')
            let number := (List.range (k - vs)).all fun n => cs[vs + n]!.isDigit
            if k > vs && !call && !number && slice cs vs k != marker then
              out := out ++ slice cs i vs ++ marker
              i := k
              prevWord := true
              continue
        -- `NAME: "value"`, as YAML writes a secret: quoted only, since `Token: …` unquoted is as
        -- likely prose.
        if j < cs.size && cs[j]! == ':' && looksSecretName name then
          let vs := skipSpaces cs (j + 1)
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
          let vs := skipSpaces cs j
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
    -- `scheme://user:password@`: the password goes, `:`s in it included; and
    -- `scheme://<token>@`, a token as the user with no password.
    if c == ':' && startsAt cs i "://" then
      let us := i + 3
      let p := spanFrom cs isUserInfoChar us
      if p > us && p < cs.size && cs[p]! == '@' then
        let colon := spanFrom cs (fun c => c != ':' && c != '@') us
        if colon < p then
          let user := if looksTokenUser cs us colon then marker else slice cs us colon
          if p > colon + 1 && slice cs (colon + 1) p != marker then
            out := out ++ "://" ++ user ++ ":" ++ marker ++ "@"
            i := p + 1
            prevWord := false
            continue
        else if looksTokenUser cs us p && slice cs us p != marker then
          out := out ++ "://" ++ marker ++ "@"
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
