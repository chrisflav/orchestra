import Lean.Data.Json
import Std.Http
import Std.Net
import Orchestra.Config
import Orchestra.Dirs
import Orchestra.Queue
import Orchestra.TaskStore
import Orchestra.Listener
import Orchestra.Usage
import Orchestra.Secret
import Orchestra.Oidc
import Orchestra.Skill
import Orchestra.Interactive.Store
import Orchestra.Resident.Inbox
import Orchestra.Resident.Zulip
import Orchestra.Resident.Schedule
import Orchestra.Resident.TaskSpend
import Orchestra.Identity
import Orchestra.Utils.UnixSocket
import Orchestra.Utils.Files
import Orchestra.Utils.JsonBounds
import Orchestra.ApiClient
import Orchestra.GitHub
import Orchestra.Exec.Backend
import Orchestra.TaskLog
import Orchestra.QueueNotify


open Lean (Json ToJson FromJson)
open Std.Net
open Std.Async
open Std.Http (Request Response Body Chunk Header Status Method)
open Std.Http.Server (Handler)

/-!
# Orchestra Web Dashboard

`orchestrad dashboard` answers six things on one port:

  * `GET /api/openapi.json` — the API's own description, uncredentialed.
  * `POST /api/login`, `POST /api/logout`, `GET /api/session`, and — when a provider is
    configured — `GET /api/oidc/login` and `GET /api/oidc/callback`: the authentication surface.
  * `GET /api/v1/<kind>` — the read API: resources and collections, described by that spec.
  * `POST`/`PUT`/`DELETE /api/v1/<kind>` — the write API: orchestra's configuration, plus the
    actions that are not configuration at all (`POST /api/v1/queue` and
    `POST /api/v1/queue/{id}/cancel`).
  * `GET /sse/v1/<kind>` — the read payloads pushed as Server-Sent Events when they change.
  * everything else — the compiled front-end from `--site`, with a single-page-app fallback.

The API is a general one that this repository's front-end happens to be a client of, not a
set of view models shaped for its pages. That distinction is what the wire conventions and
the collection envelope below are for: the payloads carry instants rather than rendered
phrases, `null` rather than `""`, and every list is pageable, so a script or another UI can
consume them without knowing which page asked first.

The transport is `Std.Http`, Lean's HTTP/1.1 server. This module supplies a `Handler` and
nothing below it: request parsing, header validation, keep-alive, chunked encoding, the
timeouts that bound a slow client, and the accept loop are all the library's. What is left
here is routing, authentication, and turning orchestra's state into JSON.

`Std.Http` leaves a request-target alone — percent-escapes undecoded, dot-segments
unnormalised — which is exactly what the path guards below rely on: `%2e%2e` has to stay an
ordinary filename that names nothing, rather than arrive as a second spelling of `..`.

The front-end is a React/TypeScript app under `web/`, built by Vite into `web/dist` and
handed to `serve` with `--site`. It is not compiled into the binary: the bundle is a build
artifact, so the Docker image builds it in a Node stage and copies it to a fixed path (see
`docker/Dockerfile`). Nothing here renders HTML.

Adding a page = a Lean `Json` builder plus a route arm in `renderStoreApi` or `renderApi` (here)
+ a typed client call and a React page under `web/src/pages/`.

## What is writable, and what a write costs

Two resources are configuration, and both are writable: **listeners** (event sources
that enqueue work) and **skills** (the Markdown an agent
is handed). Everything else the API serves — the queue, task history, concerts, the
authentication sources — is either a record of something that already happened or is owned by
another system, and is read-only here.

One route writes no file and configures nothing: `POST /api/v1/queue/{id}/cancel` asks the
daemon to stop the one task that id names. It is on the API because the cancellation tokens are
held by the process that launched that sandbox and by nothing else — an operator watching a run
from this dashboard would otherwise have to reach a shell to stop it. What travels is one message
over the daemon's unix socket, naming the entry; the socket stays off the network, and this route
is the only thing on the HTTP side that speaks to it. It stops one task rather than all of them
because that is the decision the person looking at the page is making: the other three runs on
this host are not part of it. Nothing here stamps a status: the worker running the task is the one
that writes `cancelled` onto its entry, and a second writer would race it.

`POST /api/v1/queue` puts a task on the queue, for an **API client** (`Orchestra.ApiClient`)
rather than for the operator: another system holding a token of its own, bounded by a policy in
its client file. The entry is built here and handed to the daemon over the same socket, as the
`add_task` message `orchestra queue add` sends, so the daemon stays the one writer of new entries.
A client may also read (`GET /api/v1/queue/{id}`, and its stream) and cancel the entries it
queued, and nothing else — see *Authentication*.

Two properties every write holds to:

  * **A rejected body changes nothing.** Validation runs to completion against the *text the
    client sent* before anything is opened for writing; the store never sees a half-checked
    record. See `Listener.validateListenerConfig` and `Skill.validate`,
    which live beside the models rather than here so that each rule has one definition rather
    than one per caller.
  * **A reader never sees a torn file.** Every write is a write-and-rename
    (`Utils.writeFileAtomically`), because the process reading these files is not the process
    writing them: the daemon re-reads listener configs on every tick.

The API stores the raw text it was given rather than a re-serialised record. Listener configs
are the reason: they are read through `applySecrets`, so a client that fetched a *parsed* config
and sent it back would write the expanded secret into a file whose entire purpose is not to
contain one. Storing text also means a field this version does not know about survives an edit
by a client that does not know about it either.

## Authentication

One shared secret, presented two ways:

  * **Browsers** `POST /api/login` with it and get an opaque session id back in an `HttpOnly`,
    `SameSite=Strict` cookie. The secret itself never reaches JavaScript, so an XSS bug in the
    front-end cannot exfiltrate it, and the cookie rides SSE requests automatically — which is
    what lets `EventSource` authenticate without a token in the URL (and therefore out of
    access logs, `Referer` headers and browser history).
  * **Scripts** send `Authorization: Bearer <secret>` directly. This is how `orchestra`, the
    CLI, talks to this server.

A third credential reaches a handful of routes only: an **API client's** token
(`Orchestra.ApiClient`), sent as `Authorization: Bearer <token>`. It may `POST /api/v1/queue`, and
`GET /api/v1/queue/{id}` (or stream it), and `POST /api/v1/queue/{id}/cancel` — the last two only
for entries it queued; anyone else's is a `404`, as if it did not exist. Every other route answers
it `403`. `POST /api/v1/queue` is a client's route alone: the operator queues from a shell, where
the queue's socket already is, and a request that came with the password would have no policy to
be held to.

Browsers have a second way to the same session when an OpenID Connect provider is configured
(`Orchestra.Oidc`): `GET /api/oidc/login` sends the browser to the provider, and
`GET /api/oidc/callback` issues the session cookie — the very cookie `POST /api/login` issues, from
the same store — once the provider has vouched for someone on the allowlist. Everything below
about the session holds for it unchanged. What is particular to that flow is how its cookies
travel, which is *Logging in through a provider* below.

Every comparison is constant-time (`Secret.constantTimeEq`). There is no CORS header anywhere:
the site and the API are the same origin, and a wildcard `Access-Control-Allow-Origin` is
incompatible with cookie credentials in the first place. Development against Vite's dev server
goes through its proxy (`web/vite.config.ts`), which keeps that property.

Every route that is not a `GET` requires that credential, including the ones that only read —
there are none. `POST /api/login` is the single exception, by definition: it is how the
credential is obtained. `GET /api/session` and `GET /api/openapi.json` are also uncredentialed,
and both are covered above; neither discloses anything a caller could not learn by trying. So are
the two OIDC routes, for the reason `POST /api/login` is: they are how a credential is obtained.

### Cross-site request forgery

A cookie is an *ambient* credential: the browser attaches it to a request the user did not
knowingly make. That is what makes a write API reachable by cookie a CSRF question, and it does
not have a one-word answer.

**The first lock is `SameSite=Strict`.** The session cookie carries it, so no request initiated
from another site carries the cookie at all — not a form post, not an image, not a `fetch`. A
page on `evil.example` that posts to `DELETE /api/v1/listeners/nightly` reaches this server
unauthenticated and is answered `401`. That covers the entire classical CSRF surface.

It is worth being precise about what that argument leans on, because "SameSite handles it" is
usually said too quickly:

  * It is enforced by the *browser*, not by this server. A server cannot verify that the client
    honoured it. Every currently-supported browser does; a sufficiently old one does not, and
    against such a client the second lock below is what remains.
  * `SameSite` is same-*site*, not same-origin: another origin on the same registrable domain
    would be treated as first-party. In the deployment this is built for the dashboard is the
    only thing on its origin and it serves no user-supplied HTML, so there is no sibling origin
    to be attacked from. Behind a reverse proxy that puts other applications on the same domain,
    that assumption is the operator's to check.
  * It says nothing about a request the *user's own page* makes, which is XSS, not CSRF. The
    answer to that is that the secret never reaches JavaScript and the session is `HttpOnly`, so
    an injected script can act only for as long as it is running in the page.

**The second lock is the content type.** Every write must arrive as `application/json`. An HTML
form can only send `application/x-www-form-urlencoded`, `multipart/form-data` or `text/plain`,
so a form post cannot satisfy this whatever the browser does about cookies. A cross-origin
`fetch` that sets `Content-Type: application/json` is no longer a CORS *simple* request and is
preflighted; this server answers no `OPTIONS` and sends no `Access-Control-Allow-*`, so the
preflight fails and the real request is never sent. The two locks fail independently, which is
the point of having two.

**A synchroniser token is deliberately absent.** It would add a third lock covering neither more
nor different ground: with `SameSite=Strict` the attacker cannot obtain a cookie-bearing
request, and with the content-type gate they cannot form one without a preflight. What it would
add is a token to mint, store, rotate and get wrong, and a second failure mode (a stale token
after a restart) for the one client — the browser — that already works. If the cookie ever loses
`SameSite=Strict` (a deployment that needs cross-site framing, say), that trade changes and the
token is the thing to add.

**An `Origin` check is also deliberately absent.** Rejecting a write whose `Origin` header names
a host other than `Host` would be a cheap third lock, and it is what many APIs do. It is left
out because it is the one of the three that can fail *closed on a correct deployment*: a reverse
proxy that rewrites `Host` to an internal name — a common and otherwise harmless configuration —
makes every browser write fail with a header mismatch the operator did not cause and cannot see
from the front-end. Non-browser clients send no `Origin` at all, so the check would protect
exactly the case `SameSite` already covers, at the cost of a deployment failure mode. If it is
ever added, it must be `Origin`-present-and-mismatched, never `Origin`-absent.

### Logging in through a provider

The provider sends the browser back to `GET /api/oidc/callback` with a top-level navigation that
*another site* initiated. A `SameSite=Strict` cookie is not sent on such a request, which is the
whole point of Strict, so nothing the flow needs at the callback can live in the session cookie
or in any Strict cookie. Two things are needed there, and each lives where it can be reached:

  * **The flow's secrets** — `state`, `nonce` and the PKCE verifier — stay in this process
    (`Oidc.Pending`), short-lived, bounded in number and single-use. They never reach the
    browser except `state`, which the protocol sends through it anyway.
  * **Proof that this browser started the flow** is a second cookie, `orchestra_oidc`, holding
    the `state` it was sent off with. It is `SameSite=Lax`, which is exactly what lets it ride
    the provider's redirect back (Lax cookies are sent on cross-site top-level `GET`
    navigations), and it is scoped as narrowly as a cookie can be: `HttpOnly`, `Path=/api/oidc/`,
    ten minutes, cleared by the callback whatever the outcome. It authenticates nothing; it only
    has to equal the `state` in the URL. Without it, a callback URL the attacker obtained for
    their own account would log the victim in as the attacker (login CSRF), because the
    server-side store would recognise the attacker's `state` as perfectly valid.

The session cookie itself stays `SameSite=Strict`, so nothing in *Cross-site request forgery*
changes. The callback sets it and answers `303 See Other` to `/`, and that redirect is the hop
the Strict cookie needs. The navigation to `/` is still part of the chain the provider started, so
the browser does not send the brand-new cookie on it — but it does not have to: `/` is the app
shell, which is served without a credential. The first thing the app does is `fetch`
`/api/session`, and that request is initiated by a page on this origin, so it is same-site and
carries the cookie. From there on every request does. The callback never needs to see the
session cookie, and no page that does is reached by the cross-site navigation itself.

A callback that fails goes back to `/` too, with `?oidc_error=<reason>`, where `<reason>` is one
of six fixed words the login page knows how to say (`unavailable`, `denied`, `expired`,
`failed`, `forbidden`, and `busy` for an address that has started too many logins at once). Nothing the request carried is reflected into the page. The details —
which claim failed, who was not on the allowlist — go to the server's log, which is the one place
an operator can act on them and the one place an attacker probing the flow cannot read.
-/

namespace Orchestra.Dashboard

/-! ## Secret resolution

Resolution and comparison of the shared secret live in `Orchestra.Secret`, because the CLI needs
both and is no longer in the same binary as this module. -/

open Orchestra.Secret (constantTimeEq randomHex)

/-! ## Responses -/

/-- What every response carries. `nosniff` and `DENY` matter because this server hands out
    both JSON and the app bundle: they stop a JSON body from being coerced into a script
    context and stop the whole dashboard from being framed by another page. -/
private def secured (b : Response.Builder) : Response.Builder :=
  b |>.header! "X-Content-Type-Options" "nosniff"
    |>.header! "X-Frame-Options" "DENY"
    |>.header! "Referrer-Policy" "no-referrer"

/-- A JSON response, optionally setting the session cookie. -/
private def jsonResp (j : Json) (status : Status := .ok) (setCookie : Option String := none)
    : Async (Response Body.Any) := do
  let b := (secured (Response.withStatus status)).header! "Cache-Control" "no-store"
  let b := match setCookie with
    | some cookie => b.header! "Set-Cookie" cookie
    | none        => b
  return ← b.json (Json.compress j)

private def errorResp (msg : String) (status : Status) : Async (Response Body.Any) :=
  jsonResp (Json.mkObj [("error", msg)]) status

private def tooLargeResp : Async (Response Body.Any) :=
  errorResp "the request body is too large" .payloadTooLarge

/-- The request body as text, or `none` when it is longer than `limit` bytes (or unreadable). -/
private def readBounded (req : Request Body.Stream) (limit : UInt64) : Async (Option String) := do
  try return some (← req.body.readAll (maximumSize := some limit))
  catch _ => return none

private def unauthorizedResp : Async (Response Body.Any) := errorResp "unauthorized" .unauthorized
private def notFoundJsonResp : Async (Response Body.Any) := errorResp "not found" .notFound
private def methodNotAllowedResp : Async (Response Body.Any) :=
  errorResp "method not allowed" .methodNotAllowed

/-! ## Request accessors

The request-target is used verbatim throughout: `Std.Http` neither decodes percent-escapes
nor normalises dot-segments, so what these return is what the client sent. -/

/-- The request path, without the query string and with its segments still percent-encoded.

    Not `private`: this is the input every path guard below is handed, and its verbatim-ness
    is a property of `Std.Http` rather than of this code, so `OrchestraTest.Dashboard` pins it
    directly. -/
def pathOf (uri : Std.Http.RequestTarget) : String :=
  toString uri.path

/-- Look up a request header. `Header.Name` is case-insensitive, so `Cookie` and `cookie` are
    the same key. -/
private def reqHeader (req : Request Body.Stream) (name : String) : Option String :=
  (req.line.headers.get? (Header.Name.ofString! name)).map toString

/-! ## Request parsing -/

private def hexVal? (c : Char) : Option UInt8 :=
  if '0' ≤ c && c ≤ '9' then some (UInt8.ofNat (c.toNat - '0'.toNat))
  else if 'a' ≤ c && c ≤ 'f' then some (UInt8.ofNat (c.toNat - 'a'.toNat + 10))
  else if 'A' ≤ c && c ≤ 'F' then some (UInt8.ofNat (c.toNat - 'A'.toNat + 10))
  else none

private def percentDecodeAux : List Char → ByteArray → Option ByteArray
  | [],               acc => some acc
  | '%' :: h :: l :: t, acc =>
    match hexVal? h, hexVal? l with
    | some hv, some lv => percentDecodeAux t (acc.push (hv * 16 + lv))
    | _,       _       => none
  | '%' :: _,         _   => none
  | c :: t,           acc => percentDecodeAux t (acc ++ c.toString.toUTF8)

/-- Percent-decode a URL component. `none` when the escapes are malformed or the result is
    not valid UTF-8 — a rejected request beats a silently mangled one. -/
def percentDecode (s : String) : Option String := do
  let bytes ← percentDecodeAux s.toList ByteArray.empty
  String.fromUTF8? bytes

/-- Decode one path component and accept it only if it can name nothing but itself.

    Every detail endpoint (`/api/tasks/<id>`, `/api/listeners/<name>`, …) feeds its component
    to a loader that builds a filename from it, so this is the same boundary `staticCandidate`
    guards for the site directory, and it is enforced *after* decoding — otherwise `%2e%2e`
    would be a second spelling of `..` that the raw check never sees. -/
def safeSegment (raw : String) : Option String := do
  let s ← percentDecode raw
  if s.isEmpty || s == "." || s == ".." then none
  else if s.any (fun c => c == '/' || c == '\\' || c.toNat < 0x20 || c.toNat == 0x7f) then none
  else some s

/-- The value of one cookie in a `Cookie:` header value. -/
def cookieValue (raw : String) (name : String) : Option String :=
  (raw.splitOn ";").findSome? fun kv =>
    match kv.trimAscii.toString.splitOn "=" with
    | k :: vs => if k == name then some (String.intercalate "=" vs) else none
    | _       => none

/-- Extract the API/SSE kind from a `/api/<kind>` or `/sse/<kind>` path. The prefix is
    stripped verbatim; individual components are validated later by `renderApi`. -/
def apiKind (prefix_ : String) (path : String) : Option String :=
  if path.startsWith prefix_ then some (path.drop prefix_.length).toString else none

/-! ## Paging

Every collection answers the same three parameters, and every collection answers in the same
envelope. A bad value is a `400`, and so is a parameter the collection cannot honour: a caller
that sends `?limit=abc`, or asks a list of listeners for everything `?since` yesterday, has a
bug, and answering with a plausible page hides it. Parameters this version does not know are
ignored, so a later one can add some without breaking a caller that sends them. -/

/-- What a read produced. `badRequest` exists so that a rejected parameter is distinguishable
    from a resource that does not exist — the two are different bugs on the caller's side. -/
inductive ApiResult
  | ok (payload : Json)
  | notFound
  | badRequest (why : String)
deriving BEq

/-- Page size when `limit` is absent. -/
private def defaultLimit : Nat := 50

/-- The most any one response will carry, whatever `limit` asks for. Present so that a client
    cannot turn a single request into an unbounded read of the task store. -/
private def maxLimit : Nat := 500

/-- Ceiling on `offset`. Not a bound on a page, which `maxLimit` is: an offset is where a page
    starts, and a history longer than a page has to be reachable past its first `maxLimit` items.
    Capping it at `maxLimit`, as it was, made everything older than the newest 550 unreachable
    while answering as though the offset had been honoured. -/
private def maxOffset : Nat := 1000000000

/-- How much of a list item's `prompt` a `brief=true` read carries (`briefPrompts`). -/
def briefPromptChars : Nat := 200

/-- `brief=true` or `brief=false` (the default). -/
private def briefParam (q : Std.Http.URI.Query) : Except String Bool :=
  match q.get "brief" with
  | none | some "false" => .ok false
  | some "true" => .ok true
  | some raw => .error s!"'brief' must be 'true' or 'false', got '{raw}'"

/-- A list as a list shows it: every item's `prompt` cut to its first `briefPromptChars`
    characters. The lists of entries and runs carry each one's prompt, which for a task written
    as an issue is kilobytes, and a row shows one line of it; fifty rows of whole prompts were most
    of the bytes of the queue, the task list and the overview. The item's detail still has all of
    it, and so does a read without `brief`, which is what an API client gets unless it asks.

    Applied to the arrays a list or the overview carries: `items`, `activeQueue`, `recentTasks`.
    Public, so that `OrchestraTest.Dashboard` can pin it. -/
def briefPrompts (j : Json) : Json :=
  let cut (item : Json) : Json :=
    match item.getObjValAs? String "prompt" with
    | .ok p =>
      if p.length ≤ briefPromptChars then item
      else item.setObjVal! "prompt" (Json.str ((p.take briefPromptChars).toString ++ "…"))
    | .error _ => item
  ["items", "activeQueue", "recentTasks"].foldl (init := j) fun j key =>
    match j.getObjVal? key with
    | .ok (.arr xs) => j.setObjVal! key (Json.arr (xs.map cut))
    | _ => j

/-- How much of a task's log a response carries when `logLimit` is absent.

    Bounded by default because this payload is re-sent on every SSE tick: an agent that has
    been running for hours produces a log far larger than anything a reader scrolls through,
    and shipping all of it every two seconds costs the server a full re-read and the client a
    full re-parse. The tail is the end people actually read, and `logTotal` reports what was
    left out — a caller that wants more asks for it. -/
private def defaultLogLimit : Nat := 500

private def maxLogLimit : Nat := 10000

/-- Ceiling on the transcript cursor. Not a bound on anything real — a cursor is a position, not
    a quantity — but `natParam` takes one, and a value this far past the end of any transcript
    means the same thing as any other: nothing follows it. -/
private def maxAfter : Nat := 1000000000

/-- Ceiling on what a caller may set a session's budget to, in USD.

    Not a policy about what a session should cost — that is `config.json`'s default — but the
    same kind of bound every other parameter in this API carries, so that one request cannot
    turn into an unbounded bill. -/
private def maxSessionBudgetUsd : Float := 100.0

/-- An amount of USD as a sentence says it, to the cent.

    `toString` on a `Float` writes six decimal places, and "at most 100.000000 USD" is the kind
    of message that reads as a machine talking to itself — which matters now that the dashboard's
    own start form can provoke it.

    Rounded **down**, so a bound rendered through this is always a value the bound itself
    accepts. To nearest it would not be: `2.675 * 100.0` is `267.4999…` in binary, which rounds
    to `268`, and a caller who then sends `2.68` would be refused by the very message that told
    them `2.68` was allowed. Negatives and anything past `UInt64` are not amounts of money and
    come back as `0`, which is what `Float.toUInt64` saturates them to anyway. -/
def usdLabel (usd : Float) : String :=
  let cents := (usd * 100.0).floor.toUInt64.toNat
  if cents % 100 == 0 then toString (cents / 100)
  else
    let frac := cents % 100
    s!"{cents / 100}.{if frac < 10 then "0" else ""}{frac}"

/-- The session budget ceiling, as a sentence says it. -/
private def maxSessionBudgetLabel : String := usdLabel maxSessionBudgetUsd

/-- Ceiling on the daily budget an operator may set for a resident, in USD. A bound on a slip of
    the keyboard, as `maxSessionBudgetUsd` is, and higher than it because that is already what
    `residents.budget_per_day` defaults to. What configuration says is not held to it. -/
private def maxResidentBudgetUsd : Float := 1000.0

/-- The most tasks a day an operator may let a resident queue: a bound on a slip of the keyboard, as
    `maxResidentBudgetUsd` is. A `max_tasks` in configuration is not held to it. -/
private def maxResidentTasksPerDay : Nat := 100

private structure Page where
  size   : Nat
  skip   : Nat
  /-- Keep only items created at or after this instant, as epoch seconds. -/
  since  : Option Int

private abbrev Query := Std.Http.URI.Query

private def natParam (q : Query) (name : String) (dflt cap : Nat) : Except String Nat :=
  match q.get name with
  | none     => .ok dflt
  | some raw =>
    match raw.toNat? with
    | some n => .ok (min n cap)
    | none   => .error s!"'{name}' must be a non-negative integer, got '{raw}'"

/-- Reject a paging parameter this collection has no meaning for. -/
private def refuse (q : Query) (name : String) (why : String) : Except String Unit :=
  if (q.get name).isSome then .error s!"'{name}' {why}" else .ok ()

/-- Parse the page for a collection ordered by time. -/
private def parsePage (q : Query) : Except String Page := do
  let size   ← natParam q "limit" defaultLimit maxLimit
  let skip   ← natParam q "offset" 0 maxOffset
  let since ← match q.get "since" with
    | none     => pure none
    | some raw =>
      match Usage.parseIso8601 raw with
      | some e => pure (some e)
      | none   => .error s!"'since' must be an RFC 3339 timestamp, got '{raw}'"
  return { size, skip, since }

/-- Parse the page for a collection that has no time order — a listener or a skill is
    configuration, not an event, so `since` would have nothing to compare against. -/
private def parseUnorderedPage (q : Query) : Except String Page := do
  refuse q "since" "is not supported by this collection, which is not ordered by time"
  let size   ← natParam q "limit" defaultLimit maxLimit
  let skip   ← natParam q "offset" 0 maxOffset
  return { size, skip, since := none }

/-- The one collection envelope.

    `total` counts what matched *before* the window is applied, which is what lets a caller
    tell "50 of 812" from "the last 50 that exist", and is what makes `offset` usable without
    guessing. -/
private def collection (p : Page) (total : Nat) (items : Array Json) : Json :=
  Json.mkObj [
    ("items",  Json.arr items),
    ("total",  ToJson.toJson total),
    ("limit",  ToJson.toJson p.size),
    ("offset", ToJson.toJson p.skip)
  ]

/-- The same, for a collection with no time order.

    The collections that *are* ordered by time are record stores, and they page in the database:
    `TaskStore.page`, `Queue.entriesPage`, `Queue.concertRunsPage`, `Interactive.sessionsPage`
    each take the `since`, the offset and the limit and answer with the window and the total.
    What is left here is configuration — listeners and skills — which is read from
    files whole because there is no other way to read it. -/
private def pageOverUnordered [Monad m] (p : Page) (items : Array α) (render : α → m Json) :
    m Json := do
  let window := (items.toList.drop p.skip |>.take p.size).toArray
  return collection p items.size (← window.mapM render)

/-! ## Wire conventions

Four rules, applied by every builder below and asserted by `docs/openapi.json`. They exist so
that a consumer that is not this repository's front-end can read a payload without knowing
which page it was shaped for.

  * **Instants** are RFC 3339 in UTC (`2026-07-23T10:04:11Z`), in a field named `…At`. Never a
    rendered phrase: "3m ago" cannot be compared, thresholded, or read outside English.
  * **Durations** are integer seconds, in a field named `…Seconds`.
  * **Absent** is `null`. An empty string means the value is present and empty, which for a
    name or an id is a different fact.
  * **Enumerations** are the lower-case names the daemon itself uses. -/

private def optStr : Option String → Json
  | some s => Json.str s
  | none   => Json.null

private def optNum [ToJson α] : Option α → Json
  | some n => ToJson.toJson n
  | none   => Json.null

/-- Epoch seconds as an RFC 3339 UTC instant. -/
def isoOfEpoch (epoch : Int) : String :=
  let ts := Std.Time.Timestamp.ofSecondsSinceUnixEpoch (Std.Time.Second.Offset.ofInt epoch)
  (Std.Time.DateTime.ofTimestamp ts Std.Time.TimeZone.ZoneRules.UTC).format "uuuu-MM-dd'T'HH:mm:ss'Z'"

private def optEpochIso : Option Int → Json
  | some e => Json.str (isoOfEpoch e)
  | none   => Json.null

/-- A stored timestamp, restated in the one format the API promises.

    The stores write ISO 8601 already, but not all of it in UTC with a `Z`, and a contract that
    says "RFC 3339 UTC" has to be true of every value or it is not a contract. Anything
    unparseable passes through untouched rather than becoming a wrong instant. -/
private def normIso (s : String) : Json :=
  match Usage.parseIso8601 s with
  | some e => Json.str (isoOfEpoch e)
  | none   => Json.str s

private def optNormIso : Option String → Json
  | some s => normIso s
  | none   => Json.null

/-! ## Resources

Two resources describe work, because the daemon has two of them: a **queue entry** is work
waiting or running, with a priority and a place in a concert; a **task** is a run that
happened, with a log. They share an id and a core of fields, and an entry that has been
claimed carries the `taskId` of the run it became. -/

private def qStText : Queue.QueueStatus → String
  | .pending    => "pending"   | .running    => "running"
  | .done       => "done"      | .failed     => "failed"
  | .unfinished => "unfinished"| .cancelled  => "cancelled"

private def tStText : TaskStore.TaskStatus → String
  | .running    => "running"   | .completed  => "completed"
  | .failed     => "failed"    | .unfinished => "unfinished"
  | .cancelled  => "cancelled"

private def cStText : Queue.ConcertStatus → String
  | .running   => "running"  | .done      => "done"
  | .failed    => "failed"   | .cancelled => "cancelled"

/-- The first line of a prompt that says anything, without Markdown heading marks, cut to
    `width` characters: what a list of entries shows of each. Not `private`, so
    `OrchestraTest.QueueInspect` can pin it. -/
def promptPreview (prompt : String) (width : Nat := 100) : String :=
  let lines := (prompt.splitOn "\n").map (·.trimAscii.toString)
  let line := (lines.find? (!·.isEmpty)).getD ""
  let line := (line.dropWhile (· == '#')).toString.trimAscii.toString
  if line.length ≤ width then line
  else (line.take (width - 1)).toString ++ "…"

/-- An actor (`Queue.Transition`) as the API shows it: the string, and its kind and name apart. -/
def actorJson (actor : String) : Json :=
  let (kind, name) := Queue.actorParts actor
  Json.mkObj [("actor", Json.str actor), ("kind", Json.str kind), ("name", optStr name)]

/-- A queue entry as the API shows it (`QueueEntry` in `docs/openapi.json`). Not private, so the
    fields it promises can be checked without a running dashboard. -/
def queueEntryJson (e : Queue.QueueEntry) : Json :=
  Json.mkObj [
    ("id",             e.id),
    ("number",         optNum e.number),
    ("label",          e.label),
    ("status",         qStText e.status),
    ("createdAt",      normIso e.createdAt),
    ("priority",       ToJson.toJson e.priority),
    ("upstream",       optStr (e.repo.map (·.upstream.toString))),
    ("fork",           optStr (e.repo.map (·.fork.toString))),
    ("prompt",         e.prompt),
    -- Its first line, for a list that shows one line per entry.
    ("promptPreview",  promptPreview e.prompt),
    ("goal",           optStr e.goal),
    -- Who put it on the queue, as far as the entry itself says (`QueueEntry.submitter`). An
    -- entry's detail answers this from the record of its queueing instead, where there is one.
    ("submittedBy",    actorJson e.submitter),
    ("series",         optStr e.series),
    ("continuesFrom",  optStr e.continuesFrom),
    ("listenerName",   optStr e.listenerName),
    ("issueNumber",    optNum e.issueNumber),
    -- What the task is granted: its optional tools (`null` = derived from its mode), whether its
    -- workspace is read-only, its budget in USD (`null` = the default), and what it may queue in
    -- turn (`null` = nothing).
    ("tools",          ToJson.toJson e.tools),
    ("readOnly",       Json.bool e.readOnly),
    ("budget",         optNum e.budget),
    ("spawnPolicy",    ToJson.toJson e.spawnPolicy),
    ("authSources",    ToJson.toJson e.authSources),
    ("resolvedAuthSource", optStr e.resolvedAuthSource),
    ("backend",        optStr e.backend),
    ("model",          optStr e.model),
    ("taskId",         optStr e.taskId),
    ("concertId",      optStr e.concertId),
    ("concertStepKey", optStr e.concertStepKey),
    -- Provenance for an entry an agent queued itself (`queue_task`): without it a task that
    -- appeared out of a running agent's turn is indistinguishable from one a person added.
    ("spawnedBy",      optStr e.spawnedBy),
    -- Who the entry runs as (`Orchestra.Identity`). The same provenance question as `spawnedBy`,
    -- asked of the tracker: an operator reading a comment signed by an identity needs to be able
    -- to find the run that wrote it.
    ("identity",       optStr e.identity),
    -- What the entry's kleis token is to be derived from, where the entry itself says so, and
    -- how it is narrowed (`Orchestra.Kleis`). The token is a `{{secret}}` reference: the name of
    -- a secret, never its value.
    ("kleisSpec",      optStr e.kleisSpec),
    ("kleisToken",     optStr e.kleisToken),
    ("kleisRoleSpec",  optStr e.kleisRoleSpec),
    ("kleisNarrow",    ToJson.toJson e.kleisNarrow),
    -- Provenance for an entry queued over HTTP (`Orchestra.ApiClient`), and the client's own id
    -- for it.
    ("apiClient",      optStr e.apiClient),
    ("externalId",     optStr e.externalId),
    -- Whether whoever queued it is told when it ends (`Orchestra.QueueNotify`): the default is to
    -- tell, and `false` opted out.
    ("notify",         Json.bool (e.notify != some false)),
    -- The image the entry's task runs in, where whatever queued it named one: on a cluster this

    -- beats the repository's own and the operator's pin, so it is what explains a pod running
    -- something other than either (`Kubernetes.imageFor`).
    ("executionImage", optStr e.executionImage),
    -- The commit the task is checked out at instead of the default branch, where it names one.
    ("checkout",       ToJson.toJson e.checkout),
    -- The container resources the task's pod asks for in place of `execution.options.resources`,
    -- where its task file named them: what explains a pod sized other than the rest, or one
    -- waiting on the namespace's quota when the others are not.
    ("resources",      e.resources.getD .null),
    -- The node selector the task's pod is placed by in place of `execution.options.node_selector`,
    -- where it named one: what explains an entry that keeps going back to `pending` while the
    -- cluster has room, because the one node it may run on has none.
    ("nodeSelector",   e.nodeSelector.getD .null),
    -- When a pending entry put back because its node is away may be claimed again, and how many
    -- times in a row it
    -- has been put back (`Queue.putBackDelaySeconds`): what explains a pending entry the daemon
    -- passes over while it has free slots. Still `pending`: nothing is wrong with it.
    ("notBefore",      optEpochIso e.notBefore),
    ("putBacks",       Json.num e.putBacks)
  ]

private def taskRecJson (r : TaskStore.TaskRecord) : Json :=
  Json.mkObj [
    ("id",            r.id),
    ("number",        optNum r.number),
    ("label",         r.label),
    ("status",        tStText r.status),
    ("createdAt",     normIso r.createdAt),
    ("upstream",      optStr (r.repo.map (·.upstream.toString))),
    ("fork",          optStr (r.repo.map (·.fork.toString))),
    ("prompt",        r.prompt),
    -- Its first line, for a list that shows one line per run (as `queueEntryJson` has it).
    ("promptPreview", promptPreview r.prompt),
    ("series",        optStr r.series),
    ("backend",       optStr r.backend),
    ("model",         optStr r.model),
    ("sessionId",     optStr r.sessionId),
    ("continuesFrom", optStr r.continuesFrom),
    ("budgetUsd",     optNum r.budget)
  ]

private def concertRunJson (r : Queue.ConcertRun) : Json :=
  Json.mkObj [
    ("id",           r.id),
    ("status",       cStText r.status),
    ("name",         optStr r.name),
    ("workflowFile", optStr r.workflowFile),
    ("startedAt",    normIso r.startedAt),
    ("finishedAt",   optNormIso r.finishedAt)
  ]

/-! ## What a read takes from the host

The reads below are generic in their monad (`docs/effects.md` §5.13): the stores they read have
classes, and the configuration file is `MonadConfig`'s. A few things they show are not in a store:
a run's log, which is files under the data directory; how many listener files there are; a
resident's budget day, which is what the delivery loop charges against; a Zulip feed's
connection, which only the runner holding it knows; and the configuration's secrets and the
completions already built, both kept in this process's memory. Those stay `IO` and are handed in,
as `hostReads`. -/

/-- The credentials of this instance's configuration, scrubbed by value from every log a client
    reads (`Redact.configSecrets`). Re-read once a minute rather than on every request and every
    tick of a stream; a configuration that cannot be read leaves the shapes pass to do the work. -/
private initialize secretsCache : IO.Ref (Option (Int × List String)) ← IO.mkRef none

private def readSecrets (configPath : Option System.FilePath) : IO (List String) := do
  let now ← Usage.nowEpoch
  if let some (at_, ss) ← secretsCache.get then
    if now < at_ + 60 then return ss
  let ss ← try pure (Redact.configSecrets (← loadAppConfig configPath)) catch _ => pure []
  secretsCache.set (some (now, ss))
  return ss

/-- What the dashboard's reads take from the host rather than from a store. -/
structure HostReads (m : Type → Type) where
  /-- The last `atMost` log lines of run `id` and how many it has (`TaskLog.taskLogTail`). -/
  taskLogTail : (repo : Option RepoPair) → (id : String) → (atMost : Nat) → m (Array String × Nat)
  /-- What run `id`'s log says it spent and how it ended (`TaskLog.logSummary`): `summarizeLog` of
      `taskLogLines`, which the host keeps rather than working out again on every read. -/
  taskLogSummary : (repo : Option RepoPair) → (id : String) → m TaskLog.LogSummary
  /-- How many listener files there are (`Listener.loadAllListenerConfigs`). -/
  listenerCount : m Nat
  /-- Today's budget day in zone `tz` (`Resident.today`). -/
  residentDay : (tz : String) → m String
  /-- Whether an API client names resident `name` (`ApiClient.forResident`); `false` when the
      client files cannot be read, as the daemon takes it. -/
  residentHasClient : (name : String) → m Bool
  /-- The Zulip feeds that deliver to a resident (`Resident.Zulip.feedsOf`). -/
  residentFeeds : (resident : String) → m (List (String × Resident.ZulipFeed))
  /-- A feed's connection, if its runner is up (`Resident.Zulip.statusOf`). -/
  feedStatus : (listener : String) → m (Option String)
  /-- The configuration's credentials, scrubbed from every log a client reads (`readSecrets`). -/
  secrets : m (List String)
  /-- A run's numbered log items, and the completions built from them and kept
      (`QueueNotify.host`). -/
  completions : QueueNotify.CompletionHost m

/-- The host itself, for the configuration at `configPath`. -/
def hostReads (configPath : Option System.FilePath) : HostReads IO where
  secrets := readSecrets configPath
  completions := QueueNotify.host
  taskLogTail := TaskLog.taskLogTail
  taskLogSummary := TaskLog.logSummary
  listenerCount := return (← Listener.loadAllListenerConfigs).size
  residentDay := Resident.today
  residentHasClient name := try return (← ApiClient.forResident name).isSome catch _ => pure false
  residentFeeds := Resident.Zulip.feedsOf
  feedStatus := Resident.Zulip.statusOf

-- Authentication sources
--
-- The dashboard is a *reader* of `Orchestra.Usage`'s on-disk state, never a poller: the
-- queue daemon refreshes it on its own cadence, and the usage endpoint meters requests, so
-- a page that re-polled on every SSE tick (every two seconds) would rate-limit the very
-- monitor it is displaying. Every row therefore also carries when it was last polled, so a
-- stale view reads as stale rather than as current.

private def limitJson (l : Usage.Limit) : Json :=
  Json.mkObj [
    ("kind",     l.kind.toString),
    ("scope",    optStr l.scopeModel),
    ("percent",  ToJson.toJson l.percent),
    ("severity", l.severity),
    ("active",   Json.bool l.isActive),
    ("resetsAt", optNormIso l.resetsAt)
  ]

/-- One recorded block, as the dashboard shows it. -/
private def blockJson (b : Usage.Block) : Json :=
  Json.mkObj [
    ("model",          optStr b.model),
    ("reason",         Json.str b.reason),
    ("until",          optEpochIso b.untilEpoch)
  ]

/-- One configured authentication source, joined with whatever the usage store knows about it.

    Availability is judged with no model, which is what a reader with no task in hand can ask:
    a `weekly_scoped` limit only closes one model family, so a source carrying nothing but an
    exhausted scoped limit is genuinely still usable.

    Which is why the blocks are reported alongside the limits rather than folded into `state`.
    The limit rows come from polls, and a poll cannot see a model-scoped window at all — so an
    observed "Fable is spent here" appears in neither `state` (correctly available: other families
    still run) nor `limits`. Without a row of its own it appears nowhere, and an operator asking
    why one family stopped being dispatched has nothing to look at. -/
private def authSourceJson [Monad m] [MonadUsageStore m] [MonadLogger m] (backend : String)
    (src : AuthSource) (isDefault : Bool) (now : Int) : m Json := do
  let st ← Usage.loadState backend src.label
  let (kind, baseUrl) := match src.kind with
    | .oauthToken _    => ("oauth", none)
    | .apiKey _ base   => ("api-key", base)
    | .googleSignin _ _ => ("google-signin", none)
  let (state, reason, availableAt) := match Usage.availabilityOf st none now with
    | .available   => ("available", none, none)
    | .blocked u r => ("blocked", some r, u)
  return Json.mkObj [
    ("label",        src.label),
    ("backend",      backend),
    ("kind",         kind),
    ("baseUrl",      optStr baseUrl),
    ("isDefault",    Json.bool isDefault),
    -- Only OAuth sources have a subscription to report on; an API-key source bills per token
    -- and has no window to poll, so an empty limit list on one is expected, not a gap.
    ("pollable",     Json.bool (kind == "oauth")),
    ("state",        state),
    ("reason",       optStr reason),
    -- When the block lifts. `null` on an available source, and `null` on a blocked one whose
    -- limit reported no reset time — which is why `state` is what you branch on, not this.
    ("availableAt",  optEpochIso availableAt),
    ("pressure",     ToJson.toJson (Usage.pressureOf st none)),
    ("polledAt",     optEpochIso st.fetchedEpoch),
    -- `lastUsedTick` is nanoseconds (it orders dispatches); everything else here is seconds.
    ("lastUsedAt",   optEpochIso (st.lastUsedTick.map (· / 1000000000))),
    ("lastError",    optStr st.lastError),
    -- Set only while a backoff is still in the future; a lapsed one is not a fact about now.
    ("backoffUntil", optEpochIso (st.pollAfter.filter (· > now))),
    ("limits",       Json.arr (st.limits.map limitJson)),
    ("blocks",       Json.arr ((st.blocks.filter (Usage.blockIsLive · now)).map blockJson))
  ]

/-- Every configured backend and source, or the reason the config could not be read.

    The config is re-read per request rather than captured at start-up, so a source added to
    `config.json` shows up without restarting the server. -/
private def authApi [Monad m] [MonadExceptOf IO.Error m] [MonadClock m] [MonadConfig m]
    [MonadUsageStore m] [MonadLogger m] (configPath : Option System.FilePath) : m Json := do
  let now ← Usage.nowEpoch
  let cfg ← try
      pure (Except.ok (← loadConfigOrDefault configPath))
    catch e : IO.Error => pure (Except.error (toString e))
  match cfg with
  | .error e => return Json.mkObj [("configError", Json.str e), ("backends", Json.arr #[])]
  | .ok cfg =>
    let backends ← cfg.agentAuthConfigs.mapM fun a => do
      let sources ← a.authSources.mapM fun src => do
        -- `Usage.resolutionFor`: the configured default(s), or the sole source when there is
        -- exactly one. Marking it matters because it is what a task that names no source gets —
        -- and with a pool configured that is every member of the pool, not one of them.
        let isDefault := if a.defaultAuthSources.isEmpty
          then a.authSources.size == 1
          else a.defaultAuthSources.contains src.label
        authSourceJson a.name src isDefault now
      -- Joined rather than sent as an array: the field is a caption on the Auth page, and
      -- widening its type would be a breaking change to `AuthBackend` in the web client.
      let defaultSource :=
        if a.defaultAuthSources.isEmpty then none
        else some (", ".intercalate a.defaultAuthSources)
      return Json.mkObj [
        ("name",          a.name),
        ("defaultSource", optStr defaultSource),
        ("sources",       Json.arr sources)
      ]
    return Json.mkObj [("configError", Json.null), ("backends", Json.arr backends)]

/-- Available/total across every configured source, for the overview's stat box. Silent about
    failure: the overview must still render when the config is unreadable. -/
private def authCounts [Monad m] [MonadExceptOf IO.Error m] [MonadClock m] [MonadConfig m]
    [MonadUsageStore m] [MonadLogger m] (configPath : Option System.FilePath) : m (Nat × Nat) := do
  try
    let cfg ← loadConfigOrDefault configPath
    let now ← Usage.nowEpoch
    let mut total := 0
    let mut free := 0
    for a in cfg.agentAuthConfigs do
      for src in a.authSources do
        total := total + 1
        let st ← Usage.loadState a.name src.label
        if (Usage.availabilityOf st none now).isAvailable then free := free + 1
    return (free, total)
  catch _ : IO.Error => return (0, 0)

-- Usage history
--
-- The same store, read for the other question. `auth` answers "what is left right now"; this
-- answers "what has been spent, window by window" — the peak each session window reached and
-- the peak each week reached, which are the two graphs the dashboard draws.
--
-- Windows come back oldest first, because that is the order a graph is drawn in, and the tail
-- is what a response carries: the recent windows are the ones anyone reads, and the store keeps
-- far more of them than a page has pixels for.

/-- How many windows *per series* a response carries when `windows` is absent, and the ceiling
    whatever it asks for. Sixty session windows is around a fortnight of continuous use; sixty
    weeks is longer than the store keeps. -/
private def defaultWindowCount : Nat := 60

private def maxWindowCount : Nat := 240

/-- One rolled-up window. `isLatest` says whether it is the newest of its series, which is what
    `open` is mostly a question about.

    `peakPercent` is the highest reading inside the window and `percent` is where it last
    stood. They part company whenever a reading inside the window came back down, so a client
    drawing the window still filling wants `percent` — the number this source's `limits` carry
    for that window, both being written by the same poll — and the peak as a mark rather than
    as the value. Drawing the peak there instead reports a number the live limit disagrees
    with, and the page has no way to say which of the two it is showing.

    "Both from the same poll" is the ordinary case and not an invariant: a poll that stops
    reporting a window replaces `limits` without touching the record here, and between a reset
    and the poll that follows it this window is already closed while `limits` still describes
    it.

    Open means "still filling", and that is a fact about the series rather than about the window
    alone: only the newest window of a series can be the one filling. Deciding it from the
    window's own timestamps — as this did — reads a *closed* window that reported no reset time
    as open for a whole nominal window length after its successor had already started, which for
    a weekly window is a week of two bars both claiming to be the current one. -/
private def usageWindowJson (now : Int) (isLatest : Bool) (w : Usage.Window) : Json :=
  let stillOpen := isLatest && match w.resetEpoch with
    | some r => r > now
    | none   => now - w.lastEpoch ≤ Usage.windowLengthSecs w.kind
  Json.mkObj [
    ("kind",        w.kind.toString),
    ("scope",       optStr w.scope),
    ("startedAt",   Json.str (isoOfEpoch w.startEpoch)),
    ("updatedAt",   Json.str (isoOfEpoch w.lastEpoch)),
    ("resetsAt",    optEpochIso w.resetEpoch),
    ("peakPercent", ToJson.toJson w.peakPercent),
    ("percent",     ToJson.toJson w.lastPercent),
    -- How many polls saw this window. One is a glimpse of it rather than a measurement, which
    -- is a thing a reader may want to say next to a bar.
    ("samples",     ToJson.toJson w.samples),
    ("open",        Json.bool stillOpen)
  ]

/-- The recorded history of one source, split into the series a reader asks about separately.

    `other` exists so that nothing recorded is unreachable: the poller keeps limit kinds it has
    never heard of rather than dropping them, and a graph that only knows two of them must not
    be the reason the rest cannot be read. -/
private def usageSourceJson [Monad m] [MonadUsageStore m] [MonadLogger m] (backend : String)
    (src : AuthSource) (count : Nat) (now : Int) : m Json := do
  let windows ← Usage.loadHistory backend src.label
  -- Walked newest first, which settles both things this has to get right. `count` bounds each
  -- *series* — a kind, and a model scope where it has one — rather than the array they are
  -- merged into: `weeks` carries the account-wide window alongside every model-scoped one, and
  -- one budget shared between series that roll over at different rates would return an
  -- arbitrary split of them, undoing at the boundary exactly what `Usage.pruneWindows` is
  -- careful to do in the store. The first window of a series is also the only one that can
  -- still be open, which is what `usageWindowJson` needs told.
  let tail (p : Usage.Window → Bool) : Array Json := Id.run do
    let mut taken : Array (Usage.Window × Bool) := #[]
    for w in (windows.filter p).reverse do
      let seen := (taken.filter fun (k, _) => k.kind == w.kind && k.scope == w.scope).size
      if seen < count then taken := taken.push (w, seen == 0)
    return taken.reverse.map fun (w, isLatest) => usageWindowJson now isLatest w
  let isWeekly (w : Usage.Window) := w.kind == .weeklyAll || w.kind == .weeklyScoped
  return Json.mkObj [
    ("label",    src.label),
    ("backend",  backend),
    ("kind",     match src.kind with
      | .oauthToken _ => "oauth" | .apiKey _ _ => "api-key" | .googleSignin _ _ => "google-signin"),
    -- An API-key source bills per token against an organisation: it has no subscription window,
    -- so empty history on one is the expected state rather than a gap.
    ("pollable", Json.bool (src.kind matches .oauthToken _)),
    ("sessions", Json.arr (tail fun w => w.kind == .session)),
    ("weeks",    Json.arr (tail isWeekly)),
    ("other",    Json.arr (tail fun w => !(w.kind == .session || isWeekly w)))
  ]

/-- Every configured source with what its usage has looked like over time.

    Kept apart from `auth` rather than folded into it, because the two answer different
    questions at different rates: `auth` is the current verdict and changes with every poll,
    while this is a log that only grows. A client that wants one does not pay for the other. -/
private def usageApi [Monad m] [MonadExceptOf IO.Error m] [MonadClock m] [MonadConfig m]
    [MonadUsageStore m] [MonadLogger m] (configPath : Option System.FilePath) (count : Nat) :
    m Json := do
  let now ← Usage.nowEpoch
  let cfg ← try
      pure (Except.ok (← loadConfigOrDefault configPath))
    catch e : IO.Error => pure (Except.error (toString e))
  match cfg with
  | .error e => return Json.mkObj [("configError", Json.str e), ("backends", Json.arr #[])]
  | .ok cfg =>
    let backends ← cfg.agentAuthConfigs.mapM fun a => do
      let sources ← a.authSources.mapM fun src => usageSourceJson a.name src count now
      return Json.mkObj [("name", a.name), ("sources", Json.arr sources)]
    return Json.mkObj [("configError", Json.null), ("backends", Json.arr backends)]

private def overviewApi [Monad m] [MonadExceptOf IO.Error m] [MonadClock m] [MonadConfig m]
    [MonadUsageStore m] [MonadLogger m] [MonadQueueRead m] [MonadTaskRead m] (h : HostReads m)
    (configPath : Option System.FilePath) : m Json := do
  -- The counts are counted by the database and the two listings are the two the page shows.
  -- This used to read the whole queue and the whole task history to render eight numbers and
  -- ten rows, on every poll of every open tab.
  let byStatus ← Queue.countByStatus
  let entries  ← Queue.activeEntries
  let listeners ← h.listenerCount
  let runningConcerts ← Queue.runningConcertCount
  let (authFree, authTotal) ← authCounts configPath
  -- Running first, then pending, each newest first — the order the panel is read in.
  let active := entries.filter (·.status == .running) ++ entries.filter (·.status == .pending)
  let recent ← TaskStore.recent 10
  return Json.mkObj [
    ("counts", Json.mkObj [
      ("running",    ToJson.toJson (byStatus .running)),
      ("pending",    ToJson.toJson (byStatus .pending)),
      ("failed",     ToJson.toJson (byStatus .failed)),
      ("concerts",   ToJson.toJson runningConcerts),
      ("listeners",  ToJson.toJson listeners),
      ("totalTasks", ToJson.toJson (← TaskStore.count)),
      ("authFree",   ToJson.toJson authFree),
      ("authTotal",  ToJson.toJson authTotal)
    ]),
    ("activeQueue", Json.arr (active.map queueEntryJson)),
    ("recentTasks", Json.arr (recent.map taskRecJson))
  ]

private def queueApi [Monad m] [MonadLogger m] [MonadQueueRead m]
    (status? : Option Queue.QueueStatus) (p : Page) : m Json := do
  let (entries, total) ← Queue.entriesPage p.since p.skip p.size status?
  return collection p total (entries.map queueEntryJson)

/-- One recorded status change (`Queue.QueueEvent`) as the API shows it. -/
def queueEventJson (ev : Queue.QueueEvent) : Json :=
  Json.mkObj [
    ("at",     normIso ev.changedAt),
    ("status", ev.status),
    ("actor",  (ev.actor.map actorJson).getD .null),
    ("reason", optStr ev.reason)
  ]

/-- An entry with what its history says (`Queue.entryHistory`), oldest first:

      * `history` — every recorded status change, with who made it and why;
      * `submittedBy` — from the record of its queueing where there is one, with that record's
        `reason` (a restart resume, a retry), and otherwise as `queueEntryJson` derives it;
      * `lastChange` — the latest change, `null` with no history;
      * `cancelled` — for a cancelled entry, who cancelled it, when and why; `null` otherwise, and
        `null` too for one cancelled before changes were recorded.

    Pure, so `OrchestraTest.QueueInspect` can pin it without a database. -/
def entryWithHistoryJson (e : Queue.QueueEntry) (history : Array Queue.QueueEvent) : Json :=
  let base := queueEntryJson e
  let submitted := match history[0]? with
    | some first =>
      match first.actor with
      | some a => (actorJson a).setObjVal! "reason" (optStr first.reason)
        |>.setObjVal! "at" (normIso first.changedAt)
      | none => (actorJson e.submitter).setObjVal! "reason" .null
    | none => (actorJson e.submitter).setObjVal! "reason" .null
  let last := history.back?
  let cancelled :=
    if e.status == .cancelled then
      match last with
      | some ev => if ev.status == "cancelled" then queueEventJson ev else .null
      | none => .null
    else .null
  base
    |>.setObjVal! "submittedBy" submitted
    |>.setObjVal! "history" (Json.arr (history.map queueEventJson))
    |>.setObjVal! "lastChange" ((last.map queueEventJson).getD .null)
    |>.setObjVal! "cancelled" cancelled

/-- The number of the run entry `e` became, if it has one. -/
private def taskNumberOf [Monad m] [MonadLogger m] [MonadTaskRead m] (e : Queue.QueueEntry) :
    m (Option Nat) := do
  match e.taskId with
  | some tid => return (← TaskStore.loadTask tid).bind (·.number)
  | none => return none

/-- `entryWithHistoryJson`, with the history read from the store, and the number of the entry's
    run as `taskNumber` and `taskLabel` (`Orchestra.RecordNumber`; `null` with no run). -/
private def withHistoryJson [Monad m] [MonadLogger m] [MonadQueueRead m] [MonadTaskRead m]
    (e : Queue.QueueEntry) : m Json := do
  let taskNumber ← taskNumberOf e
  return entryWithHistoryJson e (← Queue.entryHistory e.id)
    |>.setObjVal! "taskNumber" (optNum taskNumber)
    |>.setObjVal! "taskLabel" (optStr (e.taskId.map (RecordNumber.label · taskNumber)))

/-- The queue as an API client sees it: its own entries and nobody else's
    (`Queue.isClientEntry`), newest first. `since` is not supported here. -/
private def clientQueueApi [Monad m] [MonadLogger m] [MonadQueueRead m] [MonadTaskRead m]
    (c : ApiClient.ApiClient) (status? : Option Queue.QueueStatus) (p : Page) : m Json := do
  let (entries, total) ← Queue.clientEntriesPage c.name c.resident p.skip p.size status?
  return collection p total (← entries.mapM withHistoryJson)

private def concertsApi [Monad m] [MonadLogger m] [MonadQueueRead m] (p : Page) : m Json := do
  let (runs, total) ← Queue.concertRunsPage p.since p.skip p.size
  return collection p total (runs.map concertRunJson)

private def concertDetailApi [Monad m] [MonadLogger m] [MonadQueueRead m] (id : String) :
    m (Option Json) := do
  match ← Queue.loadConcertRun id with
  | none => return none
  | some r =>
    let steps ← Queue.entriesOfConcert id
    return some (Json.mkObj [
      ("concert", concertRunJson r),
      ("steps",   Json.arr (steps.map queueEntryJson))
    ])

private def sourceSummary : Listener.SourceConfig → (String × String)
  | .githubIssues repos labels _ _    =>
      let r := String.intercalate ", " (repos.map (·.upstream.toString))
      ("github-issues",
        r ++ (if labels.isEmpty then "" else s!" [labels: {String.intercalate "," labels}]"))
  | .githubPrReviews repos labels _ _ =>
      let r := String.intercalate ", " (repos.map (·.upstream.toString))
      ("github-pr-reviews",
        r ++ (if labels.isEmpty then "" else s!" [labels: {String.intercalate "," labels}]"))
  | .githubComments repos labels _ _  =>
      let r := String.intercalate ", " (repos.map (·.upstream.toString))
      ("github-comments",
        r ++ (if labels.isEmpty then "" else s!" [labels: {String.intercalate "," labels}]"))
  | .shell cmd args                   => ("shell", s!"{cmd} {String.intercalate " " args}")
  | .githubLabelCount repos labels max kind =>
      let r := String.intercalate ", " (repos.map (·.upstream.toString))
      ("github-label-count", s!"{r} kind={kind} max={max} labels=[{String.intercalate "," labels}]")
  | .githubLabels repos labels kind _ =>
      let r := String.intercalate ", " (repos.map (·.upstream.toString))
      ("github-labels", s!"{r} kind={kind} labels=[{String.intercalate "," labels}]")
  | .zulipFeed f =>
      ("zulip-feed", s!"{f.site} ({f.name}) notify=[{String.intercalate "," f.notify}]")

private def sourceExtras : Listener.SourceConfig → List (String × String)
  | .githubIssues _ _ trig authU
  | .githubPrReviews _ _ trig authU
  | .githubComments _ _ trig authU =>
      [("trigger", trig), ("authorized users", String.intercalate ", " authU)]
  | .githubLabels _ _ _ authU =>
      [("authorized users", String.intercalate ", " authU)]
  | _ => []

/-- One dispatch ceiling and where it stands. `nextAllowedAt` is null while the window still has
    room, which is the same thing `remaining` being non-zero says; it answers *when*, not
    *whether*. -/
private def rateLimitJson (s : Listener.RateLimitStatus) : Json :=
  Json.mkObj [
    ("description",   Json.str s.rule.describe),
    ("max",           ToJson.toJson s.rule.max),
    ("windowSeconds", ToJson.toJson s.rule.windowSeconds),
    ("used",          ToJson.toJson s.used),
    ("remaining",     ToJson.toJson (s.rule.max - s.used)),
    ("nextAllowedAt", optEpochIso s.nextAllowedAt)
  ]

/-- `c`'s ceilings measured against the dispatches `st` has on record, as of now. -/
private def rateLimitsJson (c : Listener.ListenerConfig) (st : Listener.ListenerState) :
    IO Json := do
  if c.rateLimits.isEmpty then return Json.arr #[]
  -- `Usage.nowEpoch`, not `TaskStore.currentIso8601`: this runs once per paced listener and the
  -- whole payload is rebuilt every two seconds per SSE client, so a `date` subprocess each time
  -- adds up to process spawns per second on a handful of listeners and open dashboards.
  let now ← Usage.nowEpoch
  let statuses := Listener.rateLimitStatuses c.rateLimits st.dispatches now
  return Json.arr (statuses.map rateLimitJson).toArray

private def listenerSummaryJson (name : String) (c : Listener.ListenerConfig)
    (st : Listener.ListenerState) : IO Json := do
  let (srcType, _) := sourceSummary c.source
  return Json.mkObj (([
    ("name",            Json.str name),
    ("enabled",         Json.bool st.enabled),
    ("sourceType",      srcType),
    ("intervalSeconds", ToJson.toJson c.intervalSeconds),
    ("lastCheckedAt",   optNormIso (if st.lastChecked.isEmpty then none else some st.lastChecked)),
    ("eventCount",      ToJson.toJson st.processedIds.size),
    ("rateLimits",      ← rateLimitsJson c st)
  ] : List (String × Json)) ++ (← feedFields name c st))
where
  /-- A feed's connection, checkpoint, last error and resident, for the dashboard (§10). -/
  feedFields (name : String) (c : Listener.ListenerConfig) (st : Listener.ListenerState) :
      IO (List (String × Json)) := do
    unless c.source.isLongPoll do return []
    let conn := (← Resident.Zulip.statusOf name).getD (if st.enabled then "stopped" else "disabled")
    return [("feed", Json.mkObj [
      ("connection", .str conn),
      ("resident", optStr c.action.deliverTo),
      ("checkpoint", optStr st.checkpoint),
      ("error", optStr st.error)])]

private def listenersApi (p : Page) : IO Json := do
  pageOverUnordered p (← Listener.loadAllListenerConfigs) fun (name, c) => do
    listenerSummaryJson name c (← Listener.loadListenerState name)

private def actionJson (a : Listener.ActionConfig) : Json :=
  Json.mkObj [
    ("mode",           ToJson.toJson a.mode),
    ("upstream",       a.upstream),
    ("fork",           a.fork),
    ("series",         optStr a.series),
    ("backend",        optStr a.backend),
    ("model",          optStr a.model),
    ("workflowPath",   optStr a.workflowPath),
    ("priority",       ToJson.toJson a.priority),
    ("promptTemplate", a.promptTemplate),
    -- The field that says what the tasks a listener queues may themselves put on the queue.
    ("spawnPolicy",    ToJson.toJson a.spawnPolicy),
    ("executionImage", optStr a.executionImage)
  ]

private def listenerDetailApi (name : String) : IO (Option Json) := do
  match ← Listener.loadListenerConfig name with
  | none => return none
  | some expanded =>
    let st ← Listener.loadListenerState name
    let raw ← Listener.loadListenerConfigRaw name
    -- The fields below are for display, so they come from the file as stored, placeholders in
    -- place of the secrets; `expanded` has the values filled in. Should the stored text not read
    -- as a config on its own, the expanded one is shown with every secret value scrubbed out.
    let c := (raw.bind Listener.displayListenerConfig?).getD expanded
    let secretValues := (← loadSecrets).map (·.2)
    let (srcType, srcDetail) := sourceSummary c.source
    let extras := sourceExtras c.source
    let extrasJson : Array Json := (extras.filter (fun (_, value) => ! value.isEmpty)).map
      (fun (k, value) => (Json.arr #[Json.str k, Json.str value])) |>.toArray
    let recent := st.processedIds.toList.reverse.take 50
    -- Newest 50, back in oldest-first order — the order the state keeps them in, and the
    -- one a reader following a window forward wants.
    let recentDispatches := (st.dispatches.toList.reverse.take 50).reverse
    -- The file as stored, `{{secret}}` placeholders intact — this is the document a client edits
    -- and sends back to `PUT`. Everything above it is derived and is what a *display* wants; a
    -- round trip through those fields would lose whatever this version does not model and would
    -- write expanded secrets back into a config that deliberately does not carry any.
    let config := raw.bind (Json.parse · |>.toOption)
    let derived := Redact.scrubJson secretValues (Json.mkObj [
      ("name",            name),
      ("enabled",         Json.bool st.enabled),
      ("intervalSeconds", ToJson.toJson c.intervalSeconds),
      ("lastCheckedAt",   optNormIso (if st.lastChecked.isEmpty then none else some st.lastChecked)),
      ("eventCount",      ToJson.toJson st.processedIds.size),
      ("sourceType",      srcType),
      ("sourceDetail",    srcDetail),
      ("sourceExtras",    Json.arr extrasJson),
      ("rateLimits",      ← rateLimitsJson c st),
      ("recentDispatches", Json.arr (recentDispatches.map normIso).toArray),
      ("action",          actionJson c.action),
      ("recentEvents",    Json.arr (recent.map Json.str).toArray)
    ])
    return some (derived.setObjVal! "config" (config.getD Json.null))

/-! ### Skills

The other configuration resource. It had no read endpoint before writes existed, for the honest
reason that nothing displayed it; it is here now because a client cannot edit what it cannot
fetch. -/

private def skillSummaryJson (s : Skill.Skill) : Json :=
  Json.mkObj [
    ("name",        s.name),
    ("description", optStr s.description),
    ("updatedAt",   optEpochIso s.updatedAt)
  ]

private def skillsApi (p : Page) : IO Json := do
  pageOverUnordered p (← Skill.loadAllSkills) fun s => return skillSummaryJson s

private def skillDetailApi (name : String) : IO (Option Json) := do
  let some s ← Skill.loadSkill name | return none
  return some ((skillSummaryJson s).mergeObj (Json.mkObj [("content", Json.str s.content)]))

private def tasksApi [Monad m] [MonadLogger m] [MonadTaskRead m] (p : Page) : m Json := do
  let (tasks, total) ← TaskStore.page p.since p.skip p.size
  return collection p total (tasks.map taskRecJson)

private def loadTaskLog [Monad m] (h : HostReads m) (repo : Option RepoPair) (id : String)
    (atMost : Nat) : m (Array Json × Nat) := do
  let (kept, total) ← h.taskLogTail repo id atMost
  let mut out : Array Json := #[]
  for line in kept do
    match Json.parse line with
    | .ok j    => out := out.push j
    | .error _ => out := out.push (Json.mkObj [("type", "unknown"), ("event_type", "parse_error")])
  return (out, total)

/-- One task, addressed by either of the two ids it answers to, or by either number.

    A queue entry and the task it becomes are numbered separately (see the TODO in
    `TaskRunner.runIOTask`), and the log is written under the *task's* id — so an entry read by
    its own id has to be followed to its run before the log can be found. `taskId` reports where
    that landed: the record's own id when the caller named a task, the entry's run when it named
    an entry that has one, and null for an entry with no run — one still waiting for a worker, or
    one that failed before it could start. Either way, null means there is no trace to read.

    The page is the run's, however it was reached: `id`, `number` and `label` are the run's when
    there is one, so a run shows under one name whether the URL named it or its entry. Only an
    entry with no run is named as the entry. The entry stays reachable as `entryId`, `entryNumber`
    and `entryLabel`, null when the run came from no queue entry. -/
private def taskDetailApi [Monad m] [MonadLogger m] [MonadQueueRead m] [MonadTaskRead m]
    (h : HostReads m) (id : String) (logLimit : Nat) : m (Option Json) := do
  let record  ← TaskStore.resolveTask id
  let qEntry  ← Queue.findEntry id
  let infoOpt : Option (Option RepoPair × String × String × String × Option String) :=
    match record with
    | some r => some (r.repo, tStText r.status, r.createdAt, r.prompt, some r.id)
    | none =>
      match qEntry with
      | some q => some (q.repo, qStText q.status, q.createdAt, q.prompt, q.taskId)
      | none   => none
  match infoOpt with
  | none => return none
  | some (repo, st, createdAt, prompt, taskId) =>
    -- Who the page names: the run when there is one, else the entry. One of `record` and
    -- `qEntry` is there, or `infoOpt` would be `none`.
    let (ownId, number) ← match record, taskId, qEntry with
      | some r, _, _ => pure (r.id, r.number)
      | none, some tid, _ => pure (tid, (← TaskStore.loadTask tid).bind (·.number))
      | none, none, some q => pure (q.id, q.number)
      | none, none, none => pure (id, none)
    let (log, total) ← match taskId with
      | some tid => loadTaskLog h repo tid logLimit
      | none     => pure (#[], 0)
    return some (Json.mkObj [
      ("id",           ownId),
      ("number",       optNum number),
      ("label",        RecordNumber.label ownId number),
      ("taskId",       optStr taskId),
      ("entryId",      optStr (qEntry.map (·.id))),
      ("entryNumber",  optNum (qEntry.bind (·.number))),
      ("entryLabel",   optStr (qEntry.map fun q => RecordNumber.label q.id q.number)),
      ("status",       st),
      ("fork",         optStr (repo.map (·.fork.toString))),
      ("createdAt",    normIso createdAt),
      ("prompt",       prompt),
      ("log",          Json.arr log),
      ("logTotal",     ToJson.toJson total),
      ("logLimit",     ToJson.toJson logLimit),
      ("logTruncated", Json.bool (total > log.size))
    ])

/-- The run an entry became, as its `task`: the record's status, what the log says it spent and
    how it ended, the pull requests it mentions, and where it pushes. `null` for an entry that has
    no run yet. -/
private def taskSummaryJson [Monad m] [MonadLogger m] [MonadTaskRead m] (h : HostReads m)
    (e : Queue.QueueEntry) : m Json := do
  let some tid := e.taskId | return .null
  let record ← TaskStore.loadTask tid
  let sum ← h.taskLogSummary e.repo tid
  return Json.mkObj [
    ("id",           tid),
    ("number",       optNum (record.bind (·.number))),
    ("label",        RecordNumber.label tid (record.bind (·.number))),
    ("status",       optStr (record.map (tStText ·.status))),
    ("createdAt",    optNormIso (record.map (·.createdAt))),
    ("costUsd",      optNum sum.costUsd),
    ("endReason",    optStr sum.endReason),
    ("numTurns",     optNum sum.numTurns),
    ("pullRequests", ToJson.toJson sum.pullRequests),
    -- Where a writable task pushes its branches; the branch itself is the agent's to name.
    ("forkUrl",      optStr (e.repo.map fun r => s!"https://github.com/{r.fork}"))
  ]

/-- One entry, by its own id or the id of the run it became (as `queue/{id}/cancel` takes it): the
    entry with its history (`entryWithHistoryJson`), its run (`task`), and `continuedBy`: the
    entry that carries its run on, when a restart resume or a retry of an interrupted run has
    queued one — for a client's entry, one that is the client's too. That is how a client that
    only knows the id it was given follows its work past an interrupted run, which ends
    `unfinished` and is continued under a new id. -/
private def queueEntryDetailApi [Monad m] [MonadLogger m] [MonadQueueRead m] [MonadTaskRead m]
    (h : HostReads m) (client : Option ApiClient.ApiClient) (id : String) : m (Option Json) := do
  let some e ← Queue.findEntry id | return none
  let next ← match e.taskId with
    | some tid =>
      let cont ← Queue.continuationOf tid e.apiClient
      -- A client is only ever pointed at an entry it may read: a resident's `queue_task` entry has
      -- no client, and `continuationOf` would then answer any continuation, an operator's too.
      pure <| match client with
        | some c => cont.filter (Queue.isClientEntry c.name c.resident)
        | none   => cont
    | none     => pure none
  return some ((← withHistoryJson e)
    |>.setObjVal! "continuedBy" (optStr (next.map (·.id)))
    |>.setObjVal! "continuedByLabel" (optStr (next.map (·.label)))
    |>.setObjVal! "task" (← taskSummaryJson h e))

/-! ### An entry's log, as its client follows it

`GET /api/v1/queue/{id}/log` and its stream `/sse/v1/queue/{id}/log`: the run's numbered, redacted
items (`TaskLog.load`) and the entry's status history, in one of the views a reading agent asks for
so as not to flood its context (`LogView`). -/

/-- How much of an entry's log `GET /api/v1/queue/{id}/log` answers with (`?view=`). -/
inductive LogView where
  /-- The default: `final` once the entry has ended, `tail` while it has not. -/
  | auto
  /-- The run's final answer and the entry's status, and nothing else. -/
  | final
  /-- The last `?tail=` items that are not bookkeeping, long strings shortened. -/
  | tail
  /-- One line per attempt: how the agent ended, what validation said, its pull requests. -/
  | summary
  /-- Every item after `?since=`, a page at a time. -/
  | full
deriving Repr, BEq, Inhabited

def LogView.name : LogView → String
  | .auto => "auto" | .final => "final" | .tail => "tail" | .summary => "summary" | .full => "full"

def LogView.parse : Option String → Except String LogView
  | none | some "auto" => .ok .auto
  | some "final" => .ok .final
  | some "tail" => .ok .tail
  | some "summary" => .ok .summary
  | some "full" => .ok .full
  | some v => .error s!"'view' must be one of auto, final, tail, summary, full, got '{v}'"

/-- How many items `tail` shows when `?tail=` is absent, and the default view of a running entry. -/
def defaultTailItems : Nat := 5
def maxTailItems : Nat := 200
/-- Items per page of the full log, and the most a page may carry by count and by size. -/
def defaultLogPage : Nat := 200
def maxLogPage : Nat := 1000
def maxLogPageBytes : Nat := 1048576

/-- Whether an entry has reached a status it does not leave by itself. -/
def entryEnded (st : Queue.QueueStatus) : Bool :=
  match st with
  | .done | .failed | .unfinished | .cancelled => true
  | .pending | .running => false

private def finalJson (items : Array TaskLog.Item) (maxChars : Option Nat := none) : Json :=
  match TaskLog.finalAnswer items with
  | none => .null
  | some a => Json.mkObj [
      ("attempt", ToJson.toJson a.attempt),
      ("endReason", optStr a.endReason),
      ("text", .str (match maxChars with
        | some n => TaskLog.textTail a.text.trimAscii.toString n
        | none => a.text))]

/-- The view `view` of entry `e`'s log. Pure, so `OrchestraTest.QueueLog` pins every view.

    Every view says where the entry is (`status`, `ended`) and what happened to it (`history`),
    how many items the log holds (`total`) and the seq of the last (`lastSeq`), which is the
    cursor a follower starts from. Then: `final` the answer; `tail` and `full` the `events`;
    `summary` one line per attempt and the answer's end. -/
def queueLogView (e : Queue.QueueEntry) (history : Array Queue.QueueEvent)
    (items : Array TaskLog.Item) (view : LogView) (tailN : Nat := defaultTailItems)
    (since : Nat := 0) (limit : Nat := defaultLogPage) (taskNumber : Option Nat := none) : Json :=
  let ended := entryEnded e.status
  let view := if view == .auto then (if ended then .final else .tail) else view
  let base := Json.mkObj [
    ("id",       .str e.id),
    ("number",   optNum e.number),
    ("label",    .str e.label),
    ("taskId",   optStr e.taskId),
    ("taskLabel", optStr (e.taskId.map (RecordNumber.label · taskNumber))),
    ("status",   qStText e.status),
    ("ended",    .bool ended),
    ("view",     .str view.name),
    ("history",  Json.arr (history.map queueEventJson)),
    ("total",    ToJson.toJson items.size),
    ("lastSeq",  ToJson.toJson ((items.back?.map (·.seq)).getD 0)),
    ("pullRequests", ToJson.toJson (TaskLog.pullRequestsOf items))]
  match view with
  | .final | .auto => base.setObjVal! "final" (finalJson items)
  | .tail => base.setObjVal! "events" (Json.arr ((TaskLog.tail items tailN).map ToJson.toJson))
  | .summary =>
    base.setObjVal! "attempts" (Json.arr ((TaskLog.attemptSummaries items).map ToJson.toJson))
      |>.setObjVal! "final" (finalJson items (some QueueNotify.answerTailChars))
  | .full =>
    let (page, more) := TaskLog.page items since limit maxLogPageBytes
    base.setObjVal! "events" (Json.arr (page.map ToJson.toJson))
      |>.setObjVal! "since" (ToJson.toJson since)
      |>.setObjVal! "nextSince" (ToJson.toJson ((page.back?.map (·.seq)).getD since))
      |>.setObjVal! "more" (.bool more)

/-- The query of a log request, read: the view, `tail`, `since` and `limit`. -/
private def logQuery (q : Query) : Except String (LogView × Nat × Nat × Nat) := do
  let view ← LogView.parse (q.get "view")
  let tailN ← natParam q "tail" defaultTailItems maxTailItems
  let since ← natParam q "since" 0 (2 ^ 62)
  let limit ← natParam q "limit" defaultLogPage maxLogPage
  return (view, tailN, since, limit)

/-- The log of the run entry `id` became (`queueLogView`), redacted. `?logLimit=` without `?view=`
    is the shape `orchestra queue task` reads: the last `logLimit` agent events as `log`. -/
private def queueEntryLogApi [Monad m] [MonadLogger m] [MonadQueueRead m] [MonadTaskRead m]
    (h : HostReads m) (id : String) (q : Query) : m ApiResult := do
  let some e ← Queue.findEntry id | return .notFound
  let items ← match e.taskId with
    | some tid => h.completions.taskLog e.repo tid (← h.secrets)
    | none => pure #[]
  if (q.get "logLimit").isSome && (q.get "view").isNone then
    match natParam q "logLimit" defaultLogLimit maxLogLimit with
    | .error err => return .badRequest err
    | .ok atMost =>
      let agent := (items.filter (·.kind == "agent")).map (·.event)
      let log := agent.extract (agent.size - atMost) agent.size
      return .ok (Json.mkObj [
        ("id",           e.id),
        ("number",       optNum e.number),
        ("label",        e.label),
        ("taskId",       optStr e.taskId),
        ("status",       qStText e.status),
        ("log",          Json.arr log),
        ("logTotal",     ToJson.toJson agent.size),
        ("logLimit",     ToJson.toJson atMost),
        ("logTruncated", Json.bool (agent.size > log.size))])
  match logQuery q with
  | .error err => return .badRequest err
  | .ok (view, tailN, since, limit) =>
    return .ok (queueLogView e (← Queue.entryHistory e.id) items view tailN since limit
      (← taskNumberOf e))

/-- `GET /api/v1/queue/completions`: the completions of the caller's entries after `?after=` (a
    cursor, or `latest` for none of those already recorded), at most `?limit=`, and the cursor to
    ask from next (`QueueNotify.feed`). -/
private def completionsApi [Monad m] [MonadLogger m] [MonadQueueRead m] [MonadTaskRead m]
    (h : HostReads m) (client : Option ApiClient.ApiClient) (q : Query) : m ApiResult := do
  let after ← match q.get "after" with
    | none => pure 0
    | some "latest" => QueueNotify.latestCursor
    | some raw => match raw.toNat? with
      | some n => pure n
      | none => return .badRequest s!"'after' must be a cursor (a number) or 'latest', got '{raw}'"
  match natParam q "limit" 50 200 with
  | .error err => return .badRequest err
  | .ok limit =>
    let (cs, cursor) ← QueueNotify.feed h.completions client after limit (← h.secrets)
    return .ok (Json.mkObj [("items", Json.arr (cs.map (·.toJson))),
                            ("cursor", ToJson.toJson cursor)])

/-! ### Interactive sessions

Read off `<data>/interactive/`, never by asking the daemon. The two may be separate containers,
and a transcript that could only be read by asking the process that is busy writing it would be
unreadable exactly when there is most to read. Writes are the other way round — see
`askDaemon`. -/

/-- One session, as a list entry: enough to tell conversations apart without their transcripts. -/
private def interactiveSummaryJson (r : Interactive.SessionRecord) : Json :=
  Json.mkObj [
    ("id",             Json.str r.id),
    ("status",         ToJson.toJson r.status),
    ("createdAt",      normIso r.createdAt),
    ("lastActivityAt", normIso r.lastActivityAt),
    ("endedAt",        optNormIso r.endedAt),
    ("upstream",       optStr (r.upstream.map toString)),
    ("fork",           optStr (r.fork.map toString)),
    ("backend",        Json.str r.backend),
    ("model",          optStr r.model),
    ("turnCount",      ToJson.toJson r.turnCount),
    ("costUsd",        ToJson.toJson r.costUsd),
    ("lastEventSeq",   ToJson.toJson r.lastEventSeq),
    ("title",          optStr r.title),
    ("error",          optStr r.error),
    -- Who the session is being held as (`Orchestra.Identity`), so a list of conversations says
    -- which of them are speaking on the tracker as somebody other than orchestra.
    ("identity",       optStr r.identity),
    -- The resident this session is, when it is one, and why it is paused, when it is.
    ("resident",       optStr r.resident),
    ("pausedReason",   optStr r.pausedReason)
  ]

private def interactiveApi [Monad m] [MonadLogger m] [MonadInteractiveStore m] (p : Page) :
    m Json := do
  let (sessions, total) ← Interactive.sessionsPage p.since p.skip p.size
  return collection p total (sessions.map interactiveSummaryJson)

private def interactiveDetailApi [Monad m] [MonadExceptOf IO.Error m] [MonadLogger m]
    [MonadInteractiveStore m] (id : String) : m (Option Json) := do
  let some r ← Interactive.loadSession id | return none
  return some <| Json.mkObj [
    ("id",             Json.str r.id),
    ("status",         ToJson.toJson r.status),
    ("createdAt",      normIso r.createdAt),
    ("lastActivityAt", normIso r.lastActivityAt),
    ("endedAt",        optNormIso r.endedAt),
    ("upstream",       optStr (r.upstream.map toString)),
    ("fork",           optStr (r.fork.map toString)),
    ("backend",        Json.str r.backend),
    ("model",          optStr r.model),
    ("budget",         ToJson.toJson r.budget),
    ("slot",           ToJson.toJson r.slot),
    ("agentSessionId", optStr r.agentSessionId),
    ("resumedFrom",    optStr r.resumedFrom),
    ("turnCount",      ToJson.toJson r.turnCount),
    ("costUsd",        ToJson.toJson r.costUsd),
    ("lastEventSeq",   ToJson.toJson r.lastEventSeq),
    ("title",          optStr r.title),
    ("error",          optStr r.error),
    ("identity",       optStr r.identity),
    -- The resident this session is, when it is one, and why it is paused, when it is.
    ("resident",       optStr r.resident),
    ("pausedReason",   optStr r.pausedReason)
  ]

/-- A page of the transcript, from a cursor.

    `after` rather than `offset` because a transcript only grows at the end: a client that has
    read to seq 40 asks for what follows 40, and gets the same answer whatever has been appended
    since — where an offset would shift under it. `total` counts what is left after the cursor,
    so "you are 12 behind" needs no second request.

    `none` for a session that does not exist, so the route is a `404` rather than an empty page,
    which would tell a client with a mistyped id that it was merely up to date. -/
private def interactiveEventsApi [Monad m] [MonadExceptOf IO.Error m] [MonadLogger m]
    [MonadInteractiveStore m] (id : String) (after : Nat) (atMost : Nat) : m (Option Json) := do
  let some _ ← Interactive.loadSession id | return none
  let (items, total) ← Interactive.readEvents id after atMost
  return some <| Json.mkObj [
    ("items",  Json.arr items),
    ("total",  ToJson.toJson total),
    ("limit",  ToJson.toJson atMost),
    ("after",  ToJson.toJson after)
  ]

/-! ### Residents

A resident is an identity with one session that never ends (`docs/design/resident-sessions.md`).
Read here off its session record, its inbox and its spend; the writes go to the daemon. -/

/-- The residents configuration, and the resident's settings as it gives them — `none` when no
    identity names it a resident any more. -/
private def residentSettingsFor [Monad m] [MonadExceptOf IO.Error m] [MonadConfig m]
    [MonadIdentityStore m] (configPath : Option System.FilePath) (name : String) :
    m (ResidentsConfig × Option Identity.ResidentSettings) := do
  let cfg := (← try some <$> loadConfigOrDefault configPath catch _ : IO.Error => pure none)
    |>.map (·.residents) |>.getD {}
  let idn ← try Identity.loadIdentity name catch _ : IO.Error => pure none
  return (cfg, idn.bind (·.resident) |>.map (·.settings cfg))

/-- The spawn policy resident `name` queues under: `none` when it has none, and when an API client
    names it, since it then queues through that client and its spawn policy is not used. -/
private def residentSpawnPolicy [Monad m] [MonadExceptOf IO.Error m] [MonadConfig m]
    [MonadIdentityStore m] (h : HostReads m) (configPath : Option System.FilePath)
    (name : String) : m (Option SpawnPolicy) := do
  let (_, settings) ← residentSettingsFor configPath name
  let some policy := settings.bind (·.spawnPolicy) | return none
  return if ← h.residentHasClient name then none else some policy

/-- What a resident is doing, in the words the design uses: running, idle, warm, cold, paused —
    and waking, between cold and idle. -/
def residentState : Interactive.SessionStatus → String
  | .running  => "running"
  | .idle     => "idle"
  | .warm     => "warm"
  | .dormant  => "cold"
  | .paused   => "paused"
  | .starting => "waking"
  | .ended    => "ended"
  | .failed   => "failed"

private def residentJson [Monad m] [MonadExceptOf IO.Error m] [MonadConfig m]
    [MonadIdentityStore m] [MonadResidentStore m] (h : HostReads m)
    (configPath : Option System.FilePath) (r : Interactive.SessionRecord) : m Json := do
  let name := r.resident.getD ""
  let (cfg, settings) ← residentSettingsFor configPath name
  let day ← h.residentDay cfg.timezone
  let spent ← Resident.spentOn name day
  let budgetSet ← Resident.budgetSet? name
  let ready ← Resident.ready name
  -- What the delivery loop records beside the record: failures and backoff, and the token the
  -- running process holds (`Resident.Runtime`).
  let rt ← try Resident.loadRuntime name catch _ : IO.Error => pure {}
  let (latest, _) ← Resident.recent name 1
  let epochIso (t : Int) : Json := Json.str (Usage.secsToIso8601 t)
  return Json.mkObj [
    ("failures",       ToJson.toJson rt.failures),
    ("retryAfter",     if rt.retryAfter > 0 then epochIso rt.retryAfter else Json.null),
    ("tokenExpiresAt", match rt.tokenExpires with | some t => epochIso t | none => Json.null),
    -- The newest thing to arrive in its inbox, whatever became of it.
    ("lastEvent",      match latest[0]? with
                       | some i => Json.mkObj [
                           ("source", .str i.source), ("receivedAt", normIso i.receivedAt),
                           ("text", .str (let t := i.text
                             if t.length ≤ 200 then t else (t.take 197).toString ++ "..."))]
                       | none => Json.null),
    ("name",           Json.str name),
    ("sessionId",      Json.str r.id),
    ("status",         ToJson.toJson r.status),
    ("state",          Json.str (residentState r.status)),
    ("pausedReason",   optStr r.pausedReason),
    ("error",          optStr r.error),
    -- Configuration no longer naming it: it is left asleep and is not delivered to.
    ("configured",     Json.bool settings.isSome),
    ("budgetDay",      Json.str day),
    ("spentToday",     ToJson.toJson spent),
    -- The one in force: the operator's, when one is set (`budgetSetAt`), else configuration's.
    ("budgetPerDay",   match settings with
                       | some s => ToJson.toJson ((budgetSet.map (·.1)).getD s.budgetPerDay)
                       | none   => Json.null),
    ("configuredBudgetPerDay", optNum (settings.map (·.budgetPerDay))),
    ("budgetSetAt",    optNormIso (budgetSet.map (·.2))),
    ("inboxReady",     ToJson.toJson ready.size),
    ("oldestReadyAt",  optNormIso (ready[0]?.map (·.receivedAt))),
    ("lastActivityAt", normIso r.lastActivityAt),
    ("turnCount",      ToJson.toJson r.turnCount),
    ("costUsd",        ToJson.toJson r.costUsd),
    ("lastEventSeq",   ToJson.toJson r.lastEventSeq),
    ("backend",        Json.str r.backend),
    ("model",          optStr r.model)
  ]

private def residentsApi [Monad m] [MonadExceptOf IO.Error m] [MonadLogger m] [MonadConfig m]
    [MonadIdentityStore m] [MonadInteractiveStore m] [MonadResidentStore m] (h : HostReads m)
    (configPath : Option System.FilePath) (p : Page) : m Json := do
  pageOverUnordered p (← Interactive.loadResidentSessions) (residentJson h configPath)

private def residentDetailApi [Monad m] [MonadExceptOf IO.Error m] [MonadClock m] [MonadLogger m]
    [MonadConfig m] [MonadIdentityStore m] [MonadInteractiveStore m] [MonadResidentStore m]
    [MonadListenerStore m] [MonadQueueRead m] (h : HostReads m)
    (configPath : Option System.FilePath) (name : String) : m (Option Json) := do
  let some r ← Interactive.loadResidentSession name | return none
  let base ← residentJson h configPath r
  -- What the tasks it queued today spent, beside what it spent itself. Here and not in the list,
  -- which is polled and would read the logs of every resident's tasks.
  -- The day and its spend are the ones `base` says, not read again: the answer must not be of two
  -- days when midnight falls between.
  let day := (base.getObjValAs? String "budgetDay").toOption.getD ""
  let own := (base.getObjValAs? Float "spentToday").toOption.getD 0.0
  let policy ← residentSpawnPolicy h configPath name
  let limitSet ← Resident.taskLimitSet? name
  let inForce := policy.map fun p => { p with maxTasks := (limitSet.map (·.1)).getD p.maxTasks }
  let tasks := Resident.TaskSpend.summarize name day inForce
    (← Resident.TaskSpend.tasksOn h.taskLogSummary name day)
  let (recent, total) ← Resident.recent name 20
  let watches ← Resident.listWatches name
  let schedules ← Resident.listSchedules name
  -- Its feeds and how each stands: the listener they are, connected or not, the last error.
  let feeds ← (← h.residentFeeds name).mapM fun (listener, f) => do
    let st ← Listener.loadListenerState listener
    pure (Json.mkObj [
      ("listener", .str listener), ("name", .str f.name), ("site", .str f.site),
      ("enabled", .bool st.enabled),
      ("connection", .str ((← h.feedStatus listener).getD
        (if st.enabled then "stopped" else "disabled"))),
      ("checkpoint", optStr st.checkpoint), ("error", optStr st.error),
      ("lastEventAt", optNormIso (if st.lastChecked.isEmpty then none else some st.lastChecked))])
  return some (base.setObjVal! "inbox" (Json.mkObj [
    ("items", Json.arr (recent.map ToJson.toJson)), ("total", ToJson.toJson total)])
    |>.setObjVal! "tasksToday" tasks.toJson
    |>.setObjVal! "totalSpentToday" (ToJson.toJson (own + tasks.spent))
    -- The one in force: the operator's, when one is set (`maxTasksSetAt`), else its policy's.
    |>.setObjVal! "maxTasksPerDay" (optNum (inForce.map (·.maxTasks)))
    |>.setObjVal! "configuredMaxTasksPerDay" (optNum (policy.map (·.maxTasks)))
    |>.setObjVal! "maxTasksSetAt" (optNormIso (limitSet.map (·.2)))
    |>.setObjVal! "watches" (Json.arr (watches.map ToJson.toJson))
    |>.setObjVal! "schedules" (Json.arr (schedules.map ToJson.toJson))
    |>.setObjVal! "feeds" (Json.arr feeds.toArray))

/-- A resident's detail as its own API client reads it: without the inbox, the last event's text
    and the feeds' internals, which are the operator's. Not `private`, so `OrchestraTest.ApiClient`
    can pin what is left out. -/
def residentForClient (j : Json) : Json :=
  match j with
  | .obj kvs => .obj ((kvs.erase "inbox").erase "feeds" |>.erase "lastEvent")
  | j => j

private def residentInboxApi [Monad m] [MonadLogger m] [MonadInteractiveStore m]
    [MonadResidentStore m] (name : String) (atMost : Nat) : m (Option Json) := do
  let some _ ← Interactive.loadResidentSession name | return none
  let (items, total) ← Resident.recent name atMost
  return some <| Json.mkObj [
    ("items", Json.arr (items.map ToJson.toJson)),
    ("total", ToJson.toJson total),
    ("limit", ToJson.toJson atMost)]

/-- `renderStoreApi` without `brief`.

    Detail kinds run their component through `safeSegment` first: every one of them ends up
    in a filename, and this is the only place that check can be made once for all of them. -/
private def renderStoreApiCore [Monad m] [MonadExceptOf IO.Error m] [MonadClock m] [MonadLogger m]
    [MonadConfig m] [MonadUsageStore m] [MonadQueueRead m] [MonadTaskRead m]
    [MonadInteractiveStore m] [MonadResidentStore m] [MonadIdentityStore m] [MonadListenerStore m]
    (h : HostReads m) (configPath : Option System.FilePath) (kind : String)
    (q : Std.Http.URI.Query) (client : Option ApiClient.ApiClient) : m (Option ApiResult) := do
  -- Paging is parsed before the read so a malformed parameter costs nothing, and so the same
  -- rejection reaches `/api` and `/sse` alike.
  let paged (f : Page → m Json) : m (Option ApiResult) := do
    match parsePage q with
    | .error e => return some (.badRequest e)
    | .ok p    => return some (.ok (← f p))
  let unpaged (f : Page → m Json) : m (Option ApiResult) := do
    match parseUnorderedPage q with
    | .error e => return some (.badRequest e)
    | .ok p    => return some (.ok (← f p))
  let plain (f : m Json) : m (Option ApiResult) := do
    match refuse q "limit" "is not supported by this endpoint, which is not a collection" *>
          refuse q "offset" "is not supported by this endpoint, which is not a collection" *>
          refuse q "since" "is not supported by this endpoint, which is not a collection" with
    | .error e => return some (.badRequest e)
    | .ok _    => return some (.ok (← f))

  -- The caller's completions, and an entry's log: both matched before `queue/{id}`, which would
  -- otherwise take the whole of them.
  if kind == "queue/completions" then return some (← completionsApi h client q)
  if let ["queue", seg, "log"] := kind.splitOn "/" then
    let some seg := safeSegment seg | return some .notFound
    return some (← queueEntryLogApi h seg q)
  if kind == "overview"  then return ← plain (overviewApi h configPath)
  if kind == "auth"      then return ← plain (authApi configPath)
  if kind == "usage"     then
    -- Not a collection — there is no envelope and no offset — so `limit` is refused like
    -- everywhere else, and the one thing this endpoint can be asked to bound has its own name.
    match natParam q "windows" defaultWindowCount maxWindowCount with
    | .error e => return some (.badRequest e)
    | .ok n    => return ← plain (usageApi configPath n)
  if kind == "queue"     then
    -- `status` keeps the entries in that one status; anything that is not a status is refused.
    let status? ← match q.get "status" with
      | none => pure none
      | some raw =>
        match (FromJson.fromJson? (Json.str raw) : Except String Queue.QueueStatus) with
        | .ok st => pure (some st)
        | .error _ =>
          return some (.badRequest s!"'status' must be one of \
{String.intercalate ", " (Queue.allStatuses.map qStText)}, got '{raw}'")
    match client with
    | some c =>
      -- Refused rather than ignored, as everywhere a collection cannot honour a parameter.
      if let .error e := refuse q "since" "is not supported for an API client's own queue" then
        return some (.badRequest e)
      return ← paged (clientQueueApi c status?)
    | none   => return ← paged (queueApi status?)
  if kind == "interactive" then return ← paged interactiveApi
  if kind == "residents" then return ← unpaged (residentsApi h configPath)
  if kind == "concerts"  then return ← paged concertsApi
  if kind == "tasks"     then return ← paged tasksApi

  let detail (prefix_ : String) (f : String → m (Option Json)) : m (Option ApiResult) := do
    unless kind.startsWith prefix_ do return none
    -- An id that could name a directory or an ancestor never reaches a loader; it simply
    -- names nothing, which is a 404 rather than an error.
    let some seg := safeSegment (kind.drop prefix_.length).toString | return some .notFound
    match ← f seg with
    | some j => return some (.ok j)
    | none   => return some .notFound
  if let some r ← detail "queue/"     (queueEntryDetailApi h client) then return some r
  if let some r ← detail "concerts/"  concertDetailApi  then return some r
  -- Two detail routes under one prefix, so they are matched before the plain `interactive/{id}`
  -- that `detail` would otherwise claim the whole of.
  if kind.startsWith "interactive/" then
    let rest := (kind.drop "interactive/".length).toString
    if rest.endsWith "/events" then
      let idPart := (rest.dropEnd "/events".length).toString
      let some seg := safeSegment idPart | return some .notFound
      match natParam q "after" 0 maxAfter, natParam q "limit" defaultLimit maxLimit with
      | .error e, _ | _, .error e => return some (.badRequest e)
      | .ok after, .ok atMost =>
        match ← interactiveEventsApi seg after atMost with
        | some j => return some (.ok j)
        | none   => return some .notFound
    let some seg := safeSegment rest | return some .notFound
    match ← interactiveDetailApi seg with
    | some j => return some (.ok j)
    | none   => return some .notFound
  if kind.startsWith "residents/" then
    let rest := (kind.drop "residents/".length).toString
    if rest.endsWith "/watches" then
      let some seg := safeSegment (rest.dropEnd "/watches".length).toString | return some .notFound
      if (← Interactive.loadResidentSession seg).isNone then return some .notFound
      let ws ← Resident.listWatches seg
      return some (.ok (Json.mkObj [("name", Json.str seg), ("watches", ToJson.toJson ws)]))
    if rest.endsWith "/schedules" then
      let some seg := safeSegment (rest.dropEnd "/schedules".length).toString
        | return some .notFound
      if (← Interactive.loadResidentSession seg).isNone then return some .notFound
      let ss ← Resident.listSchedules seg
      return some (.ok (Json.mkObj [("name", Json.str seg), ("schedules", ToJson.toJson ss)]))
    if rest.endsWith "/inbox" then
      let some seg := safeSegment (rest.dropEnd "/inbox".length).toString | return some .notFound
      match natParam q "limit" defaultLimit maxLimit with
      | .error e => return some (.badRequest e)
      | .ok atMost =>
        match ← residentInboxApi seg atMost with
        | some j => return some (.ok j)
        | none   => return some .notFound
    let some seg := safeSegment rest | return some .notFound
    match ← residentDetailApi h configPath seg with
    | some j =>
      -- For the resident's own client (the gate lets no other client here), its state without
      -- what the operator reads it for: the inbox -- other people's messages, still waiting, with
      -- the trust they were given -- the last event's text, and the feeds' internals. The inbox
      -- route stays the operator's.
      match client with
      | some _ => return some (.ok (residentForClient j))
      | none => return some (.ok j)
    | none   => return some .notFound
  if kind.startsWith "tasks/" then
    match natParam q "logLimit" defaultLogLimit maxLogLimit with
    | .error e => return some (.badRequest e)
    | .ok atMost =>
      let some seg := safeSegment (kind.drop "tasks/".length).toString | return some .notFound
      match ← taskDetailApi h seg atMost with
      | some j => return some (.ok j)
      | none   => return some .notFound
  return none

/-- Dispatch an `/api/…` or `/sse/…` kind that reads the stores to the matching builder: every
    kind but the configuration (`listeners`, `skills`), which `renderApi` answers in `IO` before it
    asks this. `none` for a kind that is none of these.
    Generic, so `OrchestraTest.DashboardEffects` runs it against a fake world, and public for that.

    `brief=true` on the lists a page shows one line of each item of — the queue, the tasks and the
    overview — cuts their prompts (`briefPrompts`). -/
def renderStoreApi [Monad m] [MonadExceptOf IO.Error m] [MonadClock m] [MonadLogger m]
    [MonadConfig m] [MonadUsageStore m] [MonadQueueRead m] [MonadTaskRead m]
    [MonadInteractiveStore m] [MonadResidentStore m] [MonadIdentityStore m] [MonadListenerStore m]
    (h : HostReads m) (configPath : Option System.FilePath) (kind : String)
    (q : Std.Http.URI.Query) (client : Option ApiClient.ApiClient) : m (Option ApiResult) := do
  let brief ← if kind == "overview" || kind == "queue" || kind == "tasks" then
      match briefParam q with
      | .error e => return some (.badRequest e)
      | .ok b => pure b
    else pure false
  let r ← renderStoreApiCore h configPath kind q client
  if !brief then return r
  return r.map fun
    | .ok j => .ok (briefPrompts j)
    | other => other

/-- Dispatch an `/api/…` or `/sse/…` kind to the matching builder: the configuration here, in
    `IO`, and every other kind through `renderStoreApi`. -/
private def renderApi (configPath : Option System.FilePath) (kind : String) (q : Query)
    (client : Option ApiClient.ApiClient) : IO ApiResult := do
  let unpaged (f : Page → IO Json) : IO ApiResult := do
    match parseUnorderedPage q with
    | .error e => return .badRequest e
    | .ok p    => return .ok (← f p)
  if kind == "listeners" then return ← unpaged listenersApi
  if kind == "skills"    then return ← unpaged skillsApi
  let detail (prefix_ : String) (f : String → IO (Option Json)) : IO (Option ApiResult) := do
    unless kind.startsWith prefix_ do return none
    let some seg := safeSegment (kind.drop prefix_.length).toString | return some .notFound
    match ← f seg with
    | some j => return some (.ok j)
    | none   => return some .notFound
  if let some r ← detail "listeners/" listenerDetailApi then return r
  if let some r ← detail "skills/"    skillDetailApi    then return r
  return (← renderStoreApi (hostReads configPath) configPath kind q client).getD .notFound

/-! ## Writes

Two resources, one shape each. A listener *is* a JSON document, so the request body
is that document verbatim — there is no envelope to unwrap and no field to disagree with the
file. A skill is Markdown, which JSON cannot be, so it arrives wrapped: `{"content": "…"}`.

`POST` to a collection creates and refuses to overwrite (`409`), taking the name from the body.
`PUT` to a member creates or replaces, taking the name from the path; a body naming a different
one is a `400` rather than a silent rename, because the two spellings would otherwise disagree
forever. `DELETE` is `204` and, unlike `PUT`, is not idempotent-by-silence: deleting something
that is not there is a `404`, since it is the answer to a different question than "it is gone".

Every arm validates the text it was given and only then touches the disk. -/

/-- Who a request is from, once it has been authenticated: the operator (the password, or a
    session obtained with it), or an API client (`Orchestra.ApiClient`). -/
inductive Principal
  | operator
  | client (c : ApiClient.ApiClient)

/-- What a write produced, before it is a response (`writeResponse`). -/
inductive WriteResult
  | created (payload : Json)
  | ok (payload : Json)
  | noContent
  | notFound
  | badRequest (why : String)
  | conflict (why : String)
  | forbidden (why : String)
  | tooManyRequests (why : String)

/-- Split an `/api/v1/…` kind into path components, rejecting any component that could name
    something other than itself.

    The same `safeSegment` the read side uses, applied to every component rather than only the
    last: a write turns its name into a filename, and `listeners/../../etc/passwd/enabled` must
    fail on the middle segment, not be trusted because the last one is fine. -/
private def kindSegments (kind : String) : Option (List String) :=
  let raw := (kind.splitOn "/").filter (!·.isEmpty)
  if raw.isEmpty then none else raw.mapM safeSegment

/-- The name a create-by-`POST` body gives itself. Reported as a `400` naming the field, because
    a body with no name is the commonest way to get this wrong. -/
private def nameFromBody (what : String) (body : String) : Except String String :=
  match Json.parse body with
  | .error e => .error s!"the body is not valid JSON: {e}"
  | .ok j    =>
    match j.getObjValAs? String "name" with
    | .ok n    => .ok n
    | .error _ => .error s!"the body has no 'name'; a {what} created by POST is named by its body \
(use PUT to name it by its path instead)"

/-! ### Listeners -/

/-! Validation comes before the existence probe in all three writers below, and the order is
load-bearing rather than tidy.

The probe builds a path from `name` and stats it. On a `PUT` that name has already been through
`safeSegment`, but on a `POST` it comes from the request *body* and has been through nothing —
so probing first would let an authenticated client read `409`-versus-`404` as an oracle for
whether an arbitrary path exists, without ever sending a body that could be accepted. Rejecting
the name first means nothing outside the store is ever looked at. -/

/-- Store a listener config, creating or replacing.

    No `mustBeNew`, unlike the two writers below it: a listener is named by its file, so `PUT` is
    the only way to write one and there is no `POST` for it to refuse to overwrite on. The probe
    is still here, because 201-versus-200 is the difference between having created a listener and
    having replaced one. -/
private def writeListener (name : String) (body : String) : IO WriteResult := do
  match ← Listener.validateListenerConfig name body with
  | .error e => return .badRequest e
  | .ok _    =>
    let existed := (← Listener.loadListenerConfigRaw name).isSome
    Listener.saveListenerConfigRaw name body
    let payload := (← listenerDetailApi name).getD Json.null
    return if existed then .ok payload else .created payload

private def deleteListener (name : String) : IO WriteResult := do
  if ← Listener.deleteListenerConfig name then return .noContent else return .notFound

/-- Toggle a listener without editing its config.

    `enabled` lives in the listener's *state* file, not its config, which is why it is a
    sub-resource rather than a field of the document a `PUT` replaces: turning a listener off is
    an operational act, and it must not require — or risk — rewriting the configuration. -/
private def setListenerEnabled (name : String) (body : String) : IO WriteResult := do
  let some _ ← Listener.loadListenerConfig name | return .notFound
  let enabled ← match Json.parse body with
    | .error e => return .badRequest s!"the body is not valid JSON: {e}"
    | .ok j    =>
      match j.getObjValAs? Bool "enabled" with
      | .ok b    => pure b
      | .error _ => return .badRequest "expected a JSON body of the form {\"enabled\": true}"
  let _ ← Listener.modifyListenerState name fun st => { st with enabled }
  return .ok ((← listenerDetailApi name).getD Json.null)

/-! ### Skills -/

/-- The `content` of a skill write. Markdown cannot be a JSON body, so it is wrapped in one. -/
private def skillContentFromBody (body : String) : Except String String :=
  match Json.parse body with
  | .error e => .error s!"the body is not valid JSON: {e}"
  | .ok j    =>
    match j.getObjValAs? String "content" with
    | .ok c    => .ok c
    | .error _ => .error "expected a JSON body of the form {\"content\": \"---\\nname: …\"}; \
a skill is Markdown, so it travels as a string rather than as the body itself"

private def writeSkill (name : String) (body : String) (mustBeNew : Bool) : IO WriteResult := do
  let content ← match skillContentFromBody body with
    | .error e => return .badRequest e
    | .ok c    => pure c
  match Skill.validate name content with
  | .error e => return .badRequest e
  | .ok _    =>
    let existed := (← Skill.loadSkill name).isSome
    if mustBeNew && existed then
      return .conflict s!"a skill named '{name}' already exists; PUT it to replace it"
    Skill.saveSkill name content
    let payload := (← skillDetailApi name).getD Json.null
    return if existed then .ok payload else .created payload

private def deleteSkill (name : String) : IO WriteResult := do
  if ← Skill.deleteSkill name then return .noContent else return .notFound

/-! ### Running work -/

/-- Send one request to the daemon's control socket and read its answer.

    Every route that does something rather than storing something goes through here, because
    "doing" means a live process and this server is not it. The daemon may be another container
    entirely; the socket is the thing the two share (`MonadDaemonClient`).

    An `error` is a sentence for a `409`: either nothing is listening, or the daemon considered
    the request and refused it. Both are statements about the daemon rather than about the
    server answering, which is why neither is a `500`. -/
private def askDaemon [Monad m] [MonadDaemonClient m] (request : Json) :
    m (Except String Json) := do
  match ← daemonRoundTrip request with
  -- Nothing is listening on the socket, or something was and stopped mid-request. Either way
  -- the request did not happen, and it is the daemon that is missing rather than this server.
  | .error e => return .error s!"could not reach the queue daemon: {e}"
  | .ok line =>
    match Json.parse line with
    | .error _ => return .error "the queue daemon answered with something that is not JSON"
    | .ok j =>
      -- The daemon is the only process that knows what it is holding. Its "no" is reported
      -- rather than smoothed over: to a caller, "refused" and "never happened" are different
      -- answers, and only that process can tell them apart.
      if let .ok msg := j.getObjValAs? String "error" then
        return .error s!"the queue daemon refused the request: {msg}"
      return .ok j

/-- A daemon message with who is acting and why (`DaemonRequest.transitionOf`), for the entry's
    history. -/
private def transitionFields (t : Queue.Transition) (fields : List (String × Json)) : Json :=
  Json.mkObj (fields ++ [("actor", Json.str t.actor)] ++
    ((t.reason.map fun r => [("reason", Json.str r)]).getD []))

/-- The longest `reason` a cancel may carry. -/
def maxCancelReason : Nat := 500

/-- The optional `reason` of a cancel's body, recorded on the entry's history beside who cancelled
    it. An empty body, `{}` and a `null` reason all mean none. Not `private`, so
    `OrchestraTest.QueueInspect` can pin what it accepts. -/
def cancelReason (body : String) : Except String (Option String) := do
  if body.trimAscii.isEmpty then return none
  let some j := (Json.parse body).toOption | .error "the body is not JSON"
  if j.getObj?.toOption.isNone then .error "the body must be a JSON object"
  match j.getObjVal? "reason" with
  | .error _ | .ok .null => return none
  | .ok (.str r) =>
    let r := r.trimAscii.toString
    if r.isEmpty then return none
    if r.length > maxCancelReason then
      .error s!"'reason' must be at most {maxCancelReason} characters"
    return some r
  | .ok _ => .error "'reason' must be a string"

/-- Ask the queue daemon to cancel the one task `id` names.

    `id` is a queue entry's id or the id of the run it became, because both are ids the rest of
    this API hands out for the same piece of work — the queue lists entries, the task history
    lists runs, and either can be the id in the URL a person is looking at. Resolving the two
    here is what lets the daemon's table be keyed by one of them alone.

    The daemon is reached over its control socket rather than through the queue directory,
    because a running task is not a file: it is a sandbox with a cancellation token, and only the
    process that started it holds that token. `orchestrad dashboard` and `orchestrad queue` may
    be separate processes (they are in the compose deployment), so the socket is the way there
    even when they are not.

    Three answers that are not success, and each is a different fact:

      * `404` — no entry and no run carries this id.
      * `409` with a status — it exists and is not running. Cancelling a finished task is not a
        failure to cancel; it is a request that no longer applies, and saying which status it is
        in is what tells a stale page from a mistyped id.
      * `409` about the daemon — the socket refused the connection or did not answer.

    Whether a daemon is up is established by connecting, and deliberately not by
    `Queue.daemonRunning`. That predicate answers "should this process start a daemon", not "is
    one reachable from here": it reads a pid file and then *excludes its own pid*, which is what
    lets a restarted container ignore its own stale file — and which makes it answer `false`
    under `orchestrad serve`, where the daemon is this very process, and again under the compose
    deployment, where both containers are PID 1 in their own namespaces and neither can see the
    other's `/proc`. The socket is the thing that is actually shared, so opening it is the
    question worth asking.

    Nothing here stamps a *queue* status. The worker running the task writes `cancelled` onto
    the entry as it lands, and a second writer would race it; what comes back is the pair of ids
    the request resolved to, so a caller can tell which run it just stopped.

    The one thing it does write is the task record, and only in the `409` above: an entry that
    is not running had no worker to race. That case is not hypothetical — it is how this button
    comes to be on screen at all for a stranded run, because the page renders the control off
    the record's status and the record is the half that was never repaired. Answering "not
    running" and leaving the page still saying `running` is a dead end a reader can do nothing
    with, so the mismatch is closed on the way out. -/
private def cancelEntry [Monad m] [MonadLogger m] [MonadTaskStore m] [MonadQueueRead m]
    [MonadDaemonClient m] (id : String) (who : Queue.Transition) : m WriteResult := do
  let some entry ← Queue.findEntry id
    | return .notFound
  unless entry.status == .running do
    let repaired ← match entry.taskId with
      | some taskId => Queue.markTaskUnfinished taskId
      | none        => pure false
    if repaired then
      return .conflict s!"entry {entry.label} is {qStText entry.status}, not running; \
the task record still said running and has been marked unfinished"
    return .conflict s!"entry {entry.label} is {qStText entry.status}, not running"
  match ← askDaemon (transitionFields who [("type", Json.str "cancel"), ("id", Json.str entry.id)]) with
  | .error why => return .conflict why
  | .ok _ =>
    return .ok (Json.mkObj [
      ("id",     Json.str entry.id),
      ("number", optNum entry.number),
      ("label",  Json.str entry.label),
      ("taskId", optStr entry.taskId)
    ])

/-- The half of `queueForClient` that runs under the server's lock (`clientQueueLock`): count the
    client's active entries and hand the entry to the daemon — one local query and one socket
    round trip, so the lock is never held across GitHub. -/
private def queueLocked [Monad m] [MonadClock m] [MonadIdGen m] [MonadLogger m] [MonadQueueRead m]
    [MonadDaemonClient m] (c : ApiClient.ApiClient) (r : ApiClient.QueueRequest)
    (resolved : ResolvedSpawn) (fork : Option Repository) (existing : m (Option Json)) :
    m WriteResult := do
  let active ← Queue.countActiveOfClient c.name
  if active ≥ c.maxActive then
    return .tooManyRequests s!"client '{c.name}' already has {active} task(s) pending or running, \
which is all it may have at once (max_active {c.maxActive})"
  let id ← freshId
  let createdAt := Time.secsToIso8601 (← epochSecs)
  let entry := c.entry r resolved fork id createdAt
  match ← askDaemon (Json.mkObj [("type", Json.str "add_task"), ("entry", ToJson.toJson entry)]) with
  -- Read back for the number the store gave it on its first write.
  | .ok _ => return .created (queueEntryJson ((← Queue.loadEntry id).getD entry))
  | .error why =>
    -- The save the daemon refused may be the unique index answering a request that raced this
    -- one with the same `external_id`; if so, that one's entry is the answer to both.
    if let some e ← existing then return .ok e
    return .conflict why

/-- Queue a task for API client `c` (`Orchestra.ApiClient`). The body is a queue request; the
    answer is the entry, `201` when this call queued it and `200` when the client had already
    queued one under the same `external_id`.

    Everything the client may choose is checked against its policy before anything else happens,
    and the entry is then handed to the daemon as `add_task` over its socket — the message
    `orchestra queue add` sends — so this server never writes a queue entry itself.

    `max_active` is counted and the entry queued under one lock, so parallel requests cannot all
    pass the same count. `external_id` is also held by the store: the pair is unique, so the
    second of two racing requests fails to be saved and is answered with the first one's entry.
    The lock is the server's (`clientQueueLock`), handed in as `underLock`: generic code holds no
    concurrency primitive (`docs/effects.md` §8, rule 8). -/
private def queueForClient [Monad m] [MonadClock m] [MonadConfig m] [MonadIdGen m] [MonadLogger m]
    [MonadQueueRead m] [MonadDaemonClient m] (underLock : m WriteResult → m WriteResult)
    (configPath : Option System.FilePath) (c : ApiClient.ApiClient) (body : String) :
    m WriteResult := do
  let some j := (Json.parse body).toOption | return .badRequest "the body is not JSON"
  let r ← match ApiClient.parseRequest j with
    | .error e => return .badRequest e
    | .ok r    => pure r
  let existing : m (Option Json) := do
    match r.externalId with
    | none     => return none
    | some ext => return (← Queue.findByExternalId c.name ext).map queueEntryJson
  -- Before the policy: a retry of work already queued is answered with that work, even if the
  -- policy has been tightened since — that is the promise `external_id` makes.
  if let some e ← existing then return .ok e
  let resolved ← match c.resolve r with
    | .error e => return .badRequest e
    | .ok x    => pure x
  -- A named repository by the name GitHub gives it now, checked against the policy again
  -- (`ResolvedSpawn.withCanonicalRepo`). Asked of the daemon, which holds the PATs.
  let resolved ← match resolved.repo, resolved.repoPolicy with
    | some asked, some _ =>
      let canonical ← match ← askDaemon (Json.mkObj [
          ("type", Json.str "canonical_repo"), ("upstream", Json.str asked.toString)]) with
        | .error _ => pure CanonicalName.unknown
        | .ok reply =>
          match (reply.getObjValAs? String "id").toOption.bind (Repository.parse · |>.toOption),
              (reply.getObjValAs? Nat "notVisible").toOption with
          | some r, _ => pure (.named r)
          | none, some status => pure (.notVisible status)
          | none, none => pure .unknown
      if let .notVisible status := canonical then logLine (CanonicalName.fallbackLine asked status)
      match resolved.withCanonicalRepo canonical with
      | .ok x => pure x
      | .error e => return .badRequest (c.reword e)
    | _, _ => pure resolved
  -- Refused here as well as when it runs: a client should hear it now, not from a failed task.
  if resolved.checkout.isSome then
    let appConfig ← loadConfigOrDefault configPath
    if let some e := appConfig.execution.checkoutRefusal? resolved.checkout resolved.backend then
      return .badRequest e
  -- Sources the request named are chosen between in the backend's `default_auth_mode`: a request
  -- has no field for a mode (`ResolvedSpawn.withDefaultAuthMode`).
  let resolved ← if resolved.authSources.isEmpty then pure resolved
    else pure (resolved.withDefaultAuthMode (← loadConfigOrDefault configPath))
  -- A read-only task works in the upstream itself and pushes nothing, as the auto-reviewer does;
  -- forking for it would create a repository per reviewed upstream for nothing. A writable one
  -- gets its fork by the rule every other dispatch path uses — outside the lock, since probing
  -- GitHub retries with sleeps and may create a repository.
  let fork ← match resolved.repo with
    | none => pure none
    | some upstream =>
      if resolved.readOnly then pure none
      else
        -- Asked of the daemon, which holds the GitHub App's key; this server does not, and
        -- resolving here failed every time ("could not determine whether the GitHub App can push").
        match ← askDaemon (Json.mkObj [
            ("type", Json.str "resolve_fork"), ("upstream", Json.str upstream.toString)]) with
        | .error why => return .conflict s!"no task was queued: {why}"
        | .ok reply =>
          match (reply.getObjValAs? String "id").toOption.bind (Repository.parse · |>.toOption) with
          | some f => pure (some f)
          | none => return .conflict "no task was queued: the queue daemon named no fork"
  -- One lock for every client rather than one each: what it covers is a local count and a
  -- socket round trip.
  underLock (queueLocked c r resolved fork existing)

/-- Cancel for an API client: a running entry is stopped by the daemon, as for the operator, and
    a pending one is withdrawn — which is the case a client has most often, since it is what
    `max_active` counts.

    Withdrawn by the daemon (`withdraw` over its socket), under the lock its claims take, so the
    entry is either withdrawn or claimed and never both; this server writes no queue entry. One
    claimed in the meantime is no longer pending, and is cancelled as a running one.

    Only an entry `c` queued: another's is `notFound`, as if it did not exist. The gate has already
    said so for a request that reaches this through the route (`clientAdmits`), from the same
    entry, so for those this changes nothing; it is checked here as well so that what a client may
    cancel does not rest on every caller having asked the gate first. -/
private def cancelForClient [Monad m] [MonadLogger m] [MonadTaskStore m] [MonadQueueRead m]
    [MonadDaemonClient m] (c : ApiClient.ApiClient) (id : String) (body : String) :
    m WriteResult := do
  let reason ← match cancelReason body with
    | .error e => return .badRequest e
    | .ok r    => pure r
  let some entry ← Queue.findEntry id | return .notFound
  unless Queue.isClientEntry c.name c.resident entry do return .notFound
  let why := match reason with
    | some r => s!"withdrawn by client {c.name}: {r}"
    | none   => s!"withdrawn by client {c.name}"
  let who : Queue.Transition := { actor := s!"client:{c.name}", reason := some why }
  if entry.status == .pending then
    match ← askDaemon (transitionFields who [("type", Json.str "withdraw"), ("id", Json.str entry.id)]) with
    | .ok _ => return .ok (Json.mkObj [("id", Json.str entry.id), ("number", optNum entry.number),
        ("label", Json.str entry.label), ("taskId", Json.null)])
    | .error why =>
      unless (why.splitOn "is no longer pending").length > 1 do return .conflict why
  cancelEntry id who

/-- Whether client `c` may act on the entry `id` names: only on one it queued. Public, so that
    `OrchestraTest.DashboardEffects` checks it against a fake queue. -/
def clientOwns [Monad m] [MonadLogger m] [MonadQueueRead m] [MonadTaskRead m]
    (c : ApiClient.ApiClient) (id : String) : m Bool := do
  match ← Queue.findEntry id with
  | some e => return Queue.isClientEntry c.name c.resident e
  | none   => return false

/-! ### Interactive sessions, the writing half

Four routes, and not one of them stores a file. Every one forwards to the daemon, because a
session is a live process: starting one, telling it something, interrupting it and ending it are
all things only the process holding it can do. -/

/-- Start a session. The body is the spec; the daemon answers with the id it minted.

    A `400` for a body that does not name both repositories, and for a backend that cannot host
    a session — that second one is the daemon's judgement, relayed, because only it knows which
    backends it was built with. -/
private def startInteractive [Monad m] [MonadExceptOf IO.Error m] [MonadLogger m]
    [MonadInteractiveStore m] [MonadDaemonClient m] (body : String) : m WriteResult := do
  let some j := (Json.parse body).toOption | return .badRequest "the body is not JSON"
  let field (name : String) : Option String := j.getObjValAs? String name |>.toOption
  let some upstreamStr := field "upstream"
    | return .badRequest "the body must name an upstream repository as \"upstream\""
  let some forkStr := field "fork"
    | return .badRequest "the body must name a fork repository as \"fork\""
  let .ok upstream := Repository.parse upstreamStr
    | return .badRequest s!"invalid upstream '{upstreamStr}', expected 'owner/repo'"
  let .ok fork := Repository.parse forkStr
    | return .badRequest s!"invalid fork '{forkStr}', expected 'owner/repo'"
  -- `Repository.parse` only checks for one slash, and both halves become path components of a
  -- clone directory. This is the first network-reachable route that turns a client-supplied
  -- repository into a path, so it is the one that has to say no: an owner of `..` resolves a
  -- clone — and, for a directory that turns out not to be a git repository, a `removeDirAll` —
  -- outside the work tree.
  for (what, part) in [("upstream owner", upstream.owner), ("upstream name", upstream.name),
                       ("fork owner", fork.owner), ("fork name", fork.name)] do
    if let .error e := Utils.checkConfigName what part then return .badRequest e
  -- The two ids in this feature that do not arrive as a path segment, and so are the ones the
  -- routing layer's `safeSegment` never sees. `resumeFrom` becomes a directory name in the
  -- session store; `identity` becomes one under both `<config>/identities` and
  -- `<data>/identities`.
  --
  -- The store refuses either on its own (`Utils.ensureConfigName`), so this is not what stops a
  -- traversal. It is what makes the refusal a `400` naming the field, rather than a `409` — the
  -- daemon reports a start failure as a conflict, and the sentence it carries for a bad name is
  -- the store's, which quotes the daemon's absolute config path back at the caller.
  if let some resume := field "resumeFrom" then
    if let .error e := Utils.checkConfigName "resumeFrom session" resume then
      return .badRequest e
  if let some identity := field "identity" then
    if let .error e := Utils.checkConfigName "identity" identity then
      return .badRequest e
  -- A ceiling on the one route that spends money. Everything else in this API is scrupulous
  -- about caps — `maxLimit`, `maxLogLimit`, `maxWindowCount` — precisely so one request cannot
  -- become an unbounded cost, and `max_sessions` bounds how many sessions there are, never what
  -- any one of them may spend.
  --
  -- Matched on the value present rather than on `getObjValAs? Float`, whose failure is
  -- indistinguishable from an absent key once it is an `Option`. `{"budget": "1000"}` — which
  -- is what a shell script interpolating a variable into JSON sends — was neither rejected nor
  -- honoured: the check was skipped, the daemon's own read failed the same way, and the session
  -- ran on the default while the caller believed it was capped. The one field whose purpose is
  -- to bound spending is the one that must not fail quietly, on this side of the wire too.
  match j.getObjVal? "budget" |>.toOption with
  | none | some Json.null => pure ()
  | some b =>
    match b.getNum? |>.toOption with
    | none => return .badRequest "'budget' must be a number of USD"
    | some n =>
      let budget := n.toFloat
      -- A floor as well as a ceiling. `--max-budget-usd` reaches the agent through
      -- `Float.toString`, which writes six decimals, so anything under a microdollar arrives as
      -- `0.000000` — a session that clones a repository, mints a token, starts an MCP server and
      -- launches a sandbox in order to refuse its first turn. A cent is the smallest amount that
      -- means anything.
      if budget < 0.01 || budget > maxSessionBudgetUsd then
        return .badRequest
          s!"'budget' must be at least 0.01 and at most {maxSessionBudgetLabel} USD"
  -- A blank model is no model. `--model ""` reaches the vendor CLI as an argument it rejects
  -- outright, and it does so only after the clone, the installation token, the MCP server and
  -- the sandbox launch — a session that costs everything and answers nothing. Absent is what
  -- the caller meant, so absent is what the daemon is asked for. Done here rather than in one
  -- client because every client can send it: the dashboard's box, `orchestra chat --model ""`,
  -- and whatever asks next.
  let j := match j.getObjValAs? String "model" |>.toOption with
    | some m => if m.trimAscii.isEmpty then j.setObjVal! "model" Json.null else j
    | none   => j
  match ← askDaemon (Json.mkObj [("type", Json.str "interactive_start"), ("spec", j)]) with
  -- The daemon's refusals are not all the same kind of thing. A backend that cannot host a
  -- session, or a repository it will not accept, is permanent and the caller's fault — a `409`
  -- invites a client to retry something that can never work.
  | .error why =>
    if (why.splitOn "cannot host an interactive session").length > 1 then
      return .badRequest why
    -- Same reasoning: an identity that is not configured is a request naming something that does
    -- not exist, and no amount of retrying will make it. Matched on the sentence because that is
    -- all the control socket carries back — see `Identity.requireIdentity`, which writes it.
    if (why.splitOn "no identity named").length > 1 then
      return .badRequest why
    return .conflict why
  | .ok reply =>
    let id := reply.getObjValAs? String "id" |>.toOption |>.getD ""
    -- The record rather than the bare id: a client that has just created something should not
    -- have to fetch it to find out what it got.
    match ← interactiveDetailApi id with
    | some payload => return .created payload
    | none         => return .created (Json.mkObj [("id", Json.str id)])

/-- Post a turn.

    Answers the seq the turn was written at, so a client can start reading from exactly there
    rather than from wherever the transcript happens to be by the time it asks. -/
private def sendInteractive [Monad m] [MonadExceptOf IO.Error m] [MonadLogger m]
    [MonadInteractiveStore m] [MonadDaemonClient m] (id : String) (body : String) :
    m WriteResult := do
  let some j := (Json.parse body).toOption | return .badRequest "the body is not JSON"
  let some text := j.getObjValAs? String "text" |>.toOption
    | return .badRequest "the body must carry the turn as \"text\""
  if text.trimAscii.isEmpty then
    return .badRequest "the turn is empty"
  if (← Interactive.loadSession id).isNone then return .notFound
  match ← askDaemon (Json.mkObj [
      ("type", Json.str "interactive_message"), ("id", Json.str id), ("text", Json.str text)]) with
  | .error why => return .conflict why
  | .ok reply =>
    -- A resident's session takes its turns through its inbox, and a person writing to it while it
    -- is busy is queued rather than refused: the answer is then the inbox item, and the seq comes
    -- once the item is handed over (`GET /residents/{name}/inbox` says when).
    if let .ok item := reply.getObjValAs? Nat "queued" then
      return .ok (Json.mkObj [("id", Json.str id), ("queued", Json.bool true),
        ("inboxItem", ToJson.toJson item),
        ("why", Json.str ((reply.getObjValAs? String "why").toOption.getD ""))])
    let seq := (reply.getObjValAs? String "id" |>.toOption).bind (·.toNat?) |>.getD 0
    return .ok (Json.mkObj [("id", Json.str id), ("seq", ToJson.toJson seq)])

/-- A person's message to a resident, by name: through its inbox, as `sendInteractive` does for
    its session. Answers the seq once it is handed over, or the inbox item while it waits. -/
private def sendResident [Monad m] [MonadLogger m] [MonadInteractiveStore m] [MonadDaemonClient m]
    (name : String) (body : String) : m WriteResult := do
  let some j := (Json.parse body).toOption | return .badRequest "the body is not JSON"
  let some text := j.getObjValAs? String "text" |>.toOption
    | return .badRequest "the body must carry the message as \"text\""
  if text.trimAscii.isEmpty then return .badRequest "the message is empty"
  let some r ← Interactive.loadResidentSession name | return .notFound
  match ← askDaemon (Json.mkObj [
      ("type", Json.str "resident_message"), ("name", Json.str name), ("text", Json.str text)]) with
  | .error why => return .conflict why
  | .ok reply =>
    if let .ok item := reply.getObjValAs? Nat "queued" then
      return .ok (Json.mkObj [("name", Json.str name), ("sessionId", Json.str r.id),
        ("queued", Json.bool true), ("inboxItem", ToJson.toJson item),
        ("why", Json.str ((reply.getObjValAs? String "why").toOption.getD ""))])
    let seq := (reply.getObjValAs? String "id" |>.toOption).bind (·.toNat?) |>.getD 0
    return .ok (Json.mkObj [("name", Json.str name), ("sessionId", Json.str r.id),
      ("queued", Json.bool false), ("seq", ToJson.toJson seq)])

/-- Pause, resume or reset a resident. -/
private def controlResident [Monad m] [MonadLogger m] [MonadInteractiveStore m]
    [MonadDaemonClient m] (name action : String) : m WriteResult := do
  if (← Interactive.loadResidentSession name).isNone then return .notFound
  match ← askDaemon (Json.mkObj [
      ("type", Json.str "resident_control"), ("name", Json.str name),
      ("action", Json.str action)]) with
  | .error why => return .conflict why
  | .ok _ => return .ok (Json.mkObj [("name", Json.str name), ("action", Json.str action)])

/-- Add or remove one of a resident's watches: the body is what its `watch` or `unwatch` tool
    takes (`feed`, `key`, `until`, `note`), and the answer carries the sentence the tool would have
    shown. Forwarded to the daemon, which checks a new watch against what the bot sees on its live
    feed connection — the API cannot add a watch the tool would refuse. -/
private def residentWatch [Monad m] [MonadClock m] [MonadLogger m] [MonadInteractiveStore m]
    [MonadDaemonClient m] (h : HostReads m) (name action body : String) : m WriteResult := do
  let args ← match Json.parse body with
    | .ok j@(.obj _) => pure j
    | _ => return .badRequest s!"the body must be a JSON object: the arguments of `{action}` \
(\"key\": \{\"stream\": …, \"topic\": …}, and optionally \"feed\", \"until\", \"note\")"
  if (← Interactive.loadResidentSession name).isNone then return .notFound
  -- The caller's own mistakes — no key, an unknown feed, an `until` that does not read — are a
  -- `400` here rather than the daemon's `409`: only what needs the live feed is left to it.
  let feeds := (← h.residentFeeds name).map (·.2.name)
  if let .error e := Resident.checkWatchArgs action args feeds (← Usage.nowEpoch) then
    return .badRequest e
  match ← askDaemon (Json.mkObj [
      ("type", Json.str "resident_watch"), ("name", Json.str name),
      ("action", Json.str action), ("args", args)]) with
  | .error why => return .conflict why
  | .ok reply =>
    let message := (reply.getObjValAs? String "id").toOption.getD ""
    return .ok (Json.mkObj [("name", Json.str name), ("action", Json.str action),
      ("message", Json.str message)])

/-- Schedule a wake-up for a resident: the body is what its `schedule` tool takes (`at` or `cron`,
    `prompt`, and optionally `tz`, `missed`). Written to the store here rather than forwarded to
    the daemon: nothing about a schedule needs a live connection, and the daemon's scheduler reads
    the store. `createdBy` says whose it is: `operator`, or `resident` for its own client. -/
private def residentSchedule [Monad m] [MonadExceptOf IO.Error m] [MonadClock m] [MonadConfig m]
    [MonadIdentityStore m] [MonadLogger m] [MonadInteractiveStore m] [MonadResidentStore m] [MonadTimeZones m]
    (configPath : Option System.FilePath) (name body createdBy : String) : m WriteResult := do
  let args ← match Json.parse body with
    | .ok j@(.obj _) => pure j
    | _ => return .badRequest "the body must be a JSON object: the arguments of `schedule` \
(\"at\" or \"cron\", \"prompt\", and optionally \"tz\", \"missed\")"
  if (← Interactive.loadResidentSession name).isNone then return .notFound
  let req ← match Resident.parseScheduleArgs args with
    | .ok r => pure r
    | .error e => return .badRequest e
  let (cfg, settings) ← residentSettingsFor configPath name
  let tz := (settings.map (·.timezone)).getD cfg.timezone
  -- No turn to inherit trust from here: the operator's schedule is trusted, the resident's own
  -- client's is not, since the turn it was made in may have carried an untrusted item.
  match ← Resident.addSchedule name req createdBy (Resident.scheduleLimits cfg tz)
      (trusted := createdBy == "operator") with
  | .error e => return .badRequest e
  | .ok sched =>
    return .created ((ToJson.toJson sched).setObjVal! "message"
      (Json.str (← Resident.describeNew sched)))

/-- Remove one of a resident's schedules, by id. Another resident's schedule of that id is not
    found: the id is looked up among `name`'s own. -/
private def residentUnschedule [Monad m] [MonadLogger m] [MonadInteractiveStore m]
    [MonadResidentStore m] (name idStr : String) : m WriteResult := do
  if (← Interactive.loadResidentSession name).isNone then return .notFound
  let some id := idStr.toNat? | return .notFound
  if ← Resident.removeSchedule name id then
    return .ok (Json.mkObj [("name", Json.str name), ("id", ToJson.toJson id),
      ("message", Json.str s!"Schedule {id} removed.")])
  return .notFound

/-- Mark schedule `id` of `name` trusted or untrusted: the body is `{"trusted": true|false}`. The
    operator's alone — a resident's own client is not let through to this route
    (`clientResidentRoute?`), since a resident that could mark its own wake-ups trusted would undo
    what `Resident.turnTrust` decided. -/
private def residentScheduleTrust [Monad m] [MonadLogger m] [MonadInteractiveStore m]
    [MonadResidentStore m] (name idStr body : String) : m WriteResult := do
  let trusted ← match Json.parse body >>= (·.getObjValAs? Bool "trusted") with
    | .ok t => pure t
    | .error _ => return .badRequest "the body must be a JSON object {\"trusted\": true|false}"
  if (← Interactive.loadResidentSession name).isNone then return .notFound
  let some id := idStr.toNat? | return .notFound
  unless ← Resident.setScheduleTrust name id trusted do return .notFound
  let word := if trusted then "trusted" else "untrusted"
  logLine s!"[resident {name}] the operator marked schedule {id} {word}"
  return .ok (Json.mkObj [("name", Json.str name), ("id", ToJson.toJson id),
    ("trusted", Json.bool trusted),
    ("message", Json.str s!"Schedule {id} is now delivered {word}.")])

/-- The daily budget a `PUT …/budget` asks for. Read off the value rather than with
    `getObjValAs? Float`, and bounded at both ends, for the reasons `startInteractive` gives about
    a session's. -/
private def parseDailyBudget (body : String) : Except String Float := do
  let v ← (Json.parse body >>= (·.getObjVal? "budgetPerDay")).mapError fun _ =>
    "the body must be a JSON object {\"budgetPerDay\": <USD>}"
  let n ← v.getNum?.mapError fun _ => "'budgetPerDay' must be a number of USD"
  let usd := n.toFloat
  if usd < 0.01 || usd > maxResidentBudgetUsd then
    throw s!"'budgetPerDay' must be at least 0.01 and at most {usdLabel maxResidentBudgetUsd} USD \
(to stop a resident, pause it)"
  return usd

/-- Set `name`'s daily budget, or with `none` go back to the configured one. The operator's alone: a
    resident's own client is not let through to this route (`clientResidentRoute?`), since a budget
    a resident could raise would bound nothing.

    Written to the store here, which every delivery reads. The daemon is only asked to do something
    when the resident is paused for a spent budget: whether the new one lifts that pause. A daemon
    that does not answer leaves the budget set and the resident paused, and the message says so. -/
private def residentBudget [Monad m] [MonadExceptOf IO.Error m] [MonadConfig m]
    [MonadIdentityStore m] [MonadLogger m] [MonadInteractiveStore m] [MonadResidentStore m]
    [MonadDaemonClient m] (configPath : Option System.FilePath) (name : String)
    (usd? : Option Float) : m WriteResult := do
  if (← Interactive.loadResidentSession name).isNone then return .notFound
  let (_, settings) ← residentSettingsFor configPath name
  let configured := settings.map (·.budgetPerDay)
  let said ← match usd?, configured with
    | some _, none => return .conflict s!"no identity configures {name} as a resident any more"
    | some usd, some _ => do
      Resident.setDailyBudget name usd
      pure s!"The daily budget of {name} is now ${usdLabel usd}."
    | none, _ => do
      let was ← Resident.clearDailyBudget name
      let figure := (configured.map fun c => s!", ${usdLabel c}").getD ""
      pure (if was then s!"The daily budget of {name} is the configured one again{figure}."
        else s!"The daily budget of {name} already was the configured one{figure}.")
  logLine s!"[resident {name}] by the operator: {said}"
  -- Looked at after the write: a turn that runs into its cap before it has paused the resident by
  -- now, and one that does later sees the new budget itself.
  let budgetPaused := (← Interactive.loadResidentSession name).any fun r =>
    r.status == .paused && (r.pausedReason.getD "").startsWith "budget:"
  let (resumed, after) ←
    if !budgetPaused then pure (false, "")
    else match ← askDaemon (Json.mkObj [
        ("type", Json.str "resident_budget_changed"), ("name", Json.str name)]) with
      | .error why => pure (false, s!" It is still paused for the spent one: {why}")
      | .ok reply =>
        if (reply.getObjValAs? String "id").toOption == some "resumed" then
          pure (true, " It is no longer paused.")
        else pure (false, " Today's spend is not below it, so the resident stays paused until the \
next budget day.")
  return .ok (Json.mkObj [("name", Json.str name),
    ("budgetPerDay", optNum (configured.map fun c => usd?.getD c)),
    ("configuredBudgetPerDay", optNum configured),
    ("resumed", Json.bool resumed), ("message", Json.str (said ++ after))])

/-- The number of tasks a day a `PUT …/max-tasks` asks for. 0 is let through, unlike in a policy: it
    is how an operator stops a resident from queueing until it is removed again. -/
private def parseMaxTasks (body : String) : Except String Nat := do
  let v ← (Json.parse body >>= (·.getObjVal? "maxTasksPerDay")).mapError fun _ =>
    "the body must be a JSON object {\"maxTasksPerDay\": <number>}"
  let bad := s!"'maxTasksPerDay' must be a whole number from 0 to {maxResidentTasksPerDay}"
  let n ← v.getNat?.mapError fun _ => bad
  if n > maxResidentTasksPerDay then throw bad
  return n

/-- Set how many tasks `name` may queue per budget day, or with `none` go back to its spawn policy's
    `max_tasks`. The operator's alone, as its budget is. Nothing is asked of the daemon: every
    `queue_task` call reads it (`Interactive.residentSpawn`).

    Refused for a resident that has no spawn policy, or does not queue under it: a number alone does
    not say what it may queue. -/
private def residentMaxTasks [Monad m] [MonadExceptOf IO.Error m] [MonadConfig m]
    [MonadIdentityStore m] [MonadLogger m] [MonadInteractiveStore m] [MonadResidentStore m]
    (h : HostReads m) (configPath : Option System.FilePath) (name : String) (max? : Option Nat) :
    m WriteResult := do
  if (← Interactive.loadResidentSession name).isNone then return .notFound
  let configured := (← residentSpawnPolicy h configPath name).map (·.maxTasks)
  let tasks (n : Nat) := s!"{n} task{if n == 1 then "" else "s"}"
  let said ← match max?, configured with
    | some _, none => return .conflict s!"{name} does not queue tasks under a spawn policy of its \
own: it has none, or it queues through an API client, whose queue_policy sets the limit"
    | some n, some _ => do
      Resident.setTaskLimit name n
      pure s!"{name} may now queue {tasks n} a day."
    | none, _ => do
      let was ← Resident.clearTaskLimit name
      let figure := (configured.map fun c => s!", {tasks c}").getD ""
      pure (if was then s!"The daily task limit of {name} is the configured one again{figure}."
        else s!"The daily task limit of {name} already was the configured one{figure}.")
  logLine s!"[resident {name}] by the operator: {said}"
  return .ok (Json.mkObj [("name", Json.str name),
    ("maxTasksPerDay", optNum (configured.map fun c => max?.getD c)),
    ("configuredMaxTasksPerDay", optNum configured),
    ("message", Json.str said)])

/-- Abandon the turn in flight. The session stays up; only the turn is over. -/
private def interruptInteractive [Monad m] [MonadExceptOf IO.Error m] [MonadLogger m]
    [MonadInteractiveStore m] [MonadDaemonClient m] (id : String) : m WriteResult := do
  if (← Interactive.loadSession id).isNone then return .notFound
  match ← askDaemon (Json.mkObj [
      ("type", Json.str "interactive_interrupt"), ("id", Json.str id)]) with
  | .error why => return .conflict why
  | .ok _      => return .ok (Json.mkObj [("id", Json.str id)])

/-- End a session and release everything it holds.

    A session the daemon is no longer holding but that is already terminal on disk is a `204`
    rather than a `409`: ending something that has ended is a request that no longer applies,
    not a request that failed. -/
private def endInteractive [Monad m] [MonadExceptOf IO.Error m] [MonadLogger m]
    [MonadInteractiveStore m] [MonadDaemonClient m] (id : String) : m WriteResult := do
  let some r ← Interactive.loadSession id | return .notFound
  if r.status.isTerminal then return .noContent
  match ← askDaemon (Json.mkObj [("type", Json.str "interactive_end"), ("id", Json.str id)]) with
  | .error why => return .conflict why
  | .ok _      => return .noContent

/-- Dispatch a non-`GET` `/api/v1/…` request that changes the queue, a session or a resident:
    every write but the listener and skill files, which `renderWrite` answers first. Generic in its
    monad, so `OrchestraTest.DashboardWrites` runs it against the fake stores and a fake daemon
    (`docs/effects.md` §5.14). `none` for a path this method does not serve, which
    the caller turns into a `405`. The server's lock around a client's count and queueing is
    `underLock`; a resident's feeds come from `h`. -/
def renderStoreWrite [Monad m] [MonadExceptOf IO.Error m] [MonadClock m] [MonadConfig m]
    [MonadIdentityStore m] [MonadIdGen m] [MonadLogger m] [MonadQueueRead m] [MonadTaskStore m] [MonadInteractiveStore m]
    [MonadResidentStore m] [MonadTimeZones m] [MonadDaemonClient m] (h : HostReads m)
    (underLock : m WriteResult → m WriteResult) (configPath : Option System.FilePath)
    (principal : Principal) (method : Method) (kind : String) (body : String) :
    m (Option WriteResult) := do
  let some segs := kindSegments kind | return some .notFound
  match segs, method with
  -- Not a resource: an action on one running entry, which is why it is a `POST` to a verb
  -- under it rather than a `PUT` to a thing. The entry is named by the path; the body carries at
  -- most a `reason`, recorded in the entry's history beside who cancelled it (`cancelReason`).
  | ["queue", id, "cancel"],        .post   =>
    match principal with
    | .client c => return some (← cancelForClient c id body)
    | .operator =>
      let reason ← match cancelReason body with
        | .error e => return some (.badRequest e)
        | .ok r    => pure r
      let why := match reason with
        | some r => s!"cancelled by the operator: {r}"
        | none   => "cancelled by the operator, over the API"
      return some (← cancelEntry id { actor := "operator", reason := some why })
  -- An API client's route alone: the operator queues over the socket, from a shell, and a
  -- request made with the password would have no policy to be held to (`Orchestra.ApiClient`).
  | ["queue"],                      .post   =>
    match principal with
    | .client c => return some (← queueForClient underLock configPath c body)
    | .operator =>
      return some (.forbidden "POST /api/v1/queue is for API clients, each held to the policy in \
its client file; queue as the operator with `orchestra queue add`")
  -- The interactive routes. None of them writes a file; each forwards to the daemon, which is
  -- the only process that can hold a live session. `POST /interactive` is the one route in this
  -- API that starts an agent — see the module docs.
  | ["interactive"],                .post   => return some (← startInteractive body)
  | ["interactive", id],            .delete => return some (← endInteractive id)
  | ["interactive", id, "messages"], .post  => return some (← sendInteractive id body)
  | ["interactive", id, "interrupt"], .post => return some (← interruptInteractive id)
  -- A resident, by name: a person's message through its inbox, and the three things an operator
  -- does to one. None of them ends it — a resident's session does not end.
  | ["residents", name, "messages"], .post  => return some (← sendResident name body)
  | ["residents", name, "pause"], .post     => return some (← controlResident name "pause")
  | ["residents", name, "resume"], .post    => return some (← controlResident name "resume")
  | ["residents", name, "reset"], .post     => return some (← controlResident name "reset")
  -- A resident's watches, for the resident itself through its API client (`clientResidentRoute?`)
  -- as much as for the operator: what its `watch` and `unwatch` tools do, over HTTP.
  | ["residents", name, "watches"], .post   => return some (← residentWatch h name "watch" body)
  | ["residents", name, "unwatch"], .post   => return some (← residentWatch h name "unwatch" body)
  -- Its scheduled wake-ups, for the operator and for its own client alike (§16).
  | ["residents", name, "schedules"], .post =>
    let createdBy := match principal with | .operator => "operator" | .client _ => "resident"
    return some (← residentSchedule configPath name body createdBy)
  | ["residents", name, "schedules", id], .delete => return some (← residentUnschedule name id)
  -- Re-marking a schedule's trust is the operator's alone (`residentScheduleTrust`).
  | ["residents", name, "schedules", id, "trust"], .put =>
    match principal with
    | .operator => return some (← residentScheduleTrust name id body)
    | .client _ => return some (.forbidden "only the operator re-marks a schedule's trust")
  -- Its daily budget, in place of the configured one, or back to that: the operator's alone.
  | ["residents", name, "budget"], .put =>
    match principal with
    | .client _ => return some (.forbidden "only the operator sets a resident's budget")
    | .operator =>
      match parseDailyBudget body with
      | .error e => return some (.badRequest e)
      | .ok usd  => return some (← residentBudget configPath name (some usd))
  | ["residents", name, "budget"], .delete =>
    match principal with
    | .client _ => return some (.forbidden "only the operator sets a resident's budget")
    | .operator => return some (← residentBudget configPath name none)
  -- How many tasks it may queue a day, likewise.
  | ["residents", name, "max-tasks"], .put =>
    match principal with
    | .client _ => return some (.forbidden "only the operator sets how many tasks a resident may queue")
    | .operator =>
      match parseMaxTasks body with
      | .error e => return some (.badRequest e)
      | .ok n    => return some (← residentMaxTasks h configPath name (some n))
  | ["residents", name, "max-tasks"], .delete =>
    match principal with
    | .client _ => return some (.forbidden "only the operator sets how many tasks a resident may queue")
    | .operator => return some (← residentMaxTasks h configPath name none)
  | _, _ => return none

/-- The lock `queueForClient` counts and queues under. -/
private initialize clientQueueLock : Std.BaseMutex ← Std.BaseMutex.new

/-- `act` under `clientQueueLock`. -/
private def underClientQueueLock (act : IO WriteResult) : IO WriteResult := do
  clientQueueLock.lock
  try act
  finally clientQueueLock.unlock

/-- Dispatch a non-`GET` `/api/v1/…` request.

    Mirrors `renderApi`'s shape: the listener and skill files here, in `IO`, and every other
    write through `renderStoreWrite`, so that the set of writes the server performs can be read in
    two adjacent places and cross-checked against `docs/openapi.json`. A path that exists but not
    for this method answers `405`, which is reported by the `none` case the caller turns into
    one — telling a client that `PATCH /api/v1/skills/x` is the wrong verb is more useful than
    telling it the skill does not exist. -/
private def renderWrite (configPath : Option System.FilePath) (principal : Principal)
    (method : Method) (kind : String) (body : String) : IO (Option WriteResult) := do
  -- The name comes from the body for a `POST`, so a body that does not carry one is a `400`
  -- about the body rather than a route that failed to match.
  let create (what : String) (write : String → String → Bool → IO WriteResult) :
      IO WriteResult := do
    match nameFromBody what body with
    | .error e => return .badRequest e
    | .ok name => write name body true
  let some segs := kindSegments kind | return some .notFound
  match segs, method with
  -- A listener has no name of its own to be created by: its file names it. Answered as a
  -- sentence rather than as a `405`, because such a request is one `PUT` away from working and a
  -- bare "method not allowed" would not say so.
  | ["listeners"],                  .post   =>
    return some (.badRequest "a listener is named by its file, not by its body; create one with \
PUT /api/v1/listeners/{name}")
  | ["listeners", name],            .put    => return some (← writeListener name body)
  | ["listeners", name],            .delete => return some (← deleteListener name)
  | ["listeners", name, "enabled"], .put    => return some (← setListenerEnabled name body)
  | ["skills"],                     .post   => return some (← create "skill" writeSkill)
  | ["skills", name],               .put    => return some (← writeSkill name body false)
  | ["skills", name],               .delete => return some (← deleteSkill name)
  | _, _ =>
    renderStoreWrite (hostReads configPath) underClientQueueLock configPath principal method kind body

/-! ## Server configuration and session state -/

/-- How a `serve` invocation is configured. -/
structure ServeConfig where
  /-- The shared secret: the password browsers log in with, and the bearer token scripts
      send. -/
  password : String
  /-- Port to bind; `0` auto-assigns. -/
  port : UInt16 := 8080
  /-- Address to bind. Loopback by default — the API is unencrypted, so anything wider is a
      deliberate choice (a container publishing a port, a reverse proxy terminating TLS). -/
  host : String := "127.0.0.1"
  /-- The built front-end (`web/dist`) to serve alongside the API, so one origin answers
      both. When absent no HTML is served and only the JSON API answers. -/
  siteDir : Option System.FilePath := none
  /-- `config.json` to read authentication sources from; `none` uses the XDG default. -/
  configPath : Option System.FilePath := none
  /-- How long a session cookie stays valid, in seconds. -/
  sessionTtlSeconds : Nat := 43200
  /-- Add `Secure` to the session cookie. On by default: browsers store a `Secure` cookie over
      HTTPS and on `http://localhost`, which covers a TLS-terminating proxy in front and the
      default loopback deployment. `--insecure-cookie` turns it off, for plain HTTP on any other
      address during local development. -/
  secureCookie : Bool := true
  /-- The reverse proxies whose `X-Forwarded-For` and `X-Forwarded-Proto` are believed
      (`--trusted-proxy`): addresses, or IPv4 networks as `a.b.c.d/n` (`Oidc.proxyEntryMatches`).
      Empty — the default — believes no one, and the connection's peer is the client. -/
  trustedProxies : List String := []
  /-- An OpenID Connect provider browsers may log in through (`Orchestra.Oidc`), in addition to
      the password. `none` — the default — leaves the password the only way in. -/
  oidc : Option Oidc.Config := none
  /-- Whether browsers may log in with the password at `POST /api/login`. Off
      (`--no-password-login`, `$ORCHESTRA_DASHBOARD_PASSWORD_LOGIN=false`) leaves the provider the
      only way a browser signs in; the password stays the bearer token scripts and the `orchestra`
      CLI send, so `Authorization: Bearer <password>` is unaffected. Off is only accepted with a
      provider configured (`checkPasswordLogin`). -/
  passwordLogin : Bool := true
  /-- The API client a bearer token belongs to, if any: by default `ApiClient.authenticate`, over
      the process's own client files and `secrets.json`. A test serves clients it made up. -/
  clientFor : String → IO (Option ApiClient.ApiClient) := ApiClient.authenticate

/-- The environment variable that switches the password login off, beside `--no-password-login`. -/
def passwordLoginEnvVar : String := "ORCHESTRA_DASHBOARD_PASSWORD_LOGIN"

/-- Whether the password login is on, from `--no-password-login` and
    `$ORCHESTRA_DASHBOARD_PASSWORD_LOGIN`. The flag wins; an unset or blank variable leaves the
    default, on. Anything but a recognisable boolean is an error rather than a guess: a typo in a
    setting that exists to lock a door should not leave it open. -/
def resolvePasswordLogin (noPasswordLogin : Bool) (env : Option String) : Except String Bool :=
  if noPasswordLogin then .ok false else
  match env.map (·.trimAscii.toString.toLower) with
  | none | some "" => .ok true
  | some "true" | some "1" | some "yes" | some "on" => .ok true
  | some "false" | some "0" | some "no" | some "off" => .ok false
  | some v => .error s!"${passwordLoginEnvVar} must be true or false, got '{v}'"

/-- Refuse a configuration in which no browser could log in: the password login switched off with
    no provider to log in through instead. -/
def checkPasswordLogin (passwordLogin : Bool) (oidc : Option Oidc.Config) : Except String Unit :=
  if !passwordLogin && oidc.isNone then
    .error s!"the password login is switched off (--no-password-login / ${passwordLoginEnvVar}=false), \
but no OpenID Connect provider is configured (--oidc-issuer / ${Oidc.envIssuer}), so no browser \
could log in. Configure a provider, or leave the password login on."
  else .ok ()

/-- The password-login decision `orchestrad` makes at start-up, before it binds a port: the flag and
    the variable read by `resolvePasswordLogin`, then refused by `checkPasswordLogin` if no browser
    could log in. An error here means the server does not start. -/
def startupPasswordLogin (noPasswordLogin : Bool) (env : Option String)
    (oidc : Option Oidc.Config) : Except String Bool := do
  let passwordLogin ← resolvePasswordLogin noPasswordLogin env
  checkPasswordLogin passwordLogin oidc
  return passwordLogin

/-- Live server state: the config plus the set of issued sessions.

    An in-memory store, so a restart logs everyone out. That is the honest behaviour for a
    process whose password can be regenerated on the same restart, and it means a stolen
    cookie cannot outlive the process it was issued by. -/
private structure ServeState where
  cfg : ServeConfig
  /-- Session id paired with its expiry, as an epoch second. A handful of browser tabs at
      most, so a linear scan is cheaper than a hash map and prunes in the same pass. -/
  sessions : IO.Ref (Array (String × Int))
  /-- The provider's runtime state — its discovery document and the logins in flight — when one
      is configured. -/
  oidc : Option Oidc.Runtime := none
  /-- Failed password attempts per client address in the current window (`Oidc.rateLimitAllow`),
      through the login form or as an `Authorization: Bearer` token: an address that has used up
      its window is refused until it closes. -/
  loginFailures : IO.Ref (Array Oidc.RateWindow)
  /-- Whether the warning about an `X-Forwarded-For` header from a peer that is not a trusted
      proxy has been logged; it is logged once per server. -/
  forwardedWarned : IO.Ref Bool

def sessionCookieName : String := "orchestra_session"

private def issueSession (st : ServeState) : IO String := do
  let id ← randomHex 32
  let now ← Usage.nowEpoch
  st.sessions.modify fun ss =>
    (ss.filter (fun (_, exp) => exp > now)).push (id, now + st.cfg.sessionTtlSeconds)
  return id

private def sessionValid (st : ServeState) (id : String) : IO Bool := do
  let now ← Usage.nowEpoch
  let ss ← st.sessions.get
  return ss.any fun (sid, exp) => exp > now && constantTimeEq sid id

private def revokeSession (st : ServeState) (id : String) : IO Unit := do
  st.sessions.modify (·.filter fun (sid, _) => !constantTimeEq sid id)

/-- The session id the request carries, if any. -/
private def requestSession (req : Request Body.Stream) : Option String :=
  (reqHeader req "cookie").bind (cookieValue · sessionCookieName)

/-- Count a failed password attempt by `key` at `now`, and say whether it was still within the
    address's limit. Checked and counted in one step, so concurrent attempts cannot all pass the
    check before any of them is counted. -/
private def countLoginFailure (st : ServeState) (key : String) (now : Int) : IO Bool :=
  st.loginFailures.modifyGet (Oidc.rateLimitAllow · key now)

/-- Whether `key` has used up its window of failed attempts at `now`. -/
private def loginLimited (st : ServeState) (key : String) (now : Int) : IO Bool := do
  return Oidc.rateLimitExhausted (← st.loginFailures.get) key now

/-- What `authenticate` found. -/
private inductive AuthOutcome where
  /-- The principal, or `none` for a request without a valid credential. -/
  | found (p : Option Principal)
  /-- The request's address has used up its failed attempts; answered `429`. -/
  | limited

/-- Who a request is from: the operator, for a valid session cookie or the shared secret as a
    bearer token; an API client, for a bearer token one of them holds; or nobody. Every
    comparison is constant-time.

    A bearer token that matches nothing counts as a failed attempt of the request's address
    (`key`), as a wrong password on the login form does: it is a guess at the operator password.
    The operator password is refused while the address is over its limit, so guessing on past
    the limit tells nothing. An API client's token is neither counted nor refused: behind a
    reverse proxy that is not a trusted proxy, or on one host, every request shares one address,
    and wrong tokens from anywhere must not lock out the clients that hold a correct one. -/
private def authenticate (st : ServeState) (req : Request Body.Stream) (key : String) :
    IO AuthOutcome := do
  if let some auth := reqHeader req "authorization" then
    if auth.startsWith "Bearer " then
      let token := (auth.drop "Bearer ".length).trimAscii.toString
      let now ← Usage.nowEpoch
      if constantTimeEq token st.cfg.password then
        return if ← loginLimited st key now then .limited else .found (some .operator)
      if let some c ← st.cfg.clientFor token then return .found (some (.client c))
      unless ← countLoginFailure st key now do return .limited
  if let some sid := requestSession req then
    if ← sessionValid st sid then return .found (some .operator)
  return .found none

private def cookieHeader (st : ServeState) (value : String) (maxAge : Nat) : String :=
  let attrs := s!"{sessionCookieName}={value}; HttpOnly; SameSite=Strict; Path=/; \
Max-Age={maxAge}"
  if st.cfg.secureCookie then attrs ++ "; Secure" else attrs

/-! ## Authentication endpoints -/

/-- Cap on a login body. One JSON object with one field, so anything larger is a mistake or
    an attempt to sit on memory; `Std.Http.Config` bounds everything else about a request. -/
private def maxLoginBytes : UInt64 := 8192

private def tooManyLoginsResp : Async (Response Body.Any) :=
  errorResp "too many failed logins from this address; wait a minute and try again"
    .tooManyRequests

private def loginHandler (st : ServeState) (key : String) (body : String) :
    Async (Response Body.Any) := do
  -- Refused before the body is looked at, so that the answer is the same whatever was sent: a
  -- correct password learns nothing here that a wrong one does not.
  unless st.cfg.passwordLogin do
    return ← errorResp "password login is switched off on this server; log in through the \
OpenID Connect provider (GET /api/oidc/login)" .forbidden
  let now ← Usage.nowEpoch
  let supplied := match Json.parse body with
    | .ok j    => (j.getObjValAs? String "password").toOption
    | .error _ => none
  match supplied with
  | none => errorResp "expected a JSON body of the form {\"password\": \"…\"}" .badRequest
  | some p =>
    -- Compared first, then counted and checked in one step (`countLoginFailure`): once an address
    -- is over its limit, the right password is refused as a wrong one is, so guessing on past it
    -- tells nothing.
    unless constantTimeEq p st.cfg.password do
      unless ← countLoginFailure st key now do return ← tooManyLoginsResp
      return ← errorResp "invalid password" .unauthorized
    if ← loginLimited st key now then return ← tooManyLoginsResp
    let sid ← issueSession st
    jsonResp (Json.mkObj [("authenticated", Json.bool true)])
      (setCookie := cookieHeader st sid st.cfg.sessionTtlSeconds)

private def logoutHandler (st : ServeState) (req : Request Body.Stream)
    : Async (Response Body.Any) := do
  if let some sid := requestSession req then revokeSession st sid
  jsonResp (Json.mkObj [("authenticated", Json.bool false)])
    (setCookie := cookieHeader st "" 0)

/-- Whether the caller is already authenticated. Deliberately reachable without credentials:
    it is what the front-end asks on load to decide between the login screen and the app, and
    it discloses nothing but a boolean the caller could learn by trying any other endpoint. -/
private def sessionHandler (st : ServeState) (principal : Option Principal)
    : Async (Response Body.Any) := do
  -- The operator's question: the front-end asks it, and an API client's token opens nothing the
  -- front-end could show.
  let isOperator := match principal with
    | some .operator => true
    | _              => false
  -- Whether there is a provider to offer, and what to call it. Answered here rather than by a
  -- route of its own because it is the same question the login screen is already asking — what
  -- do I show — and it is no more secret than the button that would display it.
  let oidc := match st.oidc with
    | some rt => Json.mkObj [("name", Json.str rt.cfg.displayName),
                             ("loginUrl", Json.str "/api/oidc/login")]
    | none    => Json.null
  -- Whether to show the password form: the login screen hides it when the server would refuse it.
  jsonResp (Json.mkObj [("authenticated", Json.bool isOperator), ("oidc", oidc),
    ("passwordLogin", Json.bool st.cfg.passwordLogin)])

/-! ### OpenID Connect

The flow itself, and why the ID token is trusted without its signature being checked, is
`Orchestra.Oidc`; how its cookies travel is *Logging in through a provider* in the module docs. -/

def oidcFlowCookieName : String := "orchestra_oidc"

/-- The `SameSite=Lax` cookie that binds a callback to the browser that started the flow. Never
    the session: it authenticates nothing. -/
private def flowCookieHeader (st : ServeState) (value : String) (maxAge : Nat) : String :=
  let attrs := s!"{oidcFlowCookieName}={value}; HttpOnly; SameSite=Lax; Path=/api/oidc/; \
Max-Age={maxAge}"
  if st.cfg.secureCookie then attrs ++ "; Secure" else attrs

/-- A `303 See Other`, optionally setting cookies. `no-store`, because each of these carries a
    one-time value — a `state` going out, a session cookie coming back — that a cache must never
    hand to anyone else. -/
private def redirectResp (location : String) (cookies : List String := [])
    : Async (Response Body.Any) := do
  let some b := (secured (Response.withStatus .seeOther)).header? "Location" location
    | errorResp "the redirect target is not a valid header value" .internalServerError
  let b := b.header! "Cache-Control" "no-store"
  let b := cookies.foldl (fun b c => b.header! "Set-Cookie" c) b
  return ← b.fromBytes ByteArray.empty

/-- The connection's peer address, without the port. -/
private def peerAddress (req : Request Body.Stream) : Option String :=
  (req.extensions.get Std.Http.Server.RemoteAddr).map fun r => match r.addr with
    | .v4 a => toString a.addr
    | .v6 a => toString a.addr

/-- The address a request is counted under (`Oidc.clientKey`). An `X-Forwarded-For` header from
    a peer that is not a trusted proxy is ignored; the first one is logged, since behind a
    reverse proxy that is not named with `--trusted-proxy` every client is counted under the
    proxy's address. -/
private def requestClientKey (st : ServeState) (req : Request Body.Stream) : IO String := do
  let peer := peerAddress req
  let forwarded := reqHeader req "x-forwarded-for"
  if forwarded.isSome then
    let p := peer.getD "unknown"
    unless st.cfg.trustedProxies.any (Oidc.proxyEntryMatches · p) do
      unless ← st.forwardedWarned.swap true do
        IO.eprintln s!"dashboard: a request from {Utils.escapeForLog p} carries X-Forwarded-For, \
but {Utils.escapeForLog p} is not a trusted proxy; the header is ignored. Behind a reverse proxy, \
name it with --trusted-proxy, or every client shares its address for the login limit"
  return Oidc.clientKey peer forwarded st.cfg.trustedProxies

/-- `GET /api/oidc/login`: start a flow and send the browser to the provider.

    The address is counted before anything else is done, so a request over the limit costs
    neither a discovery fetch nor a place in the pending store (*Starting a login, under load* in
    `Orchestra.Oidc`). -/
private def oidcLoginHandler (st : ServeState) (req : Request Body.Stream)
    : Async (Response Body.Any) := do
  let some rt := st.oidc | return ← notFoundJsonResp
  let now ← Usage.nowEpoch
  let key ← requestClientKey st req
  -- Not logged: a flood would otherwise write one line per request.
  unless ← rt.allowStart key now do return ← redirectResp "/?oidc_error=busy"
  let prov ← (try
      pure (some (← rt.getProvider now))
    catch e => do
      IO.eprintln s!"dashboard: OIDC login: {e}"
      pure none)
  let some prov := prov | return ← redirectResp "/?oidc_error=unavailable"
  let p ← Oidc.newPending now
  rt.pending.modify (Oidc.addPending · p now)
  redirectResp (Oidc.authorizationUrl rt.cfg prov p)
    [flowCookieHeader st p.state Oidc.pendingTtlSeconds]

/-- `GET /api/oidc/callback`: finish a flow and, for someone on the allowlist, issue the session.

    The flow is taken out of the store before anything else is looked at, so whatever happens
    below — success, a refusal, an error at the provider — its `state` is spent. -/
private def oidcCallbackHandler (st : ServeState) (req : Request Body.Stream) (q : Query)
    : Async (Response Body.Any) := do
  let some rt := st.oidc | return ← notFoundJsonResp
  let now ← Usage.nowEpoch
  let clearFlow := flowCookieHeader st "" 0
  let fail (reason : String) : Async (Response Body.Any) :=
    redirectResp s!"/?oidc_error={reason}" [clearFlow]
  let some state := q.get "state" | return ← fail "expired"
  let pending ← rt.pending.modifyGet (Oidc.takePending · state now)
  let some p := pending | return ← fail "expired"
  let cookieState := (reqHeader req "cookie").bind (cookieValue · oidcFlowCookieName)
  unless cookieState.any (constantTimeEq · state) do
    IO.eprintln "dashboard: OIDC callback refused: it did not come from the browser that \
started the login"
    return ← fail "expired"
  -- The provider declined: the person cancelled, or it refused them itself.
  if let some err := q.get "error" then
    IO.eprintln s!"dashboard: OIDC provider answered '{Utils.escapeForLog err}'"
    return ← fail "denied"
  let some code := q.get "code" | return ← fail "failed"
  let outcome ← (try
      let prov ← rt.getProvider now
      Except.ok <$> Oidc.redeem rt.cfg prov p code now
    catch e => pure (Except.error (toString e)))
  match outcome with
  | .error e =>
    IO.eprintln s!"dashboard: OIDC login failed: {Utils.escapeForLog e}"
    fail "failed"
  | .ok id =>
    unless rt.cfg.allow.admits id do
      IO.eprintln s!"dashboard: OIDC login refused, not on the allowlist: \
{Utils.escapeForLog id.describe}"
      return ← fail "forbidden"
    IO.println s!"dashboard: OIDC login: {Utils.escapeForLog id.describe}"
    let sid ← issueSession st
    redirectResp "/" [cookieHeader st sid st.cfg.sessionTtlSeconds, clearFlow]

/-! ## Static single-page-app serving -/

private def contentTypeOf (name : String) : String :=
  if      name.endsWith ".html" then "text/html; charset=utf-8"
  else if name.endsWith ".css"  then "text/css; charset=utf-8"
  else if name.endsWith ".js"   then "text/javascript; charset=utf-8"
  else if name.endsWith ".json" then "application/json; charset=utf-8"
  else if name.endsWith ".svg"  then "image/svg+xml"
  else if name.endsWith ".png"  then "image/png"
  else if name.endsWith ".ico"  then "image/x-icon"
  else if name.endsWith ".woff2" then "font/woff2"
  else "application/octet-stream"

/-- The file a request path names under `root`, or `none` if it escapes.

    Segments are rebuilt onto `root` one at a time and `.`/`..` are rejected outright rather
    than normalised, so no request can address a file outside the site directory. Nothing is
    percent-decoded, which is what keeps `%2e%2e` an ordinary (and absent) filename rather
    than a second spelling of `..`.

    Not `private`: `OrchestraTest.Dashboard` covers the traversal cases directly, which is the
    part of static serving worth testing and the part that must not silently regress. -/
def staticCandidate (root : System.FilePath) (path : String) : Option System.FilePath :=
  let segs := (path.splitOn "/").filter (!·.isEmpty)
  if segs.any (fun s => s == "." || s == ".." || s.contains '\\') then none
  else some (segs.foldl (fun (p : System.FilePath) (s : String) => p / s) root)

/-- Whether a path should fall back to `index.html` when it names no file.

    Client-side routing means `/tasks/abc123` is a valid app URL with no file behind it, so a
    reload of that URL has to be answered with the app shell. Paths whose last segment looks
    like a filename — anything with an extension — are excluded, so a missing
    `/assets/main.js` still 404s instead of returning HTML that the browser would then fail
    to parse as a script. -/
def wantsAppShell (path : String) : Bool :=
  match (path.splitOn "/").filter (!·.isEmpty) |>.getLast? with
  | none      => true
  | some last => !last.contains '.'

/-- Resolve a request path to a file under `root`: the file itself, that directory's
    `index.html`, or the app shell for a client-side route. -/
private def resolveStatic (root : System.FilePath) (path : String)
    : IO (Option System.FilePath) := do
  let shell := root / "index.html"
  let fallback : IO (Option System.FilePath) := do
    if wantsAppShell path && (← shell.pathExists) then return some shell else return none
  let some file := staticCandidate root path | return none
  if ← file.isDir then
    let index := file / "index.html"
    if ← index.pathExists then return some index else return ← fallback
  if ← file.pathExists then return some file else return ← fallback

/-- Serve one file from the site directory.

    Sent as raw bytes with an explicit `Content-Type` rather than through one of the text
    helpers: the bundle is text today, but a font or an image emitted by Vite must not become
    a decoding error.

    Vite fingerprints everything under `assets/`, so those are immutable and cached for a
    year; `index.html` names them and must never be cached, or a reload after a rebuild pairs
    a new shell with stale chunks. -/
private def serveStatic (root : System.FilePath) (path : String)
    : Async (Response Body.Any) := do
  let some file ← resolveStatic root path
    | return ← (secured Response.notFound).text "not found\n"
  let bytes ← IO.FS.withFile file .read fun h => h.readBinToEnd
  let cache :=
    if path.startsWith "/assets/" then "public, max-age=31536000, immutable" else "no-cache"
  return ← (secured Response.ok)
    |>.header! "Content-Type" (contentTypeOf file.toString)
    |>.header! "Cache-Control" cache
    |>.fromBytes bytes

/-! ## Route dispatch -/

/-- Answer a `/api/<kind>` read.

    A builder that throws must still produce a response. `auth` reads `config.json`, so an unparseable config is an
    ordinary runtime condition here, and a 500 carrying the reason beats a dropped
    connection. -/
private def apiResponse (st : ServeState) (kind : String) (q : Query)
    (client : Option ApiClient.ApiClient) : Async (Response Body.Any) := do
  match ← (try
      Except.ok <$> renderApi st.cfg.configPath kind q client
    catch e => pure (Except.error (toString e))) with
  | .ok (.ok j)          => jsonResp j
  | .ok .notFound        => notFoundJsonResp
  | .ok (.badRequest e)  => errorResp e .badRequest
  | .error e             => errorResp e .internalServerError

/-- Cap on a write body.

    Generous next to the reads, because one of these resources is prose: a skill is a Markdown
    document, written to be read by a model
    rather than to fit in a field. A quarter of a megabyte is far more than any of them, and far
    less than a client could use to sit on the server's memory. -/
private def maxWriteBytes : UInt64 := 262144

/-- Whether a `Content-Type` header value declares JSON.

    The second CSRF lock (see the module docs): an HTML form can only send
    `application/x-www-form-urlencoded`, `multipart/form-data` or `text/plain`, so requiring JSON
    puts every write out of a form's reach whatever the browser does about `SameSite`.

    Parameters after the `;` are ignored — `application/json; charset=utf-8` is JSON — and the
    `+json` structured suffix is accepted, since a client that labels its body
    `application/merge-patch+json` is not the one this is defending against.

    Not `private`: this is a security decision about a string, which is exactly the kind of thing
    `OrchestraTest.Dashboard` pins directly. -/
def isJsonContentType : Option String → Bool
  | none   => false
  | some raw =>
    let ty := ((raw.splitOn ";").headD "").trimAscii.toString.toLower
    ty == "application/json" || (ty.startsWith "application/" && ty.endsWith "+json")

private def jsonContentType (req : Request Body.Stream) : Bool :=
  isJsonContentType (reqHeader req "content-type")

/-- Answer a `/api/v1/<kind>` write, or `none` when the path is a route this method does not
    serve — which the caller turns into a `405`.

    A `204` carries no body by definition, which is why it is built here rather than through
    `jsonResp`: an empty JSON document would be a body, and a client that reads one where the
    status promised none has been given something to misparse. -/
private def writeResponse (st : ServeState) (principal : Principal) (kind : String)
    (method : Method) (body : String) : Async (Option (Response Body.Any)) := do
  -- A writer that throws must still produce a response, for the same reason a reader must: the
  -- store is a filesystem, and a full disk or a permission change is an ordinary runtime
  -- condition rather than a bug in the route.
  match ← (try
      Except.ok <$> renderWrite st.cfg.configPath principal method kind body
    catch e => pure (Except.error (toString e))) with
  | .error e            => return some (← errorResp e .internalServerError)
  | .ok none            => return none
  | .ok (some .noContent) =>
    return some (← (secured (Response.withStatus .noContent))
      |>.header! "Cache-Control" "no-store" |>.fromBytes ByteArray.empty)
  | .ok (some (.created j))    => return some (← jsonResp j .created)
  | .ok (some (.ok j))         => return some (← jsonResp j .ok)
  | .ok (some .notFound)       => return some (← notFoundJsonResp)
  | .ok (some (.badRequest e)) => return some (← errorResp e .badRequest)
  | .ok (some (.conflict e))   => return some (← errorResp e .conflict)
  | .ok (some (.forbidden e))  => return some (← errorResp e .forbidden)
  | .ok (some (.tooManyRequests e)) => return some (← errorResp e .tooManyRequests)

/-! ## SSE streaming -/

/-- Encode a payload as a single SSE `message` event. -/
private def sseFrame (payload : String) : String :=
  let lines := payload.splitOn "\n"
  (lines.map (fun l => "data: " ++ l) |> String.intercalate "\n") ++ "\n\n"

/-- Refresh interval for SSE pushes, in milliseconds. -/
private def sseIntervalMs : Nat := 2000

/-- How often a waiting stream writes an SSE comment (`:`), in milliseconds.

    Not for the client, which ignores comments, and not only for proxies: for the server. When a
    client goes away, `Std.Http`'s connection loop finds the socket at end of input and polls it
    again at once, and again, until the next write to the response fails — a core's worth of
    spinning for every stream a browser closes. Every page change closes one, and a stream that
    wrote only when its payload changed or on an eight-second keep-alive spun for up to ten
    seconds each time. Writing three bytes every fifth of a second bounds that to well under one, and
    the write that fails is also what ends the stream's loop.

    It is also the keep-alive: `lingeringTimeout` closes a connection ten seconds after the last
    byte moves in either direction (see `transcriptKeepAliveTicks`), and this moves one well
    inside that. -/
private def pulseMs : Nat := 200

/-- Wait `ms` milliseconds, writing an SSE comment into `out` every `pulseMs` (`pulseMs`). Throws,
    like any write, once the client has gone, which is what ends the stream. -/
private def pause (out : Body.Stream) (ms : Nat) : Async Unit := do
  let mut left := ms
  while left > 0 do
    let slice := min left pulseMs
    Std.Async.sleep (Std.Time.Millisecond.Offset.ofNat slice)
    out.send (Chunk.ofByteArray ":\n\n".toUTF8)
    left := left - slice

/-- Push `kind` into `out` until the client goes away.

    Only *changed* payloads are sent. An idle orchestra re-renders to a byte-identical
    document, and a dashboard left open on a second monitor should cost the network nothing
    while that is true — the client would discard the frame anyway.

    A disconnected client surfaces as a throw from `send` once the connection is torn down,
    which ends the generator and closes the stream. -/
private partial def sseLoop (st : ServeState) (out : Body.Stream) (kind : String) (q : Query)
    (client : Option ApiClient.ApiClient) (lastSent : String) : Async Unit := do
  -- A builder that throws (config momentarily unreadable) skips this tick
  -- rather than closing the stream: the client keeps the last good frame on screen and picks
  -- the next one up when the condition clears. Closing would instead blank the page and set
  -- `EventSource` reconnecting every few seconds for as long as the outage lasts.
  let outcome ← try
      Except.ok <$> renderApi st.cfg.configPath kind q client
    catch e => pure (Except.error (toString e))
  match outcome with
  -- The resource is gone or the parameters are wrong; neither improves by waiting, so the
  -- stream ends. The status was already sent, so the client learns by the stream closing.
  | .ok .notFound | .ok (.badRequest _) => return
  | .error _ =>
    pause out sseIntervalMs
    sseLoop st out kind q client lastSent
  | .ok (.ok j) =>
    let payload := Json.compress j
    if payload != lastSent then
      out.send (Chunk.ofByteArray (sseFrame payload).toUTF8)
    pause out sseIntervalMs
    sseLoop st out kind q client payload

/-! ### How many streams a client holds

Every stream is a loop that reads the store every second or two for as long as it is open, and
an API client is a program: one that opens a stream per entry it queued, or reconnects without
closing, would otherwise hold as many as it liked. -/

/-- How many streams one API client may hold open at once. The operator's are not counted. -/
def maxStreamsPerClient : Nat := 8

private initialize openStreams : IO.Ref (Std.HashMap String Nat) ← IO.mkRef {}

/-- Take one of client `name`'s stream slots: `false` when it holds them all. -/
def takeStreamSlot (name : String) : IO Bool :=
  openStreams.modifyGet fun m =>
    let n := m.getD name 0
    if n ≥ maxStreamsPerClient then (false, m) else (true, m.insert name (n + 1))

/-- Give one of client `name`'s stream slots back. -/
def releaseStreamSlot (name : String) : IO Unit :=
  openStreams.modify fun m =>
    match m.get? name with
    | some n => if n ≤ 1 then m.erase name else m.insert name (n - 1)
    | none => m

/-- A `200` event stream running `body`, held against `client`'s slots while it is open (a
    `429` when they are all taken). A closed connection fails the next send, which ends `body`
    and gives the slot back. -/
private def eventStream (client : Option ApiClient.ApiClient) (body : Body.Stream → Async Unit) :
    Async (Response Body.Any) := do
  if let some c := client then
    unless ← takeStreamSlot c.name do
      return ← errorResp s!"client '{c.name}' already has {maxStreamsPerClient} streams open; \
close one first" .tooManyRequests
  (secured Response.ok)
    |>.header! "Content-Type" "text/event-stream"
    |>.header! "Cache-Control" "no-store"
    |>.header! "X-Accel-Buffering" "no"
    |>.stream fun out => do
      try body out
      finally
        if let some c := client then releaseStreamSlot c.name

/-- The SSE response for `kind`. `X-Accel-Buffering` tells an nginx in front not to hold
    frames back; the rest is what `EventSource` requires. -/
private def sseResponse (st : ServeState) (kind : String) (q : Query)
    (client : Option ApiClient.ApiClient) : Async (Response Body.Any) := do
  -- The first payload is produced *before* the status is committed, so a rejected parameter
  -- or a resource that does not exist is a status the client can read. A stream that opens
  -- `200` and closes immediately tells `EventSource` only to reconnect, which turns a typo in
  -- a query string into a silent retry loop.
  match ← (try
      Except.ok <$> renderApi st.cfg.configPath kind q client
    catch e => pure (Except.error (toString e))) with
  | .ok .notFound       => notFoundJsonResp
  | .ok (.badRequest e) => errorResp e .badRequest
  | .error e            => errorResp e .internalServerError
  | .ok (.ok j) =>
    let first := Json.compress j
    eventStream client fun out => do
      out.send (Chunk.ofByteArray (sseFrame first).toUTF8)
      sseLoop st out kind q client first


/-! ### The one stream that carries a cursor

Every other stream is a read repeated: re-render the whole payload, send it when it differs. A
transcript cannot work that way. It only grows, so the whole payload is the whole conversation,
and re-sending it every time a word is added is quadratic in the length of the chat — with every
frame after the first mostly what the client already has.

So this one advances a cursor instead. Each frame carries only what follows the last one sent,
and its `id:` is the last seq in it. A browser reconnects with `Last-Event-ID` and picks up
exactly there; anything else passes the same number as `?after=`. Neither sees an event twice,
and neither misses one. -/

/-- How often the transcript stream looks for new events. Faster than the two seconds the
    dashboard streams use, because this is a conversation and the wait is felt. A tick that
    finds nothing costs one read of a file that has not changed. -/
private def transcriptIntervalMs : Std.Time.Millisecond.Offset := 300

/-- Keep-alive after this many quiet ticks — 0.6 seconds at the interval above.

    Two reasons, both about the server rather than a proxy. `Std.Http`'s `lingeringTimeout` closes
    a connection ten seconds after the last byte moves in either direction, whatever a proxy in
    front of it would have tolerated; a quiet conversation writes nothing at all, so a stream that
    stayed quiet longer than that dropped on every pause in the conversation. Measured, not
    assumed: a transcript stream fed an event a second stays up indefinitely, and the same stream
    left quiet was closed at ten seconds exactly. And a stream whose client has gone keeps the
    server's connection loop spinning until the next write fails (`pulseMs`), so the quiet between
    writes is also how long each closed chat costs a core. -/
private def transcriptKeepAliveTicks : Nat := 2

/-- One SSE frame carrying its own `id`, so a reconnect can say where it got to. -/
private def sseFrameWithId (seq : Nat) (payload : String) : String :=
  s!"id: {seq}\n" ++ sseFrame payload

/-- The highest seq in a page of transcript events, or `after` when the page is empty. -/
private def lastSeqOf (payload : Json) (after : Nat) : Nat :=
  let items := (payload.getObjVal? "items" |>.toOption.bind (·.getArr?.toOption)).getD #[]
  items.foldl (init := after) fun acc j => max acc (j.getObjValAs? Nat "seq" |>.toOption |>.getD 0)

private def pageIsEmpty (payload : Json) : Bool :=
  match payload.getObjVal? "items" |>.toOption.bind (·.getArr?.toOption) with
  | some items => items.isEmpty
  | none       => true

private partial def transcriptLoop (out : Body.Stream) (id : String) (atMost : Nat)
    (after : Nat) (idleTicks : Nat) : Async Unit := do
  let outcome ← try
      Except.ok <$> interactiveEventsApi id after atMost
    catch e => pure (Except.error (toString e))
  match outcome with
  -- The session is gone. Nothing improves by waiting, so the stream ends; the client learns by
  -- it closing, having already had its `200`.
  | .ok none => return
  | .error _ =>
    -- A read that threw is a torn file, or a directory momentarily unreadable. Skip the tick
    -- rather than close: the next one gets it whole, and closing would set `EventSource`
    -- reconnecting for as long as the condition lasts. The tick still counts towards the
    -- keep-alive, so a stream that is failing every time does not also go silent.
    let (frame, idleTicks) :=
      if idleTicks + 1 ≥ transcriptKeepAliveTicks then (some ": keep-alive\n\n", 0)
      else (none, idleTicks + 1)
    if let some f := frame then
      out.send (Chunk.ofByteArray f.toUTF8)
    Std.Async.sleep transcriptIntervalMs
    transcriptLoop out id atMost after idleTicks
  | .ok (some payload) =>
    let newAfter := lastSeqOf payload after
    -- Caught up on a session that has ended: nothing further will ever arrive, so the stream
    -- has an ending rather than polling a finished conversation for as long as the tab is open.
    if pageIsEmpty payload then
      if let some r ← Interactive.loadSession id then
        if r.status.isTerminal then return
    let (frame, idleTicks) :=
      if pageIsEmpty payload then
        if idleTicks + 1 ≥ transcriptKeepAliveTicks then (some ": keep-alive\n\n", 0)
        else (none, idleTicks + 1)
      else (some (sseFrameWithId newAfter (Json.compress payload)), 0)
    if let some f := frame then
      out.send (Chunk.ofByteArray f.toUTF8)
    -- A full page means there is more behind it. Sleeping a whole tick after one would cap the
    -- stream at `atMost` events per interval, and a turn that outran that would fall further
    -- behind on every tick and never catch up.
    -- `atMost > 0` matters: a client may ask for `?limit=0`, every page would then be "full",
    -- and the loop would never sleep.
    let full := atMost > 0 && (payload.getObjVal? "items" |>.toOption.bind (·.getArr?.toOption)).any
      (·.size ≥ atMost)
    unless full do Std.Async.sleep transcriptIntervalMs
    transcriptLoop out id atMost newAfter idleTicks

/-- The transcript stream, or `none` when `kind` does not name one.

    Answers `404` and `400` before committing a `200`, for the same reason `sseResponse` does: a
    stream that opens and closes immediately tells `EventSource` only to reconnect, which turns a
    mistyped id into a silent retry loop. -/
private def transcriptResponse (kind : String) (q : Query) (lastEventId : Option Nat)
    : Async (Option (Response Body.Any)) := do
  unless kind.startsWith "interactive/" && kind.endsWith "/events" do return none
  let idPart := ((kind.drop "interactive/".length).dropEnd "/events".length).toString
  let some id := safeSegment idPart | return some (← notFoundJsonResp)
  match natParam q "after" 0 maxAfter, natParam q "limit" defaultLimit maxLimit with
  | .error e, _ | _, .error e => return some (← errorResp e .badRequest)
  | .ok after, .ok atMost =>
    -- `EventSource` reconnects to the URL it was constructed with — cursor and all — and says
    -- where it actually got to in `Last-Event-ID`. Without reading that, every drop replayed
    -- the conversation from wherever the page happened to load, which for a long chat is
    -- minutes of re-streaming before anything new can arrive. The larger of the two wins, so a
    -- client that passes an explicit `after` is never sent backwards either.
    let after := max after (lastEventId.getD 0)
    -- The first page goes out on the connection that asked for it, so a client attaching to a
    -- conversation already in progress sees it without a second request.
    let some first ← interactiveEventsApi id after atMost | return some (← notFoundJsonResp)
    let firstAfter := lastSeqOf first after
    return some <| ← (secured Response.ok)
      |>.header! "Content-Type" "text/event-stream"
      |>.header! "Cache-Control" "no-store"
      |>.header! "X-Accel-Buffering" "no"
      |>.stream fun out => do
        out.send (Chunk.ofByteArray (sseFrameWithId firstAfter (Json.compress first)).toUTF8)
        transcriptLoop out id atMost firstAfter 0

/-! ### Following an entry's log, and a client's completions

Two more cursor streams. An entry's log only grows at the end (`TaskLog`), so a follower is sent
the items after its cursor, each frame's `id:` the seq of the last; a reconnect passes it back as
`Last-Event-ID` or `?since=` and misses nothing. The entry's status history rides along whenever
it changes. When the entry has ended and the follower has every item, a last frame (`"type":
"end"`) carries the final answer and the stream closes: there is nothing more to wait for.

Frames are JSON with a `type`:

* `view` — the first, on a fresh connection: the view asked for (`queueLogView`).
* `update` — what changed: `events` (the items after the cursor, a page at a time; shortened
  for the compact views, none for `final` and `summary`), `history` from index `historyFrom`,
  `status`, and `nextSince`.
* `end` — the last: the `final` view, or the `summary` one when that was asked for.

The completions stream is the same over `QueueNotify.feed`: a frame whenever one of the caller's
entries ends, its `id:` the cursor to resume from. -/

/-- How often an entry's log is looked at for new items. The wait between ticks writes a comment
    every `pulseMs` (`pause`), which is also the stream's keep-alive. -/
private def queueLogIntervalMs : Nat := 1000

/-- One tick of a log follower at `cursor`, having sent `historySent` history entries: the frame to
    send, if anything changed, the new cursor, and whether the stream is over (the `end` frame is
    then the one returned). Pure, so `OrchestraTest.QueueLog` pins following and reconnecting. -/
def queueLogStep (e : Queue.QueueEntry) (history : Array Queue.QueueEvent)
    (items : Array TaskLog.Item) (view : LogView) (cursor historySent limit : Nat) :
    Option Json × Nat × Bool :=
  let withEvents := view == .auto || view == .tail || view == .full
  let (page, more) :=
    if withEvents then TaskLog.page items cursor limit maxLogPageBytes else (#[], false)
  -- The compact views stream what `tail` would show of each item: no bookkeeping, long strings cut.
  let shown := if view == .full then page
    else (page.filter (!·.isNoise)).map fun i => { i with event := TaskLog.shorten TaskLog.compactChars i.event }
  let newCursor := if withEvents then (page.back?.map (·.seq)).getD cursor
    else (items.back?.map (·.seq)).getD cursor
  if entryEnded e.status && !more then
    let endView := if view == .summary then LogView.summary else .final
    (some ((queueLogView e history items endView).setObjVal! "type" (.str "end")), newCursor, true)
  else if !page.isEmpty || history.size > historySent then
    (some (Json.mkObj [
      ("type", .str "update"),
      ("status", qStText e.status),
      ("historyFrom", ToJson.toJson historySent),
      ("history", Json.arr ((history.extract historySent history.size).map queueEventJson)),
      ("events", Json.arr (shown.map ToJson.toJson)),
      ("nextSince", ToJson.toJson newCursor),
      ("more", .bool more)]), newCursor, false)
  else (none, newCursor, false)

private partial def queueLogLoop (configPath : Option System.FilePath) (out : Body.Stream)
    (id : String) (view : LogView) (limit : Nat) (cursor historySent : Nat) :
    Async Unit := do
  let outcome ← try
      match ← Queue.findEntry id with
      | none => pure (Except.ok none)
      | some e =>
        let items ← match e.taskId with
          | some tid => TaskLog.load e.repo tid (← readSecrets configPath)
          | none => pure #[]
        pure (Except.ok (some (e, ← Queue.entryHistory e.id, items)))
    catch err => pure (Except.error (toString err))
  match outcome with
  -- The entry is gone; nothing improves by waiting.
  | .ok none => return
  | .error _ =>
    -- A torn read; the next tick gets it whole.
    pause out queueLogIntervalMs
    queueLogLoop configPath out id view limit cursor historySent
  | .ok (some (e, history, items)) =>
    let (frame, newCursor, over) := queueLogStep e history items view cursor historySent limit
    match frame with
    | some f =>
      out.send (Chunk.ofByteArray (sseFrameWithId newCursor f.compress).toUTF8)
      if over then return
      -- A full page means more behind it: no sleep, as for the transcript.
      unless (f.getObjValAs? Bool "more").toOption == some true do
        pause out queueLogIntervalMs
      queueLogLoop configPath out id view limit newCursor history.size
    | none =>
      pause out queueLogIntervalMs
      queueLogLoop configPath out id view limit newCursor historySent

/-- The log stream of entry `queue/{id}/log`, or `none` when `kind` does not name one. A `404` or
    `400` before the `200`, as for the transcript. A reconnect (`Last-Event-ID`, or `?since=`)
    resumes from its cursor with an `update` rather than starting over with a `view`. -/
private def queueLogResponse (configPath : Option System.FilePath) (kind : String) (q : Query)
    (lastEventId : Option Nat) (client : Option ApiClient.ApiClient) :
    Async (Option (Response Body.Any)) := do
  let ["queue", seg, "log"] := kind.splitOn "/" | return none
  let some id := safeSegment seg | return some (← notFoundJsonResp)
  match logQuery q with
  | .error err => return some (← errorResp err .badRequest)
  | .ok (view, tailN, since, limit) =>
    let since := max since (lastEventId.getD 0)
    let resuming := since > 0
    let some e ← Queue.findEntry id | return some (← notFoundJsonResp)
    let items ← match e.taskId with
      | some tid => TaskLog.load e.repo tid (← readSecrets configPath)
      | none => pure #[]
    let history ← Queue.entryHistory e.id
    -- A fresh follower is sent the view it asked for and followed from its end; a reconnect is
    -- sent nothing twice. The full view's first frame is its first page, so it goes on from there.
    let first := (queueLogView e history items view tailN since limit (← taskNumberOf e)).setObjVal!
      "type" (.str "view")
    let cursor := if view == .full then (first.getObjValAs? Nat "nextSince").toOption.getD since
      else (items.back?.map (·.seq)).getD 0
    return some <| ← eventStream client fun out => do
      if resuming then
        queueLogLoop configPath out id view limit since 0
      else
        out.send (Chunk.ofByteArray (sseFrameWithId cursor first.compress).toUTF8)
        queueLogLoop configPath out id view limit cursor history.size

/-- How often the completions stream looks. The wait writes a comment every `pulseMs` (`pause`),
    which is also the stream's keep-alive. -/
private def completionsIntervalMs : Nat := 2000

private partial def completionsLoop (configPath : Option System.FilePath) (out : Body.Stream)
    (client : Option ApiClient.ApiClient) (cursor : Nat) : Async Unit := do
  let outcome ← try
      Except.ok <$> QueueNotify.feed (m := IO) QueueNotify.host client cursor 50 (← readSecrets configPath)
    catch err => pure (Except.error (toString err))
  let cursor ← match outcome with
    | .ok (cs, next) =>
      unless cs.isEmpty do
        out.send (Chunk.ofByteArray (sseFrameWithId next (Json.mkObj [
          ("items", Json.arr (cs.map (·.toJson))), ("cursor", ToJson.toJson next)]).compress).toUTF8)
      pure next
    | .error _ => pure cursor
  pause out completionsIntervalMs
  completionsLoop configPath out client cursor

/-- The completions stream, or `none` when `kind` is not `queue/completions`. -/
private def completionsResponse (configPath : Option System.FilePath) (kind : String) (q : Query)
    (lastEventId : Option Nat) (client : Option ApiClient.ApiClient) :
    Async (Option (Response Body.Any)) := do
  unless kind == "queue/completions" do return none
  let after ← match q.get "after" with
    | none => pure 0
    | some "latest" => QueueNotify.latestCursor (m := IO)
    | some raw => match raw.toNat? with
      | some n => pure n
      | none => return some (← errorResp s!"'after' must be a cursor (a number) or 'latest', \
got '{raw}'" .badRequest)
  let after := max after (lastEventId.getD 0)
  return some <| ← eventStream client fun out => do
    -- A comment first, so the client sees the stream open before the first completion.
    out.send (Chunk.ofByteArray ": following completions\n\n".toUTF8)
    completionsLoop configPath out client after

/-! ## Route dispatch -/

/-! ## The published contract

`docs/openapi.json` describes every route below. It is embedded at build time and served, so
the description a client reads always came from the same binary that answers it — a spec that
lives only in a repository is a spec that has already drifted. `OrchestraTest.Dashboard`
checks the two against each other, so a route added without a spec entry fails the suite. -/

/-- The OpenAPI description of this API, embedded from `docs/openapi.json`. -/
def openApiSpec : String := include_str "../docs/openapi.json"


/-- Where the spec is served, and the prefix everything it describes lives under. -/
def apiVersion : String := "v1"

/-- Every route the API serves under the version prefix: the `<kind>` that `renderApi` and
    `renderWrite` dispatch on, paired with the methods it answers.

    Not `private`: the spec cross-check in `OrchestraTest.Dashboard` walks this, which is what
    keeps `docs/openapi.json` honest — a route added without a spec entry, or a method added to
    one, fails the suite. Detail routes appear with their OpenAPI template parameter, since that
    is how the spec names them. -/
def apiRoutes : Array (String × Array String) :=
  #[("overview",                 #["get"]),
    ("queue",                    #["get", "post"]),
    ("queue/completions",        #["get"]),
    ("queue/{id}",               #["get"]),
    ("queue/{id}/cancel",        #["post"]),
    ("queue/{id}/log",           #["get"]),
    ("interactive",              #["get", "post"]),
    ("interactive/{id}",         #["get", "delete"]),
    ("interactive/{id}/events",  #["get"]),
    ("interactive/{id}/messages",   #["post"]),
    ("interactive/{id}/interrupt",  #["post"]),
    ("residents",                #["get"]),
    ("residents/{name}",         #["get"]),
    ("residents/{name}/inbox",   #["get"]),
    ("residents/{name}/messages", #["post"]),
    ("residents/{name}/pause",   #["post"]),
    ("residents/{name}/resume",  #["post"]),
    ("residents/{name}/reset",   #["post"]),
    ("residents/{name}/budget",  #["put", "delete"]),
    ("residents/{name}/max-tasks", #["put", "delete"]),
    ("residents/{name}/watches", #["get", "post"]),
    ("residents/{name}/unwatch", #["post"]),
    ("residents/{name}/schedules", #["get", "post"]),
    ("residents/{name}/schedules/{id}", #["delete"]),
    ("residents/{name}/schedules/{id}/trust", #["put"]),
    ("tasks",                    #["get"]),
    ("tasks/{id}",               #["get"]),
    ("concerts",                 #["get"]),
    ("concerts/{id}",            #["get"]),
    ("listeners",                #["get"]),
    ("listeners/{name}",         #["get", "put", "delete"]),
    ("listeners/{name}/enabled", #["put"]),
    ("skills",                   #["get", "post"]),
    ("skills/{name}",            #["get", "put", "delete"]),
    ("auth",                     #["get"]),
    ("usage",                    #["get"])]

/-- Every *read* the API serves. This is also exactly the set `/sse/v1/` streams, since a stream
    is a read repeated. -/
def apiKinds : Array String :=
  apiRoutes.filterMap fun (kind, methods) => if methods.contains "get" then some kind else none

/-- Every path reachable without a credential. There are six, and there is a reason for each:

      * `/api/login` — how a credential is obtained; gating it would be circular.
      * `/api/oidc/login`, `/api/oidc/callback` — the same, through a provider. Both are a `404`
        when none is configured.
      * `/api/logout` — revoking a session one may no longer hold is not a privileged act.
      * `/api/session` — a boolean the caller could learn by trying any other endpoint.
      * `/api/openapi.json` — a client has to be able to discover what it is talking to, and how
        to authenticate, before it can authenticate.

    A value rather than the shape of six `if`s, so that the gate below can be one check and so
    that `OrchestraTest.Dashboard` can assert this list is still exactly those six. Nothing
    under `/api/v1/` is here, and in particular no write is. -/
def publicPaths : Array String :=
  #["/api/login", "/api/logout", "/api/session", "/api/openapi.json",
    "/api/oidc/login", "/api/oidc/callback"]

/-- What an API client may reach (`Orchestra.ApiClient`): `none` for anything it may not, and
    otherwise the entry id the route names, if it names one, for the ownership check.

    Matched on method and path together, before any arm runs, for the reason the credential is
    checked up front: a route a client can reach by omission is a route that was never meant for
    it. Not `private`, so that `OrchestraTest.ApiClient` can pin exactly what it lets through. -/
def clientRoute? (method : Method) (path : String) : Option (Option String) := do
  let (kind, isSse) ← match apiKind s!"/api/{apiVersion}/" path with
    | some k => pure (k, false)
    | none   => (apiKind s!"/sse/{apiVersion}/" path).map (·, true)
  let segs ← kindSegments kind
  match segs, method with
  | ["queue"], .post => if isSse then none else some none
  -- Its own entries only (`clientQueueApi`); never streamed, because the stream does not know
  -- whose queue it is reading and would send the whole of it.
  | ["queue"], .get => if isSse then none else some none
  -- Its own completions (`QueueNotify.feed` filters them), polled or streamed.
  | ["queue", "completions"], .get => some none
  | ["queue", id], .get => some (some id)
  | ["queue", id, "cancel"], .post => if isSse then none else some (some id)
  -- The log of the run its own entry became, polled or followed.
  | ["queue", id, "log"], .get => some (some id)
  | _, _ => none

/-- The resident a route is about, for the routes a resident's own API client (one whose file
    names it, `ApiClient.resident`) may reach besides `clientRoute?`'s: reading its state, and
    listing, adding and removing its watches and its scheduled wake-ups. `none` for any other
    route. Not streamed: a client polls. Not `private`, so that `OrchestraTest.ApiClient` can pin
    it as it pins `clientRoute?`. -/
def clientResidentRoute? (method : Method) (path : String) : Option String := do
  let kind ← apiKind s!"/api/{apiVersion}/" path
  let segs ← kindSegments kind
  match segs, method with
  -- Its own state: asleep or awake, its turns and spend today -- not its inbox (`residentForClient`).
  | ["residents", name], .get              => some name
  | ["residents", name, "watches"], .get  => some name
  | ["residents", name, "watches"], .post => some name
  | ["residents", name, "unwatch"], .post => some name
  | ["residents", name, "schedules"], .get  => some name
  | ["residents", name, "schedules"], .post => some name
  | ["residents", name, "schedules", _], .delete => some name
  | _, _ => none

/-- What the dashboard does with an API client's request, before any arm runs. -/
inductive ClientGate where
  /-- Let it through. -/
  | allow
  /-- Let it through if the client queued entry `id`; a `404` otherwise. -/
  | ownEntry (id : String)
  /-- A `404`, as if the resource did not exist: another resident's watches. -/
  | notFound
  /-- A `403`: a route no API client may reach. -/
  | forbidden
deriving Repr, BEq, DecidableEq

/-- The gate for client `c`: `clientRoute?`'s queue routes for every client, and a resident's
    watch routes (`clientResidentRoute?`) for that resident's own client only — a client naming
    no resident, or another one, is told there is nothing there. Pure, so `OrchestraTest.ApiClient`
    pins the decision itself and not only the route matchers it is made of. -/
def clientGate (c : ApiClient.ApiClient) (method : Method) (path : String) : ClientGate :=
  match clientRoute? method path with
  | some none => .allow
  | some (some id) => .ownEntry id
  | none =>
    match clientResidentRoute? method path with
    | some name => if c.resident == some name then .allow else .notFound
    | none => .forbidden

/-- `clientGate`, with the ownership it asks about looked up (`clientOwns`): an entry the client
    did not queue is `notFound`, as if it did not exist. Never `ownEntry`. -/
def clientAdmits [Monad m] [MonadLogger m] [MonadQueueRead m] [MonadTaskRead m]
    (c : ApiClient.ApiClient) (method : Method) (path : String) : m ClientGate := do
  match clientGate c method path with
  | .ownEntry id => return if ← clientOwns c id then .allow else .notFound
  | g => return g

/-- Everything the dashboard answers, in one place.

    The credential is required **first**, before any arm runs, with two exemptions: the six
    `publicPaths`, and the site. The site is exempt because a browser has to load the app shell
    and its bundle in order to render the login screen that acquires a session at all; it is
    static build output and discloses nothing about this instance.

    Checking once, up front, is deliberate. The alternative — a check inside each arm — is how a
    route ends up unauthenticated by omission, and a *write* that reached the disk that way would
    not be a disclosure bug but a corruption one. -/
private def route (st : ServeState) (req : Request Body.Stream) : Async (Response Body.Any) := do
  let path := pathOf req.line.uri
  let query := req.line.uri.query
  let method := req.line.method

  let isSite := method == .get && !(path.startsWith "/api/") && !(path.startsWith "/sse/")
  let key ← requestClientKey st req
  let .found principal ← authenticate st req key | return ← tooManyLoginsResp
  unless publicPaths.contains path || isSite || principal.isSome do
    return ← unauthorizedResp
  -- An API client reaches its few routes and nothing else, besides what needs no credential at
  -- all; an entry it did not queue is a `404`, as if it did not exist, rather than a `403`
  -- confirming that it does.
  if let some (.client c) := principal then
    unless publicPaths.contains path || isSite do
      -- A resident's client also reaches that resident's watches, and no other resident's: a
      -- name that is not its own is a `404`, as an entry it did not queue is.
      match ← clientAdmits c method path with
      | .allow => pure ()
      | .notFound => return ← notFoundJsonResp
      | .forbidden =>
        return ← errorResp "an API client may only queue tasks and read and cancel its own, and \
a resident's client its resident's watches" .forbidden
      | .ownEntry _ => return ← notFoundJsonResp
  let session := principal
  let principal := principal.getD .operator
  -- Who a read is for: a client's `queue` is its own entries (`clientQueueApi`), its entries'
  -- `continuedBy` only ever names its own, and its resident's state leaves out the inbox.
  let client := match principal with
    | .client c => some c
    | .operator => none

  if path == "/api/login" then
    unless method == .post do return ← methodNotAllowedResp
    let some body ← readBounded req maxLoginBytes | return ← tooLargeResp
    if let some why := Orchestra.Utils.JsonBounds.checkNumbers body then
      return ← errorResp s!"the body is refused: {why}" .badRequest
    return ← loginHandler st key body
  if path == "/api/logout" then
    unless method == .post do return ← methodNotAllowedResp
    return ← logoutHandler st req
  if path == "/api/session" then
    unless method == .get do return ← methodNotAllowedResp
    return ← sessionHandler st session
  if path == "/api/oidc/login" then
    unless method == .get do return ← methodNotAllowedResp
    return ← oidcLoginHandler st req
  if path == "/api/oidc/callback" then
    unless method == .get do return ← methodNotAllowedResp
    return ← oidcCallbackHandler st req query

  -- Served without a credential and outside the version prefix: a client has to be able to
  -- discover what it is talking to, and how to authenticate, before it can authenticate.
  if path == "/api/openapi.json" then
    unless method == .get do return ← methodNotAllowedResp
    return ← (secured Response.ok)
      |>.header! "Cache-Control" "no-cache"
      |>.json openApiSpec

  if let some kind := apiKind s!"/sse/{apiVersion}/" path then
    unless method == .get do return ← methodNotAllowedResp
    -- The transcript is the one stream that advances a cursor rather than re-sending its whole
    -- payload; every other kind falls through to the loop that does.
    -- `Last-Event-ID` is a request header, so it is read here where the request is.
    let lastEventId := (reqHeader req "last-event-id").bind (·.trimAscii.toString.toNat?)
    if let some r ← transcriptResponse kind query lastEventId then return r
    if let some r ← queueLogResponse st.cfg.configPath kind query lastEventId client then return r
    if let some r ← completionsResponse st.cfg.configPath kind query lastEventId client then return r
    return ← sseResponse st kind query client

  if isSite then
    if let some root := st.cfg.siteDir then
      return ← serveStatic root path

  let some kind := apiKind s!"/api/{apiVersion}/" path | return ← notFoundJsonResp
  if method == .get then return ← apiResponse st kind query client

  -- Writes. The credential was already required above, so what is left here is the shape of the
  -- request rather than the right to make it.
  unless method == .post || method == .put || method == .delete do
    return ← methodNotAllowedResp
  if method == .post || method == .put then
    unless jsonContentType req do
      return ← errorResp "writes must be sent as application/json" .unsupportedMediaType
  let some body ← readBounded req maxWriteBytes | return ← tooLargeResp
  -- One check for every JSON route below: a body is parsed only once its numbers are in bounds.
  if let some why := Orchestra.Utils.JsonBounds.checkNumbers body then
    return ← errorResp s!"the body is refused: {why}" .badRequest
  match ← writeResponse st principal kind method body with
  | some resp => return resp
  | none      => methodNotAllowedResp

/-- The `Std.Http` handler: state plus the routing above. -/
private structure Dashboard where
  st : ServeState

/-- The Content Security Policy the dashboard's pages are held to, enforced: scripts and styles
    from the site's own files only — none written into a page, which the app shell does not have
    (`web/src/csp.test.ts`), and the theme it applies before first paint is `theme-init.js` — and
    nothing loaded from elsewhere. Styles the front-end sets on elements go through the CSSOM,
    which `style-src` does not restrict. -/
def contentSecurityPolicy : String :=
  "default-src 'self'; script-src 'self'; style-src 'self'; \
img-src 'self' data:; font-src 'self' data:; connect-src 'self'; object-src 'none'; \
base-uri 'self'; form-action 'self'; frame-ancestors 'none'"

/-- Headers every response gets besides `secured`'s, given whether the request reached us over
    HTTPS. `Strict-Transport-Security` only then — and only while cookies are `Secure`, since
    `--insecure-cookie` says the dashboard is meant to be reached over plain HTTP. -/
def transportHeaders (secureCookie overHttps : Bool) : List (String × String) :=
  [("Content-Security-Policy", contentSecurityPolicy)] ++
  (if secureCookie && overHttps then [("Strict-Transport-Security", "max-age=31536000")] else [])

/-- Whether `req` reached the dashboard over HTTPS: the dashboard speaks plain HTTP itself, so
    only a trusted proxy's `X-Forwarded-Proto: https` says so. -/
private def overHttps (cfg : ServeConfig) (req : Request Body.Stream) : Bool :=
  match peerAddress req with
  | some p =>
    cfg.trustedProxies.any (Oidc.proxyEntryMatches · p) &&
      ((reqHeader req "x-forwarded-proto").map (·.trimAscii.toString.toLower) == some "https")
  | none => false

private instance : Handler Dashboard where
  onRequest d req := do
    let resp ← route d.st req
    let extra := transportHeaders d.st.cfg.secureCookie (overHttps d.st.cfg req)
    return { resp with line := { resp.line with
      headers := extra.foldl (fun h (k, v) => h.insert! k v) resp.line.headers } }
  -- A dropped connection is the normal way a dashboard tab goes away, and a socket error
  -- carries nothing an operator can act on. Silence beats a log line per closed tab.
  onFailure _ _ := pure ()

/-! ## Server -/

/-- Bounds on a single request. Reads are `GET`s and writes are bounded by `maxWriteBytes`,
    which is what `maxBodySize` is set from; SSE is what the rest is tuned for.

    `maxRequests` has to be unlimited: it caps requests per connection, and a browser holding
    an `EventSource` open reuses one connection for as long as the page is open. -/
private def httpConfig : Std.Http.Config where
  maxRequests := 0
  -- Large enough for the biggest thing a write can carry (`maxWriteBytes`): a skill is a
  -- Markdown document, and rejecting one at the transport layer would produce a dropped
  -- connection instead of the sentence saying what was too big.
  maxBodySize := 262144
  maxUriLength := 4096

/-- Start the dashboard server: the JSON API, the SSE streams, and — with `cfg.siteDir` — the
    built front-end, all on `cfg.host`:`cfg.port` (`0` = auto-assign).

    Returns `(boundPort, shutdown)`. Throws if `cfg.host` is not an IPv4 address. -/
def serve (cfg : ServeConfig) : IO (UInt16 × IO Unit) := do
  let some hostAddr := IPv4Addr.ofString cfg.host
    | throw (.userError s!"dashboard: '{cfg.host}' is not an IPv4 address")
  let sessions ← IO.mkRef (#[] : Array (String × Int))
  let oidc ← cfg.oidc.mapM Oidc.Runtime.new
  let loginFailures ← IO.mkRef #[]
  let forwardedWarned ← IO.mkRef false
  let st : ServeState := { cfg, sessions, oidc, loginFailures, forwardedWarned }
  let server ← Async.block do
    Std.Http.Server.serve (SocketAddress.v4 { addr := hostAddr, port := cfg.port })
      (Dashboard.mk st) httpConfig
  let boundPort := match server.localAddr with
    | some (.v4 a) => a.port
    | some (.v6 a) => a.port
    | none         => cfg.port
  -- No agent may listen where this answers: see `Exec.orchestraPorts`.
  Exec.reserveOrchestraPort boundPort
  return (boundPort, Async.block server.shutdownAndWait)

end Orchestra.Dashboard
