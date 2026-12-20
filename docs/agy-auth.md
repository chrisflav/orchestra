# agy's Google sign-in: can orchestra hold it and refresh it?

**Status: design (a′) is implemented** as the `google_signin` auth source of the `agy` backend
(`Orchestra/Agents/AgyVault.lean`, README "the agy backend"). The operator's side is at the end,
in [Operating (a′)](#6-operating-a). The rest of this note is the research it rests on, as
written for #244.

This note is research for the `agy` backend (#243). It covers no code. The question is whether
orchestra can keep agy's Google sign-in itself and refresh it, so that the agent only ever sees a
short-lived access token, and how long the sign-in lasts.

**Short answer:**

- **Technically yes, with caveats.**
  - agy stores the sign-in as a plain JSON file. It accepts a file that holds only an access token
    and uses it until five minutes before the expiry written in the file.
  - Rotated tokens are written back to the file.
  - Its Google traffic honours `HTTPS_PROXY` and trusts `SSL_CERT_FILE`, with no certificate
    pinning.
- **The caveats:**
  - An access-token-only file limits a run to about 55 minutes. agy does not pick up a file that is
    replaced while it runs.
  - Antigravity's terms forbid using its OAuth credentials in third-party software outside the
    Antigravity runtime. If orchestra or kleis calls Google's token endpoint with agy's client,
    that is the conduct Google has suspended accounts for.
- **Refresh token lifetime.** It does not expire on a timer for a personal Google account: agy's
  client is Google's own published app. It dies when it goes unused for 6 months, when the user
  revokes it, when it is pushed out by the 100-tokens-per-client limit, or when agy demands a new
  scope. For a Workspace account it can also die after the admin's Google Cloud session length,
  which is between 1 and 24 hours.
- **Recommendation:** design **(a′)**, a variant of (a) in which agy itself does every refresh in a
  vault state directory that only the daemon can read (see [the designs](#5-designs-for-orchestra)).
  Keep (c) as the documented default until (a′) exists.

Everything below was checked against the official **agy 1.5.28** Linux build, which was still the
current version in Google's release manifest on 2026-12-10. It was downloaded the way #243
describes and its sha512 was checked against the manifest. There was no Google account, so every
"observed" result comes from one of three sources:

- running the binary against fabricated token files;
- a local TLS-intercepting proxy, which agy accepted through `HTTPS_PROXY` plus `SSL_CERT_FILE`.
  It answered `oauth2.googleapis.com/token` with made-up tokens and everything else with 404;
- agy's own logs (`~/.gemini/antigravity-cli/log/cli-*.log`), the strings in the binary, and
  `agy changelog`.

Each finding is marked **observed** or **inferred**.

## 1. The token file

**Where it is (observed).** agy uses `~/.gemini/antigravity-cli/antigravity-oauth-token`, with
mode `0600` in a `0700` directory. It uses that path when no OS keyring is used. On Linux that is
the case whenever there is no D-Bus session bus. The log says so:

```
composite_token_storage.go:149] Using file-based token storage because no D-Bus session bus detected
```

The binary also contains `AGY_CLI_FORCE_FILE_TOKEN_STORAGE`, which by its name forces the file even
where a keyring exists (inferred, not exercised). The changelog adds that the CLI falls back to the
file after a keyring timeout, over SSH when the keychain is locked, and in `agy remote-control`
daemons.

**Format (observed).** A real `agy login` against the probe proxy wrote this file (227 bytes):

```json
{"token":{"access_token":"ya29.…","token_type":"Bearer","refresh_token":"1//…",
          "expiry":"2026-12-10T22:09:22.333953941Z","expires_in":3599},
 "auth_method":"consumer","id_token_email":"user@example.com"}
```

- `token` is a Go `golang.org/x/oauth2` `Token`, serialized with its JSON names. That is inferred
  from the field names and from the library's error strings in the log (`oauth2: token expired and
  refresh token is not set`).
- The file does **not** store a client ID, a client secret or the scopes. Those are compiled in.
- `auth_method` is required: with it missing the log says `failed to get oauth params: unknown auth
  method:`. A personal sign-in uses `consumer`. The strings suggest other values for enterprise and
  ADC sign-ins (inferred).
- `id_token_email` is what `agy login --status` prints. agy took it from the `id_token` of the
  token response without checking the signature (observed: the probe's unsigned JWT was accepted).

**Malformed files (observed, `agy login --status`):**

| file | message |
| --- | --- |
| not JSON | `Error: failed to load saved credentials: failed to unmarshal token: invalid character 'g' …` |
| a bare `oauth2.Token` with no `token` wrapper | `Error: not signed in (unrecognized saved credential format); run 'antigravity login' to sign in` |
| `{}` | `Error: not signed in; run 'antigravity login' to sign in` |

The changelog mentions a "legacy token file format", which may be another accepted shape. It was
not found.

The binary has a few related strings, none of them exercised:

- `stored CLI credentials are expired or revoked; run `%s` to sign in again`;
- `Authentication expired. Please log back in.`;
- `Sign-in update needed`, together with `sign-out-missing-aicode-scope`.

**Other credentials in agy's state (observed).** Remote MCP servers that sign in with OAuth keep
their tokens in `~/.config/antigravity/plugin-secrets.json` (log: `Using file-based secret storage
at …`). That file is outside this question, but it is just as readable as the Google token.

## 2. Refresh behaviour

All of this was observed with `--print`. The log lines come from agy's own log.

- **agy refreshes by itself.** With an expired `expiry` and a refresh token, it POSTs
  `grant_type=refresh_token` to `https://oauth2.googleapis.com/token` before its first API call. It
  then **writes the new access token and expiry back** to the file and keeps the refresh token.
- **Rotation is persisted.** When the token response carries a new `refresh_token`, the file is
  rewritten with it. Google does not normally rotate refresh tokens, but agy handles it if it
  happens.
- **It refreshes five minutes early.** A token expiring 4 minutes from now was refreshed, or
  failed without a refresh token. One expiring in 6 or 11 minutes was used as it was. The changelog
  says the CLI "now refreshes tokens ahead of expiry and retries a pre-stream `401` automatically".
- **An access-token-only file works until 5 minutes before its expiry.** A file with
  `access_token`, `expiry` and `auth_method` but no `refresh_token`:
  - is accepted while `expiry` is more than about 5 minutes away (log: `keyringAuth: loaded token …
    expired=false` and then `Print mode: silent auth succeeded`). Its token goes out as
    `Authorization: Bearer …` to every Google host;
  - once that point is reached, gives `token refresh failed: oauth2: token expired and refresh
    token is not set`. In `--print` mode agy then starts the interactive browser login (`Print mode:
    triggering interactive OAuth`). That waits about 60 seconds, then exits 1 with `error:
    authentication failed or timed out`;
  - nothing checks the expiry against Google. agy trusts whatever the file says. A placeholder token
    with `"expiry":"2099-01-01T00:00:00Z"` was used for every request, and the token endpoint was
    never called.
- **A file replaced mid-run is not picked up.** A run was started with a token that would reach
  the 5-minute margin while it ran. The file was then atomically replaced with a fresh access
  token, but agy kept the token it had in memory and failed with `Post
  "https://daily-cloudcode-pa.googleapis.com/v1internal:loadCodeAssist": oauth2: token expired and
  refresh token is not set`.
  - The binary has `Stored token changed externally; hydrating updated session from storage` and
    `Skipping refreshed token save because stored token changed externally`. These protect agy's
    own concurrent writers, and they did not fire here.
  - **So an access-token-only run lasts at most about 55 minutes.** Google access tokens live 3599
    s, less the 5-minute margin.
- **A failed refresh keeps the file in print mode.** On `invalid_grant` ("Token has been expired or
  revoked") the file was left as it was, and agy went on to the interactive login. The changelog
  says that elsewhere a definitive rejection signs you out and clears the tokens.
- **Which commands refresh, and which ones persist:**
  - `agy models` and `agy usage` refresh an expired token and write it back.
  - `agy login --status` always does a refresh grant to check the refresh token, even for an
    unexpired token, and does **not** write the result back.
- **`agy logout` revokes nothing.** It deletes the file and makes no network request, and the
  binary has no revoke URL. A copied refresh token stays valid after `agy logout`, until the user
  removes Antigravity at <https://myaccount.google.com/connections>.

**Ways to supply a token, checked against the binary:**

| name | in 1.5.28? | what it does |
| --- | --- | --- |
| `AGY_OAUTH_TOKEN` | **absent** | — |
| `ANTIGRAVITY_OAUTH_TOKEN` | **absent** | — |
| `JETSKI_OAUTH_TOKEN` | present | Setting it with no file made no difference to `login --status` or `--print` (observed). Probably for the IDE or internal use. |
| `AGY_ADC_AUTH` | present | Uses Google Cloud Application Default Credentials (`gcloud auth application-default login`). The changelog ties it to Business, Vertex AI pay-as-you-go and Gemini Enterprise sign-ins, and to a Cloud project's model catalog, so it is **not** the AI Pro/Ultra subscription (inferred from the changelog, not exercised). |
| `AGY_CLI_FORCE_FILE_TOKEN_STORAGE` | present | The keyring-versus-file switch (inferred from the name). Without it, the file is used when there is no D-Bus session bus (observed). |
| `GEMINI_HOME` | present | Pointing it at another directory did **not** move the token lookup (observed). A per-run state directory therefore needs a per-run `HOME` or a bind mount. |

The binary also has `AGY_CA_CERT` and `AGY_PROXY_STRICT_SSL` (not exercised).

## 3. The OAuth client

**Observed** from `agy login --no-browser` and the token request the probe proxy captured:

- **Client ID:** `1071006060591-tmhssin2h21lcre235vtolojh4g403ep.apps.googleusercontent.com`.
  It is the only one used by a personal sign-in. The binary contains two more,
  `884354919052-…` and `1098991175725-…`, next to enterprise and plugin code. Neither was used.
- **Client secret:** embedded, and sent in both the code exchange and the refresh grant. It is the
  `GOCSPX-K58F…` string; the full value is left out here because GitHub's secret scanning flags
  that pattern. Google's docs say plainly that for installed apps "the client secret is obviously
  not treated as a secret".
- **Authorization:** `https://accounts.google.com/o/oauth2/auth` with `access_type=offline`,
  `prompt=consent`, PKCE (`S256`) and `redirect_uri=https://antigravity.google/oauth-callback`.
  Because of `prompt=consent`, every sign-in mints a new refresh token.
- **Token endpoint:** `https://oauth2.googleapis.com/token`, a form POST with `client_id`,
  `client_secret` and either `code` + `code_verifier` or `refresh_token`. The user agent is
  `Go-http-client/1.1`.
- **Scopes:** `cloud-platform`, `userinfo.email`, `userinfo.profile`, `cclog`,
  `experimentsandconfigs`, `aicode` (all `https://www.googleapis.com/auth/…`) and `openid`.
- **Hosts the token is sent to** in a print run: `www.googleapis.com` (`/oauth2/v2/userinfo`),
  `daily-cloudcode-pa.googleapis.com` (`/v1internal:loadCodeAssist`, `:listExperiments`, …) and
  `play.googleapis.com` (`/log`, telemetry).

**Can a third party refresh with this client?** Technically yes. Nothing binds the refresh token
to agy: the client ID and secret are public, and a plain form POST from anywhere refreshes it. That
is how the third-party OpenCode and OpenClaw "Antigravity auth" plugins work.

**What the terms say.** Section 6 of the [Google Antigravity Additional Terms of
Service](https://antigravity.google/terms), as revised around 2026-12-02, says:

> Do not abuse, harm, interfere with, or disrupt the Service. This includes, but is not limited
> to: (a) using entitlements or credentials (such as OAuth tokens) provided by the Antigravity
> service directly within third-party software, tools, or services outside the official
> Antigravity runtime; (b) modifying or bypassing the Antigravity runtime, or repurposing the
> Antigravity harness to act as a raw model proxy for an external agent loop or inference backend;
> or (c) sharing, pooling, or reselling individual entitlements across multiple users. However,
> running the unmodified Antigravity harness through its supported interfaces—such as wrapping it
> with a third-party user interface (e.g., via agent client protocol), calling it as a tool or
> subagent from another harness, using the Antigravity CLI in headless mode, […]—is permitted.
> Violations may result in suspension of your Antigravity access with an appeal path for
> re-enablement. This will have no impact on your broader Google account.

What that means for orchestra:

- Running agy headless is explicitly permitted, which is what #243 does.
- Orchestra or kleis calling the token endpoint with agy's refresh token is "using … OAuth tokens
  provided by the Antigravity service directly within third-party software". That holds even when
  the access token it mints only ever goes back to agy.
- Google has enforced this. Many AI Pro and Ultra subscribers lost Antigravity access with a 403
  "violation of Terms of Service" after using OpenCode or OpenClaw with Antigravity OAuth. The
  binary has a matching `TOS_VIOLATION_CONTACT_SUPPORT` reason.
- Copying an access token that agy itself minted into another agy run is a greyer case. Every
  request still comes from the unmodified runtime, but orchestra handles the credential in between.
  The terms do not address this.

## 4. How long the refresh token lasts

Google's [OAuth 2.0 overview, "Refresh token
expiration"](https://developers.google.com/identity/protocols/oauth2#expiration) lists when a
refresh token stops working. The table says how each case applies to agy's client.

| Google's rule | applies to agy? |
| --- | --- |
| The user revoked the app's access. | **Yes**, at <https://myaccount.google.com/connections>. `agy logout` does *not* revoke (observed). |
| Not used for six months. | **Yes, but not a practical limit.** Every refresh is a use, and agy refreshes about hourly while it runs. |
| Password change, when the token has Gmail scopes. | **No.** agy asks for no Gmail scope. |
| More than the limit of live refresh tokens. "There is currently a limit of 100 refresh tokens per Google Account per OAuth 2.0 client ID"; the oldest is invalidated silently. | **Yes.** `prompt=consent` mints a new token on every sign-in, on any machine, so 100 sign-ins to agy or the Antigravity IDE push out the oldest. Inferred: the IDE uses the same client ID, as third-party plugins report. |
| Time-based access that expired. | Only if the user picked time-limited access on the consent screen. Not seen. |
| The app is "Testing" with an external user type: a token that expires in 7 days. | **No (inferred).** The client belongs to Google's own Antigravity project, a launched product that any Google account can sign in to. A Testing-status app is limited to 100 listed test users. |
| An admin set a requested service to *Restricted* (`admin_policy_enforced`). | **Workspace accounts only.** |
| "For Google Cloud Platform APIs — the session length set by the admin could have been exceeded." | **Workspace accounts only, and likely to bite.** agy asks for `cloud-platform`, and the [Google Cloud session control](https://knowledge.workspace.google.com/admin/security/set-session-length-for-google-cloud-services) "applies to all Google and third-party apps that require Google Cloud scopes". "The minimum frequency allowed is 1 hour, and the maximum is 24 hours", unless the admin exempts the app as trusted. |

Antigravity adds two ways the sign-in can end:

- **A forced re-login when agy needs a new scope.** The binary has `sign-out-missing-aicode-scope`
  and the "Sign-in update needed" warning. The changelog has "asks you to run `/logout` and sign in
  again when your sign-in is missing a newly required permission". So an agy update can require a
  fresh interactive sign-in.
- **A Terms of Service suspension** (above). The changelog mentions no fixed session length or
  periodic forced re-login for personal accounts.

**Answer:** for a personal Google AI Pro/Ultra account, the refresh token has **no fixed
lifetime**. In practice it lasts until the user revokes it, until agy demands a new scope, until it
goes unused for 6 months, or until about 100 later sign-ins push it out. For a Workspace account,
the admin's Google Cloud reauthentication interval, if one is set, caps it at 1–24 hours.

## 5. Designs for orchestra

All three share one premise. Today the sandbox reads and writes `~/.gemini/antigravity-cli`, so a
prompt-injected agent can read the refresh token. It also has an easy way to send it out: it can
put it in a commit or a comment on GitHub, which every task is allowed to reach.

### (a) The daemon holds the refresh token and mints an access token per run

The daemon stores the refresh token as a new auth source. Before each run it calls the token
endpoint and writes an access-token-only file into a per-run agy state directory: `{"token":
{"access_token":…,"token_type":"Bearer","expiry":…},"auth_method":"consumer","id_token_email":…}`.
After the run it takes back any token agy rotated.

- **Feasible (observed):** agy accepts that file, and never needs the refresh token while the
  access token is valid.
- **"Take back a rotated token" is unnecessary.** With no refresh token, agy never refreshes, so
  nothing rotates in the sandbox.
- **Run length is capped at about 55 minutes.** agy does not reload a replaced file. A longer run
  fails with exit 1 after the 60-second interactive-login wait. Orchestra could treat that like a
  usage limit and resume with `--conversation` and a fresh token. That needs agy's conversation
  state to survive between per-run directories, while the token file differs.
- **Per-run state** needs a per-run `HOME` or a bind mount over `~/.gemini/antigravity-cli`.
  `GEMINI_HOME` does not move the token.
- **Terms: this is the conduct the terms forbid.** The daemon is third-party software using
  Antigravity's OAuth credentials, and the account risks suspension.

### (a′) Like (a), but agy itself does every refresh (recommended)

The daemon keeps a **vault** agy state directory: a `HOME` that only the daemon user can read,
holding the file from a normal `agy login --no-browser`. Before each run it does the following:

1. If the vault token has less than about 60 minutes left, run the vault's own unmodified agy to
   refresh it, outside any sandbox, with no prompt and no agent: `HOME=<vault> agy usage`. agy
   refreshes the token and writes it back (observed). agy only refreshes inside its 5-minute
   margin, so to get a full hour the daemon would first set the vault file's `expiry` to the past.
   That edits agy's file, which is a small hack.
2. Copy the access token, `expiry`, `auth_method` and `id_token_email` into the per-run file,
   leaving out `refresh_token`.

Pros and cons:

- **Pros:**
  - The refresh token never enters a sandbox.
  - Every call to Google's token endpoint is made by the official agy binary.
  - No orchestra code speaks OAuth.
  - Rotation is handled by agy in the vault.
- **Cons:**
  - The same 55-minute cap as (a).
  - It depends on an undocumented file format, which an agy update can change. The changelog
    already mentions a "legacy" format.
  - The daemon briefly handles an access token on its way into agy. Whether that is "using
    credentials … within third-party software" is not settled. It is far closer to "running the
    unmodified harness" than (a) or (b).
  - Re-authentication stays manual: run `agy login --no-browser` against the vault after a
    revocation, a scope change, or a Workspace session expiry.
- **Feasibility:** high, all observed: the file format, the access-only behaviour, `agy usage`
  persisting the refresh, and the 5-minute margin.

### (b) kleis injects the token at the proxy

The sandbox's file holds a placeholder access token with a far-future `expiry`. kleis swaps the
`Authorization` header on Google hosts for a real access token, which it mints from a refresh
token it holds.

- **Can agy's Google traffic go through kleis? Yes (observed).**
  - Everything went through `HTTPS_PROXY` (CONNECT). That covers `oauth2.googleapis.com`,
    `www.googleapis.com`, `daily-cloudcode-pa.googleapis.com` and `play.googleapis.com`.
  - agy trusted a private CA given in `SSL_CERT_FILE`, so it does no certificate pinning.
  - Those are exactly the variables orchestra already sets under kleis (`Orchestra/Kleis.lean`,
    `launch`).
  - The changelog also says agy honours `HTTP(S)_PROXY`, `ALL_PROXY` and `NO_PROXY`.
- **The placeholder works (observed).** `"expiry":"2099-01-01T00:00:00Z"` made agy send the
  placeholder on all 7 requests of a run and never call the token endpoint.
- **Pros:**
  - The sandbox holds no Google credential at all, and runs have no 55-minute limit.
  - It is the model orchestra already uses for GitHub, and kleis's audit log records every
    request.
- **Cons:**
  - kleis needs a new credential kind: refresh with a client ID and secret, cache until expiry, and
    attach to a list of Google hosts. Whether kleis has one could not be checked here.
  - Google, not the sandbox, has to be allowed to reach those hosts. That is also an egress channel
    for the agent (inferred).
  - **The worst position under the terms.** A third-party proxy both refreshes with Antigravity's
    client and rewrites the runtime's requests. That is closest to "using … OAuth tokens …
    outside the official Antigravity runtime" and "bypassing the runtime".
- **Feasibility:** technically high. In practice it is a high-risk route to an account suspension.

### (c) Status quo: a file the agent can read, documented

#243 as it stands: sign in on the host, and the sandbox has the state directory read-write.

- **Pros:**
  - Fully within the terms.
  - No run-length limit, since agy refreshes as needed.
  - No new code.
- **Cons:** the agent can read the refresh token and send it out. It stays valid until the user
  revokes it in their Google account, because `agy logout` does not revoke. The damage is limited
  to the Antigravity entitlement and the account's `cloud-platform` access. The second one matters
  if the account owns Cloud projects.
- **Mitigation:** use a separate Google account for orchestra that owns no Cloud projects, and
  revoke at <https://myaccount.google.com/connections> after an incident.

### Recommendation

1. **Ship (c) now**, as #243 does, with the warning above in the README: use a dedicated account,
   and revoke it in the Google account rather than with `agy logout`.
2. **Build (a′) next**, as an `agy` auth source of kind `vault` (or `google_signin`). It takes the
   refresh token out of the sandbox and leaves every token-endpoint call to agy. Handle the cap
   explicitly:
   - Refresh the vault token before every run.
   - Recognise agy's `authentication failed or timed out` exit after about 55 minutes as a
     resumable auth expiry, not a task failure.
   - Resume with `--conversation` and a fresh token.
3. **Do not build (a) or (b) for subscription sign-ins.** They work technically, but they are the
   conduct Google has suspended Antigravity accounts for. (b) is the right design only for
   credentials whose terms allow a proxy, such as a Gemini API key, where kleis could hold
   `GEMINI_API_KEY` the way it holds GitHub tokens.

Re-check all of this after agy updates. The file format, the 5-minute margin, and the missing
mid-run reload are all undocumented.

## 6. Operating (a′)

What orchestra does, as built:

- **The vault** is the directory a `google_signin` source names: agy's home for the sign-in, read
  by the daemon only. It is never granted to a sandbox and never carried into a pod. It has to be a
  directory of its own in `agy` in orchestra's data directory, such as
  `~/.local/share/orchestra/agy/vault`, but not in `agy/runs`. Links are resolved before the check.
  landrun refuses every grant that reaches orchestra's data directory.
- **The agy that refreshes** is `~/.local/bin/agy` of the daemon's home, or the source's
  `agy_binary`. It is never looked up on `PATH`. It is refused when it lies in a directory a sandbox
  may write (`TaskRunner.agentWritableDirs`), as written or with links resolved, or when any link
  on the way to it does (a sandbox could point that link at a shell), since it runs with the vault
  as its home.
  `orchestra usage --refresh` checks the same. A task whose own configuration file grants write
  access to the `agy` one of its `google_signin` sources runs, or to a directory above it, is
  refused before it starts. Any other task's grants count as writable from then on, so an `agy`
  they reach is refused afterwards as well: they are kept in `agy/sandbox-writable.json` in
  orchestra's data directory (written whole, under a lock), which every process that runs agy with
  a sign-in reads, the daemon after a restart and `orchestra usage --refresh` included.
- **Refreshing.** Before each run, and every 30 minutes, the daemon reads the vault's token file.
  When the access token has less than 50 minutes left, it moves `expiry` into the past and runs
  `HOME=<vault> AGY_CLI_FORCE_FILE_TOKEN_STORAGE=true AGY_CLI_DISABLE_AUTO_UPDATE=true agy usage`,
  outside any sandbox, in a process group of its own, and with a two-minute limit. At the limit
  the group is killed, and output a leftover process still holds open is not waited for. A lock
  file in the vault (`.orchestra-vault.lock`, `flock`) keeps the daemon and
  `orchestra usage --refresh` from refreshing at once. Then it reads the file again. If agy did not
  refresh the token, orchestra puts the file back as it was and reports what agy said. An
  `invalid_grant` is reported as a revoked or expired sign-in, together with the command that signs
  in again. That command names agy by its absolute path as configured (links unresolved, so it
  outlasts an update, and checked as above), never as a bare `agy`: the first
  `agy` on `PATH` may be one a sandbox wrote (`~/.elan/bin` comes first in the container image),
  and it would run with the vault as its home. A vault in the wrong place gets no lock file.
- **The run's file** is built from an allowlist of fields: `access_token`, `token_type`,
  `expiry`, `auth_method` and `id_token_email`. It is mode `0600`, in the run's own directory under
  `agy/runs` in orchestra's data directory (mode `0700`). Under landrun it is at
  `.gemini/antigravity-cli/antigravity-oauth-token` of the run's home, written beside that path and
  renamed into place, and refused if anything is there already, a link included. In a pod it is
  written to the same path of the pod's home over `kubectl exec`, from memory
  (`Session.putHomeFile`, which refuses links on the way).
- **The 55-minute cap.** A run is stopped (`SIGTERM`) at the first output after `expiry` minus
  seven minutes. It is then continued with `--conversation <id>`, a fresh token and a short
  prompt saying the run was paused, at most 24 times. A run that ends with agy's
  `authentication failed or timed out` or `refresh token is not set` is continued the same way.
  The parts share one log. The last part's result is the run's, with the turns, time and cost of
  the parts before it added, so a continuation is not counted as an attempt and its turns are not
  lost.
- **A token that stops working early.** When a part lapses before its stop time, the sign-in may
  have been revoked while the vault's token still looks fresh. The next token is then refreshed
  by agy whatever its expiry. A failed refresh ends the task with the sign-in command and is
  recorded in the status. A refreshed token that stops working early again ends it too.
- **Status.** `orchestra usage` shows each `google_signin` source: valid or not, the account,
  until when the access token is good, when agy last refreshed it, and the last error.
  `--refresh` checks it now.

**On a host.** Sign in once as the daemon's user:

```
VAULT=~/.local/share/orchestra/agy/vault
mkdir -p $VAULT && chmod 700 $VAULT
HOME=$VAULT AGY_CLI_FORCE_FILE_TOKEN_STORAGE=true ~/.local/bin/agy login --no-browser
```

Use the `agy` the daemon runs (`~/.local/bin/agy`, or the source's `agy_binary`) by its absolute
path, not a bare `agy` from `PATH`, which may be one a sandbox wrote. orchestra's messages print
the command with that path filled in.

Then remove any sign-in from the daemon's own `~/.gemini/antigravity-cli` (`agy logout`):
orchestra refuses to start a `google_signin` run beside one, because every agy sandbox can read
it. Run `orchestra usage --refresh` to check.

**In Kubernetes.** The daemon and its vault stay where the daemon runs. If the daemon itself runs
in a pod, the vault has to be on a volume only that pod mounts, for example a small
`ReadWriteOnce` claim at `~/.local/share/orchestra/agy/vault`. Sign in with `kubectl exec` into the
daemon's pod, using the same command. Agent pods get only the per-run token file. Their image
must not contain a sign-in of its own in `~/.gemini/antigravity-cli`.

**Manual check: a continued run after its home is gone.** Each part of a run has a home of its own,
which is removed when the part ends. agy writes its conversations and `brain` artifacts through
the links into the shared `~/.gemini/antigravity-cli`, so a continuation reads them there. The
tests check this with files. They cannot check whether agy records `$HOME`-based absolute paths
inside a conversation. To check that against a real agy:

1. Start an agy task on a `google_signin` source whose prompt makes agy write a plan or another
   artifact (it lands in `~/.gemini/antigravity-cli/brain/<conversation>/`).
2. Either let it run past about 50 minutes, or set the vault's `expiry` to 12 minutes from now
   first, so that the run is stopped and continued within a few minutes.
3. In the task's log, check that the continuation (`continuing conversation …`) reads or updates
   that artifact without a "no such file" error from a path under `agy/runs/run-…`.

A failure there would mean agy keeps absolute paths of the home it ran in. The fix would then be a
home path that stays the same for every part of a run.

## Sources

**Google and Antigravity:**

- Google, *Using OAuth 2.0 to Access Google APIs*, section "Refresh token expiration":
  <https://developers.google.com/identity/protocols/oauth2#expiration>
- Google, *OAuth 2.0 for iOS & Desktop Apps* (installed-app clients):
  <https://developers.google.com/identity/protocols/oauth2/native-app>
- Google Workspace Admin Help, *Set session length for Google Cloud services*:
  <https://knowledge.workspace.google.com/admin/security/set-session-length-for-google-cloud-services>
  (formerly <https://support.google.com/a/answer/9368756>)
- Google Antigravity Additional Terms of Service, section 6: <https://antigravity.google/terms>
- Antigravity CLI troubleshooting (keyring and file storage):
  <https://antigravity.google/docs/cli/troubleshooting/>

**Reports of enforcement:**

- InfoWorld, *Google limits Antigravity bans to the coding tool, spells out banned agent setups*:
  <https://infoworld.com/article/4255695/google-limits-antigravity-bans-to-the-coding-tool-spells-out-banned-agent-setups.html>
- Google AI developer forum, *Important Reminder: Antigravity Terms of Service (Section 6) & Recent
  Gemini Access Suspensions*:
  <https://discuss.ai.google.dev/t/important-reminder-antigravity-terms-of-service-section-6-recent-gemini-access-suspensions/125193>
- Examples of suspensions after third-party OAuth use:
  <https://discuss.ai.google.dev/t/paid-pro-subscriber-banned-instantly-for-testing-opencode-oauth/124403>,
  <https://discuss.ai.google.dev/t/account-restricted-without-warning-google-ai-ultra-oauth-via-openclaw/122778>

**agy itself:**

- The agy 1.5.28 binary from
  <https://antigravity-cli-auto-updater-974169037036.us-central1.run.app/manifests/linux_amd64.json>,
  sha512 `0114379…bc11`.
- Its `agy changelog`, its logs, and the probes described above.
