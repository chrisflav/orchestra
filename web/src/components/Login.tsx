import { useEffect, useState } from "react";
import type { FormEvent } from "react";
import { useAuth } from "../auth";
import { errorMessage } from "../format";
import { ThemeToggle } from "../theme";
import { Mark } from "./Mark";

/**
 * The login screen.
 *
 * A real `<form>` with a `password` input, so browsers and password managers treat it as one:
 * the field is masked, offered for saving, and submitted on Enter. The value goes straight to
 * `signIn` and is never stored — the server answers with a cookie.
 *
 * The hint below the button names where the password comes from, because the most common way
 * to arrive here is having just started the server and not read its output.
 *
 * When the server has an OpenID Connect provider configured, a second button sits beside the
 * form. It is a plain link rather than a `fetch`: the flow is a series of top-level navigations
 * through the provider's own pages, and it ends with the server redirecting back here holding a
 * session cookie. A login that did not work comes back as `?oidc_error=<reason>`, one of a few
 * fixed words; it is turned into a sentence here and then taken out of the address bar, so a
 * reload does not repeat a stale complaint.
 *
 * When the server has switched the password login off, which it only does with a provider
 * configured, the form and its hint are left out and the provider's button is the whole screen:
 * a form the server would refuse is only a way to get an error.
 */
const oidcFailed = "The login could not be completed. The server log says why.";

const oidcErrors: Record<string, string> = {
  unavailable: "The login provider could not be reached. Try again.",
  denied: "The login provider did not sign you in.",
  expired: "That login had expired or was started in another browser. Please try again.",
  failed: oidcFailed,
  forbidden: "You signed in, but that account is not allowed into this dashboard.",
  busy: "Too many logins were started from your address. Wait a minute and try again.",
};

function takeOidcError(passwordLogin: boolean): string | null {
  const url = new URL(window.location.href);
  const reason = url.searchParams.get("oidc_error");
  if (reason === null) return null;
  url.searchParams.delete("oidc_error");
  window.history.replaceState(window.history.state, "", url.pathname + url.search + url.hash);
  return oidcErrorMessage(reason, passwordLogin);
}

/** The sentence for the `oidc_error` reason word the server redirected back with. The word comes
 *  from the URL, so only the table's own keys count: anything else is the generic failure. */
export function oidcErrorMessage(reason: string, passwordLogin: boolean): string {
  if (reason === "unavailable" && passwordLogin) {
    return "The login provider could not be reached. Try again, or use the password.";
  }
  return Object.prototype.hasOwnProperty.call(oidcErrors, reason) ? oidcErrors[reason]! : oidcFailed;
}

export function Login() {
  const { signIn, oidc, passwordLogin } = useAuth();
  const [password, setPassword] = useState("");
  const [error, setError] = useState<string | null>(null);
  const [busy, setBusy] = useState(false);

  useEffect(() => {
    const message = takeOidcError(passwordLogin);
    if (message !== null) setError(message);
  }, [passwordLogin]);

  const onSubmit = async (event: FormEvent) => {
    event.preventDefault();
    if (busy) return;
    setBusy(true);
    setError(null);
    try {
      const ok = await signIn(password);
      if (!ok) {
        setError("That password was not accepted.");
        setPassword("");
      }
    } catch (err: unknown) {
      setError(errorMessage(err));
    } finally {
      setBusy(false);
    }
  };

  return (
    <div className="gate">
      <div className="gate-corner">
        <ThemeToggle />
      </div>
      <div className="gate-card">
        <div className="gate-mark">
          <Mark size={30} />
        </div>
        <h1 className="gate-title">Orchestra</h1>
        <p className="gate-note">Sign in to watch the queue.</p>

        {passwordLogin ? (
          <form className="gate-form" onSubmit={(e) => void onSubmit(e)}>
            <label className="gate-label" htmlFor="password">
              Password
            </label>
            <input
              id="password"
              name="password"
              className="gate-input"
              type="password"
              autoComplete="current-password"
              autoFocus
              value={password}
              onChange={(e) => setPassword(e.target.value)}
              disabled={busy}
            />
            {error !== null && (
              <p className="gate-error" role="alert">
                {error}
              </p>
            )}
            <button className="gate-button" type="submit" disabled={busy || password === ""}>
              {busy ? "Signing in…" : "Sign in"}
            </button>
          </form>
        ) : (
          error !== null && (
            <p className="gate-error" role="alert">
              {error}
            </p>
          )
        )}

        {oidc !== null && (
          <>
            {passwordLogin && <p className="gate-or">or</p>}
            <a
              className={passwordLogin ? "gate-button gate-button-alt" : "gate-button gate-button-only"}
              href={oidc.loginUrl}
            >
              Log in with {oidc.name}
            </a>
          </>
        )}

        {passwordLogin && (
          <p className="gate-hint">
            <code>orchestra dashboard</code> prints the password when it generates one, and keeps
            it in <code>&lt;data&gt;/dashboard.secret</code>.
          </p>
        )}
      </div>
    </div>
  );
}
