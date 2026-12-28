import { afterEach, describe, expect, it, vi } from "vitest";
import { renderToStaticMarkup } from "react-dom/server";
import { AuthContext } from "../auth";
import { ThemeProvider } from "../theme";
import { checkSession } from "../api";
import type { OidcProvider } from "../api";
import { Login, oidcErrorMessage } from "./Login";

const provider: OidcProvider = { name: "pyle", loginUrl: "/api/oidc/login" };

const render = (oidc: OidcProvider | null, passwordLogin: boolean) =>
  renderToStaticMarkup(
    <AuthContext.Provider
      value={{
        authenticated: false,
        oidc,
        passwordLogin,
        signIn: async () => false,
        signOut: async () => {},
        onUnauthorized: () => {},
      }}
    >
      <ThemeProvider>
        <Login />
      </ThemeProvider>
    </AuthContext.Provider>,
  );

describe("the login screen", () => {
  it("shows the password form, and the provider beside it, by default", () => {
    const html = render(provider, true);
    expect(html).toContain('type="password"');
    expect(html).toContain("dashboard.secret");
    expect(html).toContain("Log in with pyle");
  });

  it("shows only the provider's button when the password login is switched off", () => {
    const html = render(provider, false);
    expect(html).not.toContain("<form");
    expect(html).not.toContain('type="password"');
    expect(html).not.toContain("dashboard.secret");
    expect(html).toContain('href="/api/oidc/login"');
    expect(html).toContain("Log in with pyle");
  });

  it("shows only the password form when there is no provider", () => {
    const html = render(null, true);
    expect(html).toContain('type="password"');
    expect(html).not.toContain("Log in with");
  });
});

describe("oidcErrorMessage", () => {
  it("names a known reason", () => {
    expect(oidcErrorMessage("forbidden", true)).toContain("not allowed");
  });

  it("falls back to the generic failure for a word that is not a reason", () => {
    const generic = oidcErrorMessage("no-such-reason", true);
    for (const word of ["__proto__", "constructor", "toString", "hasOwnProperty"]) {
      expect(oidcErrorMessage(word, true)).toBe(generic);
      expect(typeof oidcErrorMessage(word, false)).toBe("string");
    }
  });
});

describe("checkSession", () => {
  afterEach(() => {
    vi.unstubAllGlobals();
  });

  const answering = (body: unknown) =>
    vi.stubGlobal("fetch", async () => new Response(JSON.stringify(body), { status: 200 }));

  it("reads passwordLogin from the server", async () => {
    answering({ authenticated: false, oidc: provider, passwordLogin: false });
    expect(await checkSession()).toEqual({
      authenticated: false,
      oidc: provider,
      passwordLogin: false,
    });
  });

  it("takes a server that does not say as accepting the password", async () => {
    answering({ authenticated: true, oidc: null });
    expect((await checkSession()).passwordLogin).toBe(true);
  });
});
