import { afterEach, describe, expect, it, vi } from "vitest";
import { renderToStaticMarkup } from "react-dom/server";
import { AuthContext } from "../auth";
import { setResidentBudget } from "../api";
import type { ResidentSummary } from "../api";
import { parseUsd } from "../format";
import { looksLikeASlip, ResidentBudget, ResidentBudgetView } from "./ResidentBudget";

const noop = () => {};
const configured = { budgetPerDay: 3, configuredBudgetPerDay: 3, budgetSetAt: null };
const set = { budgetPerDay: 7.5, configuredBudgetPerDay: 3, budgetSetAt: "2026-01-01T00:00:00Z" };

const view = (budget: typeof configured | typeof set, typed: string | null = null) =>
  renderToStaticMarkup(
    <ResidentBudgetView
      budget={budget}
      typed={typed}
      phase={{ kind: "idle" }}
      onType={noop}
      onSave={noop}
      onReset={noop}
    />,
  );

const withAuth = (authenticated: boolean | null, extra: Partial<ResidentSummary> = {}) =>
  renderToStaticMarkup(
    <AuthContext.Provider
      value={{
        authenticated,
        oidc: null,
        passwordLogin: true,
        signIn: async () => false,
        signOut: async () => {},
        onUnauthorized: noop,
      }}
    >
      <ResidentBudget resident={{ name: "steward", ...set, ...extra } as ResidentSummary} />
    </AuthContext.Provider>,
  );

afterEach(() => vi.unstubAllGlobals());

describe("the resident budget control", () => {
  it("shows the budget in force, and the way back only when it is not the configured one", () => {
    expect(view(configured)).toContain('value="3"');
    expect(view(configured)).not.toContain("Use configured");
    expect(view(set)).toContain('value="7.5"');
    expect(view(set)).toContain("Use configured ($3.00)");
  });

  it("offers Save once something was typed", () => {
    expect(view(set)).toMatch(/type="submit" disabled=""/);
    expect(view(set, "9")).not.toMatch(/type="submit" disabled=""/);
    expect(view(set, "9")).toContain('value="9"');
  });

  it("is shown to the operator session, for a configured resident and a backend that has it", () => {
    expect(withAuth(true)).toContain("Daily budget");
    expect(withAuth(false)).toBe("");
    expect(withAuth(null)).toBe("");
    expect(withAuth(true, { budgetPerDay: null })).toBe("");
    const { configuredBudgetPerDay: _, ...older } = set;
    expect(withAuth(true, { ...older, configuredBudgetPerDay: undefined } as never)).toBe("");
  });

  it("asks again before an amount more than five times the one in force", () => {
    expect(looksLikeASlip(500, 50)).toBe(true);
    expect(looksLikeASlip(250, 50)).toBe(false);
    expect(looksLikeASlip(5, 50)).toBe(false);
    expect(looksLikeASlip(500, null)).toBe(false);
  });

  it("PUTs an amount, DELETEs to go back, and hands on what the server says", async () => {
    const fetchMock = vi.fn(async () => new Response('{"message":"Done."}', { status: 200 }));
    vi.stubGlobal("fetch", fetchMock);
    expect(await setResidentBudget("steward", 12.5)).toBe("Done.");
    await setResidentBudget("steward", null);
    const calls = fetchMock.mock.calls as unknown as [string, RequestInit][];
    expect(calls.map(([path, init]) => [path, init.method, init.body])).toEqual([
      ["/api/v1/residents/steward/budget", "PUT", '{"budgetPerDay":12.5}'],
      ["/api/v1/residents/steward/budget", "DELETE", undefined],
    ]);
  });
});

describe("parseUsd", () => {
  it("takes amounts and refuses everything else", () => {
    expect(parseUsd(" 12.50 ")).toEqual({ amount: 12.5 });
    for (const bad of ["", "five", "0x10", "1,50", "$5", "0", "0.001", "-3", "1e999"]) {
      expect(parseUsd(bad)).toHaveProperty("error");
    }
  });
});
