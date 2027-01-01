import { afterEach, describe, expect, it, vi } from "vitest";
import { renderToStaticMarkup } from "react-dom/server";
import { AuthContext } from "../auth";
import { setResidentMaxTasks } from "../api";
import type { ResidentDetail } from "../api";
import { parseCount } from "../format";
import { ResidentTaskLimit, ResidentTaskLimitView } from "./ResidentTaskLimit";

const noop = () => {};
const configured = { maxTasksPerDay: 3, configuredMaxTasksPerDay: 3, maxTasksSetAt: null };
const set = { ...configured, maxTasksPerDay: 0, maxTasksSetAt: "2026-01-01T00:00:00Z" };

const view = (limit: typeof configured | typeof set, typed: string | null = null) =>
  renderToStaticMarkup(
    <ResidentTaskLimitView
      limit={limit}
      typed={typed}
      phase={{ kind: "idle" }}
      onType={noop}
      onSave={noop}
      onReset={noop}
    />,
  );

const withAuth = (authenticated: boolean | null, extra: Partial<ResidentDetail> = {}) =>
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
      <ResidentTaskLimit resident={{ name: "steward", ...set, ...extra } as ResidentDetail} />
    </AuthContext.Provider>,
  );

afterEach(() => vi.unstubAllGlobals());

describe("the resident task limit control", () => {
  it("shows the number in force, 0 included, and the way back only when it was set here", () => {
    expect(view(configured)).toContain('value="3"');
    expect(view(configured)).not.toContain("Use configured");
    expect(view(set)).toContain('value="0"');
    expect(view(set)).toContain("Use configured (3)");
  });

  it("offers Save once something was typed", () => {
    expect(view(set)).toMatch(/type="submit" disabled=""/);
    expect(view(set, "9")).not.toMatch(/type="submit" disabled=""/);
  });

  it("is shown to the operator session, for a resident that queues and a backend that has it", () => {
    expect(withAuth(true)).toContain("Tasks per day");
    expect(withAuth(false)).toBe("");
    expect(withAuth(null)).toBe("");
    expect(withAuth(true, { maxTasksPerDay: null })).toBe("");
    expect(withAuth(true, { maxTasksPerDay: undefined } as never)).toBe("");
  });

  it("PUTs a number, DELETEs to go back, and hands on what the server says", async () => {
    const fetchMock = vi.fn(async () => new Response('{"message":"Done."}', { status: 200 }));
    vi.stubGlobal("fetch", fetchMock);
    expect(await setResidentMaxTasks("steward", 0)).toBe("Done.");
    await setResidentMaxTasks("steward", null);
    const calls = fetchMock.mock.calls as unknown as [string, RequestInit][];
    expect(calls.map(([path, init]) => [path, init.method, init.body])).toEqual([
      ["/api/v1/residents/steward/max-tasks", "PUT", '{"maxTasksPerDay":0}'],
      ["/api/v1/residents/steward/max-tasks", "DELETE", undefined],
    ]);
  });
});

describe("parseCount", () => {
  it("takes whole numbers and refuses everything else", () => {
    expect(parseCount(" 12 ")).toEqual({ count: 12 });
    expect(parseCount("0")).toEqual({ count: 0 });
    for (const bad of ["", "five", "0x10", "1.5", "-3", "1e2"]) {
      expect(parseCount(bad)).toHaveProperty("error");
    }
  });
});
