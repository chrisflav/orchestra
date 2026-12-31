import { afterEach, describe, expect, it, vi } from "vitest";
import { renderToStaticMarkup } from "react-dom/server";
import { AuthContext } from "../auth";
import { setScheduleTrust } from "../api";
import type { ResidentSchedule } from "../api";
import { ScheduleTrust, ScheduleTrustView } from "./ScheduleTrust";
import type { TrustPhase } from "./ScheduleTrust";

const schedule: ResidentSchedule = {
  id: 7,
  resident: "steward",
  kind: "cron",
  spec: "0 9 * * *",
  timezone: "UTC",
  prompt: "Digest the inbox.\nThen post the second line, too.",
  createdBy: "resident",
  createdAt: "2026-01-01T00:00:00Z",
  nextFire: null,
  lastFired: null,
  enabled: true,
  missed: "once",
  state: "scheduled",
  trusted: false,
};

const noop = () => {};
const view = (phase: TrustPhase, trusted = false) =>
  renderToStaticMarkup(
    <ScheduleTrustView
      schedule={{ ...schedule, trusted }}
      phase={phase}
      onTrust={noop}
      onUntrust={noop}
      onConfirm={noop}
      onCancel={noop}
    />,
  );

const withAuth = (authenticated: boolean | null) =>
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
      <ScheduleTrust resident="steward" schedule={schedule} />
    </AuthContext.Provider>,
  );

afterEach(() => vi.unstubAllGlobals());

describe("the schedule trust control", () => {
  it("offers Trust on an untrusted schedule and Untrust on a trusted one", () => {
    expect(view({ kind: "idle" })).toContain(">Trust<");
    expect(view({ kind: "idle" }, true)).toContain(">Untrust<");
  });

  it("asks before marking trusted, showing the whole prompt", () => {
    const html = view({ kind: "armed" });
    expect(html).toContain("Digest the inbox.\nThen post the second line, too.");
    expect(html).toContain("Mark trusted");
  });

  it("is shown to the operator session only", () => {
    expect(withAuth(true)).toContain(">Trust<");
    expect(withAuth(false)).toBe("");
    expect(withAuth(null)).toBe("");
  });

  it("PUTs the new mark to the schedule's trust route", async () => {
    const fetchMock = vi.fn(async () => new Response("{}", { status: 200 }));
    vi.stubGlobal("fetch", fetchMock);
    await setScheduleTrust("steward", 7, true);
    const [path, init] = fetchMock.mock.calls[0] as unknown as [string, RequestInit];
    expect(path).toBe("/api/v1/residents/steward/schedules/7/trust");
    expect(init.method).toBe("PUT");
    expect(init.credentials).toBe("same-origin");
    expect(init.body).toBe('{"trusted":true}');
  });
});
