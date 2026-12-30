import { describe, expect, it } from "vitest";
import indexHtml from "../index.html?raw";

// The dashboard sends `Content-Security-Policy` with `script-src 'self'` and `style-src 'self'`
// (`Dashboard.contentSecurityPolicy`): a browser runs no script and applies no style written into
// the page itself. The app shell is the one page, so it carries neither. Styles React sets on an
// element go through the CSSOM, which the policy does not restrict.
describe("index.html under the dashboard's Content-Security-Policy", () => {
  it("loads every script from a file", () => {
    const scripts = [...indexHtml.matchAll(/<script\b([^>]*)>([\s\S]*?)<\/script>/gi)];
    expect(scripts.length).toBeGreaterThan(0);
    for (const [, attrs, body] of scripts) {
      expect(attrs ?? "").toMatch(/\ssrc="\//);
      expect((body ?? "").trim()).toBe("");
    }
  });

  it("has no inline style and no event handler attribute", () => {
    expect(indexHtml).not.toMatch(/<style\b/i);
    expect(indexHtml).not.toMatch(/\sstyle\s*=/i);
    expect(indexHtml).not.toMatch(/\son[a-z]+\s*=/i);
  });
});
