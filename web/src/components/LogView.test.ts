import { describe, expect, it } from "vitest";
import type { LogEvent } from "../api";
import { expectLinear } from "../testing/growth";
import { thoughtPreview, withoutEchoedResults } from "./LogView";

const text = (t: string): LogEvent => ({ type: "assistant", item: { type: "text", text: t } });
const thought: LogEvent = { type: "assistant", item: { type: "thinking", text: "hmm" } };
const tool: LogEvent = { type: "tool_result", stdout: "ok" };
const result = (r: string, subtype = "success"): LogEvent => ({ type: "result", subtype, result: r });
const resultOf = (events: LogEvent[]) => {
  const out = withoutEchoedResults(events);
  return out[out.length - 1]?.result;
};

describe("withoutEchoedResults", () => {
  it("drops a result that repeats the last message", () => {
    expect(resultOf([text("Done.\n"), result("Done.")])).toBe("");
  });

  it("drops a result that repeats every block of a message", () => {
    const events = [
      text("old"),
      tool,
      text("First."),
      thought,
      text("Second."),
      result("First.\nSecond."),
    ];
    expect(resultOf(events)).toBe("");
    expect(resultOf([...events.slice(0, -1), result("Second.")])).toBe("");
  });

  it("keeps a result that says something else", () => {
    expect(resultOf([text("First."), text("Second."), result("First.")])).toBe("First.");
    expect(resultOf([text("old"), tool, result("old")])).toBe("old");
  });

  it("keeps an error whatever it says", () => {
    expect(resultOf([text("boom"), result("boom", "error_during_execution")])).toBe("boom");
  });
});

describe("thoughtPreview", () => {
  it("drops the heading and emphasis marks around the first line", () => {
    expect(thoughtPreview("## **Planning the fix**")).toBe("Planning the fix");
    expect(thoughtPreview("***")).toBe("");
    expect(thoughtPreview("a*b")).toBe("a*b");
  });

  it("is linear in a line of stars that ends in something else", () => {
    // `/\*+$/` rescanned the run from each of its stars: 40k took 8.6 s.
    const line = (n: number) => "a" + "*".repeat(n) + "x";
    expect(thoughtPreview(line(40000))).toHaveLength(161);
    expectLinear(25000, (n) => thoughtPreview(line(n)), 100);
    expectLinear(25000, (n) => thoughtPreview("*".repeat(n) + "a" + "*".repeat(n)), 100);
  });
});
