import { describe, expect, it } from "vitest";
import type { LogEvent } from "../api";
import { withoutEchoedResults } from "./LogView";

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
