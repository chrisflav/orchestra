import { renderToStaticMarkup } from "react-dom/server";
import { MemoryRouter } from "react-router";
import { describe, expect, it } from "vitest";
import type { ResidentTask, ResidentTasksToday } from "../api";
import { costLabel, ResidentTasks, tasksLabel, totalLabel } from "./ResidentTasks";

const task: ResidentTask = {
  id: "q-1",
  label: "orchestra#7",
  status: "done",
  spent: 5.4,
  costComplete: true,
  budget: 9,
  runs: 1,
};
const day: ResidentTasksToday = {
  count: 1,
  spent: 5.4,
  unknownCost: 0,
  budget: 9,
  ceiling: null,
  items: [task],
};

describe("what a resident's tasks spent", () => {
  it("names spend, budget, number and ceiling", () => {
    expect(tasksLabel(day)).toBe("$5.40 / $9.00 (1 task)");
    expect(tasksLabel({ ...day, count: 3, ceiling: 30 })).toBe(
      "$5.40 / $9.00 (3 tasks, policy allows $30.00 a day)",
    );
    expect(totalLabel({ tasksToday: day, totalSpentToday: 7.5 })).toBe("$7.50");
    expect(tasksLabel(day, 5)).toBe("$5.40 / $9.00 (1 of 5 tasks)");
    expect(tasksLabel(day, null)).toBe("$5.40 / $9.00 (1 task)");
  });

  it("does not pass an unknown cost off as nothing", () => {
    const unknown = { ...day, unknownCost: 1 };
    expect(tasksLabel(unknown)).toBe("at least $5.40 / $9.00 (1 task, 1 with cost not fully known)");
    expect(totalLabel({ tasksToday: unknown, totalSpentToday: 7.5 })).toBe("at least $7.50");
    expect(costLabel({ ...task, spent: null, costComplete: false })).toBe(
      "cost unknown, budget $9.00",
    );
    expect(costLabel({ ...task, costComplete: false })).toBe("at least $5.40 / $9.00");
  });

  it("lists each task, linked", () => {
    const html = renderToStaticMarkup(
      <MemoryRouter>
        <ResidentTasks tasks={{ ...day, items: [{ ...task, runs: 2 }] }} />
      </MemoryRouter>,
    );
    expect(html).toContain('href="/tasks/q-1"');
    expect(html).toContain("2 runs");
  });
});
