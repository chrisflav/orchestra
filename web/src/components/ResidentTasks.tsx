import type { ResidentDetail, ResidentTask, ResidentTasksToday } from "../api";
import { usd } from "../format";
import { Empty, List, Row } from "./List";
import { Section } from "./Page";
import { Status } from "./Status";

/** What the tasks spent of what they were given, how many of `limit`, and what that allows a day. */
export function tasksLabel(t: ResidentTasksToday, limit?: number | null): string {
  const of = typeof limit === "number" ? ` of ${limit}` : "";
  const notes = [
    `${t.count}${of} task${(limit ?? t.count) === 1 ? "" : "s"}`,
    t.unknownCost > 0 ? `${t.unknownCost} with cost not fully known` : null,
    t.ceiling !== null ? `policy allows ${usd(t.ceiling)} a day` : null,
  ].filter((n) => n !== null);
  const least = t.unknownCost > 0 ? "at least " : "";
  return `${least}${usd(t.spent)} / ${usd(t.budget)} (${notes.join(", ")})`;
}

export function totalLabel(r: Pick<ResidentDetail, "tasksToday" | "totalSpentToday">): string {
  if (r.totalSpentToday === undefined) return "—";
  return `${(r.tasksToday?.unknownCost ?? 0) > 0 ? "at least " : ""}${usd(r.totalSpentToday)}`;
}

export function costLabel(t: ResidentTask): string {
  if (t.spent === null) return `cost unknown, budget ${usd(t.budget)}`;
  return `${t.costComplete ? "" : "at least "}${usd(t.spent)} / ${usd(t.budget)}`;
}

/** The tasks a resident queued today, each with what it cost. */
export function ResidentTasks({ tasks }: { tasks: ResidentTasksToday }) {
  return (
    <Section title="Tasks queued today" meta={`${tasks.count}`}>
      <List>
        {tasks.items.length === 0 ? (
          <Empty>It has queued no tasks today.</Empty>
        ) : (
          tasks.items.map((t) => (
            <Row
              key={t.id}
              to={`/tasks/${encodeURIComponent(t.id)}`}
              title={t.label}
              end={<Status status={t.status} />}
              meta={[costLabel(t), t.runs > 1 ? `${t.runs} runs` : null]}
            />
          ))
        )}
      </List>
    </Section>
  );
}
