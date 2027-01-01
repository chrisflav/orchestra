import { useState } from "react";
import { setResidentMaxTasks, UnauthorizedError } from "../api";
import type { ResidentDetail } from "../api";
import { useAuth } from "../auth";
import { errorMessage, parseCount } from "../format";
import { Section } from "./Page";
import { looksLikeASlip } from "./ResidentBudget";
import type { BudgetPhase } from "./ResidentBudget";
import { Time } from "./Time";

type Limit = Pick<ResidentDetail, "maxTasksPerDay" | "configuredMaxTasksPerDay" | "maxTasksSetAt">;

/** The form as it looks in a given phase, apart from what it does. */
export function ResidentTaskLimitView({
  limit,
  typed,
  phase,
  onType,
  onSave,
  onReset,
}: {
  limit: Limit;
  /** What the box holds, or `null` while nobody has touched it and it shows the one in force. */
  typed: string | null;
  phase: BudgetPhase;
  onType: (text: string) => void;
  onSave: () => void;
  onReset: () => void;
}) {
  const busy = phase.kind === "busy";
  const setAt = limit.maxTasksSetAt ?? null;
  const configured = limit.configuredMaxTasksPerDay ?? null;
  return (
    <form
      className="budget-form"
      onSubmit={(e) => {
        e.preventDefault();
        onSave();
      }}
    >
      <div className="cancel">
        <input
          type="text"
          inputMode="numeric"
          aria-label="Tasks it may queue per day"
          value={typed ?? String(limit.maxTasksPerDay ?? "")}
          disabled={busy}
          onChange={(e) => onType(e.target.value)}
        />
        <span className="cancel-note">tasks per day</span>
        <button className="cancel-button" type="submit" disabled={busy || typed === null}>
          Save
        </button>
        {setAt !== null && (
          <button className="cancel-button" type="button" disabled={busy} onClick={onReset}>
            Use configured{configured !== null && ` (${configured})`}
          </button>
        )}
      </div>
      <p className="cancel-note">
        {setAt === null ? (
          "From its spawn policy."
        ) : (
          <>
            Set here <Time iso={setAt} />, in place of the configured one.
          </>
        )}{" "}
        How many tasks the resident may queue a day; 0 stops it from queueing. A change holds at
        once, and tasks already queued today stay queued and count.
      </p>
      {phase.kind === "said" && (
        <p
          className={phase.bad ? "cancel-note bad" : "cancel-note"}
          role={phase.bad ? "alert" : "status"}
        >
          {phase.text}
        </p>
      )}
    </form>
  );
}

/**
 * Change how many tasks a resident may queue a day, from its page.
 *
 * Shown to the operator only, as the server refuses everyone else, and only for a resident that
 * queues under a spawn policy. The page is live, so the new number arrives over the stream.
 */
export function ResidentTaskLimit({ resident }: { resident: ResidentDetail }) {
  const { authenticated, onUnauthorized } = useAuth();
  const [typed, setTyped] = useState<string | null>(null);
  const [phase, setPhase] = useState<BudgetPhase>({ kind: "idle" });
  const inForce = resident.maxTasksPerDay;
  // `undefined`: a backend that does not have the route.
  if (authenticated !== true || inForce === null || inForce === undefined) return null;

  const run = async (limit: number | null) => {
    setPhase({ kind: "busy" });
    try {
      const text = await setResidentMaxTasks(resident.name, limit);
      setTyped(null);
      setPhase({ kind: "said", text, bad: false });
    } catch (err: unknown) {
      if (err instanceof UnauthorizedError) {
        onUnauthorized();
        return;
      }
      setPhase({ kind: "said", text: errorMessage(err), bad: true });
    }
  };

  return (
    <Section title="Tasks per day">
      <ResidentTaskLimitView
        limit={resident}
        typed={typed}
        phase={phase}
        onType={setTyped}
        onSave={() => {
          if (typed === null) return;
          const parsed = parseCount(typed);
          if ("error" in parsed) setPhase({ kind: "said", text: parsed.error, bad: true });
          else if (
            // From 0, which switched queueing off, any number is more than five times as many.
            inForce === 0 ||
            !looksLikeASlip(parsed.count, inForce) ||
            window.confirm(
              `Let ${resident.name} queue ${parsed.count} tasks a day? It is ${inForce} now.`,
            )
          ) {
            void run(parsed.count);
          }
        }}
        onReset={() => void run(null)}
      />
    </Section>
  );
}
