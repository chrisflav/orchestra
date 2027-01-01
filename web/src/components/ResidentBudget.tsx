import { useState } from "react";
import { setResidentBudget, UnauthorizedError } from "../api";
import type { ResidentSummary } from "../api";
import { useAuth } from "../auth";
import { errorMessage, parseUsd, usd } from "../format";
import { Section } from "./Page";
import { Time } from "./Time";

export type BudgetPhase =
  | { kind: "idle" }
  | { kind: "busy" }
  | { kind: "said"; text: string; bad: boolean };

type Budget = Pick<ResidentSummary, "budgetPerDay" | "configuredBudgetPerDay" | "budgetSetAt">;

/** Whether `amount` is so far above the budget in force that it may be a slip, like 500 for 50. */
export function looksLikeASlip(amount: number, inForce: number | null | undefined): boolean {
  return typeof inForce === "number" && amount > 5 * inForce;
}

/** The form as it looks in a given phase, apart from what it does. */
export function ResidentBudgetView({
  budget,
  typed,
  phase,
  onType,
  onSave,
  onReset,
}: {
  budget: Budget;
  /** What the box holds, or `null` while nobody has touched it and it shows the one in force. */
  typed: string | null;
  phase: BudgetPhase;
  onType: (text: string) => void;
  onSave: () => void;
  onReset: () => void;
}) {
  const busy = phase.kind === "busy";
  const setAt = budget.budgetSetAt ?? null;
  const configured = budget.configuredBudgetPerDay ?? null;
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
          inputMode="decimal"
          aria-label="Daily budget in USD"
          value={typed ?? String(budget.budgetPerDay ?? "")}
          disabled={busy}
          onChange={(e) => onType(e.target.value)}
        />
        <span className="cancel-note">USD per day</span>
        <button className="cancel-button" type="submit" disabled={busy || typed === null}>
          Save
        </button>
        {setAt !== null && (
          <button className="cancel-button" type="button" disabled={busy} onClick={onReset}>
            Use configured{configured !== null && ` (${usd(configured)})`}
          </button>
        )}
      </div>
      <p className="cancel-note">
        {setAt === null ? (
          "From configuration."
        ) : (
          <>
            Set here <Time iso={setAt} />, in place of the configured one.
          </>
        )}{" "}
        A change holds from the next turn on; to stop spending now, pause the resident. Tasks the resident queues have budgets of their own.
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
 * Change a resident's daily budget, from its page.
 *
 * Shown to the operator only, as the server refuses everyone else, and only for a resident that
 * configuration still names. The page is live, so the new figure arrives over the stream.
 */
export function ResidentBudget({ resident }: { resident: ResidentSummary }) {
  const { authenticated, onUnauthorized } = useAuth();
  const [typed, setTyped] = useState<string | null>(null);
  const [phase, setPhase] = useState<BudgetPhase>({ kind: "idle" });
  // `undefined`: a backend that does not have the route.
  if (
    authenticated !== true ||
    resident.budgetPerDay === null ||
    resident.configuredBudgetPerDay === undefined
  ) {
    return null;
  }

  const run = async (amount: number | null) => {
    setPhase({ kind: "busy" });
    try {
      const text = await setResidentBudget(resident.name, amount);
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
    <Section title="Daily budget">
      <ResidentBudgetView
        budget={resident}
        typed={typed}
        phase={phase}
        onType={setTyped}
        onSave={() => {
          if (typed === null) return;
          const parsed = parseUsd(typed);
          if ("error" in parsed) setPhase({ kind: "said", text: parsed.error, bad: true });
          else if (
            !looksLikeASlip(parsed.amount, resident.budgetPerDay) ||
            window.confirm(
              `Set the daily budget of ${resident.name} to ${usd(parsed.amount)}? It is ${usd(resident.budgetPerDay ?? 0)} now.`,
            )
          ) {
            void run(parsed.amount);
          }
        }}
        onReset={() => void run(null)}
      />
    </Section>
  );
}
