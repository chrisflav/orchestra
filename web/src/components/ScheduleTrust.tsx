import { useState } from "react";
import { setScheduleTrust, UnauthorizedError } from "../api";
import type { ResidentSchedule } from "../api";
import { useAuth } from "../auth";
import { errorMessage } from "../format";

/** What the control is in the middle of, which is the only state it has. */
export type TrustPhase =
  | { kind: "idle" }
  /** Asked to mark trusted, not yet confirmed. */
  | { kind: "armed" }
  | { kind: "busy" }
  | { kind: "said"; text: string; bad: boolean };

/**
 * The control as it looks in a given phase, apart from what the buttons do.
 *
 * Marking a schedule trusted is the operator vouching for its prompt, so it asks first and shows
 * the whole prompt, not the first line the list shows. Marking one untrusted only narrows what it
 * can do and needs no question.
 */
export function ScheduleTrustView({
  schedule,
  phase,
  onTrust,
  onUntrust,
  onConfirm,
  onCancel,
}: {
  schedule: Pick<ResidentSchedule, "id" | "prompt" | "trusted">;
  phase: TrustPhase;
  onTrust: () => void;
  onUntrust: () => void;
  onConfirm: () => void;
  onCancel: () => void;
}) {
  if (phase.kind === "armed") {
    return (
      <span className="trust-confirm">
        <span className="cancel-ask">
          Deliver schedule #{schedule.id} as trusted? You vouch for this prompt:
        </span>
        <pre className="trust-prompt">{schedule.prompt}</pre>
        <span className="cancel">
          <button className="cancel-button danger" type="button" onClick={onConfirm}>
            Mark trusted
          </button>
          <button className="cancel-button" type="button" onClick={onCancel}>
            Keep untrusted
          </button>
        </span>
      </span>
    );
  }
  return (
    <span className="cancel">
      <button
        className="cancel-button"
        type="button"
        disabled={phase.kind === "busy"}
        onClick={schedule.trusted ? onUntrust : onTrust}
      >
        {schedule.trusted ? "Untrust" : "Trust"}
      </button>
      {phase.kind === "said" && (
        <span
          className={phase.bad ? "cancel-note bad" : "cancel-note"}
          role={phase.bad ? "alert" : "status"}
        >
          {phase.text}
        </span>
      )}
    </span>
  );
}

/**
 * Trust or untrust one schedule of a resident, from its list.
 *
 * Shown to the operator only: `authenticated` is the server's answer to "is this session the
 * operator", and the server refuses everyone else regardless. The list is live, so the new mark
 * arrives over the stream; nothing here rewrites it.
 */
export function ScheduleTrust({
  resident,
  schedule,
}: {
  resident: string;
  schedule: ResidentSchedule;
}) {
  const { authenticated, onUnauthorized } = useAuth();
  const [phase, setPhase] = useState<TrustPhase>({ kind: "idle" });
  if (authenticated !== true) return null;

  const run = async (trusted: boolean) => {
    setPhase({ kind: "busy" });
    try {
      await setScheduleTrust(resident, schedule.id, trusted);
      setPhase({ kind: "said", text: trusted ? "Marked trusted." : "Marked untrusted.", bad: false });
    } catch (err: unknown) {
      if (err instanceof UnauthorizedError) {
        onUnauthorized();
        return;
      }
      setPhase({ kind: "said", text: errorMessage(err), bad: true });
    }
  };

  return (
    <ScheduleTrustView
      schedule={schedule}
      phase={phase}
      onTrust={() => setPhase({ kind: "armed" })}
      onUntrust={() => void run(false)}
      onConfirm={() => void run(true)}
      onCancel={() => setPhase({ kind: "idle" })}
    />
  );
}
