import { memo, useEffect, useMemo, useRef, useState } from "react";
import type { ReactNode } from "react";
import type { LogEvent } from "../api";
import { truncate } from "../format";
import { Markdown } from "./Markdown";

/** Cap on how much of a single stdout/stderr blob is rendered inline.

    Sized for a task log, where a blob is the output of a command and a runaway one would wedge
    the page. A conversation is the other case — there the blob is the model's prose, and 4000
    characters is an ordinary long answer — so the chat raises it; see `maxBlob`. */
const MAX_BLOB = 4000;

function clamp(text: string, max: number): string {
  return text.length <= max ? text : `${text.slice(0, max)}\n… ${text.length - max} more characters`;
}

/**
 * One log line: what kind of event it was, then the event.
 *
 * The kind sits in a fixed left column and is right-aligned against the body, so the eye can
 * run down the boundary between them and find the tool calls without reading any of the text.
 * Its colour comes from the same five sections used for status everywhere else.
 */
function Entry({ kind, tone = "", children }: { kind: string; tone?: string; children: ReactNode }) {
  return (
    <div className="log-entry">
      <div className={`log-kind ${tone}`}>{kind}</div>
      <div className="log-body">{children}</div>
    </div>
  );
}

/**
 * Renders a tool call's input.
 *
 * Tools differ enough that a generic JSON dump is unreadable for the common ones, so the few
 * fields that carry the meaning — the command, the path, the pattern — are pulled out and
 * everything else falls back to compact JSON.
 */
function ToolInput({ input, maxBlob }: { input: Record<string, unknown>; maxBlob: number }) {
  const str = (key: string): string => {
    const v = input[key];
    return typeof v === "string" ? v : "";
  };
  const command = str("command");
  const filePath = str("file_path") || str("filePath");
  const pattern = str("pattern");
  const description = str("description");

  if (command) {
    return (
      <>
        {description && <div className="log-meta">{description}</div>}
        <pre>{clamp(command, maxBlob)}</pre>
      </>
    );
  }
  if (filePath) return <div className="log-meta">{filePath}</div>;
  if (pattern) return <div className="log-meta">pattern: {pattern}</div>;
  if (description) return <div className="log-meta">{description}</div>;
  return <pre>{truncate(JSON.stringify(input), 280)}</pre>;
}

/**
 * What a folded thought shows: its first line without the heading and emphasis marks around it,
 * cut to fit. Stripped by hand: `/^[#*\s]+|\*+$/` rescans a run of `*`s from each of its
 * positions, quadratic in a line that the model wrote and nothing bounds.
 */
export function thoughtPreview(firstLine: string): string {
  let i = 0;
  while (i < firstLine.length && /[#*\s]/.test(firstLine[i] ?? "")) i++;
  let j = firstLine.length;
  while (j > i && firstLine[j - 1] === "*") j--;
  return truncate(firstLine.slice(i, j), 160);
}

/**
 * A thought: one line of it, opening onto the whole.
 *
 * Thinking is often the longest thing in a turn and rarely what the reader came for, but it is
 * the only place the *why* of a tool call is written down — so it is in the trace, folded. The
 * first line is the preview because the model's summaries lead with their point.
 */
function Thought({ text, maxBlob }: { text: string; maxBlob: number }) {
  const [open, setOpen] = useState(false);
  const firstLine = text.trim().split("\n", 1)[0] ?? "";
  const more = text.trim().length > firstLine.length;
  return (
    <Entry kind="thinking" tone="k-think">
      {more ? (
        <>
          <button
            type="button"
            className="log-think-toggle"
            aria-expanded={open}
            onClick={() => setOpen(!open)}
          >
            <span className="log-tools-caret" aria-hidden="true">
              {open ? "▾" : "▸"}
            </span>
            {open ? "" : thoughtPreview(firstLine)}
          </button>
          {open && <Markdown className="log-think" text={clamp(text, maxBlob)} />}
        </>
      ) : (
        <Markdown className="log-think" text={clamp(text, maxBlob)} />
      )}
    </Entry>
  );
}

function LogEntry({ event, maxBlob }: { event: LogEvent; maxBlob: number }) {
  switch (event.type) {
    case "init":
      return (
        <Entry kind="start">
          {event.model ?? "unknown model"}
          <div className="log-meta">session {truncate(event.session_id ?? "", 12)}</div>
        </Entry>
      );

    case "system":
      return <Entry kind="system">{event.subtype ?? ""}</Entry>;

    case "assistant": {
      const item = event.item ?? {};
      if (item.type === "thinking") return <Thought text={item.text ?? ""} maxBlob={maxBlob} />;
      if (item.type === "tool_use")
        return (
          <Entry kind="tool" tone="k-tool">
            <span className="log-tool">{item.name ?? "?"}</span>
            <ToolInput input={item.input ?? {}} maxBlob={maxBlob} />
          </Entry>
        );
      if (item.type === "text")
        return (
          <Entry kind="says" tone="k-text">
            <Markdown text={clamp(item.text ?? "", maxBlob)} />
          </Entry>
        );
      return (
        <Entry kind={item.type ?? "unknown"}>{truncate(JSON.stringify(item), 240)}</Entry>
      );
    }

    case "tool_result": {
      const stdout = event.stdout ?? "";
      const stderr = event.stderr ?? "";
      return (
        <Entry kind="output">
          {stdout && <pre>{clamp(stdout, maxBlob)}</pre>}
          {stderr && (
            <>
              <div className="log-meta log-err">stderr</div>
              <pre>{clamp(stderr, maxBlob)}</pre>
            </>
          )}
        </Entry>
      );
    }

    case "result": {
      const subtype = event.subtype ?? "";
      const failed = subtype.startsWith("error");
      const parts: string[] = [];
      if (event.num_turns != null) parts.push(`${event.num_turns} turns`);
      if (event.duration_ms != null) parts.push(`${Math.floor(event.duration_ms / 1000)}s`);
      if (event.total_cost_usd != null) parts.push(`$${event.total_cost_usd}`);
      return (
        <Entry kind={subtype || "result"} tone={failed ? "k-err" : "k-text"}>
          {event.result &&
            (failed ? (
              <pre>{clamp(event.result, maxBlob)}</pre>
            ) : (
              <Markdown text={clamp(event.result, maxBlob)} />
            ))}
          {parts.length > 0 && <div className="log-meta">{parts.join(" · ")}</div>}
        </Entry>
      );
    }

    default:
      return (
        <Entry kind={event.type ?? "unknown"}>{truncate(JSON.stringify(event), 240)}</Entry>
      );
  }
}

/** Is this event a tool being called, or a tool answering? */
function isToolwork(event: LogEvent): boolean {
  return event.type === "tool_result" || (event.type === "assistant" && event.item?.type === "tool_use");
}

function isThought(event: LogEvent): boolean {
  return event.type === "assistant" && event.item?.type === "thinking";
}

/**
 * `system` subtypes worth a line of their own. The same allow-list as
 * `StreamFormat.noteworthySystemSubtypes`, for the same reason: the CLI emits some seventy
 * subtypes, nearly all bookkeeping, and adds more with most releases.
 */
const NOTEWORTHY_SYSTEM = new Set([
  "api_error",
  "api_retry",
  "compact_boundary",
  "model_fallback",
  "model_refusal_fallback",
  "model_refusal_no_fallback",
  "permission_denied",
  "notification",
]);

/**
 * Is this the agent's bookkeeping rather than part of its trace?
 *
 * Hook progress, task progress, state changes — and, in logs written before thinking was asked
 * for, `thinking_tokens`, which was the only trace thinking left. An `unknown` is a line type
 * nobody taught the parser, which is not something to put in front of a reader either; and a
 * `rate_limit` is recorded for the usage monitor, never for display.
 */
function isNoise(event: LogEvent): boolean {
  if (event.type === "system") return !NOTEWORTHY_SYSTEM.has(event.subtype ?? "");
  return event.type === "unknown" || event.type === "rate_limit";
}

/** `s` without its whitespace: what two renderings of the same text agree on. */
function squashed(s: string): string {
  return s.replace(/\s+/g, "");
}

/**
 * The events with the final result's text dropped where it only repeats what came before it.
 *
 * Claude's `result` carries the turn's last message again, for a caller that reads only the
 * result. In a trace that already shows the message it is the same answer twice. A message can be
 * several text blocks, each its own event, so what is compared against is every block the agent
 * has said since it last did anything else; and an echo is the end of that, so a result holding
 * only the last block goes too. A failure keeps its text: there it is the error, not an echo.
 * Mirrors `StreamFormat.spokenAfter` and `StreamFormat.withoutEchoedResult`.
 */
export function withoutEchoedResults(events: LogEvent[]): LogEvent[] {
  let said = "";
  return events.map((event) => {
    if (
      event.type === "result" &&
      !(event.subtype ?? "").startsWith("error") &&
      event.result &&
      said !== "" &&
      squashed(said).endsWith(squashed(event.result))
    ) {
      said = "";
      return { ...event, result: "" };
    }
    if (event.type === "assistant" && event.item?.type === "text") said += event.item.text ?? "";
    // Thinking and bookkeeping come between the blocks of one message; anything else ends it.
    else if (!isThought(event) && !isNoise(event)) said = "";
    return event;
  });
}

function plural(n: number, noun: string): string {
  return `${n} ${noun}${n === 1 ? "" : "s"}`;
}

/**
 * What a folded run had in it, in a few words. The count is the part worth seeing at a glance —
 * that work happened, and how much — with the detail one click away.
 */
function summarise(events: LogEvent[]): string {
  const thoughts = events.filter(isThought).length;
  const calls = events.filter((e) => e.type === "assistant" && e.item?.type === "tool_use").length;
  const results = events.filter((e) => e.type === "tool_result").length;
  const noise = events.filter(isNoise);
  const parts: string[] = [];
  if (thoughts > 0) parts.push(thoughts === 1 ? "thought" : `thought ${thoughts}×`);
  // A run with results but no calls is a torn transcript, not nothing — but it is not evidence
  // of calls either, so it says what it actually has.
  if (calls > 0) parts.push(`called ${plural(calls, "tool")}`);
  else if (results > 0) parts.push(plural(results, "tool result"));
  if (parts.length > 0) return parts.join(" · ");
  const kinds = [...new Set(noise.map((e) => e.subtype || e.event_type || e.type || "?"))];
  return `${plural(noise.length, "system event")}: ${truncate(kinds.join(", "), 120)}`;
}

/**
 * A run of events behind one line saying what was in it.
 *
 * In a conversation it folds the agent's working — thoughts, tool calls and their output — because
 * that is not the conversation: a turn that reads six files to answer one question is six calls
 * and six blobs of output around one sentence, and left open the sentence is what you have to hunt
 * for. In a task log it folds only the agent's bookkeeping, which is noise in either.
 */
function FoldedRun({ events, maxBlob }: { events: LogEvent[]; maxBlob: number }) {
  const [open, setOpen] = useState(false);
  return (
    <div className="log-tools">
      <button
        type="button"
        className="log-tools-toggle"
        aria-expanded={open}
        onClick={() => setOpen(!open)}
      >
        <span className="log-tools-caret" aria-hidden="true">
          {open ? "▾" : "▸"}
        </span>
        {summarise(events)}
      </button>
      {open && events.map((event, i) => <LogEntry key={i} event={event} maxBlob={maxBlob} />)}
    </div>
  );
}

/**
 * The task log, pinned to the bottom while the reader is already there.
 *
 * A running task appends events every couple of seconds. Scrolling back up to read something
 * must not be undone by the next frame, so the scroll is only forced when the reader was
 * within a few pixels of the end when the update arrived.
 *
 * `flow` turns all of that off — the panel, the box, and the pinning — for a caller that draws
 * several of these as part of its own page. A chat transcript is that caller: a conversation is
 * continuous prose, and every turn arriving as a bordered card with its own scrollbar reads as a
 * stack of documents rather than as something someone said. It also costs: each block would read
 * `scrollHeight` on every frame, a synchronous layout per block, for a page that has exactly one
 * place worth pinning to — the window.
 */
/**
 * Memoised: a conversation draws one per agent turn, and every frame of a live turn would
 * otherwise draw all the earlier ones again, which do not change.
 */
export const LogView = memo(function LogView({
  events,
  total,
  truncated,
  empty = "This task has no log file.",
  flow = false,
  collapseTools = false,
  maxBlob = MAX_BLOB,
  onShowEarlier,
}: {
  events: LogEvent[];
  total: number;
  truncated: boolean;
  /** Ask for more of the log than the tail shown; offered while `truncated`. */
  onShowEarlier?: (() => void) | undefined;
  /** Draw as part of the caller's page — no panel, no scroll box, no pinning. */
  flow?: boolean;
  /** Fold each run of the agent working — thoughts, tool calls, their output — behind a line
      saying what it did. Bookkeeping is folded either way. */
  collapseTools?: boolean;
  /** How much of one blob to render before cutting it. See `MAX_BLOB`. */
  maxBlob?: number;
  /** What to say when there is nothing to show. Only the page knows why there isn't. */
  empty?: string;
}) {
  const ref = useRef<HTMLDivElement>(null);
  const pinned = useRef(true);

  useEffect(() => {
    if (flow) return;
    const el = ref.current;
    if (el && pinned.current) el.scrollTop = el.scrollHeight;
  }, [events, flow]);

  // Consecutive folded events become one run; everything else stays one entry per event. What
  // folds depends on the reader: in a conversation, everything that is the agent working; in a
  // task log, only its bookkeeping — the tool calls there are what the log is for. Noise never
  // splits a run of work, so in a conversation it folds into whichever run it falls in.
  // Above the early return below, as a hook has to be.
  const runs = useMemo(() => {
    const folds = (event: LogEvent) =>
      isNoise(event) || (collapseTools && (isToolwork(event) || isThought(event)));
    const out: { folded: boolean; events: LogEvent[] }[] = [];
    for (const event of withoutEchoedResults(events)) {
      const folded = folds(event);
      const last = out[out.length - 1];
      if (last && last.folded === folded) last.events.push(event);
      else out.push({ folded, events: [event] });
    }
    return out;
  }, [events, collapseTools]);

  if (events.length === 0) {
    return <p className="empty">{empty}</p>;
  }

  const onScroll = () => {
    const el = ref.current;
    if (el) pinned.current = el.scrollHeight - el.scrollTop - el.clientHeight < 8;
  };


  return (
    <div className={flow ? "log-plain" : "panel"}>
      {truncated && (
        <div className="caption">
          Showing the last {events.length} of {total} events. The tail follows as the task runs.
          {onShowEarlier && (
            <>
              {" "}
              <button className="text-button" onClick={onShowEarlier}>
                Show earlier events
              </button>
            </>
          )}
        </div>
      )}
      <div className={flow ? "log log-flow" : "log"} ref={ref} onScroll={onScroll}>
        {runs.map((run, i) =>
          // Log events are append-only and carry no id, so position is a stable key here:
          // index `i` always names the same run for as long as the tail window holds.
          run.folded ? (
            <FoldedRun key={i} events={run.events} maxBlob={maxBlob} />
          ) : (
            run.events.map((event, j) => (
              <LogEntry key={`${i}-${j}`} event={event} maxBlob={maxBlob} />
            ))
          ),
        )}
      </div>
    </div>
  );
});
