import { Component, memo, useMemo } from "react";
import type { ReactNode } from "react";

/**
 * The agent's prose, rendered as the Markdown it was written in.
 *
 * Models answer in Markdown — headings, lists, fenced code, tables — and shown as plain text the
 * answer reads as its own source: asterisks around every emphasis, pipes where a table should be.
 *
 * Deliberately small, and deliberately not `innerHTML`. Everything here becomes a React element,
 * so a string from the model — which is a string from whatever the model read — can only ever be
 * text: no raw HTML, no `javascript:` links. What it covers is what agents actually write; what it
 * does not cover falls through as a paragraph, which is what it would have been before.
 */

type Block =
  | { kind: "heading"; level: number; text: string }
  | { kind: "code"; lang: string; text: string }
  | { kind: "quote"; lines: string[] }
  | { kind: "list"; ordered: boolean; start: number; items: string[][] }
  | { kind: "table"; head: string[]; rows: string[][] }
  | { kind: "rule" }
  | { kind: "para"; lines: string[] };

/*
 * These run on every line, and a line is as long as the model made it, so none of them may
 * backtrack over it: no two quantifiers next to each other that could take the same characters,
 * and no `(.*)$`, which fails on a line holding a U+2028 and then retries from every split. The
 * rest of a line is `[\s\S]*`, which cannot fail; what cannot be said that way is done by hand.
 */
const FENCE = /^ {0,3}(`{3,}|~{3,})\s*([^`\s]*)/;
const HEADING = /^ {0,3}(#{1,6})(?:\s|$)/;
const RULE = /^ {0,3}([-*_])(\s*\1){2,}\s*$/;
const BULLET = /^(\s*)([-*+])\s+([\s\S]*)/;
const NUMBERED = /^(\s*)(\d{1,9})[.)]\s+([\s\S]*)/;
const QUOTE = /^ {0,3}>\s?([\s\S]*)/;

/**
 * A heading's text: what follows its `#`s, without the optional closing run of `#`s, which only
 * closes the heading when whitespace comes before it (`# C#` is about C#).
 */
function headingText(rest: string): string {
  const s = rest.trim();
  let j = s.length;
  while (j > 0 && s[j - 1] === "#") j--;
  if (j === 0) return "";
  return j < s.length && /\s/.test(s[j - 1] ?? "") ? s.slice(0, j).trimEnd() : s;
}

/**
 * The most columns a table may have. Every row is drawn with as many cells as its head, so the
 * head's width multiplies the row count: unbounded, `"|".repeat(n)` over `n` one-pipe rows is
 * `n²` cells from `3n` characters. Bounded, a table is at most this many cells per line.
 */
const MAX_COLUMNS = 64;

/**
 * The cells of the line under a table's head — dashes, each optionally colon-aligned — or null
 * if it is not one.
 */
function tableRule(line: string): string[] | null {
  let s = line.trim();
  if (s.startsWith("|")) s = s.slice(1);
  if (s.endsWith("|")) s = s.slice(0, -1);
  const cells = s.split("|");
  return cells.every((c) => /^:?-+:?$/.test(c.trim())) ? cells : null;
}

function isBlank(line: string): boolean {
  return line.trim() === "";
}

function tableCells(line: string): string[] {
  let s = line.trim();
  if (s.startsWith("|")) s = s.slice(1);
  if (s.endsWith("|") && !s.endsWith("\\|")) s = s.slice(0, -1);
  // Split by hand on the pipes no backslash escapes: a lookbehind, `(?<!\\)\|`, is a syntax
  // error to Safari before 16.4, and would fail the whole bundle there.
  const cells: string[] = [];
  let start = 0;
  for (let i = 0; i < s.length; i++) {
    if (s[i] === "|" && s[i - 1] !== "\\") {
      cells.push(s.slice(start, i));
      start = i + 1;
    }
  }
  cells.push(s.slice(start));
  return cells.map((c) => c.trim().replace(/\\\|/g, "|"));
}

/**
 * The head of the table that `line` starts, with `next` its rule, or null if it starts none. As
 * in GFM, the rule must have as many cells as the head, so `a | b` over `---` is no table.
 */
function tableHead(line: string, next: string | undefined): string[] | null {
  if (next === undefined || !line.includes("|")) return null;
  const rule = tableRule(next);
  if (!rule || rule.length > MAX_COLUMNS) return null;
  const head = tableCells(line);
  return head.length === rule.length ? head : null;
}

/** Does `line` start a block other than a paragraph? Ends a paragraph that runs into it. */
function startsBlock(line: string, next: string | undefined): boolean {
  return (
    FENCE.test(line) ||
    HEADING.test(line) ||
    RULE.test(line) ||
    QUOTE.test(line) ||
    BULLET.test(line) ||
    NUMBERED.test(line) ||
    tableHead(line, next) !== null
  );
}

function indentOf(line: string): number {
  return line.length - line.trimStart().length;
}

/** Split Markdown into its blocks. Exported for its own sake: it is the part with the logic. */
export function parseBlocks(source: string): Block[] {
  const lines = source.replace(/\r\n?/g, "\n").split("\n");
  // `""` past the end: a blank line is exactly what the end of the text behaves like.
  const at = (j: number): string => lines[j] ?? "";
  const blocks: Block[] = [];
  let i = 0;
  while (i < lines.length) {
    const line = at(i);
    const next = i + 1 < lines.length ? at(i + 1) : undefined;
    if (isBlank(line)) {
      i++;
      continue;
    }

    const fence = FENCE.exec(line);
    if (fence) {
      const marker = fence[1] ?? "```";
      const body: string[] = [];
      i++;
      while (i < lines.length && !at(i).trimStart().startsWith(marker)) body.push(at(i++));
      i++; // the closing fence, or past the end of an unclosed one
      blocks.push({ kind: "code", lang: fence[2] ?? "", text: body.join("\n") });
      continue;
    }

    const heading = HEADING.exec(line);
    if (heading) {
      blocks.push({
        kind: "heading",
        level: (heading[1] ?? "#").length,
        text: headingText(line.slice(heading[0].length)),
      });
      i++;
      continue;
    }

    if (RULE.test(line)) {
      blocks.push({ kind: "rule" });
      i++;
      continue;
    }

    if (QUOTE.test(line)) {
      const quoted: string[] = [];
      for (let m = QUOTE.exec(at(i)); i < lines.length && m; m = QUOTE.exec(at(++i)))
        quoted.push(m[1] ?? "");
      blocks.push({ kind: "quote", lines: quoted });
      continue;
    }

    const head = tableHead(line, next);
    if (head) {
      const rows: string[][] = [];
      i += 2;
      // A row is cut to the head's width; the cells it lacks are drawn empty.
      while (i < lines.length && !isBlank(at(i)) && at(i).includes("|"))
        rows.push(tableCells(at(i++)).slice(0, head.length));
      blocks.push({ kind: "table", head, rows });
      continue;
    }

    const bullet = BULLET.exec(line);
    const numbered = NUMBERED.exec(line);
    const first = bullet ?? numbered;
    if (first) {
      const ordered = !bullet;
      const marker = ordered ? NUMBERED : BULLET;
      const indent = (first[1] ?? "").length;
      const items: string[][] = [];
      // An item is its first line and everything after it indented past the marker, which is how
      // a nested list or a continued paragraph stays inside the item it belongs to.
      while (i < lines.length) {
        const cur = at(i);
        const m = marker.exec(cur);
        if (m && (m[1] ?? "").length === indent) {
          items.push([m[3] ?? ""]);
          i++;
          continue;
        }
        const item = items[items.length - 1];
        if (!item) break;
        if (isBlank(cur)) {
          // A blank line ends the list unless what follows carries on with it.
          const after = i + 1 < lines.length ? at(i + 1) : undefined;
          const continues =
            after !== undefined &&
            !isBlank(after) &&
            (marker.exec(after)?.[1]?.length === indent || indentOf(after) > indent);
          if (!continues) break;
          item.push("");
          i++;
          continue;
        }
        if (indentOf(cur) > indent) {
          item.push(cur.slice(Math.min(indent + 2, indentOf(cur))));
          i++;
          continue;
        }
        // A line at the list's own indent that is not an item: a lazy continuation of the item,
        // unless it starts something else.
        if (startsBlock(cur, i + 1 < lines.length ? at(i + 1) : undefined)) break;
        // Only the indent goes: two trailing spaces are still a hard break.
        item.push(cur.trimStart());
        i++;
      }
      blocks.push({ kind: "list", ordered, start: ordered ? Number(first[2]) : 1, items });
      continue;
    }

    const para: string[] = [];
    while (
      i < lines.length &&
      !isBlank(at(i)) &&
      (para.length === 0 || !startsBlock(at(i), i + 1 < lines.length ? at(i + 1) : undefined))
    )
      para.push(at(i++));
    blocks.push({ kind: "para", lines: para });
  }
  return blocks;
}

/** Only links that go somewhere ordinary are made links; anything else stays text. */
function safeHref(href: string): string | null {
  return /^(https?:|mailto:)/i.test(href) ? href : null;
}

/**
 * Everything inline but code spans, which `inline` scans for by hand.
 *
 * Every alternative stops at the first character that ends it — a run of text in a link stops at
 * a bracket, emphasis at its own delimiter — so no attempt reads further than the next place it
 * could end, and a long run of unclosed openers costs a pass rather than a pass per opener. A
 * link's target stops at a `[` for the same reason: otherwise every `[a](` in `"[a](".repeat(n)`
 * reads to the end of the text looking for its `)`.
 * Code spans cannot be written that way: closing one takes a run of exactly as many backticks,
 * which a regex can only say with a backreference that, on a long unclosed run, is cubic.
 */
const INLINE =
  /(`+)|\*\*([\s\S]+?)\*\*|__([\s\S]+?)__|\*([^*\s][^*]*?)\*|_([^_\s][^_]*?)_(?!\w)|~~([\s\S]+?)~~|\[([^\][]+)\]\(([^)\s[]+)\)|(https?:\/\/[^\s<>()]+[^\s<>().,;:!?'"])/g;

/**
 * Where each code span in `text` closes: given an opening run of `length` backticks at `at`, the
 * start of the next run of exactly that length, or -1 if there is none and the run is literal.
 *
 * Linear over the whole text, however many runs ask: the runs are listed once, by length, and
 * each length's list is walked forward only, since openers are asked about in order.
 */
function codeSpanCloser(text: string): (at: number, length: number) => number {
  const runs = new Map<number, number[]>();
  for (let i = text.indexOf("`"); i !== -1; ) {
    let j = i;
    while (text[j] === "`") j++;
    const list = runs.get(j - i);
    if (list) list.push(i);
    else runs.set(j - i, [i]);
    i = text.indexOf("`", j);
  }
  const next = new Map<number, number>();
  return (at, length) => {
    const list = runs.get(length);
    if (!list) return -1;
    let k = next.get(length) ?? 0;
    while (k < list.length && (list[k] ?? 0) <= at) k++;
    next.set(length, k);
    return list[k] ?? -1;
  };
}

/** Render the inline syntax of one block's text. */
export function inline(text: string, key = "i"): ReactNode[] {
  const out: ReactNode[] = [];
  let closer: ((at: number, length: number) => number) | undefined;
  let from = 0; // the start of the text not yet emitted
  let at = 0; // where to look next
  let n = 0;
  for (;;) {
    // One regex for every call, so its cursor is set before each search: the calls below for
    // nested emphasis use it too.
    INLINE.lastIndex = at;
    const m = INLINE.exec(text);
    if (!m) break;
    const k = `${key}-${n}`;
    let end = m.index + m[0].length;
    at = end;
    let node: ReactNode = null;
    if (m[1] !== undefined) {
      closer ??= codeSpanCloser(text);
      const close = closer(m.index, m[1].length);
      // Unclosed, the run is only backticks; text after it is still read for other syntax.
      if (close === -1) continue;
      node = <code key={k}>{text.slice(end, close).replace(/^ (.*) $/, "$1")}</code>;
      end = at = close + m[1].length;
    } else if (m[5] !== undefined && /\w/.test(text[m.index - 1] ?? "")) {
      // `snake_case_names` are not emphasis: an `_` that opens one follows no word character.
      // Checked here rather than with a lookbehind, which older Safari cannot parse at all.
      at = m.index + 1;
      continue;
    } else if (m[2] !== undefined || m[3] !== undefined) {
      node = <strong key={k}>{inline(m[2] ?? m[3] ?? "", k)}</strong>;
    } else if (m[4] !== undefined || m[5] !== undefined) {
      node = <em key={k}>{inline(m[4] ?? m[5] ?? "", k)}</em>;
    } else if (m[6] !== undefined) {
      node = <del key={k}>{inline(m[6], k)}</del>;
    } else if (m[7] !== undefined) {
      const href = safeHref(m[8] ?? "");
      if (!href) continue;
      node = (
        <a key={k} href={href} target="_blank" rel="noreferrer noopener">
          {inline(m[7], k)}
        </a>
      );
    } else if (m[9] !== undefined) {
      node = (
        <a key={k} href={m[9]} target="_blank" rel="noreferrer noopener">
          {m[9]}
        </a>
      );
    }
    if (m.index > from) out.push(text.slice(from, m.index));
    out.push(node);
    from = end;
    n++;
  }
  if (from < text.length) out.push(text.slice(from));
  return out;
}

/** A paragraph's lines, with a hard break wherever the source ended one with two spaces. */
function paragraph(lines: string[], key: string): ReactNode[] {
  return lines.flatMap((line, j) => {
    const text = line.trim();
    if (j === lines.length - 1) return inline(text, `${key}-${j}`);
    // A backslash that breaks the line is syntax, not text; on the last line it is only text.
    // `\\` is an escaped backslash, so only an odd run of them ends in a break.
    let run = 0;
    while (text[text.length - 1 - run] === "\\") run++;
    const backslash = run % 2 === 1;
    const parts = inline(backslash ? text.slice(0, -1) : text, `${key}-${j}`);
    return [...parts, line.endsWith("  ") || backslash ? <br key={`${key}-br${j}`} /> : " "];
  });
}

/**
 * How deeply quotes and lists may nest before what is inside them is shown as it was written.
 *
 * Each level is parsed from the one around it, so the nesting is recursion, and text is not
 * bounded by what a person would write: `"- ".repeat(10000)` is ten thousand nested lists, which
 * is a stack overflow and, with it, the whole dashboard. Past this, a `pre` holds the rest.
 */
const MAX_DEPTH = 12;

/** The blocks of `source`, nested `depth` levels down — or, past `MAX_DEPTH`, `source` itself. */
function renderNested(source: string, key: string, depth: number): ReactNode[] {
  if (depth > MAX_DEPTH) return [<pre key={key}>{source}</pre>];
  return renderBlocks(parseBlocks(source), key, depth);
}

function renderBlocks(blocks: Block[], key: string, depth: number): ReactNode[] {
  return blocks.map((b, i) => {
    const k = `${key}-${i}`;
    switch (b.kind) {
      case "heading": {
        // Kept inside the log's own scale: an `h1` from the model is not a page heading.
        const Tag = `h${Math.min(b.level + 2, 6)}` as "h3" | "h4" | "h5" | "h6";
        return <Tag key={k}>{inline(b.text, k)}</Tag>;
      }
      case "code":
        return (
          <pre key={k} data-lang={b.lang || undefined}>
            <code>{b.text}</code>
          </pre>
        );
      case "quote":
        return <blockquote key={k}>{renderNested(b.lines.join("\n"), k, depth + 1)}</blockquote>;
      case "list": {
        const items = b.items.map((item, j) => {
          const source = item.join("\n");
          if (depth + 1 > MAX_DEPTH)
            return <li key={j}>{renderNested(source, `${k}-${j}`, depth + 1)}</li>;
          const [lead, ...rest] = parseBlocks(source);
          // An item's leading paragraph is its text, not a `p`, which would space the list apart.
          return (
            <li key={j}>
              {lead?.kind === "para"
                ? [
                    ...paragraph(lead.lines, `${k}-${j}`),
                    ...renderBlocks(rest, `${k}-${j}-r`, depth + 1),
                  ]
                : renderBlocks(lead ? [lead, ...rest] : [], `${k}-${j}`, depth + 1)}
            </li>
          );
        });
        return b.ordered ? (
          <ol key={k} start={b.start === 1 ? undefined : b.start}>
            {items}
          </ol>
        ) : (
          <ul key={k}>{items}</ul>
        );
      }
      case "table":
        return (
          <div key={k} className="md-table">
            <table>
              <thead>
                <tr>
                  {b.head.map((c, j) => (
                    <th key={j}>{inline(c, `${k}-h${j}`)}</th>
                  ))}
                </tr>
              </thead>
              <tbody>
                {b.rows.map((row, r) => (
                  <tr key={r}>
                    {/* Only the cells the row has: padded to the head, `|` rows under a wide
                        head would be (head width × input) cells. */}
                    {row.map((c, j) => (
                      <td key={j}>{inline(c, `${k}-${r}-${j}`)}</td>
                    ))}
                  </tr>
                ))}
              </tbody>
            </table>
          </div>
        );
      case "rule":
        return <hr key={k} />;
      case "para":
        return <p key={k}>{paragraph(b.lines, k)}</p>;
    }
  });
}

/** `text` as React elements. Exported for the tests, which have no DOM to render into. */
export function renderMarkdown(text: string): ReactNode[] {
  return renderBlocks(parseBlocks(text), "md", 0);
}

/**
 * Whatever `renderMarkdown` cannot draw is drawn as the text it was.
 *
 * Nothing in it is known to throw, but it runs over whatever the model wrote, and without this a
 * throw anywhere in it unmounts the whole dashboard rather than one message.
 */
class Fallback extends Component<{ text: string; children: ReactNode }, { failed: boolean }> {
  override state = { failed: false };

  static getDerivedStateFromError(): { failed: boolean } {
    return { failed: true };
  }

  override componentDidUpdate(prev: { text: string }): void {
    // A message that changes gets another try.
    if (this.state.failed && prev.text !== this.props.text) this.setState({ failed: false });
  }

  override render(): ReactNode {
    return this.state.failed ? <pre>{this.props.text}</pre> : this.props.children;
  }
}

/**
 * Parsed once per text, not once per render: a log re-renders on every event that arrives, and
 * every message in it would otherwise be parsed again each time.
 */
function Body({ text }: { text: string }) {
  return <>{useMemo(() => renderMarkdown(text), [text])}</>;
}

export const Markdown = memo(function Markdown({
  text,
  className = "",
}: {
  text: string;
  className?: string;
}) {
  return (
    <div className={`md ${className}`.trim()}>
      <Fallback text={text}>
        <Body text={text} />
      </Fallback>
    </div>
  );
});
