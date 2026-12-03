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

const FENCE = /^ {0,3}(`{3,}|~{3,})\s*([^`\s]*)/;
const HEADING = /^ {0,3}(#{1,6})\s+(.*?)\s*#*\s*$/;
const RULE = /^ {0,3}([-*_])(\s*\1){2,}\s*$/;
const BULLET = /^(\s*)([-*+])\s+(.*)$/;
const NUMBERED = /^(\s*)(\d{1,9})[.)]\s+(.*)$/;
const QUOTE = /^ {0,3}>\s?(.*)$/;
const TABLE_RULE = /^\s*\|?\s*:?-{1,}:?\s*(\|\s*:?-{1,}:?\s*)*\|?\s*$/;

function isBlank(line: string): boolean {
  return line.trim() === "";
}

function tableCells(line: string): string[] {
  let s = line.trim();
  if (s.startsWith("|")) s = s.slice(1);
  if (s.endsWith("|") && !s.endsWith("\\|")) s = s.slice(0, -1);
  return s.split(/(?<!\\)\|/).map((c) => c.trim().replace(/\\\|/g, "|"));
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
    (line.includes("|") && next !== undefined && TABLE_RULE.test(next) && next.includes("-"))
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
      blocks.push({ kind: "heading", level: (heading[1] ?? "#").length, text: heading[2] ?? "" });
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

    if (line.includes("|") && next !== undefined && TABLE_RULE.test(next) && next.includes("-")) {
      const head = tableCells(line);
      const rows: string[][] = [];
      i += 2;
      while (i < lines.length && !isBlank(at(i)) && at(i).includes("|")) rows.push(tableCells(at(i++)));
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
        item.push(cur.trim());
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

const INLINE =
  /(`+)([\s\S]*?[^`])\1(?!`)|\*\*([\s\S]+?)\*\*|__([\s\S]+?)__|\*([^*\s][^*]*?)\*|(?<![\w])_([^_\s][^_]*?)_(?![\w])|~~([\s\S]+?)~~|\[([^\]]+)\]\(([^)\s]+)\)|(https?:\/\/[^\s<>()]+[^\s<>().,;:!?'"])/;

/** Render the inline syntax of one block's text. */
export function inline(text: string, key = "i"): ReactNode[] {
  const out: ReactNode[] = [];
  let rest = text;
  let n = 0;
  while (rest.length > 0) {
    const m = INLINE.exec(rest);
    if (!m) {
      out.push(rest);
      break;
    }
    if (m.index > 0) out.push(rest.slice(0, m.index));
    const k = `${key}-${n++}`;
    const strong = m[3] ?? m[4];
    const em = m[5] ?? m[6];
    if (m[2] !== undefined) out.push(<code key={k}>{m[2].replace(/^ (.*) $/, "$1")}</code>);
    else if (strong !== undefined) out.push(<strong key={k}>{inline(strong, k)}</strong>);
    else if (em !== undefined) out.push(<em key={k}>{inline(em, k)}</em>);
    else if (m[7] !== undefined) out.push(<del key={k}>{inline(m[7], k)}</del>);
    else if (m[8] !== undefined) {
      const href = safeHref(m[9] ?? "");
      out.push(
        href ? (
          <a key={k} href={href} target="_blank" rel="noreferrer noopener">
            {inline(m[8], k)}
          </a>
        ) : (
          m[0]
        ),
      );
    } else if (m[10] !== undefined)
      out.push(
        <a key={k} href={m[10]} target="_blank" rel="noreferrer noopener">
          {m[10]}
        </a>,
      );
    rest = rest.slice(m.index + m[0].length);
  }
  return out;
}

/** A paragraph's lines, with a hard break wherever the source ended one with two spaces. */
function paragraph(lines: string[], key: string): ReactNode[] {
  return lines.flatMap((line, j) => {
    const parts = inline(line.trim(), `${key}-${j}`);
    if (j === lines.length - 1) return parts;
    return [...parts, /( {2,}|\\)$/.test(line) ? <br key={`${key}-br${j}`} /> : " "];
  });
}

function renderBlocks(blocks: Block[], key: string): ReactNode[] {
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
        return <blockquote key={k}>{renderBlocks(parseBlocks(b.lines.join("\n")), k)}</blockquote>;
      case "list": {
        const items = b.items.map((item, j) => {
          const [lead, ...rest] = parseBlocks(item.join("\n"));
          // An item's leading paragraph is its text, not a `p`, which would space the list apart.
          return (
            <li key={j}>
              {lead?.kind === "para"
                ? [...paragraph(lead.lines, `${k}-${j}`), ...renderBlocks(rest, `${k}-${j}-r`)]
                : renderBlocks(lead ? [lead, ...rest] : [], `${k}-${j}`)}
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
                    {b.head.map((_, j) => (
                      <td key={j}>{inline(row[j] ?? "", `${k}-${r}-${j}`)}</td>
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

export function Markdown({ text, className = "" }: { text: string; className?: string }) {
  return <div className={`md ${className}`.trim()}>{renderBlocks(parseBlocks(text), "md")}</div>;
}
