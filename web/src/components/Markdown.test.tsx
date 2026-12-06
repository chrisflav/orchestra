import { describe, expect, it } from "vitest";
import { renderToStaticMarkup } from "react-dom/server";
import { Markdown, inline, parseBlocks, renderMarkdown } from "./Markdown";

const html = (text: string) => renderToStaticMarkup(<>{renderMarkdown(text)}</>);
const inlineHtml = (text: string) => renderToStaticMarkup(<>{inline(text)}</>);

/**
 * Run `f`, failing if it takes longer than `ms`: what a hung tab looks like from a test. The
 * bounds are loose — React builds its elements slowly in development — but anything worse than
 * linear on these inputs takes seconds to minutes.
 */
function within<T>(ms: number, f: () => T): T {
  const start = performance.now();
  const out = f();
  expect(performance.now() - start).toBeLessThan(ms);
  return out;
}

describe("pathological input", () => {
  it("a long unclosed run of backticks is linear, and literal", () => {
    const text = "x" + "`".repeat(4000);
    expect(within(500, () => inlineHtml(text))).toBe(text);
  });

  it("many unclosed backtick runs of different lengths", () => {
    const text = Array.from({ length: 300 }, (_, i) => "`".repeat(i + 1) + "a").join(" ");
    expect(within(500, () => inlineHtml(text))).toBe(text);
  });

  it("many unclosed link and emphasis openers", () => {
    within(2000, () => inlineHtml("[a ".repeat(20000)));
    within(2000, () => inlineHtml("** *a* ".repeat(10000)));
    within(2000, () => inlineHtml("~~ _a_ ".repeat(10000)));
  });

  it("ten thousand nested lists do not overflow the stack", () => {
    const out = within(2000, () => html("- ".repeat(10000) + "x"));
    expect(out).toContain("<pre>");
    expect(out).toContain("x");
  });

  it("forty thousand nested quotes do not overflow the stack", () => {
    const out = within(2000, () => html(">".repeat(40000)));
    expect(out).toContain("<pre>");
  });

  it("a heading with a long run of whitespace inside it", () => {
    for (const space of [" ", "\t"]) {
      const text = "# a" + space.repeat(20000) + "x";
      expect(within(200, () => parseBlocks(text))).toEqual([
        { kind: "heading", level: 1, text: "a" + space.repeat(20000) + "x" },
      ]);
      // As a later line it is checked by every paragraph and list line before it.
      expect(within(200, () => parseBlocks("p\n- i\n" + text)).map((b) => b.kind)).toEqual([
        "para",
        "list",
        "heading",
      ]);
    }
  });

  it("many link openers whose targets never close", () => {
    const text = "[a](".repeat(25000);
    expect(within(200, () => html(text))).toBe(`<p>${text}</p>`);
  });

  it("long runs of whitespace in list, table and paragraph lines", () => {
    const space = " ".repeat(20000);
    const out = within(200, () =>
      html(["- " + space + "a ", "1. " + space + "a ", "p", "a | b", space + "x"].join("\n")),
    );
    expect(out).toContain("<ul>");
    expect(out).toContain("<ol>");
    expect(out).not.toContain("<table>");
    within(200, () => html("a" + space + "x\nb"));
  });

  it("a wide head over many short rows is not n² cells", () => {
    const n = 25000;
    const text = "|".repeat(n) + "\n-\n" + "|\n".repeat(n);
    const out = within(200, () => html(text));
    expect(out).not.toContain("<td>");
    // A matching rule makes it a table, but one no wider than the column cap.
    const wide = within(200, () => html("|".repeat(n) + "\n" + "|-".repeat(n - 1) + "|\n" + "|\n".repeat(n)));
    expect(wide).not.toContain("<td>");
    const capped = within(500, () =>
      html("|a".repeat(64) + "|\n" + "|-".repeat(64) + "|\n" + "|x".repeat(n) + "|\n"),
    );
    expect(capped.match(/<td>/g)?.length).toBe(64);
  });

  it("short rows under a wide head are not padded to it", () => {
    const text = "|a".repeat(64) + "|\n" + "|-".repeat(64) + "|\n" + "|\n".repeat(50000);
    within(200, () => parseBlocks(text));
    // Fifty thousand rows are a hundred thousand elements, slow for development React even at
    // one cell each; padded to the head they were 3.2 million and ran the test out of memory.
    const out = within(2000, () => html(text));
    expect(out).toContain("<table>");
    expect(out.match(/<td>/g)?.length ?? 0).toBeLessThanOrEqual(text.length);
  });

  it("renders through the component without throwing", () => {
    const out = renderToStaticMarkup(<Markdown text={"- ".repeat(10000) + "x"} />);
    expect(out).toContain('class="md"');
  });
});

describe("inline", () => {
  it("code spans close on a run of exactly the same length", () => {
    expect(inlineHtml("a `b` c")).toBe("a <code>b</code> c");
    expect(inlineHtml("``a ` b``")).toBe("<code>a ` b</code>");
    expect(inlineHtml("`` ` ``")).toBe("<code>`</code>");
    expect(inlineHtml("``a`")).toBe("``a`");
  });

  it("an unclosed run leaves the rest to be read", () => {
    expect(inlineHtml("`` and **bold**")).toBe("`` and <strong>bold</strong>");
  });

  it("emphasis can hold a code span", () => {
    expect(inlineHtml("**a `b` c**")).toBe("<strong>a <code>b</code> c</strong>");
  });

  it("an underscore inside a word is not emphasis", () => {
    expect(inlineHtml("snake_case_name and _this_")).toBe("snake_case_name and <em>this</em>");
  });

  it("only ordinary links become links", () => {
    expect(inlineHtml("[x](https://a.example/b)")).toBe(
      '<a href="https://a.example/b" target="_blank" rel="noreferrer noopener">x</a>',
    );
    expect(inlineHtml("[x](javascript:alert(1))")).not.toContain("<a");
  });

  it("bare URLs stop before trailing punctuation", () => {
    expect(inlineHtml("see https://a.example/x.")).toBe(
      'see <a href="https://a.example/x" target="_blank" rel="noreferrer noopener">https://a.example/x</a>.',
    );
  });
});

describe("blocks", () => {
  it("parses a list with a nested list", () => {
    const [list] = parseBlocks("- a\n  - b\n- c");
    expect(list).toMatchObject({ kind: "list", items: [["a", "- b"], ["c"]] });
  });

  it("headings drop a closing run of #s only after whitespace", () => {
    const text = (s: string) => (parseBlocks(s)[0] as { text?: string }).text;
    expect(text("## Title ##")).toBe("Title");
    expect(text("#  Title  #  ")).toBe("Title");
    expect(text("# C#")).toBe("C#");
    expect(text("# #")).toBe("");
    expect(text("#")).toBe("");
    expect(parseBlocks("#hashtag")[0]?.kind).toBe("para");
  });

  it("a table needs a rule of dashes under its head", () => {
    expect(parseBlocks("a | b\n|:--|--:|")[0]).toMatchObject({ kind: "table", head: ["a", "b"] });
    expect(parseBlocks("a | b\n- | x")[0]?.kind).toBe("para");
    expect(parseBlocks("a | b\n||--")[0]?.kind).toBe("para");
  });

  it("a rule with fewer or more cells than the head is no table", () => {
    expect(parseBlocks("foo | bar\n---").map((b) => b.kind)).toEqual(["para", "rule"]);
    expect(parseBlocks("a | b\n|-|-|-|")[0]?.kind).toBe("para");
    expect(parseBlocks("a | b | c\n--|--")[0]?.kind).toBe("para");
  });

  it("renders tables with and without outer pipes and alignment colons", () => {
    for (const text of ["| a | b |\n|:--|--:|\n| 1 | 2 |", "a | b\n:-: | ---\n1 | 2"]) {
      const out = html(text);
      expect(out).toContain("<th>a</th><th>b</th>");
      expect(out).toContain("<td>1</td><td>2</td>");
    }
    // A short row keeps its cells, a long one is cut to the head.
    expect(html("a | b\n--|--\n1 |\n|1|2|3|")).toContain(
      "<tr><td>1</td></tr><tr><td>1</td><td>2</td></tr>",
    );
  });

  it("a hard break by backslash hides the backslash", () => {
    expect(html("a\\\nb")).toBe("<p>a<br/>b</p>");
    expect(html("a\\")).toBe("<p>a\\</p>");
    // An escaped backslash is text, not a break.
    expect(html("a \\\\\nb")).not.toContain("<br/>");
    expect(html("a \\\\\\\nb")).toContain("<br/>");
  });

  it("a lazy continuation line in a list keeps its two-space break", () => {
    expect(html("- a\nb  \nc")).toBe("<ul><li>a b<br/>c</li></ul>");
  });

  it("nesting within the limit is still nesting", () => {
    const out = html("- a\n  - b\n    - c");
    expect(out.match(/<ul>/g)?.length).toBe(3);
    expect(out).not.toContain("<pre>");
  });
});
