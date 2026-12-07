import { describe, expect, it } from "vitest";
import { renderToStaticMarkup } from "react-dom/server";
import { expectLinear } from "../testing/growth";
import { Markdown, inline, parseBlocks, renderMarkdown } from "./Markdown";

const html = (text: string) => renderToStaticMarkup(<>{renderMarkdown(text)}</>);
const inlineHtml = (text: string) => renderToStaticMarkup(<>{inline(text)}</>);

describe("pathological input", () => {
  it("a long unclosed run of backticks is linear, and literal", () => {
    const text = "x" + "`".repeat(4000);
    expect(inlineHtml(text)).toBe(text);
    expectLinear(4000, (n) => inlineHtml("x" + "`".repeat(n)));
  });

  it("many unclosed backtick runs of different lengths", () => {
    const runs = (n: number) => Array.from({ length: n }, (_, i) => "`".repeat(i + 1) + "a").join(" ");
    expect(inlineHtml(runs(300))).toBe(runs(300));
    // The text is n² long already; a cubic parse grows 64-fold from n to 4n, a linear one 16.
    expectLinear(150, (n) => inlineHtml(runs(n)), 1000);
  });

  it("many unclosed link and emphasis openers", () => {
    expectLinear(5000, (n) => inlineHtml("[a ".repeat(n)));
    expectLinear(2500, (n) => inlineHtml("** *a* ".repeat(n)));
    expectLinear(2500, (n) => inlineHtml("~~ _a_ ".repeat(n)));
  });

  it("ten thousand nested lists do not overflow the stack", () => {
    const out = html("- ".repeat(10000) + "x");
    expect(out).toContain("<pre>");
    expect(out).toContain("x");
    expectLinear(2500, (n) => html("- ".repeat(n) + "x"));
  });

  it("forty thousand nested quotes do not overflow the stack", () => {
    expect(html(">".repeat(40000))).toContain("<pre>");
    expectLinear(10000, (n) => html(">".repeat(n)));
  });

  it("a heading with a long run of whitespace inside it", () => {
    for (const space of [" ", "\t"]) {
      const text = "# a" + space.repeat(20000) + "x";
      expect(parseBlocks(text)).toEqual([
        { kind: "heading", level: 1, text: "a" + space.repeat(20000) + "x" },
      ]);
      // As a later line it is checked by every paragraph and list line before it.
      expect(parseBlocks("p\n- i\n" + text).map((b) => b.kind)).toEqual([
        "para",
        "list",
        "heading",
      ]);
      expectLinear(5000, (n) => parseBlocks("p\n- i\n# a" + space.repeat(n) + "x"));
    }
  });

  it("many link openers whose targets never close", () => {
    const text = "[a](".repeat(25000);
    expect(html(text)).toBe(`<p>${text}</p>`);
    expectLinear(6000, (n) => html("[a](".repeat(n)));
  });

  it("long runs of whitespace in list, table and paragraph lines", () => {
    const lines = (space: string) =>
      ["- " + space + "a ", "1. " + space + "a ", "p", "a | b", space + "x"].join("\n");
    const out = html(lines(" ".repeat(20000)));
    expect(out).toContain("<ul>");
    expect(out).toContain("<ol>");
    expect(out).not.toContain("<table>");
    expectLinear(5000, (n) => html(lines(" ".repeat(n))));
    expectLinear(5000, (n) => html("a" + " ".repeat(n) + "x\nb"));
  });

  it("a wide head over many short rows is not n² cells", () => {
    const n = 25000;
    const text = "|".repeat(n) + "\n-\n" + "|\n".repeat(n);
    expect(html(text)).not.toContain("<td>");
    expectLinear(6000, (n) => html("|".repeat(n) + "\n-\n" + "|\n".repeat(n)));
    // A matching rule makes it a table, but one no wider than the column cap.
    const wideOf = (n: number) => "|".repeat(n) + "\n" + "|-".repeat(n - 1) + "|\n" + "|\n".repeat(n);
    expect(html(wideOf(n))).not.toContain("<td>");
    expectLinear(6000, (n) => html(wideOf(n)));
    const cappedOf = (n: number) => "|a".repeat(64) + "|\n" + "|-".repeat(64) + "|\n" + "|x".repeat(n) + "|\n";
    expect(html(cappedOf(n)).match(/<td>/g)?.length).toBe(64);
    expectLinear(6000, (n) => html(cappedOf(n)));
  });

  it("short rows under a wide head are not padded to it", () => {
    const rows = (n: number) => "|a".repeat(64) + "|\n" + "|-".repeat(64) + "|\n" + "|\n".repeat(n);
    const text = rows(50000);
    // Fifty thousand rows are a hundred thousand elements, slow for development React even at
    // one cell each; padded to the head they were 3.2 million and ran the test out of memory.
    const out = html(text);
    expect(out).toContain("<table>");
    expect(out.match(/<td>/g)?.length ?? 0).toBeLessThanOrEqual(text.length);
    expectLinear(12500, (n) => parseBlocks(rows(n)));
    expectLinear(3000, (n) => html(rows(n)));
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

  it("an escaped pipe is part of its cell", () => {
    expect(html("a | b\n--|--\nx \\| y | z \\|")).toContain("<td>x | y</td><td>z |</td>");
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
