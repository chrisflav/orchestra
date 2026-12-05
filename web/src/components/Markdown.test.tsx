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

  it("nesting within the limit is still nesting", () => {
    const out = html("- a\n  - b\n    - c");
    expect(out.match(/<ul>/g)?.length).toBe(3);
    expect(out).not.toContain("<pre>");
  });
});
