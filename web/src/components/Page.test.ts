import { describe, expect, it } from "vitest";
import { PAGE_SIZE, clampOffset } from "./Page";

describe("clampOffset", () => {
  it("keeps a page the list still reaches", () => {
    expect(clampOffset(0, 0)).toBe(0);
    expect(clampOffset(PAGE_SIZE, PAGE_SIZE + 1)).toBe(PAGE_SIZE);
  });

  it("moves a page past the end of a shrunk list to its last page", () => {
    expect(clampOffset(2 * PAGE_SIZE, 80)).toBe(PAGE_SIZE);
    expect(clampOffset(2 * PAGE_SIZE, PAGE_SIZE)).toBe(0);
    expect(clampOffset(3 * PAGE_SIZE, 2 * PAGE_SIZE)).toBe(PAGE_SIZE);
  });

  it("moves to the first page when the list is empty", () => {
    expect(clampOffset(2 * PAGE_SIZE, 0)).toBe(0);
  });
});
