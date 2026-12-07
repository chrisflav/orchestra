import { expect } from "vitest";

/** The fastest of two runs of `f`, in milliseconds: the second is warm, and a GC pause or a busy
    machine slows one run more often than both. */
function time(f: () => unknown): number {
  let best = Infinity;
  for (let k = 0; k < 2; k++) {
    const start = performance.now();
    f();
    best = Math.min(best, performance.now() - start);
  }
  return best;
}

/**
 * Fail if `f` grows like `n²` from `n` to `4n`: linear work takes four times as long there,
 * quadratic sixteen. Comparing the two rather than bounding either keeps the test meaningful
 * on a loaded machine, where an absolute bound is either flaky or too loose to catch anything.
 * The slack absorbs jitter when both runs are fast; `n` must be big enough that a quadratic `f`
 * takes well over it.
 */
export function expectLinear(n: number, f: (n: number) => unknown, slackMs = 250): void {
  const small = time(() => f(n));
  const large = time(() => f(4 * n));
  expect(large, `${n}: ${small.toFixed(1)} ms, ${4 * n}: ${large.toFixed(1)} ms`).toBeLessThan(
    8 * small + slackMs,
  );
}
