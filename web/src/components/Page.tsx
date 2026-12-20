import { type ReactNode, useEffect } from "react";
import { useSearchParams } from "react-router-dom";
import type { Endpoint, PayloadOf, QueryParams } from "../api";
import { useLiveData } from "../useLiveData";

export function PageHead({
  title,
  qualifier,
  live,
}: {
  title: string;
  qualifier?: string;
  live?: boolean;
}) {
  return (
    <div className="page-head">
      <h1 className="page-title">
        {title}
        {qualifier !== undefined && <span className="page-qualifier">{qualifier}</span>}
      </h1>
      {live !== undefined && (
        <span className={`pulse ${live ? "on" : "off"}`}>
          <span className="pulse-dot" />
          {live ? "live" : "reconnecting"}
        </span>
      )}
    </div>
  );
}

export function Section({
  title,
  meta,
  children,
}: {
  title: string;
  // Explicitly `| undefined`: callers pass a conditional, and `exactOptionalPropertyTypes`
  // distinguishes "absent" from "present and undefined".
  meta?: string | undefined;
  children: ReactNode;
}) {
  return (
    <section className="section">
      <div className="section-head">
        <h2 className="section-title">{title}</h2>
        {meta !== undefined && <span className="section-meta">{meta}</span>}
      </div>
      {children}
    </section>
  );
}

export interface Fact {
  key: string;
  value: ReactNode;
  /** Renders the value in the data face — for ids, paths and timestamps. */
  data?: boolean;
}

/**
 * The header block on a detail page.
 *
 * A row of labelled facts rather than a grid of bordered cells: detail pages carry six to
 * eight short values, and giving each one a box pushed the thing the reader came for — the
 * log, the graph, the steps — below the fold.
 */
export function Facts({ items }: { items: Fact[] }) {
  return (
    <div className="facts">
      {items.map((item) => (
        <div className="fact" key={item.key}>
          <div className="fact-key">{item.key}</div>
          <div className={item.data ? "fact-value data" : "fact-value"}>{item.value}</div>
        </div>
      ))}
    </div>
  );
}

/**
 * Wraps a page in its data lifecycle: load, fail, then render.
 *
 * Hoisting the three states here keeps them identical everywhere — a page component only ever
 * describes the shape of a payload that is known to exist by the time it runs.
 */
export function LivePage<E extends Endpoint>({
  endpoint,
  query,
  title,
  qualifier,
  missing,
  children,
}: {
  endpoint: E;
  query?: QueryParams;
  title: string;
  qualifier?: string;
  /** What to say when a detail endpoint resolves to nothing. */
  missing?: { title: string; note: string };
  children: (data: PayloadOf<E>) => ReactNode;
}) {
  const { data, error, live } = useLiveData(endpoint, query);

  if (error !== null) {
    const gone = missing !== undefined && error === "not found";
    return (
      <>
        <PageHead title={title} {...(qualifier === undefined ? {} : { qualifier })} />
        <div className="panel">
          <div className="notice">
            <div className="notice-title">{gone ? missing.title : "Could not load this page"}</div>
            <p className="notice-note">
              {gone ? missing.note : "The server returned an error."}
            </p>
            {!gone && <p className="notice-note data">{error}</p>}
          </div>
        </div>
      </>
    );
  }

  if (data === null) {
    return (
      <>
        <PageHead title={title} {...(qualifier === undefined ? {} : { qualifier })} />
        <p className="empty">Loading…</p>
      </>
    );
  }

  return (
    <>
      <PageHead title={title} {...(qualifier === undefined ? {} : { qualifier })} live={live} />
      {children(data)}
    </>
  );
}

/** How many items a page of a long list shows. */
export const PAGE_SIZE = 50;

/**
 * Which page of a long list is shown, kept in the URL under `key` so that a reload or the back
 * button returns to it. Answers the offset to ask the server for, and a setter.
 *
 * The server pages; the browser only ever holds one page. A history of a thousand runs is read
 * and drawn fifty at a time rather than all at once.
 */
export function usePageOffset(
  key = "page",
): [number, (offset: number, options?: { replace?: boolean }) => void] {
  const [params, setParams] = useSearchParams();
  const page = Math.max(0, Number.parseInt(params.get(key) ?? "0", 10) || 0);
  const setOffset = (offset: number, options?: { replace?: boolean }) => {
    const next = new URLSearchParams(params);
    const p = Math.floor(offset / PAGE_SIZE);
    if (p === 0) next.delete(key);
    else next.set(key, String(p));
    setParams(next, options);
  };
  return [page * PAGE_SIZE, setOffset];
}

/**
 * The offset of the page `offset` should be on for a list of `total` items: `offset` itself while
 * it is inside the list, and the last page's once the list has shrunk to end before it.
 */
export function clampOffset(offset: number, total: number): number {
  if (offset < total || offset === 0) return offset;
  return total === 0 ? 0 : Math.floor((total - 1) / PAGE_SIZE) * PAGE_SIZE;
}

/** "51–100 of 812" with newer and older buttons, under a list the server pages. */
export function Pager({
  offset,
  shown,
  total,
  onChange,
}: {
  offset: number;
  shown: number;
  total: number;
  onChange: (offset: number, options?: { replace?: boolean }) => void;
}) {
  // A page the list no longer reaches (it shrank since the URL was made) moves to the last page
  // there is, in place of the URL, so that "back" does not lead to it again.
  const clamped = clampOffset(offset, total);
  useEffect(() => {
    if (clamped !== offset) onChange(clamped, { replace: true });
  }, [clamped, offset, onChange]);
  if (clamped !== offset) return null;
  if (offset === 0 && shown >= total) return null;
  return (
    <div className="pager">
      <button
        className="text-button"
        disabled={offset === 0}
        onClick={() => onChange(Math.max(0, offset - PAGE_SIZE))}
      >
        ← Newer
      </button>
      <span className="pager-range">
        {shown === 0 ? 0 : offset + 1}–{offset + shown} of {total}
      </span>
      <button
        className="text-button"
        disabled={offset + shown >= total}
        onClick={() => onChange(offset + PAGE_SIZE)}
      >
        Older →
      </button>
    </div>
  );
}

/** "50 of 812", or just "812" when the list holds them all. */
export function shownOf(shown: number, total: number): string {
  return shown === total ? `${total}` : `${shown} of ${total}`;
}
