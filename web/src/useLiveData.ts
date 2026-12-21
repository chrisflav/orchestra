import { useEffect, useRef, useState } from "react";
import { ApiError, fetchEndpoint, sseUrl, UnauthorizedError } from "./api";
import type { Endpoint, PayloadOf, QueryParams } from "./api";
import { useAuth } from "./auth";
import { errorMessage } from "./format";

export interface LiveData<T> {
  data: T | null;
  /** Set when the first load failed; a later SSE frame clears it. */
  error: string | null;
  /** Whether the SSE stream is currently attached. */
  live: boolean;
}

/**
 * Subscribe to an endpoint's SSE stream and keep its payload current.
 *
 * The stream's first frame *is* the payload: the server renders it before it commits the `200`.
 * So the stream is opened straight away rather than after a `fetch` of the same document, which
 * had every page build each payload twice before it could show anything.
 *
 * `EventSource` reports a failure as an opaque event with no status code, so a 401 is
 * indistinguishable from a dropped connection there. When the stream fails, the same document is
 * read once over `fetch`, which can say why: an expired session shows the login screen, a missing
 * resource or a refused parameter shows its error, and a payload that does come back is shown
 * while the stream reconnects. A stream the browser has given up on (one answered with anything
 * but a `200`, which `EventSource` does not retry) is reopened here after a pause.
 *
 * The server only pushes frames whose content changed, so an idle orchestra produces no
 * traffic and this hook does not re-render.
 */
export function useLiveData<E extends Endpoint>(
  endpoint: E,
  query?: QueryParams,
): LiveData<PayloadOf<E>> {
  // Serialised for the dependency list: a fresh object literal on every render would tear
  // down and rebuild the SSE connection on every render.
  const queryKey = JSON.stringify(query ?? {});
  const [data, setData] = useState<PayloadOf<E> | null>(null);
  const [error, setError] = useState<string | null>(null);
  const [live, setLive] = useState(false);
  const { onUnauthorized } = useAuth();
  // Kept in a ref so the effect below does not re-subscribe when the callback identity
  // changes; re-running it would tear down and rebuild the SSE connection.
  const onUnauthorizedRef = useRef(onUnauthorized);
  onUnauthorizedRef.current = onUnauthorized;
  // The endpoint whose payload `data` holds, so a change of query alone does not clear it.
  const shownEndpoint = useRef<string | null>(null);

  useEffect(() => {
    let cancelled = false;
    let source: EventSource | null = null;
    let retry: ReturnType<typeof setTimeout> | null = null;
    // Whether a payload has been shown, which decides whether a failed reconnect is news.
    let shown = false;

    // A fresh endpoint means the previous payload is the wrong shape; clear it so a stale
    // page is never rendered against new data. A fresh query on the same endpoint — the next
    // page of a list, more of a log — keeps the old payload on screen until the new one comes,
    // rather than blanking the page in between.
    if (shownEndpoint.current !== endpoint) {
      shownEndpoint.current = endpoint;
      setData(null);
    }
    setError(null);
    setLive(false);

    const scheduleRetry = () => {
      if (retry !== null) return;
      retry = setTimeout(() => {
        retry = null;
        subscribe();
      }, 2000);
    };

    const subscribe = () => {
      if (cancelled) return;
      const current = new EventSource(sseUrl(endpoint, query), { withCredentials: true });
      source = current;
      current.onopen = () => {
        if (!cancelled) setLive(true);
      };
      current.onmessage = (event: MessageEvent<string>) => {
        if (cancelled) return;
        try {
          setData(JSON.parse(event.data) as PayloadOf<E>);
          setError(null);
          shown = true;
        } catch {
          /* a malformed frame is dropped; the next one supersedes it */
        }
      };
      current.onerror = () => {
        if (cancelled) return;
        setLive(false);
        // `EventSource` cannot tell us *why* it failed, so a revoked session or a missing
        // resource would otherwise look like a connection to retry forever: ask over fetch,
        // which can, and let that path route to the login screen or to the error.
        void fetchEndpoint(endpoint, query)
          .then((payload) => {
            if (cancelled) return;
            setData(payload);
            setError(null);
            shown = true;
            // `EventSource` retries a dropped connection itself, but not one that was answered
            // with an error status; that one is reopened here once the server answers again.
            if (current.readyState === EventSource.CLOSED) scheduleRetry();
          })
          .catch((err: unknown) => {
            if (cancelled) return;
            if (err instanceof UnauthorizedError) {
              current.close();
              onUnauthorizedRef.current();
              return;
            }
            const definitive = err instanceof ApiError && err.status >= 400 && err.status < 500;
            // A page already on screen stays there through an outage rather than being
            // replaced by the error of one failed reconnect.
            if (definitive || !shown) setError(errorMessage(err));
            // A 4xx is an answer about this request, and asking again will not change it. A 5xx
            // or a network failure is a server that may come back: keep trying.
            if (definitive) {
              current.close();
            } else if (current.readyState === EventSource.CLOSED) {
              scheduleRetry();
            }
          });
      };
    };

    subscribe();

    return () => {
      cancelled = true;
      if (retry !== null) clearTimeout(retry);
      source?.close();
    };
    // `query` is covered by `queryKey`; including the object itself would defeat it.
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [endpoint, queryKey]);

  return { data, error, live };
}
