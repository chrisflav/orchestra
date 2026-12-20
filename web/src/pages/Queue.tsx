import { Empty, List, Row } from "../components/List";
import { PAGE_SIZE, PageHead, Pager, Section, shownOf, usePageOffset } from "../components/Page";
import { Status } from "../components/Status";
import { Time } from "../components/Time";
import { repoLabel } from "../format";
import { useLiveData } from "../useLiveData";

/**
 * Queue and concerts on one page.
 *
 * A concert is queue activity — its steps are queue entries with a back-reference — so a
 * separate Concerts page was listing the same runs a second time. Merging them removed a
 * top-level destination without losing anything; concert detail is still a page, reached by
 * clicking a run.
 *
 * Two subscriptions rather than one, because the API has two collections here rather than one
 * endpoint shaped for this page. That is the trade the resource-shaped API makes: a page that
 * shows two things asks for two things, and each is independently pageable.
 */
export function Queue() {
  const [offset, setOffset] = usePageOffset();
  const [concertOffset, setConcertOffset] = usePageOffset("concerts");
  // A row shows one line of a prompt; the whole of it is on the entry's own page.
  const entries = useLiveData("queue", { brief: true, limit: PAGE_SIZE, offset });
  const concerts = useLiveData("concerts", { limit: PAGE_SIZE, offset: concertOffset });

  const error = entries.error ?? concerts.error;
  if (error !== null) {
    return (
      <>
        <PageHead title="Queue" />
        <div className="panel">
          <div className="notice">
            <div className="notice-title">Could not load the queue</div>
            <p className="notice-note data">{error}</p>
          </div>
        </div>
      </>
    );
  }

  if (entries.data === null || concerts.data === null) {
    return (
      <>
        <PageHead title="Queue" />
        <p className="empty">Loading…</p>
      </>
    );
  }

  return (
    <>
      <PageHead title="Queue" live={entries.live && concerts.live} />

      <Section
        title="Concert runs"
        meta={shownOf(concerts.data.items.length, concerts.data.total)}
      >
        <List>
          {concerts.data.items.length === 0 ? (
            <Empty>No concerts have run.</Empty>
          ) : (
            concerts.data.items.map((c) => (
              <Row
                key={c.id}
                to={`/concerts/${encodeURIComponent(c.id)}`}
                title={c.name ?? c.workflowFile ?? c.id}
                end={<Status status={c.status} />}
                meta={[c.id, <Time key="s" iso={c.startedAt} />, c.finishedAt ? "finished" : ""]}
              />
            ))
          )}
        </List>
        <Pager
          offset={concertOffset}
          shown={concerts.data.items.length}
          total={concerts.data.total}
          onChange={setConcertOffset}
        />
      </Section>

      <Section title="Entries" meta={shownOf(entries.data.items.length, entries.data.total)}>
        <List>
          {entries.data.items.length === 0 ? (
            <Empty>The queue is empty.</Empty>
          ) : (
            entries.data.items.map((e) => (
              <Row
                key={e.id}
                to={`/tasks/${encodeURIComponent(e.id)}`}
                title={e.promptPreview}
                end={<Status status={e.status} />}
                meta={[
                  e.label,
                  repoLabel(e.fork),
                  <Time key="t" iso={e.createdAt} />,
                  `priority ${e.priority}`,
                  e.series ? `series ${e.series}` : "",
                  e.concertId ? `concert ${e.concertId}` : "",
                  e.spawnedBy ? `queued by ${e.spawnedBy}` : "",
                ]}
              />
            ))
          )}
        </List>
        <Pager
          offset={offset}
          shown={entries.data.items.length}
          total={entries.data.total}
          onChange={setOffset}
        />
      </Section>
    </>
  );
}
