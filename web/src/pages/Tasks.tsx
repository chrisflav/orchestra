import { useState } from "react";
import { useParams } from "react-router-dom";
import { CancelTask } from "../components/CancelTask";
import { Empty, List, Row } from "../components/List";
import { LogView } from "../components/LogView";
import { Facts, LivePage, PAGE_SIZE, Pager, Section, usePageOffset } from "../components/Page";
import { Status } from "../components/Status";
import { Time } from "../components/Time";
import { repoLabel } from "../format";

export function Tasks() {
  const [offset, setOffset] = usePageOffset();
  return (
    <LivePage
      endpoint="tasks"
      // A row shows one line of a prompt; the whole of it is on the task's own page.
      query={{ brief: true, limit: PAGE_SIZE, offset }}
      title="Tasks"
    >
      {(data) => (
        <>
          <List>
            {data.items.length === 0 ? (
              <Empty>No tasks have run yet.</Empty>
            ) : (
              data.items.map((t) => (
                <Row
                  key={t.id}
                  to={`/tasks/${encodeURIComponent(t.id)}`}
                  title={t.promptPreview}
                  end={<Status status={t.status} />}
                  meta={[
                    t.label,
                    repoLabel(t.fork),
                    <Time key="t" iso={t.createdAt} />,
                    t.series ? `series ${t.series}` : "",
                  ]}
                />
              ))
            )}
          </List>
          <Pager
            offset={offset}
            shown={data.items.length}
            total={data.total}
            onChange={setOffset}
          />
        </>
      )}
    </LivePage>
  );
}

/**
 * How much of a run's log its page asks for at first, and the most it will ask for. A long run's
 * log is thousands of events and megabytes; the tail is what a reader opens the page for, and the
 * whole window is sent again whenever the running task adds to it.
 */
const LOG_TAIL = 100;
const LOG_MAX = 10000;

export function TaskDetail() {
  const { id = "" } = useParams();
  // Kept with the task it was widened for: another task's page starts again from the tail.
  const [widened, setWidened] = useState({ id, logLimit: LOG_TAIL });
  const logLimit = widened.id === id ? widened.logLimit : LOG_TAIL;
  const setLogLimit = (n: number) => setWidened({ id, logLimit: n });
  return (
    <LivePage
      endpoint={`tasks/${id}`}
      query={{ logLimit }}
      title="Task"
      qualifier={id}
      missing={{
        title: "No such task",
        note: "This id is not in the queue or the task store.",
      }}
    >
      {(data) => (
        <>
          <Facts
            items={[
              // The run's number, whichever of its names the URL used. An entry that has not
              // become a run yet has only its own, which the "Queue entry" row shows.
              ...(data.taskId !== null ? [{ key: "Number", value: data.label, data: true }] : []),
              {
                key: "Status",
                // The one control on the page, and it sits here rather than in a toolbar
                // because "running" is the fact it acts on: it appears the moment that word
                // does and goes when it does. A task that is not running has nothing to stop.
                value: (
                  <span className="fact-inline">
                    <Status status={data.status} />
                    {data.status === "running" && <CancelTask id={data.id} />}
                  </span>
                ),
              },
              { key: "Fork", value: repoLabel(data.fork), data: true },
              { key: "Started", value: <Time iso={data.createdAt} />, data: true },
              // The queue entry the run came from, which has a number of its own.
              ...(data.entryLabel !== null
                ? [{ key: "Queue entry", value: data.entryLabel, data: true }]
                : []),
              { key: "Log events", value: data.logTotal, data: true },
            ]}
          />

          <Section title="Prompt">
            <div className="panel">
              <pre className="pre">{data.prompt}</pre>
            </div>
          </Section>

          <Section
            title="Log"
            meta={data.logTruncated ? `last ${data.log.length} of ${data.logTotal}` : undefined}
          >
            <LogView
              events={data.log}
              total={data.logTotal}
              truncated={data.logTruncated}
              onShowEarlier={
                logLimit < LOG_MAX ? () => setLogLimit(Math.min(logLimit * 4, LOG_MAX)) : undefined
              }
              // Nothing to show means three different things, and only the status separates
              // them: a run whose log is missing, one that has not been picked up yet, and an
              // entry that reached a terminal status without ever starting one.
              empty={
                data.taskId !== null
                  ? "This task has no log file."
                  : data.status === "pending"
                    ? "Waiting for a worker. The trace appears here as the agent runs."
                    : "This entry never started a run, so there is no trace."
              }
            />
          </Section>
        </>
      )}
    </LivePage>
  );
}
