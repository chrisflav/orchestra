---
name: orchestra-taxis-issues
description: Work with taxis issues from inside an orchestra task — claim one, split it, attach a PR, release it, create and update issues, and keep the context notes that carry findings from one run to the next. Use whenever you need to find what to work on, record what you worked out, or restructure a project's issue tree. Taxis issues are not GitHub issues; `gh` cannot see them.
---

# Taxis issues

Orchestra's projects, issues, and claims live in a **taxis** tracker, not on GitHub. They are
reached only through orchestra's MCP tools.

## Taxis issues vs GitHub issues

These are two different systems and confusing them is the most common mistake here.

| | Taxis issue | GitHub issue |
| --- | --- | --- |
| Identified by | A taxis issue id (integer, tracker-wide) | An issue number (integer, per repository) |
| Lives in | The taxis instance | github.com |
| Reached with | `claim_issue`, `get_issue`, `create_issue`, … | `comment`, `get_pr_comments` |
| Is | The unit of work you are assigned | The thread a task was launched from |

`gh` cannot see taxis issues at all, and the taxis tools cannot see GitHub issues. Never pass an
id from one into a tool belonging to the other — the numbers look alike and nothing will stop
you. And never use `gh issue` for either: GitHub issues go through `comment` (see the
`orchestra-pull-requests` skill).

## Never use `gh` or curl for tracker work

There is no `gh` equivalent for taxis, and hand-rolled HTTP against the taxis API is not a
substitute for these tools. The tools apply the claim protocol, the status mapping, and the
write-scoping rules described below; a raw API call silently skips all three.

## Finding and claiming work

Most tasks are dispatched already bound to an issue — the prompt names the issue id and its
description. When you need to look for work yourself:

```
list_open_issues(project_id: 42)          open, unclaimed issues
claim_issue(issue_id: 57)                 take one; returns the target repo and branch
```

An issue may be held by one task at a time. `claim_issue` fails with `already_claimed` if
somebody else holds it — pick another rather than trying to force it. Claiming is what marks the
issue as being worked; do not start work on an issue you have not claimed.

When finished, or when abandoning:

```
release_claim(issue_id: 57, reason: "...")
```

## Recording a pull request

Once the PR is open (via `create_pr` — see the `orchestra-pull-requests` skill):

```
attach_pr(issue_id: 57, repo: "owner/name", number: 123, branch: "my-branch")
```

Attaching is what puts the issue in front of a reviewer: the dispatcher queues one for any open
issue carrying a pull request that is not yet merged. Opening a PR without attaching it leaves the
issue looking unstarted and nobody will review it.

You must hold the claim on the issue to attach to it.

## When there is nothing left to do

Sometimes the issue's work has already landed — a PR for another issue covered it — or it
duplicates another issue. Do not open an empty PR to close it. Propose it complete instead:

```
propose_complete(issue_id: 57, justification: "Done by owner/name#120, which added ...")
```

The justification is posted as a comment, your claim is released, and the issue goes in front of a
reviewer like one with a PR attached. The reviewer completes it or rejects it back to open. Point at
the evidence (the PR, commit or duplicate issue): the reviewer decides on it alone. You must hold
the claim on the issue.

## When an issue is too big

```
split_issue(parent_id: 57, reason: "...", children: [{title, description}, ...])
```

The children become open and pickable, and your claim on the parent is released. Prefer this over
half-doing a large issue. You must hold the claim on the parent.

A parent with open children is not dispatched — the children are the work. It becomes available
again on its own once they are all completed or abandoned. There is no "blocked" status to set or
clear; being decomposed is read from the tree.

## Creating and updating issues

```
list_issues(project_id: 42, status: "open", parent_id: 57)
get_issue(issue_id: 57)                    full detail: labels, assignees, children, attached PRs
create_issue(project_id: 42, title: "...", description: "...", parent_id: 57)
update_issue(issue_id: 57, title/description/status/target_repo/target_branch/dependency_ids)
update_issue(issue_id: 57, labels_add: [...], labels_remove: [...])
update_issue(issue_id: 57, assignees_add: [...], assignees_remove: [...])
list_labels()                              the labels the tracker defines
list_actors()                              the people and bots it knows, by email
```

Ids are **integers**, taxis's own convention — `42`, not `"42"`.

Put the actual task in the `description`. It is what a worker agent is shown; a title alone leaves
it guessing.

`dependency_ids` lists issues that must be finished before this one is dispatched. A dependency
blocks only while it is still **open** — completing or abandoning it unblocks the dependent, so
abandoning work does not strand everything downstream. Use this for real ordering constraints
rather than encoding them in prose. There is no priority field: ordering *is* the dependency
graph.

### Labels are how work is routed

A taxis label is not decoration. Orchestra's dispatcher selects the issues it offers, and the
role it offers them to, by label — so labelling an issue is what causes an agent to be spawned on
it, and relabelling is what sends it to a different one. Labels are inherited down the tree: a
label on a project root puts the whole subtree in scope.

Which labels mean what is your instance's configuration, not something to infer from the name.
`list_labels` is the vocabulary, and it is a closed one: a name the tracker does not already
define is refused (with the list, so you can pick a real one) rather than created.

Two are refused outright, because orchestra maintains them itself and reads state back off them:
`o-claimed` *is* an issue's claim, and `t-project` *is* what makes an issue a project. Claim an
issue with `claim_issue`, not by labelling it.

Labels and assignees are **add/remove deltas**, not a set to write: `labels_add: ["x"]` leaves
every other label alone. There is no way to set the list wholesale, which is deliberate — taxis
takes the whole label array in one write, so an agent replacing the set would drop the claim
label by omission.

### Assignees are how a human is put on the hook

`assignees_add` takes emails or display names (`list_actors` gives both; the email is what is
unique, and an ambiguous display name is refused rather than guessed). Assigning a person is the
escalation move: it says this issue is waiting on a named human rather than on an agent. Say what
you need from them with `comment_issue` in the same pass — an assignment with no question
attached tells them nothing.

### Writes are confined to your project subtree

`create_issue` and `update_issue` may only touch issues at or below **your** project root — the
nearest ancestor of your issue that carries `t-project` or has both a `repository` and a
`github-branch` artifact. Reaching outside is refused, naming the issue and the root.

So you can create children under your root or anything beneath it, and update anything in that
range. You cannot retitle another project's issues. Reads are not restricted: `list_issues` and
`get_issue` see the whole tracker, which is fine for context.

## Comments — where review feedback lives

Every taxis issue has a comment thread. It is the record of *why* something was decided, and the
only thing the next agent to pick the issue up will see.

```
list_issue_comments(issue_id: 57)          read the thread
comment_issue(issue_id: 57, body: "...")   add to it
```

**Read the thread before reworking an issue that came back to open.** There is no "rejected"
status — a rejection *is* the request-changes review on the thread, and it is the only record of
what was wrong. The merger records validation failures the same way. Without reading it you will
not know what to fix and are likely to resubmit the same work.

`get_issue` also includes the thread, so if you are already fetching detail you have it. Role
prompts can carry it directly too, via `{{issue_comments}}` — if your prompt already shows the
discussion, you do not need to fetch it again.

These are comments on the **taxis** issue. Do not confuse them with `comment`, which posts to the
GitHub issue or pull request the task was launched from — a different system, see the
`orchestra-pull-requests` skill.

## Context notes — where findings go

Besides its description and its thread, an issue carries any number of **context notes**: a title
and a block of markdown, held beside the issue rather than in it. Taxis keeps them folded behind
their titles, so they accumulate over an issue's life without any of it competing for a reader's
attention.

```
list_context(issue_id: 57)                      read them
add_context(issue_id: 57, title: …, text: …)    attach one
update_context(issue_id: 57, context_id: 9, title: …, text: …)   rewrite one in place
```

This is where implementation detail, findings and results belong. Three places, one right answer
for each:

| | What belongs there |
| --- | --- |
| `description` | What the work *is*. One statement, kept current — what every reader has to read, and what a dispatched worker is shown as its task. |
| The comment thread | The conversation: review verdicts, questions, decisions and their reasons. |
| A context note | What the next agent would otherwise rediscover: what you tried, what you measured, which approach failed and why, what the build environment needs. |

**Do not append your results to the description.** Appending run notes to the one field a reader
is meant to read displaces the task with a log of the work. And do not leave them in a comment:
the thread is a conversation, and a note dropped into it sinks under everything said since.

**Read them before you start.** `list_context` — or, if your prompt carries `{{issue_context}}`,
you already have them and need not fetch anything. Whatever the last agent on this issue learned
is there and nowhere else. Then, when your own work is done, record what you learned that the
diff does not show.

**Revise rather than pile up.** A note that has gone out of date is rewritten with
`update_context`, not contradicted by a second one. Title and text replace what was there — a
note is revised whole, so pass the full text you want it to end up with. `get_issue` shows the
titles; `list_context` gives you the bodies.

Notes are exactly as visible as the issue they hang off. Nothing secret goes in one.

## Reviewing

```
list_issues_in_review(project_id: 42)
decide_issue(issue_id: 57, decision: "approve" | "complete" | "reject", notes: "...")
```

| Decision | Effect |
| --- | --- |
| `approve` | Enqueues the merger for the latest attached PR. The PR lands; **the issue stays open.** |
| `complete` | Marks the issue finished. Merges nothing. |
| `reject` | Returns the issue to open, with your notes recorded as a request-changes review. |

An issue listed with `[proposed complete]` has no PR to judge. A worker proposed it complete with
`propose_complete`, and its comment thread says why. Check that claim, then `complete` it or
`reject` it with what is still missing. `approve` does not apply, since there is nothing to merge.

Approving is a verdict on the *pull request*, not on the issue: one PR is rarely the whole issue,
and an issue may collect several. So approve when the code should land, and `complete` separately
once the issue's actual goal is met — which may be after several approved PRs, or immediately
after one.

Judge the PR against what its issue asked for, which `get_issue` will show you.

`decide_issue` records your `notes` as a **review comment** on the issue automatically, carrying
the verdict, so it renders as a review in taxis and a rejection always leaves a trace the next
worker can read. Put the actual reasoning in `notes` — "rejected" on its
own tells them nothing. Use `comment_issue` for anything beyond the verdict, such as replying to a
worker's question or leaving guidance without deciding yet.

## Completing a project

When a project's goal is met and nothing is left worth planning, a planner says so:

```
complete_project(project_id: 42, summary: "What was delivered, and why nothing is left")
```

This marks the project's anchor issue completed and posts the summary on it. From then on the
dispatcher spawns no role for the project, planners included. It is refused while any issue in the
project is still open or claimed. Reopening the anchor issue in taxis undoes it.

## Which tools you have

Tools are gated per task by permission group:

- `manage_issues` — `list_projects`, `list_issues`, `get_issue`, `create_issue`, `update_issue`,
  `list_labels`, `list_actors`, `complete_project`
- `work_issues` — `list_open_issues`, `claim_issue`, `release_claim`, `attach_pr`, `split_issue`,
  `propose_complete`
- `review_issues` — `list_issues_in_review`, `decide_issue`

`list_issue_comments` comes with any of the three, and `comment_issue` with `work_issues` or
`review_issues` — the thread is shared ground between whoever reviews and whoever reworks.

`list_context`, `add_context` and `update_context` come with any of the three, reads and writes
alike. Every role that touches an issue learns something the next one would otherwise have to
rediscover.

Labels and assignees ride on `update_issue`, so they belong to `manage_issues`: a task that can
route work is a task that was given the group for shaping the backlog.

A refusal saying the task is not authorized for a group is deliberate, not a bug. Report what you
needed; do not look for another route to it.

`queue_task` is gated differently: it belongs to no group, and no group grants it. It appears
only when your task was configured with a spawn policy, and that policy — not your permission
groups — decides which backend, model, tools and repository a task you queue may have. Everything
you leave out is inherited from your own task, and a refusal names what you may pick from
instead, so ask for what you want and read the refusal rather than guessing.

Its `pre_claim` is the one other way a claim is taken. It claims the bound issue for the task you
are queueing, not for you, and it is refused unless the policy allows it. The issue must be
unclaimed — including by you: binding an issue you hold would take the claim off your own run.
Release it first if you mean to hand the work over.
