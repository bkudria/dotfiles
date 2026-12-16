---
name: next
description: Choose the single best thing to address, plan, implement, explore or prune next in a project, from wherever it records undone work, its goals and its work in flight. Invoked as /next; free text after the command steers that run.
argument-hint: "[steering]"
disable-model-invocation: true
---

# Next

Turn a project's captured ideas and loose ends into a short, reasoned choice of what to do next, then start it.

## When to Use

The user types `/next` when they have time and attention to move a project forward. Text after the command steers that one run, as in `/next something small` or `/next something not on the roadmap`.

## Terms

| Term | Meaning |
|------|---------|
| Project | The smallest standalone part containing the working directory, such as a skill, plugin, package or app; the whole repo at its root |
| Home | Where the project keeps one type of record: a file, a section, a directory, a local tool or a remote service |
| Source | Anywhere potential work shows up: the homes for tasks and ideas, and the other places step 2 lists |
| Item | One piece of potential work: an entry in a source, or work in flight |
| Area | A body of related items: those sharing a theme or a parent, such as one review's findings or one rollout's units |
| Streak | A run of recent landed changes that mostly served one area |
| Move | What to do with an item now: implement, plan, explore, interview, prune or set up |
| Candidate | An item paired with its move |
| Steering | Free text typed after `/next`, shaping this run only |

## What a Project Records

| Type | An entry is one when |
|------|----------------------|
| Task | Someone could start it now and know when it is done |
| Idea | Something must be decided or found out before work on it could start |
| Goal | It stays true, or stays wanted, after any one piece of work is finished |
| Vision | It says what the project is and why it exists |

**Sort entries by these tests, never by a name.** A file called roadmap, backlog, todo or plan holds whatever its entries turn out to be, often several types at once, and so does a heading inside it. One home can serve several types.

Little hangs on a borderline call. The type decides only whether a home is missing and where an outcome is written; an item's move comes from its readiness.

**Keep the project's system.** Call a home what the project calls it. Never rename, re-sort or split one to fit these types.

---

## Steering

Text typed after `/next` arrives at the end of this skill as `ARGUMENTS:`. It is the user's steering for this run, and it may bend any step: where items come from, what counts as promising, which moves are on offer, how many candidates to show. With no such text, every default below applies.

**Steering outranks the defaults for choosing.** Where it conflicts with the homes and sources of steps 1 and 2, the tracker rule included, or with the size of the shortlist, one slot per area, the streak or the choice of move, follow the steering. When the steering reads more than one way, take the likelier reading and name the other.

**Steering does not waive what protects the pick:**

- Every candidate is verified against the repo.
- The pick goes through AskUserQuestion, and a prune waits for the user's say-so.
- Work that is due, failing or exposed now, when the steering keeps it from being a candidate, is named after the candidates with what makes it urgent.
- With a tracker, a picked item the tracker lacks is added to it before the work starts.

**Unrecorded work.** When the steering asks for work no source records, read the sources anyway, to know what they cover. Then propose items from what the goals, the code and its history show and the sources miss. A proposed item says what in the repo it rests on, in place of where it was found. Proposals the user does not pick are written nowhere unless the user asks.

**Say how the steering was read.** Open the presentation with it: what the steering brought in, what it kept out, and which defaults it set aside. The facts behind a default are still reported: a streak is stated even when the steering keeps the run inside its area.

---

## 1. Find the homes

Find where the project keeps each type, in this order:

1. **Where the project says.** The session context, `CLAUDE.md`, `CLAUDE.local.md`, `AGENTS.md`, the README and memory entries about the project. A memory entry may also say the user refused a home for a type; that type is settled.
2. **What the project holds.** Look through the whole project, at any depth and in any format, for files and directories that could hold undone work or direction, for a task tool's data or configuration, and for the remote's issue tracker. Open what looks likely and sort its entries. Skip vendored code, fixtures and archives.
3. **The user.** With no home for tasks and none for ideas, ask where they are kept before proposing anything, unless the steering already answers. Offer to set one up, and to propose work from the goals and the code instead.

**A tracker owns the types it holds.** When a tool or service tracks the project's work, it is the only home for the types it holds: read them through it, and leave a file holding the same type out, since a second list beside the tracker drifts from it. Types it does not hold still come from their own homes.

**A home that cannot be read stops the run.** When the home for tasks or ideas fails, such as a service with an expired login, say what failed and ask how to go on: restore access, paste the items, or continue without it. Rank nothing before the answer. For any lesser source, carry on and say what was missed.

**A home is missing** only when its type is clearly absent. In doubt, count the type as covered: a line in the README that reads like a goal is enough.

## 2. Gather items

Gather from every source that exists:

- The homes for tasks and ideas.
- Memory entries about the project.
- Open issues and PRs, when the project has a GitHub remote.
- In-flight work: open PRs with failing checks or unanswered review, unmerged branches and worktrees, uncommitted changes. Skip what the repo's CLAUDE.md marks as routine noise, such as a tree that always carries unrelated modifications.
- `TODO` and `FIXME` comments, as leads: one becomes an item when the code around it shows work worth doing.

Goals and vision are direction, not items: they are the yardstick for which item serves the project most. Without them, say what the ranking leaned on instead.

Recent landed work is not a list of items either: it shows where the project's attention has been going. Read the last ten or so landed changes, from the commit log, merged PRs or a changelog, and note the area each served.

**Nothing to draw from.** With goals, propose items from the gap between them and what the project does now. With no goals either, load the `interview` skill to establish what the project is for and where it is headed, then propose.

## 3. Shortlist and verify

Read every item, and group the items into areas. Shortlist the 3–5 most promising by value toward the goals, what each unblocks, readiness and size.

**One slot per area.** An area's strongest item stands for the whole area, however many items it holds: a shortlist filled from one area offers no real choice. Two exceptions:

- Work due on a date, or an item that fixes something failing or exposed now, takes a slot of its own.
- A project with fewer than three areas fills the remaining slots from its largest.

Verify the shortlist against the repo, in parallel subagents when it has more than two items. For each: is it already done or superseded, what blocks it, what open decisions it hides, and roughly how large it is. A ranking built on unverified text recommends work that is already done.

Flag stale items met along the way, inside the shortlist or out: built, superseded, or no longer serving the goals. A stale item becomes a prune candidate. When a source is stale enough to mislead future runs, pruning it can be the recommendation itself.

**Missing homes.** One candidate, with the move set up, covers every type that has no home and was not refused. It competes with the rest on merit. When it does not make the shortlist, one line after the candidates names the missing types and invites the user to have them set up or to refuse. In a repo that is not the user's, raise only tasks and ideas: its goals and vision belong to its maintainers. Whoever owns the remote owns the repo, and a fork counts as someone else's project; with no remote, the repo is the user's unless something in it says otherwise.

## 4. Choose each candidate's move

| Move | When |
|------|------|
| implement | Decisions made, nothing blocking, scope clear |
| plan | Direction settled, but the work is large or the approach has real alternatives |
| explore | An unknown about the code, a tool or the domain must be answered before deciding |
| interview | An open decision only the user can make, or the item's goal is unclear |
| prune | Done, superseded, or no longer serves the goals |
| set up | The project has no home for one or more types |

The move follows from readiness, so an item worth doing but blocked on a decision gets interview, not implement.

## 5. Present and ask

Present the candidates in prose before asking, opening a steered run with how the steering was read. For each:

- the item, where it was found, its move and rough size; a prune has a size too, that of its edit
- why it might be next
- what picking it implies against the others: what it unblocks or defers, what it costs, what becomes of the rest
- for a prune, the exact edit
- for a set up, the types that have no home and the form recommended for each
- for a candidate standing for an area, how many more items the area holds

When the recent landed work forms a streak, say so: which area, and how many of the recent changes.

Then recommend one and say why it beats the runner-up. A streak counts against its area: among candidates close in value, recommend one from outside the streak, even when the streak's candidate is readier or smaller. Momentum is a reason to finish an item, not to stay in an area. Work that is due, failing or exposed is exempt.

Ask for the pick with AskUserQuestion, the recommendation first. The user may change a candidate's move through the answer's notes or "Other".

List flagged stale items that are not candidates after the candidates; prune them only on the user's say-so. The line about missing homes comes last.

## 6. Carry out the move

| Move | Action |
|------|--------|
| implement | Start the work now, under the session's and repo's usual rules for worktrees, tests, commits and landing |
| plan | Enter plan mode for the item |
| explore | Investigate and report the findings |
| interview | Load the `interview` skill on the item |
| prune | Apply the edit shown; picking the prune candidate approves it |
| set up | Follow [references/set-up.md](references/set-up.md) |

A pick from a tracker is taken up through the tracker's own way of starting an item, and its outcomes are recorded there.

**Keep homes true.** The commit that lands implemented work removes the item's entry, or rewrites it to what remains. After explore, interview or plan, write the outcome into the item's entry: what was learned or decided, and what the item needs next. Commit it under the repo's rules, and stop.

- An idea that is now a task moves to the home for tasks, in the form its entries take, and leaves the home for ideas in the same commit. Where one home holds both, or tasks have none, the entry stays where it is.
- A picked item with no entry, such as a proposed one, gains one in the home for its type. With no such home, put the outcome in the reply and create no file.

**Keep refusals.** When the user refuses a home for a type, save that to the project's memory, or to `CLAUDE.local.md` in a session without memory, and do not offer it again. Passing over the candidate or the line is not a refusal.
