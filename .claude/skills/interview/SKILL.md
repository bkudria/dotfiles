---
name: interview
description: "Run a structured interview to sharpen a plan, design, or idea before acting on it. Use when the user says \"interview me\", \"stress-test this plan\" or similar, and when a request leaves the user's goals or direction too open to settle with a couple of questions."
---

# Interview

An interview builds a shared understanding of what the user wants before any work starts. It ends when that understanding is confirmed, not when the first plan hangs together.

## When to Use

- The user asks to be interviewed or to have a plan stress-tested.
- A request leaves the goals, intended use, or direction open enough that more than a couple of questions stand between it and good work.

Skip it for a single clarifying question or a decision whose options are already clear: ask those directly.

When the skill loads without the user asking for an interview, say that an interview is starting and roughly how long it will run, so the user can cut it short.

The global asking rules govern how each question is put: presentation first, a recommendation for every decision, batching only small independent questions, weighty decisions alone. This skill decides which questions to ask, in what order, and when to stop.

---

## 1. Destination

Open with open-ended questions, in prose, about where the work is headed: what it is for, who uses it, what success looks like, what it should become. Offer no options yet; options drawn up before the destination is known only echo guesses about it.

Ask about what happened, not what might: "tell me about the last time this went wrong" yields facts, "would you use X?" yields predictions people rarely keep.

Move on once the destination fits in a sentence or two the user agrees with.

## 2. Decision tree

List the decisions the destination implies and which depend on which. The **frontier** is the set of decisions whose prerequisites are settled. **Fog** is decisions visible ahead but not yet statable precisely; they join the tree once earlier answers sharpen them.

Redraw the tree as answers arrive. An answer can add, remove, or reshape decisions.

## 3. Rounds

Each round:

1. **Research first.** Look up every fact the code, docs, config, or history can answer, with a subagent for broad searches. Put only decisions, and facts only the user holds, to the user.
2. **Ask the frontier**, two to four questions per round, in this order:
   1. decisions the latest answers unblocked
   2. areas the user named that no question has opened yet
   3. questions the user skipped
   4. follow-ups and probes on the latest answers

   Follow-ups never run out, so a round that leads with them leaves whole areas unasked.
3. **Probe the answers** with [references/probes.md](references/probes.md): a vague yes, an unexplained "obviously", an action with no actor, a consequence nobody followed.
4. **Settle vocabulary** as conflicts appear (below).
5. **Restate the running record.**

### Running record

Restate it briefly at the end of every round:

- **Destination**
- **Decided**: each decision with its reason
- **Open**: unanswered questions, including tangents parked to stay on the frontier, each marked *asked* or *not asked yet*. Only a question put to the user counts as asked: listing it does not, nor does the user mentioning that something depends on it.
- **Fog**
- **Out of scope**

The restatement survives context compaction and lets the user catch a misrecorded answer while it is cheap to fix.

### Shared vocabulary

Stop and settle a term when the user's word conflicts with the code, the docs, or an earlier answer; when two words name one thing; or when a word is vague ("user" or "customer"?). Use a concrete scenario to force the boundary. Pick one term. A note that two terms are equivalent is not a resolution: both will end up in the work.

Record settled terms in the project's one source of terms: its Allium spec, its `GLOSSARY.md`, or whatever it already uses. Never start a second source. Where a repo has none, the first settled term raises the question, even when it is the only one so far: ask whether to create `GLOSSARY.md` at the repo root. Once the user agrees, update it without asking; if they decline, keep terms in the running record. An interview with no repo behind it records terms only in the running record. The format is in [references/glossary.md](references/glossary.md). Commit glossary changes under the repo's own rules.

---

## 4. Completeness gate

An interview feels finished as soon as the main path hangs together, which is too early. Before ending:

1. Confirm the frontier is empty and nothing under Open or Fog is still unasked. Ask whatever is. Then ask again every question the user skipped or put off: "later" means later in this interview. An item stays open only when the user, asked again, still leaves it open. An area the user named goes out of scope only when the user says so.
2. Walk [references/completeness.md](references/completeness.md) against the record. For each class that applies and has no answer yet, ask the user, with a recommendation. An unasked class is not an assumption, and announcing a default with "tell me if you object" decides for the user instead of asking.
3. Run a pre-mortem without the user: assume the work shipped and failed, list the likely causes, and check each against the record. Any cause that no decision covers becomes a question now. Don't recite the covered ones.
4. Ask the user one closing question, in prose, in a message with no other question and before the read-back:
   - **By default:** "Of everything we've settled, what are you least sure or uneasy about? A vague feeling is enough; I'll work out what's behind it."
   - **When the user is building to find something out** (a prototype, an experiment, a first version of something new to them): "What do you most want to find out by building this, and what would make you stop or change direction?" If the destination already answers this, read that answer back and ask whether it still holds.
5. Work with whatever comes back:
   - **A vague worry:** offer one or two concrete readings of it, then check the one the user picks against the record. It is either covered by a decision or becomes a new question.
   - **"Nothing" or "not sure":** the step is done. Don't ask again.
   - **"Later":** record it under Open with the event that brings it back, such as the first playable build or the first week of use.

A reply that sounds like the end, at any point before the gate is done, means one of three things:

- **"Go ahead", "that covers it":** the user thinks the interview is finished. Name what the gate still needs and ask it.
- **"You decide", "whatever you recommend":** the user hands over decisions, not the gate. Make them, including any completeness class left unanswered, mark each as the agent's call in the read-back, and still ask the closing question.
- **"No more questions", "skip the rest":** the user waives the gate. Go to the read-back and say what was skipped.

## 5. Read-back

Summarize the shared understanding in the user's own terms: the destination, each decision with its reason, the scope, and what stays open on purpose. Walk one concrete scenario through it end to end. Act only after the user confirms. On a correction, update the record and read back the changed part.
