---
name: ask-ledger
description: "Show how often the user accepts Claude's recommended answers to AskUserQuestion dialogs, and review the answers that left the recommendation to record why. Use for the acceptance scoreboard, or to review the questions waiting for a reason."
argument-hint: "[report]"
disable-model-invocation: true
allowed-tools: Bash(${CLAUDE_SKILL_DIR}/scripts/ask-ledger *)
---

# Ask Ledger

The ledger holds one record for every question Claude asked through AskUserQuestion: what was recommended, what the user chose, and the text around it. From it come a scoreboard (how often the recommendation was accepted) and a review queue (answers that left the recommendation, waiting for the user's reason).

## Dependencies

| Dependency | Version | Notes |
|---|---|---|
| `jq` | 1.7 or later | Reads the store |
| `lockf` | any | Ships with macOS; serialises writes to the store |

---

## When to Use

- Reporting how often recommended answers are accepted, overall, by month or by project
- Reviewing the answers waiting in the queue and recording why each one left the recommendation

Argument `report`: give the scoreboard and stop. Any other argument, or none: state the scoreboard's headline as text first (the overall acceptance and how many questions wait), then run the review.

---

## The tool

Every figure and every record comes from `${CLAUDE_SKILL_DIR}/scripts/ask-ledger`. Write that full path at the start of each command, even though it repeats: the skill's `allowed-tools` rule matches only commands that begin with it, and any other form stops to ask the user's permission. That rules out holding the path in a variable (`L=...; $L annotate`) and putting `cd` or an assignment in front of it. Several commands in one call each start with the full path.

Its help follows, then the help of `annotate`, which defines the causes a review can record:

```!
${CLAUDE_SKILL_DIR}/scripts/ask-ledger --help
```

```!
${CLAUDE_SKILL_DIR}/scripts/ask-ledger annotate --help
```

`ask-ledger <command> --help` describes the columns of `report` and `list` and the fields of `show`.

---

## Scoreboard

Run `report`. Relay the overall acceptance, the three most recent months, the projects that stand out at either end, and how many questions wait for review. State every rate as k of n with its percentage: a rate without its count hides how little it may rest on. Leave the raw rows out unless asked for them.

---

## Review

A listed option records what the user chose and never why. The reason exists only in the user's memory, so the review asks for it. Any reading Claude proposes is a guess, and the user accepts most labelled recommendations; a guess presented as a recommendation would be confirmed and stored as if it were the user's own reason. That is why the review offers readings as unlabelled possibilities and treats the reason as a fact only the user holds.

1. Run `list --waiting`. With nothing waiting, say so and stop.
2. Work newest first, up to four items at a time. Read each batch with `show <id>...`. The questions of one dismissed dialog, or of one "Chat about this", form a single item: one question to the user, and every id of the dialog annotated together.
3. Present the batch as text. The reply that carries the AskUserQuestion call opens with two or three lines per item saying what was asked, what was recommended, and what was chosen or typed:

   ```text
   Cache (inventory-api, 27 Nov): which cache should the price lookup use?
   Recommended: In-process LRU. Chosen: Redis.

   CLI name (inventory-api, 25 Nov): what should the export command be called?
   Recommended: export. Typed instead: "export-csv, since a JSON export is coming too".
   ```

   The dialog shows only a question and its options, and it can cover the conversation; without these lines the user picks a reason for a decision they can no longer see. Reasoning about the items privately does not count: the lines have to be in the reply. Add no recommendation of a reason.
4. Ask one question per item with AskUserQuestion:
   - **Header:** exactly `Ledger`. The ledger leaves its own dialogs out by that header; any other header would file the review's questions as ordinary questions.
   - **Question:** one sentence that names the item, what was recommended and what was chosen or typed, and asks why. The dialog can be all the user sees, so the sentence has to stand on its own.
   - **Options:** at most two candidate readings, then `Not a divergence` and `Can't recall`. No option is labelled recommended. The user's own words arrive through Other.
5. Turn each answer into a cause and a one- or two-sentence reason on a single line, and record it with `annotate`. When two causes fit, the earliest of `bad_question`, `missing_context`, `missing_option`, `wrong_pick` wins. A `wrong_pick` reason says whether the user wanted less, more, or something different.
6. After the last batch, list what was recorded, one line per item, so the user can correct it in chat. A correction is another `annotate` for the same id.

The user can stop at any point; what is recorded stays recorded, and the rest keeps waiting.

### Candidate readings

Draw them from what the record already holds:

- the descriptions of the chosen and the recommended option, which state the trade-off the user resolved the other way;
- the answers to the other questions of the same dialog, which `show` prints as `siblings`;
- earlier answers to the same kind of question in the same project, found with `list --cwd` and `--grep`.

For an option pick, stop there: the transcript does not hold the reason. For a typed answer, a dismissal or a "Chat about this", the user's words do carry it, so read the record's `typed` and `followup` first, and the surrounding conversation through the `session-transcripts` skill when those are not enough.
