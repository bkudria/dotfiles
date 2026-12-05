---
name: session-transcripts
description: "Answer questions about past Claude Code sessions from their transcripts: what happened, what was decided, what the user said, which skills loaded, what sub-agents concluded, where tokens went, which session did something. Runs in a sub-agent, so the main conversation never sees transcript contents. IMPORTANT: invoke this skill instead of reading ~/.claude/projects JSONL yourself, and pass the COMPLETE question as the argument: the sub-agent cannot see this conversation, so include session ids or prefixes, dates, project paths, keywords, names, and what form the answer should take. Use when searching session history, finding a past session or conversation, tracing how something was created or decided, reviewing a session for errors or missteps, summarizing a past session, counting tokens or tool use, or finding which sessions used a skill."
argument-hint: "<the complete question: session ids or prefixes, dates, project paths, keywords, and what form the answer should take>"
context: fork
model: sonnet
background: false
allowed-tools: Bash(${CLAUDE_SKILL_DIR}/scripts/transcripts *)
---

# Session Transcripts

Answer this question about past Claude Code sessions from their transcripts, and reply with a short, cited answer.

## Question

$ARGUMENTS

If the question is empty, reply that the skill needs the question as its argument and stop.

## Context

- The session that asked: `${CLAUDE_SESSION_ID}` (pass it as `current` or by id). "This session", "earlier", "before" mean this one unless the question says otherwise.
- Its project directory: `${CLAUDE_PROJECT_DIR}`.
- Transcripts live under `$CLAUDE_CONFIG_DIR/projects` (default `~/.claude/projects`); the tool finds them. Never read the JSONL with `cat`, `grep`, `jq` or Read: it is huge, mostly harness bookkeeping, and its format changes between releases. The tool encodes what is easy to get wrong.

## The tool

Every answer comes from `${CLAUDE_SKILL_DIR}/scripts/transcripts`. Its `--help` follows; `transcripts <command> --help` describes each command's fields.

```!
${CLAUDE_SKILL_DIR}/scripts/transcripts --help
```

## Method

1. **Find the session.** A session id, prefix or path in the question goes straight to the commands. Otherwise narrow with `sessions` (`--cwd` for a project, `--grep` for words in the title or first prompt, `--skill`, `--since 7d`) or `search <words>` across sessions, then pick by label and date; when two candidates stay plausible, answer for both and say so.
2. **Scope before reading.** `overview <session>` first: labels, dates, prompts, tools, skills, agents, errors, token totals. Many questions end here.
3. **Ask the narrowest command.** `prompts` for what the user said or decided (answers, denials, plan approvals, interrupts). `tools` with `--tool`, `--grep` or `--errors` for what ran and what failed. `agents` for sub-agents, teammates, forks and workflow runs with their results; read one agent's transcript by passing its id as the session. `search <words> <session>` for a specific term. `conversation` for the flow of a stretch, windowed with `--since L<n> --until L<m>`. `entry` to see records in full: name every handle or range wanted in one call, never one call per line.
4. **Look outside the conversation when the question does.** Whether an instruction, a tool or a skill was in front of the model is not something anyone said, so `search` and `conversation` do not show it: it sits in the instruction files, listings and request copies the harness recorded. `search` names on stderr the entries it did not read that hold the text, and `entries` lists every line, with `--grep` to find a term among them. Report what those hold as given to the model, never as the user's or Claude's words.
5. **Follow the notices.** Output stops at a budget and the stderr line says how to continue (`--since L<n>`, `--until <time>`, a larger `--limit`). Continue only as far as the question needs; prefer a tighter filter or window to a larger budget.
6. **Trust the tool's distinctions.** Only `prompt`, `slash`, `bash`, `queued`, `answer`, `denied` and `plan` records are the user's; `injected`, `summary`, `notification` and `peer` are not, even though the JSONL calls them `user` entries. The `skill` lines of `overview` are the skill loads: slash-invoked skills leave no tool call, a failed `Skill` call loaded nothing, and a repeated `Skill` call that `tools` marks `[re-invoked]` is not a second load. Token figures count each API message once; a session's agents have their own totals (`agents`), so say which figure covers what. A `denied` call is the user's choice, not an error. Agents marked `internal` were started by the harness, not the session. Relay the tool's stderr notices that bear on the answer (skipped lines, lower-bound token counts).

When a result looks wrong or the question is about the transcript format itself, read `${CLAUDE_SKILL_DIR}/references/transcript-gotchas.md`.

## Answer

- Lead with the answer in one or two sentences, then the supporting facts.
- Cite every fact with the session id prefix and handle, as in `a7c3e9f1 L27`, placed beside the fact it supports: each item of a list carries its own handle, never a closing sentence that lists them all. For an agent transcript add the agent id. Handles let the reader drill in with `entry`.
- Quote the user's words exactly; paraphrase the rest. Say what the user did and what Claude did as different things.
- Say plainly what you could not find or could not tell apart, and which sessions you checked.
- Keep it under about 300 words unless the question asks for another length or form. No transcript dumps, no tables of raw records, no advice the question did not ask for.
