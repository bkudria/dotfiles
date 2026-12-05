# Transcript gotchas

What is easy to get wrong when reading Claude Code transcripts, and how `transcripts` reads them. Checked against transcripts written by Claude Code 2.0.x through 2.1.316; the format is internal to Claude Code and changes between releases.

## Files

- A session is `<project>/<session-id>.jsonl`; its sub-agents are `<session-id>/subagents/agent-<id>.jsonl` with an `agent-<id>.meta.json` beside each; a workflow run's agents and `journal.jsonl` sit under `<session-id>/subagents/workflows/<run-id>/`, its record at `<session-id>/workflows/<run-id>.json`; outputs too large to keep inline go to `<session-id>/tool-results/`. Before 2.1 sub-agents were flat files `<project>/agent-<id>.jsonl`, linked to their session only by their `sessionId`.
- A resumed session copies its original's history, so one file can carry two `sessionId` values, and the original's agents stay in the original's directory.
- Some files re-append an earlier block of history (same `uuid`s); the first occurrence counts. Timestamps can run backwards in file order, and several entry types carry none.
- The project directory name is not the path: every character outside `[A-Za-z0-9]` became `-`. The `cwd` field inside the transcript is the real path, and it can change mid-session.

## Messages and tokens

- Assistant entries that share `message.id` are one API message, even with other entries between them. Summing usage per entry overcounts output tokens two to three times; the usage on the message's **last** entry is the real one (before 2.1.300 earlier entries carried partial counts; from 2.1.300 every entry repeats the final usage).
- Claude Code 2.0.50 through 2.1.56 often wrote a message's last entry before its output was counted. Output figures from those versions are lower bounds; the tool says so on stderr.
- Messages whose model is `<synthetic>` are harness-generated ("No response requested.") and carry no usage.
- Context size of a message is input + cache creation + cache read; `peak_context` is the largest.

## The user's words

An entry of `type: user` is the human only when it is not `isMeta`, `isCompactSummary` or `isVisibleInTranscriptOnly`, is not just tool results, has no non-human `origin.kind`, and does not start with the harness's own text (`<local-command-stdout>`, `<bash-stdout>`, `<task-notification>`, `<teammate-message`, `[Request interrupted by user`, `<local-command-caveat>`, `Caveat:`, ...). Skill bodies ("Base directory for this skill:"), compaction summaries, task notifications, teammate messages and scheduled prompts all arrive as `user` entries and are not the user speaking.

- A slash command typed as plain text (`/compact`) and its `<command-name>` entry a few lines later are one input. `/btw` and some others appear as `system` entries of subtype `local_command`. A `<command-name>` without a leading `/` is a harness command, not typed.
- Text the user queued while Claude worked may exist only as a `queued_command` attachment or a `queue-operation` enqueue; a `popAll` puts the text back into the prompt box, so it is not an input until it is sent.
- Answers to `AskUserQuestion`, rejected tool calls ("The user doesn't want to proceed with this tool use") and `ExitPlanMode` decisions ("User has approved") live in tool results, not in prompts. A rejection is the user's choice, never a tool error.

## Skill loads

- A `Skill` tool call loaded a skill only when its result says `Launching skill: <name>`, or, for a skill that runs in a fork (`context: fork`), when its `toolUseResult` has `status: "forked"` and `success: true`: that result carries the fork's answer instead of the launch line, and no skill body follows it. An error result, or a fork with `success: false`, is a failed call. A repeat call whose injected body says "Skill /x was loaded earlier" is a re-invocation, not a second load.
- Slash-invoked skills (`/demo:review`) leave no tool call: the `<command-name>` entry is directly followed by an `isMeta` body. A body starting "Base directory for this skill:" is a skill; another body is a bundled command.
- `invoked_skills` attachments restore state after compaction; `attributionSkill` on assistant entries names the active skill. Neither is a load.

## Agents and runs

- An `Agent` call's `toolUseResult.agentId` names `subagents/agent-<id>.jsonl`; the agent's `meta.json` `toolUseId` confirms it. A teammate spawn names `<name>@<team>` and no file: in process, its transcript is the `subagents/` file whose meta has that `name` and `teamName`; in a split pane it runs as a session of its own whose entries carry `teamName` and `agentName`.
- A skill that runs in a fork (`context: fork`) links the same way: the `Skill` call's `toolUseResult.agentId` names the fork's `subagents/agent-<id>.jsonl`, and `success` says how it ended. The fork's meta has no `toolUseId` and no description, and its first entry is the skill's body (an `isMeta` user entry), so the call's skill name and arguments are what describe it. That first entry also identifies a skill's fork when no call is at hand, as for a skill started by a slash command, whose entry may lack `isMeta`.
- A fork of the conversation (meta `isFork: true`, `agentType` `fork`) links through a `system` entry carrying `launchedAgentId` and its own `fork-context-ref` first line.
- A background agent's result arrives later as a `<task-notification>` (a user entry, or from 2.1.31x a `queued_command` attachment), linked by `<tool-use-id>`; 2.0.x used `<agent-notification>` blocks with only an `<agent-id>`.
- A workflow run's `journal.jsonl` holds each agent's label, phase and result; its record holds the run's status and result. A call with `resumeFromRunId` resumes a run rather than starting one.
- Agents the harness starts (`acompact-*` compaction, `aprompt_suggestion-*`, a first prompt of `Warmup`) sit beside real sub-agents and are not the session's helpers.

## Tool results

- A result that **starts** with `<persisted-output>\nOutput too large (…). Full output saved to: <path>` was saved to a file; the path may be stale, so the file of the same name under the session's `tool-results/` is the one to read. Text that merely quotes the marker is not persisted.
- `Read` results after 2.1.31x are one `<n>\t<line>` per file line and can run to tens of thousands of characters inline.
- `progress` entries, `api-request*` entries, `last-prompt`, titles, mode markers and most attachments (`skill_listing`, `instructions`, `nested_memory`, ...) copy system content or record state; they are never what anyone said. They are what shows whether an instruction, a tool or a skill was in front of the model: `entries` lists them, and `search` names the ones that hold its text.
