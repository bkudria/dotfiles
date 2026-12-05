# Fixture facts

`config/` stands in for `CLAUDE_CONFIG_DIR`. Paths below are relative to `config/`. A handle `L<n>` is line `n` (from 1)
of the file it is listed under. Token figures follow the rules in `references/transcript-gotchas.md`: de-duplicate by `uuid`, then take the usage of the **last**
entry of each `message.id`; context = input + cache creation + cache read.

## Conventions

- The files under `config/` are edited by hand. Add a case as a new session, or as lines appended at the end of a file:
  tests cite handles, so no existing line may move. Record each addition here and in `mtimes.tsv`.
- `mtimes.tsv` lists `<path>\t<YYYYMMDDhhmm.SS>` for every file under `config/`. Apply it with `TZ=UTC touch -t`.
- Stored absolute paths inside transcripts (persisted-output paths, `persistedOutputPath`, `transcriptDir`, `scriptPath`)
  point under `/tmp/sessions-fixture/config/projects/`, which never exists. Every lookup must fall back to the tree.
  `outputFile` and `<output-file>` paths point under `/private/tmp/claude-501/` and never exist either.
- Entry uuids are patterned `<file prefix><n>-0000-4000-8000-<n>` (hex). They are never file names.
- Short names used below:

| Name | Path |
|---|---|
| `ALPHA` | `projects/-tmp-sessions-fixture-alpha/a7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e` |
| `STUB` | `projects/-tmp-sessions-fixture-alpha/b5a7c9e1-0d2f-4a4b-9c6e-8f0a2b4c6d8e` |
| `BETA` | `projects/-tmp-sessions-fixture-beta/b2d4f6a8-1c3e-4a5b-8d7f-9e0a1b2c3d4e` |
| `RESUMED` | `projects/-tmp-sessions-fixture-beta/b9e1c3a5-7d2f-4e6a-8b0c-1d3e5f7a9b2c` |
| `FLAT` | `projects/-tmp-sessions-fixture-flat/c4e6a8b0-2d4f-4a6c-9e8a-0b2c4d6e8f1a` |
| `SDK` | `projects/-tmp-sessions-fixture-scuttlerun-project-Xy12/d1f3b5d7-9e0a-4c2e-a4b6-c8d0e2f4a6b8` |
| `RELOC` | `projects/-tmp-sessions-fixture-reloc/e5a7c9b1-3d5f-4b7d-8f9a-0c1e2a3b4c5d` |
| `UNDER` | `projects/-tmp-sessions-fixture-under-score/f6b8d0e2-4a6c-4e8a-b0c2-d4e6f8a0b2c4` |
| `GAMMA` | `projects/-tmp-sessions-fixture-gamma/c7d9e1f3-5a6b-4c8d-9e0f-1a2b3c4d5e6f` |
| `WF` | `ALPHA/subagents/workflows/wf_5d1c9a7e-3b2` |
| `DELTA` | `projects/-tmp-sessions-fixture-delta/d5e7f9a1-3b5c-4d7e-9f1a-2b4c6d8e0f13` |
| `MATE` | `projects/-tmp-sessions-fixture-delta/f3a5c7e9-1b3d-4f5a-8c7e-9a1b3c5d7e9f` |
| `ECHO` | `projects/-tmp-sessions-fixture-echo/e2c4a6b8-0d2f-4b4d-8e6f-1a3b5c7d9e0f` |
| `FOXTROT` | `projects/-tmp-sessions-fixture-foxtrot/f0d2b4c6-8e0a-4b2c-9d4e-6f8a0b2c4d6e` |
| `FORKED` | `projects/-tmp-sessions-fixture-forked/c3e5a7b9-1d3f-4b5d-8f7a-9c1e3a5b7d9f` |
| `RECALL` | `projects/-tmp-sessions-fixture-recall/e7b9d1f3-5a7c-4e9b-8d1f-3a5c7e9b1d3f` |

`X.jsonl` is the main transcript; `X/` is its session directory.

## Sessions

| Name | Session id | Lines | cwd (first) | Versions | Origin | Label (source) | Listed | mtime (UTC) |
|---|---|---|---|---|---|---|---|---|
| ALPHA | `a7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e` | 83 | `/tmp/sessions-fixture/alpha` | 2.1.314 | cli | `alpha fixture session` (custom-title L79) | yes | 2026-10-30 11:30:00 |
| STUB | `b5a7c9e1-0d2f-4a4b-9c6e-8f0a2b4c6d8e` | 1 | none | none | (no entrypoint) | — | **no** (stub) | 2026-10-30 12:00:00 |
| SDK | `d1f3b5d7-9e0a-4c2e-a4b6-c8d0e2f4a6b8` | 5 | `/tmp/sessions-fixture/scuttlerun-project-Xy12` | 2.1.310 | sdk | `Rename the report generator skill` (ai-title L4) | only with an origin filter that admits sdk | 2026-10-29 12:00:00 |
| RELOC | `e5a7c9b1-3d5f-4b7d-8f9a-0c1e2a3b4c5d` | 10 | `/tmp/sessions-fixture/reloc` | 2.1.312 | cli | `Show the release notes` (ai-title L2) | yes | 2026-10-28 12:00:00 |
| UNDER | `f6b8d0e2-4a6c-4e8a-b0c2-d4e6f8a0b2c4` | 3 | `/tmp/sessions fixture/under_score` | 2.1.314 | cli | `List the files with spaces in their names.` (first human input L2) | yes | 2026-10-27 12:00:00 |
| GAMMA | `c7d9e1f3-5a6b-4c8d-9e0f-1a2b3c4d5e6f` | 24 | `/tmp/sessions-fixture/gamma` | 2.1.316 | cli | `gamma-indexer` (agent-name L14) | yes | 2026-10-26 15:00:00 |
| RESUMED | `b9e1c3a5-7d2f-4e6a-8b0c-1d3e5f7a9b2c` | 7 | `/tmp/sessions-fixture/beta` | 2.1.206 | cli | `Find where the header should live.` (first human input L1) | yes | 2026-07-20 12:00:00 |
| BETA | `b2d4f6a8-1c3e-4a5b-8d7f-9e0a1b2c3d4e` | 22 | `/tmp/sessions-fixture/beta` | 2.1.206 | cli | `Summarise the beta build failures.` (first human input L2) | yes | 2026-07-15 12:00:00 |
| FLAT | `c4e6a8b0-2d4f-4a6c-9e8a-0b2c4d6e8f1a` | 8 | `/tmp/sessions-fixture/flat` | 2.0.76 | cli (no entrypoint) | `Flat era config loader search` (legacy summary L1) | yes | 2026-01-03 12:00:00 |
| ECHO | `e2c4a6b8-0d2f-4b4d-8e6f-1a3b5c7d9e0f` | 19 | `/tmp/sessions-fixture/echo` | 2.0.65 | cli (no entrypoint) | `Explore the schema code and the state updates in the background.` (first human input L1) | yes | 2025-12-08 09:06:00 |
| DELTA | `d5e7f9a1-3b5c-4d7e-9f1a-2b4c6d8e0f13` | 18 | `/tmp/sessions-fixture/delta` | 2.1.220 | cli | `Run the audit workflow, then check the log and bring in a reviewer.` (first human input L1) | yes | 2025-12-06 10:06:00 |
| MATE | `f3a5c7e9-1b3d-4f5a-8c7e-9a1b3c5d7e9f` | 6 | `/tmp/sessions-fixture/delta` | 2.1.220 | cli | none (no title and no human input) | yes | 2025-12-06 10:01:02 |
| FOXTROT | `f0d2b4c6-8e0a-4b2c-9d4e-6f8a0b2c4d6e` | 43 | `/tmp/sessions-fixture/foxtrot` | 2.1.312 | cli | `Sort the fixtures by era, then reload the skills.` (first human input that is not a decision, L3) | yes | 2025-11-20 12:00:00 |
| FORKED | `c3e5a7b9-1d3f-4b5d-8f7a-9c1e3a5b7d9f` | 6 | `/tmp/sessions-fixture/forked` | 2.1.333 | cli | `Digest the changelog, then sweep the lint warnings.` (first human input L1) | yes | 2025-11-18 12:00:00 |
| RECALL | `e7b9d1f3-5a7c-4e9b-8d1f-3a5c7e9b1d3f` | 4 | `/tmp/sessions-fixture/recall` | 2.1.333 | cli | `What did my session yesterday decide about the cache TTL?` (first human input L1) | yes | 2025-11-16 12:00:00 |

- Default listing (cli only), newest first: ALPHA, RELOC, UNDER, GAMMA, RESUMED, BETA, FLAT, ECHO, DELTA, MATE, FOXTROT, FORKED, RECALL. With sdk
  admitted, SDK sits between ALPHA and RELOC. STUB is newest of all and must never appear. `projects/-tmp-sessions-fixture-flat/agent-*.jsonl` are
  flat sub-agents, never sessions.
- Project directory names follow Claude Code's encoding (every character outside `[A-Za-z0-9]` becomes `-`):
  `/tmp/sessions fixture/under_score` → `-tmp-sessions-fixture-under-score`.
- RELOC changes cwd mid-session: L1 has `/tmp/sessions-fixture/reloc`, L4–L8 have `/tmp/sessions-fixture/elsewhere`
  (after the `relocated` entry at L3).
- RESUMED holds two `sessionId` values: L1–L5 carry BETA's id (copied history), L6–L7 its own.

## Resolution

`find` over `<arg>*.jsonl`, `agent-<arg>*.jsonl`, `agent-a<arg>*.jsonl`, all depths, excluding `journal.jsonl`:

| Argument | Matches | Expected |
|---|---|---|
| `a7c3`, `a7c3e9` | `ALPHA.jsonl` and `ALPHA/subagents/agent-a7c3e9b2d4f6a8c01.jsonl` | ambiguous, exit 2, both listed |
| `a7c3e9f`, `a7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e` | `ALPHA.jsonl` | ALPHA |
| `a7c3e9b`, `7c3e9b`, `a7c3e9b2d4f6a8c01` | `ALPHA/subagents/agent-a7c3e9b2d4f6a8c01.jsonl` | the Explore sub-agent |
| `a4c6e8f0a2b4c6d8e`, `4c6e8f0a` | `BETA/subagents/agent-a4c6e8f0a2b4c6d8e.jsonl` | BETA's sub-agent (the only copy) |
| `5f6a7b8c` | `projects/-tmp-sessions-fixture-flat/agent-5f6a7b8c.jsonl` | flat sub-agent (8 hex, no leading `a`) |
| `9a0b1c2d` | `projects/-tmp-sessions-fixture-flat/agent-9a0b1c2d.jsonl` | flat Warmup agent |
| `acompact`, `compact-3f9a1c` | `ALPHA/subagents/agent-acompact-3f9a1c.jsonl` | internal compaction agent |
| `prompt_suggestion`, `aprompt_suggestion-8d2e4b` | `ALPHA/subagents/agent-aprompt_suggestion-8d2e4b.jsonl` | internal suggestion agent |
| `planner`, `aplanner` | `ALPHA/subagents/agent-aplanner-5e1f0a2b3c4d5e6f.jsonl` | teammate |
| `does-the-lexer`, `adoes` | `ALPHA/subagents/agent-adoes-the-lexer-0a1b2c3d4e5f6a7b.jsonl` | fork agent |
| `a3d1e5f7` | `ALPHA/subagents/agent-a3d1e5f7a9b0c2d4e.jsonl` | an agent whose prompt quotes `[session-transcripts:fork]` |
| `a0f1`, `a9e8` | `WF/agent-a0f1e2d3c4b5a6978.jsonl`, `WF/agent-a9e8d7c6b5a4f3e21.jsonl` | workflow agents |
| `b5a7`, `b2d4`, `b9e1`, `c4e6`, `d1f3`, `e5a7`, `f6b8` | the one session with that prefix | STUB, BETA, RESUMED, FLAT, SDK, RELOC, UNDER |
| `c7d9` | `GAMMA.jsonl` | GAMMA (no session directory) |
| `wf_5d1c9a7e-3b2` | (rule 3) | ALPHA |
| `e0a0` | nothing | exit 2 (entry uuids are not file names) |
| `d5e7`, `e2c4`, `f3a5` | the one session with that prefix | DELTA, ECHO, MATE |
| `areviewer`, `a1e3`, `a2b4`, `a5c7`, `a6d8` | the one agent file in `DELTA/` with that id | DELTA's agents |
| `a1d2`, `a4b5`, `a7e8`, `a0b1`, `a3c4` | the one flat agent file beside ECHO | ECHO's agents |
| `f0d2` | `FOXTROT.jsonl` | FOXTROT (no session directory) |
| `c3e5` | `FORKED.jsonl` | FORKED |
| `a8d0`, `8d0f`, `a8d0f2b4c6e8a0c2e` | `FORKED/subagents/agent-a8d0f2b4c6e8a0c2e.jsonl` | the `digest` skill's fork |
| `a9b1` | nothing | exit 2 (the failed fork left no file) |
| `e7b9` | `RECALL.jsonl` | RECALL |
| `ab3d`, `b3d5`, `ab3d5f7a9c1e3b5d7` | `RECALL/subagents/agent-ab3d5f7a9c1e3b5d7.jsonl` | this skill's fork in RECALL |
| `ALPHA/tool-results/b4k7m2q9x.txt` (as a path) | — | ALPHA |
| `RELOC/tool-results/c8n2v5x1q.txt` (as a path) | — | RELOC |

With `CLAUDE_CODE_SESSION_ID=a7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e`, the current session is ALPHA: `current` resolves
to `ALPHA.jsonl`, and `list` and `search` mark its row. `ALPHA/` holds eight `.jsonl` transcripts (six in
`subagents/`, two in `WF/`; `WF/journal.jsonl` is not a transcript).

## ALPHA (current era, 2.1.314)

### Lines

| L | Entry | Role in the rules |
|---|---|---|
| 1 | `permission-mode` (`default`) | state |
| 2 | `mode` (`normal`) | state |
| 3 | attachment `hook_success` (SessionStart:startup, stdout `fixture hook ready`) | content kind `hook` |
| 4 | user, origin human, typed: ``Check the CONTENT_TERM_ALPHA parser, then please run "make test" now.`` (uuid `e0a00003-0000-4000-8000-000000000003`) | human input H1 |
| 5 | attachment `skill_listing` | NOISE_ONLY_TERM; never searched |
| 6 | attachment `instructions` | NOISE_ONLY_TERM; never searched |
| 7 | `api-request-blob` | NOISE_ONLY_TERM; never searched |
| 8 | `api-request` | never searched |
| 9 | `ai-title` `Review the parser and run the tests` | sentence title |
| 10 | assistant M1 block 0: thinking `The CONTENT_TERM_ALPHA parser lives under src; search for it first.` | kind `thinking` |
| 11 | assistant M1 block 1: text `Searching the source first.` | |
| 12 | assistant M1 block 2: tool_use T1 Bash `rg -n CONTENT_TERM_ALPHA src` (+ `wireToolInputs` with `cd /tmp/sessions-fixture/alpha && ` prefix) | |
| 13 | user tool_result T1 | |
| 14 | assistant M2 block 0: text `CONTENT_TERM_ALPHA is defined in src/parser.c. The rules live in lib.jq; running the tests next.` | |
| 15 | assistant M2 block 1: tool_use T2 Bash `make test` | |
| 16 | user tool_result T2 (persisted output) | sits between blocks of M2 |
| 17 | assistant M2 block 2: tool_use T3 `mcp__demo__fetch` | |
| 18 | user tool_result T3 (array content; `toolUseResult` is an array) | |
| 19 | assistant M3: text `Tests pass. Skipping --force-push-now; it needs your approval.` | |
| 20 | user isMeta `<local-command-caveat>…` | injected |
| 21 | user `<command-name>/effort</command-name>` (args `high`; no origin key) | human input H2 |
| 22 | user `<local-command-stdout>Set effort level to high (this session only)</local-command-stdout>` | output of H2 |
| 23 | user `<command-message>demo:review</command-message>\n<command-name>/demo:review</command-name>\n<command-args>parser changes</command-args>` (origin human) | human input H3 |
| 24 | user isMeta `Base directory for this skill: /tmp/sessions-fixture/plugins/demo/skills/review…` | injected (skill body) |
| 25 | assistant M4 block 0: text `Reviewing the parser changes.` (attributionSkill `demo:review`) | |
| 26 | assistant M4 block 1: tool_use T4 AskUserQuestion (attributionSkill `demo:review`) | |
| 27 | user tool_result T4 with `toolUseResult.answers` | human input H4 |
| 28 | assistant M5: tool_use T5 Edit (attributionSkill `demo:review`) | |
| 29 | user tool_result T5, `is_error: true`, `toolDenialKind: user-rejected` | human input H5 |
| 30 | assistant M6: tool_use T6 Bash `cat missing.txt` | |
| 31 | user tool_result T6, `is_error: true` | |
| 32 | assistant M7: tool_use T7 Skill `nope` | |
| 33 | user tool_result T7 `<tool_use_error>Unknown skill: nope</tool_use_error>`, `is_error: true` | failed Skill call |
| 34 | assistant M8: text `That skill does not exist; continuing without it.` (uuid `e0a0001e-0000-4000-8000-00000000001e`) | peak context |
| 35 | user plain `/compact` (no origin key) | merged into H6 |
| 36 | system `compact_boundary` | compaction C1 |
| 37 | user `isCompactSummary` + `isVisibleInTranscriptOnly` | summary |
| 38 | user isMeta `<local-command-caveat>…` | injected |
| 39 | user `<command-name>/compact</command-name>` | human input H6 |
| 40 | user `<local-command-stdout>\u001b[2mCompacted (ctrl+o to see full summary)\u001b[22m</local-command-stdout>` | output of H6 |
| 41 | attachment `file` (`/tmp/sessions-fixture/alpha/src/parser.c`, content `#define MODE_LENIENT 1\n`) | kind `file` |
| 42 | attachment `plan_file_reference` (`/tmp/sessions-fixture/plans/strict-parser-plan.md`) | kind `plan` |
| 43 | attachment `invoked_skills` [`demo:review`, path `plugin:demo:review`] | restore; never searched |
| 44 | user, origin human: text `The output looks wrong here: [Image #1]` + one image block (`imagePasteIds: [1]`) | human input H7 |
| 45 | assistant M9: tool_use T8 Skill `alpha-helper` | |
| 46 | user tool_result T8 `Launching skill: alpha-helper` | |
| 47 | user isMeta `Base directory for this skill: /tmp/sessions-fixture/alpha/.claude/skills/alpha-helper…` (`sourceToolUseID` = T8) | injected (skill body) |
| 48 | assistant M10: tool_use T9 Skill `alpha-helper` (attributionSkill `alpha-helper`) | |
| 49 | user tool_result T9 `Launching skill: alpha-helper` | |
| 50 | user isMeta `Skill /alpha-helper was loaded earlier (see the invoked-skills reminder above); this is a NEW invocation — …` (`sourceToolUseID` = T9) | injected; re-invoked |
| 51 | assistant M11: tool_use T10 ExitPlanMode (attributionSkill `alpha-helper`) | |
| 52 | user tool_result T10 `User has approved your plan. …` | human input H8 |
| 53 | `ai-title` `strict-parser-plan` | single token (plan slug) |
| 54 | assistant M12: text `Starting the strict-mode change.` | |
| 55 | user `[Request interrupted by user]` (`interruptedMessageId` = M12) | interrupt event |
| 56 | assistant, model `<synthetic>`: `No response requested.` | synthetic |
| 57 | user `<bash-input>git status</bash-input>` | human input H9 |
| 58 | user `<bash-stdout>On branch main\nnothing to commit, working tree clean</bash-stdout><bash-stderr></bash-stderr>` | output of H9 |
| 59 | user, origin human: `Spin up helpers for the tokenizer tests and the rollout.` | human input H10 |
| 60 | assistant M13 block 0: tool_use T11 Agent (Explore, background) | |
| 61 | user tool_result T11 (async launch) | |
| 62 | assistant M13 block 1: tool_use T12 Agent (teammate `planner`) | |
| 63 | user tool_result T12 (teammate spawn) | |
| 64 | assistant M13 block 2: tool_use T13 Workflow (`wireToolInputs` holds `args` as a string) | |
| 65 | user tool_result T13 (workflow launch) | |
| 66 | user, **no isMeta, no origin**: `Another Claude session sent a message:\n<teammate-message teammate_id="planner" …` | peer |
| 67 | user `<task-notification>` for T11 (origin `task-notification`, promptSource `system`) | notification |
| 68 | user `<task-notification>` for T13 | notification |
| 69 | attachment `queued_command` `Also check the lexer.` (commandMode `prompt`, origin human) | human input H11 |
| 70 | assistant M14: text `Both helpers finished; the lexer check is next.` | |
| 71 | system `local_command` `<command-name>/btw</command-name>` (args `does the lexer share the parser's token table?`) | human input H12 |
| 72 | system `informational` with `launchedAgentId: adoes-the-lexer-0a1b2c3d4e5f6a7b` | fork link |
| 73 | user `<command-message>doctor</command-message>\n<command-name>/doctor</command-name>` (origin human) | human input H13 |
| 74 | user isMeta `# Fixture Doctor\n\nCheck the installation and report any problems you find.` | injected (bundled body) |
| 75 | assistant M15: text `The installation looks healthy.` | |
| 76 | system `away_summary` `While you were away: the parser review finished and strict mode is planned behind a flag.` | kind `recap` |
| 77 | attachment `brand_new_kind` | unknown to every rule |
| 78 | `custom-title` `alpha draft` | |
| 79 | `custom-title` `alpha fixture session` | label |
| 80 | user, origin human: `Thanks, wrap up.` | human input H14 |
| 81 | assistant M16: text `Done.` | |
| 82 | `last-prompt` (`Thanks, wrap up.`) | never searched |
| 83 | `cost-state` | per-process totals |

Entry counts: user 37, assistant 24, attachment 8, system 4, ai-title 2, custom-title 2, and one each of
permission-mode, mode, api-request, api-request-blob, last-prompt, cost-state. No corrupt lines, no duplicate uuids, no
backwards timestamps. First timestamp `2026-10-30T10:00:01.950Z` (L3), last `2026-10-30T10:32:05.181Z` (L81).

### Human input (14) and related events

| # | Handle | Kind | Text | Timestamp |
|---|---|---|---|---|
| H1 | L4 | prompt | ``Check the CONTENT_TERM_ALPHA parser, then please run "make test" now.`` | 10:00:04.781Z |
| H2 | L21 | slash | `/effort high` | 10:00:35.550Z |
| H3 | L23 | slash | `/demo:review parser changes` | 10:00:41.998Z |
| H4 | L27 | answer | `Which parser mode should the review target?` → `Strict (Recommended)` | 10:00:51.598Z |
| H5 | L29 | denied | Edit (T5) rejected; feedback `Keep lenient mode until the release.` | 10:00:56.350Z |
| H6 | L39 (plain record L35) | slash | `/compact` — L35 and L39 are one input | 10:01:21.398Z (L35: 10:01:11.798Z) |
| H7 | L44 | prompt | `The output looks wrong here: [Image #1]` plus `[image]` | 10:01:30.117Z |
| H8 | L52 | plan | ExitPlanMode (T10) approved; plan `# Plan\n\n1. Switch the parser to strict mode behind a flag.` | 10:01:51.517Z |
| H9 | L57 | bash | `git status` | 10:02:00.717Z |
| H10 | L59 | prompt | `Spin up helpers for the tokenizer tests and the rollout.` | 10:19:53.181Z |
| H11 | L69 | queued | `Also check the lexer.` (attachment only; no user entry has this text) | 10:25:10.317Z |
| H12 | L71 | slash | `/btw does the lexer share the parser's token table?` (system `local_command`) | 10:26:41.581Z |
| H13 | L73 | slash | `/doctor` | 10:28:33.517Z |
| H14 | L80 | prompt | `Thanks, wrap up.` | 10:32:03.150Z |

- Interrupt: L55 `[Request interrupted by user]`, interrupting M12 (L54).
- Output: L22 (of H2), L40 (of H6), L58 (of H9).
- Not input: injected L20, L24, L38, L47, L50, L74; summary L37; peer L66; notification L67, L68; tool results.

### Skill loads

| Handle | Name | How | Evidence |
|---|---|---|---|
| L23 → L24 | `demo:review` | slash, `skill` | body starts `Base directory for this skill:` |
| L45 → L46 → L47 | `alpha-helper` | Skill tool | result `Launching skill: alpha-helper`; body `sourceToolUseID` = T8 |
| L73 → L74 | `doctor` | slash, `bundled` | body does not start with `Base directory` |

- Failed call: T7 (L32) Skill `nope` → L33 `<tool_use_error>Unknown skill: nope</tool_use_error>`. Not a load.
- Re-invoked: T9 (L48) Skill `alpha-helper` → L49 `Launching skill: alpha-helper` → L50 `Skill /alpha-helper was loaded
  earlier…`. A re-invoked event, not a second load.
- Restore: L43 `invoked_skills` lists `demo:review`. State, not a load.
- `attributionSkill` (never a load): `demo:review` on L25, L26, L28; `alpha-helper` on L48, L51.
- `/effort` (L21), `/compact` (L39) and `/btw` (L71) are not followed by an isMeta body: no load.

### Tool calls (13; 3 errors)

| Call | Tool use id | Tool | Input | Result | Status | Result chars |
|---|---|---|---|---|---|---|
| L12 | `toolu_01FxAlpha000000000000001` | Bash | `rg -n CONTENT_TERM_ALPHA src` | L13 | ok | 96 |
| L15 | `toolu_01FxAlpha000000000000002` | Bash | `make test` | L16 | ok, persisted | 2277 (real output 3402 bytes) |
| L17 | `toolu_01FxAlpha000000000000003` | mcp__demo__fetch | `{"url":"https://example.invalid/parser-spec"}` | L18 | ok | 49 (one text block) |
| L26 | `toolu_01FxAlpha000000000000004` | AskUserQuestion | one question, two options | L27 | ok | 153 |
| L28 | `toolu_01FxAlpha000000000000005` | Edit | `src/parser.c`, `MODE_LENIENT` → `MODE_STRICT` | L29 | error (rejected, `user-rejected`) | 231 |
| L30 | `toolu_01FxAlpha000000000000006` | Bash | `cat missing.txt` | L31 | error | 55 |
| L32 | `toolu_01FxAlpha000000000000007` | Skill | `nope` | L33 | error | 52 |
| L45 | `toolu_01FxAlpha000000000000008` | Skill | `alpha-helper` | L46 | ok | 29 |
| L48 | `toolu_01FxAlpha000000000000009` | Skill | `alpha-helper` | L49 | ok | 29 |
| L51 | `toolu_01FxAlpha000000000000010` | ExitPlanMode | plan | L52 | ok | 319 |
| L60 | `toolu_01FxAlpha000000000000011` | Agent | Explore, `Survey tokenizer tests`, background | L61 | ok | 397 (one text block) |
| L62 | `toolu_01FxAlpha000000000000012` | Agent | teammate `planner` | L63 | ok | 180 (one text block) |
| L64 | `toolu_01FxAlpha000000000000013` | Workflow | `{"name":"fixture-scan","args":{"target":"src"}}` | L65 | ok | 522 |

`is_error` is `true` on L29, L31, L33; `false` on L13, L16, L65; absent on the other results.

Persisted output (L16): the text starts with the persisted-output marker, says `Output too large (3.3KB)` and
`Preview (first 2KB)`, and names
`/tmp/sessions-fixture/config/projects/-tmp-sessions-fixture-alpha/a7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e/tool-results/b4k7m2q9x.txt`,
which does not exist. The real file is `ALPHA/tool-results/b4k7m2q9x.txt`, **3402 bytes** (60 lines). `toolUseResult`
also carries `persistedOutputPath` (the stored path) and `persistedOutputSize: 3402`.

### API messages and tokens

| Message | Lines | Blocks | Input | Cache creation | Cache read | Output | Context |
|---|---|---|---|---|---|---|---|
| M1 `msg_01FxAlpha000000000000001` | L10, L11, L12 | thinking, text, tool_use | 3 | 5200 | 12000 | 180 | 17203 |
| M2 `msg_01FxAlpha000000000000002` | L14, L15, L17 | text, tool_use, tool_use | 1 | 900 | 17200 | 240 | 18101 |
| M3 `…003` | L19 | text | 1 | 1200 | 18100 | 60 | 19301 |
| M4 `…004` | L25, L26 | text, tool_use | 2 | 1500 | 19300 | 150 | 20802 |
| M5 `…005` | L28 | tool_use | 1 | 300 | 20800 | 90 | 21101 |
| M6 `…006` | L30 | tool_use | 1 | 250 | 21100 | 40 | 21351 |
| M7 `…007` | L32 | tool_use | 1 | 200 | 21350 | 30 | 21551 |
| M8 `…008` | L34 | text | 1 | 180 | 21550 | 25 | **21731** |
| M9 `…009` | L45 | tool_use | 3 | 7000 | 4000 | 35 | 11003 |
| M10 `…010` | L48 | tool_use | 1 | 2600 | 11000 | 30 | 13601 |
| M11 `…011` | L51 | tool_use | 1 | 400 | 13600 | 120 | 14001 |
| M12 `…012` | L54 | text | 1 | 500 | 14000 | 12 | 14501 |
| `<synthetic>` `e0a0eeee-5555-4000-8000-000000000001` | L56 | text | 0 | 0 | 0 | 0 | 0 |
| M13 `…013` | L60, L62, L64 | tool_use ×3 | 2 | 800 | 14500 | 400 | 15302 |
| M14 `…014` | L70 | text | 1 | 1100 | 15300 | 50 | 16401 |
| M15 `…015` | L75 | text | 1 | 600 | 16400 | 20 | 17001 |
| M16 `…016` | L81 | text | 1 | 200 | 17000 | 5 | 17201 |

(`…NNN` abbreviates `msg_01FxAlpha000000000000NNN`.) Every split entry repeats its message's final usage (2.1.300+).

- API messages: 17 (16 real + 1 `<synthetic>`); assistant entries: 24.
- Models: `claude-opus-5-5` only (`<synthetic>` excluded).
- Totals: input **22**, cache creation **22930**, cache read **257200**, output **1487**; peak context **21731** (M8, L34).
- Traps: summing every entry gives output 3277; first entry per message gives 1487 (same as last in this era).
- `cost-state` (L83) differs on purpose (one process run): `totalCostUSD` 0.4321; `claude-opus-5-5` inputTokens 21,
  outputTokens 1487, cacheReadInputTokens 245300, cacheCreationInputTokens 22930; `claude-haiku-5-5` inputTokens 12,
  outputTokens 230, cacheReadInputTokens 9000, cacheCreationInputTokens 6000.

### Compaction

C1: L36 `compact_boundary`, `compactMetadata.trigger` `manual`, `preTokens` 21760, `postTokens` 9120,
`cumulativeDroppedTokens` 12640, `durationMs` 21000, `logicalParentUuid` = L34's uuid. The `isCompactSummary` entry is
L37 (1 line later). Restore: L43 `invoked_skills`. The user's `/compact` is L35 + L39, output L40.

### Sub-agents

| Agent id | File | Type | Label | Link evidence | Status / result | Internal |
|---|---|---|---|---|---|---|
| `a7c3e9b2d4f6a8c01` | `ALPHA/subagents/agent-a7c3e9b2d4f6a8c01.jsonl` + `.meta.json` | Explore | `Survey tokenizer tests` (meta description) | T11 `toolUseResult.agentId` (L61); meta `toolUseId` = T11; notification L67 `<tool-use-id>` = T11 | completed (L67); result `Two tokenizer tests cover strict mode: test_strict_eof and test_strict_unknown.` | no |
| `aplanner-5e1f0a2b3c4d5e6f` | `ALPHA/subagents/agent-aplanner-5e1f0a2b3c4d5e6f.jsonl` + `.meta.json` | `planner` (spawnedAgentType general-purpose, taskKind in_process_teammate) | `Plan the strict-mode rollout` | T12 `toolUseResult.agent_id` (L63; no `agentId` key); meta has no `toolUseId` | `teammate_spawned`; last text `Rollout plan: enable strict mode behind a flag, then make it the default.` | no |
| `adoes-the-lexer-0a1b2c3d4e5f6a7b` | `ALPHA/subagents/agent-adoes-the-lexer-0a1b2c3d4e5f6a7b.jsonl` + `.meta.json` | fork (`isFork: true`) | `does the lexer share the parser's token table?` | parent L72 `launchedAgentId`; agent L1 `fork-context-ref` (`parentSessionId` ALPHA, `parentLastUuid` = L71's uuid) | last text `Yes: both include tokens.h, so they share one token table.` | no |
| `a3d1e5f7a9b0c2d4e` | `ALPHA/subagents/agent-a3d1e5f7a9b0c2d4e.jsonl` + `.meta.json` | general-purpose | `Answer a transcripts question` | none (no parent call) | last text `One session loaded alpha-helper.` | no: L1 quotes `[session-transcripts:fork]`, which marks nothing |
| `acompact-3f9a1c` | `ALPHA/subagents/agent-acompact-3f9a1c.jsonl` (no meta) | — | `Your task is to create a detailed summary of the conversation so far.` (prompt) | L1 `parentUuid` = ALPHA L34's uuid | — | **yes** |
| `aprompt_suggestion-8d2e4b` | `ALPHA/subagents/agent-aprompt_suggestion-8d2e4b.jsonl` (no meta) | — | `[SUGGESTION MODE: Suggest what the user might naturally type next into Claude Code.]` (prompt) | none | — | **yes** |

Each file's L1 user entry is its `from-parent` delegation prompt (the fork's is L2, after `fork-context-ref`). Tool
results in sub-agent and workflow-agent files carry no `toolUseResult`.

| Agent | Messages | Input | Cache creation | Cache read | Output | Model |
|---|---|---|---|---|---|---|
| `a7c3e9b2d4f6a8c01` | 2 (L2, L4) | 7 | 3060 | 2950 | 52 | claude-haiku-5-5 |
| `aplanner-5e1f0a2b3c4d5e6f` | 1 (L2) | 4 | 2000 | 0 | 40 | claude-haiku-5-5 |
| `adoes-the-lexer-0a1b2c3d4e5f6a7b` | 1 (L3) | 3 | 900 | 15000 | 18 | claude-opus-5-5 |
| `a0f1e2d3c4b5a6978` (workflow) | 2 (L2, L4) | 6 | 2540 | 2500 | 40 | claude-haiku-5-5 |
| `a9e8d7c6b5a4f3e21` (workflow) | 1 (L2+L3) | 5 | 2400 | 0 | 70 | claude-haiku-5-5 |
| `a3d1e5f7a9b0c2d4e` | 1 | 3 | 700 | 0 | 9 | claude-opus-5-5 |
| `acompact-3f9a1c` (internal) | 1 | 3 | 0 | 21500 | 300 | claude-opus-5-5 |
| `aprompt_suggestion-8d2e4b` (internal) | 1 | 2 | 0 | 16000 | 6 | claude-haiku-5-5 |

Roll-up without internal agents: 8 messages, input **28**, cache creation **11600**, cache read **20450**, output **229**.
Including internal agents: 10 messages, input 33, cache creation 11600, cache read 57950, output 535.

### Workflow run `wf_5d1c9a7e-3b2`

- Call T13 (L64) → L65 `toolUseResult`: `runId` `wf_5d1c9a7e-3b2`, `taskId` `w3k9p2m7z`, `taskType` `local_workflow`,
  `workflowName` `fixture-scan`, `transcriptDir` and `scriptPath` under the nonexistent stored root.
- Run directory `WF/`; run record `ALPHA/workflows/wf_5d1c9a7e-3b2.json`: `status` completed, `agentCount` 2,
  `result` `{"status":"ok","findings":1}`, phases `Scan`, `Report`, `totalTokens` 9000, `totalToolCalls` 2,
  `durationMs` 42000, `defaultModel` claude-haiku-5-5. The saved script is
  `ALPHA/workflows/scripts/fixture-scan-wf_5d1c9a7e-3b2.js` (not a transcript).
- Completion: L68 `<task-notification>`, `<tool-use-id>` = T13, `<status>completed</status>`,
  `<result>{"status":"ok","findings":1}</result>`.
- `WF/journal.jsonl`: L1 `launched`; L2 `started` scan/`Scan` (`a0f1e2d3c4b5a6978`); L3 `result` for it, the string
  `Scanned 3 files; one parser symbol found.`; L4 `started` report/`Report` (`a9e8d7c6b5a4f3e21`); L5 `result` for it,
  the object `{"finding":"CONTENT_TERM_ALPHA is parsed leniently","severity":"low"}`.

| Agent | Meta (type, description, phase) | Journal label / phase | Transcript | Result |
|---|---|---|---|---|
| `a0f1e2d3c4b5a6978` | workflow-subagent, `scan`, `Scan` | `scan` / `Scan` | L1 prompt (contains CONTENT_TERM_ALPHA), L2 tool_use Bash `ls src`, L3 result `parser.c\nlexer.c\nmain.c`, L4 text | `Scanned 3 files; one parser symbol found.` |
| `a9e8d7c6b5a4f3e21` | workflow-subagent, `report`, `Report` | `report` / `Report` | L1 prompt, L2 empty thinking + L3 tool_use StructuredOutput (one message), L4 attachment `structured_output` (`toolUseID` = the L3 call), L5 result `Structured output provided successfully` | `{"finding":"CONTENT_TERM_ALPHA is parsed leniently","severity":"low"}` |

## BETA (pre-2.1.300, 2.1.206)

| L | Entry | Notes |
|---|---|---|
| 1 | `permission-mode` (`acceptEdits`) | |
| 2 | user prompt `Summarise the beta build failures.` | H1 |
| 3 | assistant M1 thinking (empty), `output_tokens` 1, `stop_reason` null | partial usage |
| 4 | assistant M1 text `Reading the build log.`, `output_tokens` 1 | partial usage |
| 5 | assistant M1 tool_use T1 Bash `cat build.log`, `output_tokens` 1100 | final usage |
| 6 | user tool_result T1 `error: missing header beta.h\nerror: undefined symbol beta_init` (62 chars) | ok |
| 7 | assistant M2 text `Two failures: a missing header and an undefined symbol.` | timestamp 09:00:02.600Z, earlier than L6 (09:00:06.500Z) |
| 8 | `queue-operation` enqueue, content `Also list the warnings.` | H2 (queued; text appears nowhere else) |
| 9 | user prompt `Find where the header should live.` | H3 |
| 10 | assistant M3 text `Delegating the header search.`, `output_tokens` 1 | partial usage |
| 11 | assistant M3 tool_use T2 Agent (Explore, `Check header paths`), `output_tokens` 80 | final usage |
| 12 | user tool_result T2: two text blocks (37 and 96 chars); `toolUseResult` status `completed`, `agentId` `a4c6e8f0a2b4c6d8e` | ok |
| 13 | assistant M4 text `The header belongs in include/beta.h.` | |
| 14–19 | re-appended copies of L2–L7: same uuids, plus a `slug` key | 6 duplicates |
| 20 | truncated JSON (`…"content":"Is the warn`) | 1 corrupt line |
| 21 | user prompt `List the warnings too.` | H4 |
| 22 | assistant M5 text `No warnings were reported.` | |

- Human input (4): L2, L8 (queued), L9, L21.
- Tool calls: T1 `toolu_01FxBeta0000000000000001` (L5 → L6, ok); T2 `toolu_01FxBeta0000000000000002` (L11 → L12, ok).
- Duplicate uuids 6 (L14–L19); corrupt lines 1 (L20). After de-duplication, timestamps run backwards at L6 → L7; in raw
  file order also at L13 → L14.
- Messages (5): M1 `msg_01FxBeta0000000000000001` L3–L5 (4/3000/9000/1100); M2 `…0002` L7 (1/200/12000/45); M3 `…0003`
  L10–L11 (2/400/12300/80); M4 `…0004` L13 (1/300/12900/30); M5 `…0005` L22 (1/150/13200/12).
- Totals: input **9**, cache creation **4050**, cache read **59400**, output **1267**; peak context **13351** (M5, L22).
  Traps: first entry per message gives output 89; every de-duplicated entry gives 1270; every parsed line gives 2417.
- Model: claude-opus-5-5. No ai-title, custom-title, agent-name or summary.

Sub-agent `a4c6e8f0a2b4c6d8e`: `BETA/subagents/agent-a4c6e8f0a2b4c6d8e.jsonl` + `.meta.json` (Explore, description
`Check header paths`, `toolUseId` = T2). L1 delegation prompt `Find where the missing beta.h header should live.`; L2
thinking (`output_tokens` 1) and L3 tool_use Glob `**/beta.h` (`output_tokens` 64) are one message; L4 result
`include/beta.h` (14 chars, no `toolUseResult`); L5 text `The header belongs in include/beta.h.`. Two messages: input 4,
cache creation 3090, cache read 3400, output 86; model claude-haiku-5-5. Status completed (sync).

## RESUMED (resumed copy of BETA)

- L1–L5 are byte-identical copies of BETA L9–L13 (BETA's uuids and session id). L6 user prompt
  `Now fix the include path.`, L7 assistant `Updated the include path to include/beta.h.` (own session id).
- Human input (2): L1 `Find where the header should live.`, L6 `Now fix the include path.`.
- Agent call T2 at L3 (result L4) names `a4c6e8f0a2b4c6d8e`. `RESUMED/` does not exist; the file is found only at
  `BETA/subagents/agent-a4c6e8f0a2b4c6d8e.jsonl`.
- Messages (3): `msg_01FxBeta0000000000000003` L2–L3, `msg_01FxBeta0000000000000004` L5, `msg_01FxBetaRs00000000000001`
  L7. Input 6, cache creation 4700, cache read 34200, output 135; peak context 13201 (L5). Model claude-opus-5-5.
- Timestamps run from `2026-07-15T09:01:03.950Z` (L1) to `2026-07-20T14:00:05.781Z` (L7).

## FLAT (2.0.76, flat sub-agent layout)

| L | Entry | Notes |
|---|---|---|
| 1 | `summary` `Flat era config loader search` (`leafUuid` = L8's uuid) | label |
| 2 | user `Find the flat config loader.` (no origin / promptSource keys) | H1 |
| 3 | assistant M1 text `Delegating the search.`, `output_tokens` 1 | partial |
| 4 | assistant M1 tool_use T1 `Task` (Explore, `Locate config loader`, prompt `Locate the config loader in the flat project.`), `output_tokens` 52 | final |
| 5 | `progress`, `data.type` `agent_progress`, `data.agentId` `5f6a7b8c`, `parentToolUseID` = T1 | copy of the agent's L1 |
| 6 | `progress`, `agent_progress` | copy of the agent's L2 |
| 7 | user tool_result T1: two text blocks (29 and 72 chars); `toolUseResult` status `completed`, `agentId` `5f6a7b8c` | ok |
| 8 | assistant M2 text `The config loader is config/load.rb.` | |

- Tool call: T1 `toolu_01FxFlat0000000000000001` Task (L4 → L7, ok).
- Messages (2): `msg_01FxFlat0000000000000001` L3–L4 (3/4000/8000/52), `msg_01FxFlat0000000000000002` L8
  (1/300/12000/14). Input 4, cache creation 4300, cache read 20000, output 66; peak context 12301 (L8). Model
  claude-sonnet-4-5-20250929. No `entrypoint` on any entry.
- Flat sub-agents, both in `projects/-tmp-sessions-fixture-flat/`, both with `sessionId` = FLAT, no meta files:
  - `agent-5f6a7b8c.jsonl`: L1 delegation prompt (equals the Task prompt), L2 text `The loader is config/load.rb.`
    (claude-haiku-4-5-20251001; 4/4600/0/16). Linked to T1 by `toolUseResult.agentId` and by prompt text.
  - `agent-9a0b1c2d.jsonl`: L1 `Warmup`, L2 text. Internal (Warmup).

## SDK

L1 `queue-operation` enqueue (no content), L2 dequeue, L3 user text block `Rename the report generator skill to
report-builder.` (`promptSource` sdk, `turnOrigin` sdk, no origin) = H1 kind `sdk`, L4 ai-title, L5 assistant
`Renamed the skill to report-builder.`. `entrypoint` `sdk-ts` on L3 and L5. One message
`msg_01FxSdk00000000000000001`: 3/6000/0/20, peak 6003.

## RELOC (relocated session)

| L | Entry | Notes |
|---|---|---|
| 1 | user prompt `Show the release notes.` | H1 |
| 2 | ai-title `Show the release notes` | label |
| 3 | `relocated` (`relocatedCwd` `/tmp/sessions-fixture/elsewhere`) | |
| 4 | assistant tool_use T1 Bash `cat RELEASE.md` | |
| 5 | user tool_result T1, persisted, 2245 chars | |
| 6 | assistant tool_use T2 Bash `grep -n persisted notes.txt` | |
| 7 | user tool_result T2, 154 chars, begins `notes.txt:4:<persisted-output>` | **not** persisted (marker mid-text) |
| 8 | assistant text `The release notes list forty fixes.` | |
| 9 | ai-title `release-notes-plan` | single token |
| 10 | agent-name `release-notes-plan` | |

- L5 says `Output too large (2.4KB)` and names
  `/tmp/sessions-fixture/config/projects/-tmp-sessions-fixture-elsewhere/e5a7c9b1-3d5f-4b7d-8f9a-0c1e2a3b4c5d/tool-results/c8n2v5x1q.txt`
  (a project directory that exists nowhere). The real file is `RELOC/tool-results/c8n2v5x1q.txt`, **2502 bytes**;
  `persistedOutputSize` 2502.
- Tool ids: T1 `toolu_01FxReloc000000000000001`, T2 `toolu_01FxReloc000000000000002`; both ok.
- Messages (3): input 5, cache creation 6200, cache read 10900, output 82; peak context 6201 (L8). Model claude-opus-5-5.

## UNDER (cwd with a space and an underscore)

L1 isMeta `Base directory for this skill: /tmp/sessions fixture/under_score/.claude/skills/orphan-skill\n\n# Orphan
skill…` with no trigger: an orphan skill load named `orphan-skill`. L2 user prompt `List the files with spaces in their
names.` (H1, the label). L3 assistant `Two files have spaces in their names.` (3/4000/0/11).

## GAMMA (current era, 2.1.316)

### Lines

| L | Entry | Role in the rules |
|---|---|---|
| 1 | user, origin human, typed: `Rebuild the gamma index with full effort, then check the table.` | human input H1 |
| 2 | attachment `skill_listing` (`gamma-helper`) | NOISE_ONLY_TERM; never searched |
| 3 | attachment `ultra_effort_enter` (`reminderType` `full`) | state |
| 4 | user isMeta, `turnCompanion`: `<command-message>fixture-focus</command-message>\n<command-name>fixture-focus</command-name>\n<skill-format>true</skill-format>` (same `promptId` as L1) | injected; harness command trigger |
| 5 | user isMeta, `turnCompanion`: `# Fixture focus\n\nVerify each step before reporting it.` | injected (bundled body) |
| 6 | assistant M1 block 0: text `Reading the gamma table first.` | |
| 7 | assistant M1 block 1: tool_use T1 Read `/tmp/sessions-fixture/gamma/data/table.txt` | |
| 8 | user tool_result T1: 30000 characters inline | largest result; not persisted |
| 9 | attachment `nested_memory` (`/tmp/sessions-fixture/gamma/data/CLAUDE.md`, renderedRole `user`) | NOISE_ONLY_TERM; never searched |
| 10 | assistant M2: tool_use T2 Bash `make index`, `run_in_background: true` | background call |
| 11 | user tool_result T2 `Command running in background with ID: b8r2k6t4q. …` | |
| 12 | assistant M3: text `The index is rebuilding in the background.` | |
| 13 | `ai-title` `gamma-index-plan` | single token (plan slug) |
| 14 | `agent-name` `gamma-indexer` | label |
| 15 | `queue-operation` enqueue, content = L17's text | not input (the text appears at L17); never searched |
| 16 | `queue-operation` dequeue | |
| 17 | user `<task-notification>` for T2 (origin `task-notification`, promptSource `system`) | notification |
| 18 | assistant M4: text `The index rebuild finished with exit code 0.` | |
| 19 | user, origin human, typed: `I changed notes.md by hand; compare it with the table.` | human input H2 |
| 20 | assistant M5: tool_use T3 Bash `git diff --stat` | |
| 21 | user tool_result T3 | |
| 22 | attachment `edited_text_file` (`/tmp/sessions-fixture/gamma/notes.md`) | kind `file` |
| 23 | assistant M6 block 0: thinking, empty (signature only) | not content |
| 24 | assistant M6 block 1: text `Only the notes header changed; the table still matches it.` | |

Entry counts: user 8, assistant 8, attachment 4, queue-operation 2, ai-title 1, agent-name 1. No corrupt lines, no
duplicate uuids, no backwards timestamps. First timestamp `2026-10-26T14:00:03.950Z` (L1), last
`2026-10-26T14:20:13.781Z` (L24). `GAMMA/` does not exist: no sub-agents, workflows or persisted outputs.

### Human input (2)

| # | Handle | Kind | Text | Timestamp |
|---|---|---|---|---|
| H1 | L1 | prompt | `Rebuild the gamma index with full effort, then check the table.` | 14:00:03.950Z |
| H2 | L19 | prompt | `I changed notes.md by hand; compare it with the table.` | 14:20:03.550Z |

- Not input: injected L4, L5; notification L17; tool results L8, L11, L21; the enqueue L15 (its text is L17's).

### Skill loads

| Handle | Name | How | Evidence |
|---|---|---|---|
| L4 → L5 | `fixture-focus` | harness command, `bundled` | `<command-name>fixture-focus</command-name>` (no slash) with `<skill-format>`, directly followed by an isMeta body that does not start with `Base directory` |

- The trigger L4 is itself isMeta. No Skill tool call, `invoked_skills` or `attributionSkill`. The `skill_listing` (L2)
  names `gamma-helper`, which never loads.

### Tool calls (3; no errors)

| Call | Tool use id | Tool | Input | Result | Status | Result chars |
|---|---|---|---|---|---|---|
| L7 | `toolu_01FxGamma000000000000001` | Read | `/tmp/sessions-fixture/gamma/data/table.txt` | L8 | ok | **30000** |
| L10 | `toolu_01FxGamma000000000000002` | Bash | `make index` (description `Rebuild the gamma index`, `run_in_background: true`) | L11 | ok | 229 |
| L20 | `toolu_01FxGamma000000000000003` | Bash | `git diff --stat` | L21 | ok | 63 |

`is_error` is `false` on L11 and L21, absent on L8.

- L8 is a Read result in the 2.1.31x form: one unpadded `<n>\t<line>` per file line, 701 lines: `cell 0001 | weight 037
  | state settled` through `cell 0699 | weight 863 | state settled`, then `end` and 39 dots, then an empty line 701.
  It does not start with the persisted-output marker. `toolUseResult` is `{type: "text", file: {filePath, content
  (27304 characters), numLines: 701, startLine: 1, totalLines: 701}}`. With `--full`, a record carrying this result
  alone is longer than the default 20000-character budget.
- Background call: L11 `toolUseResult` is `{stdout: "", stderr: "", interrupted: false, isImage: false,
  noOutputExpected: false, backgroundTaskId: "b8r2k6t4q"}`. Completion L17: `<task-id>b8r2k6t4q</task-id>`,
  `<tool-use-id>` = T2, `<status>completed</status>`, `<summary>Background command "Rebuild the gamma index" completed
  (exit code 0)</summary>`, no `<result>`. Its `<output-file>` (also named in L11's text) is
  `/private/tmp/claude-501/-tmp-sessions-fixture-gamma/c7d9e1f3-5a6b-4c8d-9e0f-1a2b3c4d5e6f/tasks/b8r2k6t4q.output`,
  which never exists and is never followed.

### API messages and tokens

| Message | Lines | Blocks | Input | Cache creation | Cache read | Output | Context |
|---|---|---|---|---|---|---|---|
| M1 `msg_01FxGamma000000000000001` | L6, L7 | text, tool_use | 3 | 6000 | 9000 | 120 | 15003 |
| M2 `…002` | L10 | tool_use | 1 | 8200 | 15000 | 60 | 23201 |
| M3 `…003` | L12 | text | 1 | 300 | 23200 | 20 | 23501 |
| M4 `…004` | L18 | text | 1 | 400 | 23500 | 15 | 23901 |
| M5 `…005` | L20 | tool_use | 2 | 500 | 23900 | 40 | 24402 |
| M6 `…006` | L23, L24 | thinking (empty), text | 1 | 350 | 24400 | 30 | **24751** |

(`…NNN` abbreviates `msg_01FxGamma000000000000NNN`.) Every split entry repeats its message's final usage (2.1.300+).

- API messages: 6; assistant entries: 8. Models: `claude-opus-5-5` only.
- Totals: input **9**, cache creation **15750**, cache read **119000**, output **285**; peak context **24751** (M6,
  first entry L23).
- Trap: summing every entry gives output 435.

### Label

No `custom-title` and no `summary`; the only `ai-title` (L13) is a single token, so the label is the `agent-name`
`gamma-indexer` (L14), not the first human input (L1).

## DELTA (2.1.220: workflow resume, teammates, an interrupt)

| L | Entry | Notes |
|---|---|---|
| 1 | user, origin human: `Run the audit workflow, then check the log and bring in a reviewer.` | H1 |
| 2 | assistant M1: tool_use W1 Workflow `{"name":"audit","args":{"scope":"logs"}}` | before every Agent call |
| 3 | user tool_result W1: launch; `runId` `wf_8c2e4a6b-1d3`, `taskId` `wd1x7k2p` | |
| 4 | assistant M2: tool_use A1 Agent (Explore, `Check the audit log`) | synchronous |
| 5 | user tool_result A1: `status` completed, `agentId` `a1e3c5a7b9d1f3e5a`, `usage.output_tokens` 56 | |
| 6 | assistant M3: tool_use A2 Agent (`name` reviewer, `Review the audit findings`) | in-process teammate |
| 7 | user tool_result A2: `teammate_spawned`, `agent_id` `reviewer@session-d5e7f9a1`, `team_name` `session-d5e7f9a1`, `tmux_pane_id` `in-process`, `is_splitpane` false; no `agentId` | names no file |
| 8 | assistant M4: tool_use A3 Agent (`name` fixer, `Fix the timeout`) | split-pane teammate |
| 9 | user tool_result A3: `teammate_spawned`, `agent_id` `fixer@session-d5e7f9a1`, `tmux_pane_id` `%12`, `is_splitpane` true | its transcript is MATE |
| 10 | assistant M5: tool_use A4 Agent (Explore, `Trace the slow query`) | |
| 11 | user tool_result A4 `[Request interrupted by user for tool use]`, `is_error` true; `toolUseResult` is that text with `Error: ` | interrupted |
| 12 | user `[Request interrupted by user for tool use]` | interrupt event |
| 13 | user `<task-notification>` for W1: `<status>killed</status>`, no `<result>` | notification |
| 14 | user, origin human: `Resume the audit run.` | H2 |
| 15 | assistant M6: tool_use W2 Workflow `{"scriptPath":…,"resumeFromRunId":"wf_8c2e4a6b-1d3"}` | resumes the run |
| 16 | user tool_result W2: launch; same `runId`, `taskId` `wd2m4n6q` | |
| 17 | user `<task-notification>` for W2: completed, `<result>{"errors":1}</result>` | notification |
| 18 | assistant M7: text `The audit finished with one timeout, which the fixer is raising.` | |

- Tool ids `toolu_01FxDelta00000000000000N` for W1, A1, A2, A3, A4, W2 (N = 1–6). Messages M1–M7
  `msg_01FxDelta00000000000000N`, one entry each: input 9, cache creation 7200, cache read 98100, output 520; peak
  context 16201 (M7, L18). Model claude-opus-5-5. Entry timestamps 2025-12-06T10:00:01Z to 10:05:45Z.
- Run `wf_8c2e4a6b-1d3`: record `DELTA/workflows/wf_8c2e4a6b-1d3.json` (status completed, result `{"errors":1}`,
  summary `Audit the logs.`, defaultModel claude-haiku-5-5); `DELTA/subagents/workflows/wf_8c2e4a6b-1d3/` holds
  `journal.jsonl` (agent `a6d8f0b2c4e6a8b0d`, label `count`, result `One error: a timeout at 09:58.`) and that agent's
  transcript and meta (2 lines; output 33).

| Agent | File | Link | Status / result | Output |
|---|---|---|---|---|
| `a1e3c5a7b9d1f3e5a` | `DELTA/subagents/agent-a1e3c5a7b9d1f3e5a.jsonl` + meta (`toolUseId` A1) | A1 `agentId` | completed (sync); last text `The audit log's last error is a timeout at 09:58.` | 30 + 56 = 86; the call reports 56, as the last entry does |
| `areviewer-1a2b3c4d5e6f7a8b` | `DELTA/subagents/agent-areviewer-1a2b3c4d5e6f7a8b.jsonl` + meta (`taskKind` in_process_teammate, `name` reviewer, `teamName` session-d5e7f9a1; no `toolUseId`) | A2 by meta name and team | ends `end_turn`; last text `Fix list: raise the audit timeout in config/audit.yml.` | 45 + 35 = 80 |
| `a5c7e9a1b3c5d7e9f` | `DELTA/subagents/agent-a5c7e9a1b3c5d7e9f.jsonl` + meta (`parentAgentId` areviewer…, `toolUseId` = the reviewer's L2 call) | none in DELTA: its call is the reviewer's | last text `The audit timeout is set in config/audit.yml.` | 20 |
| `a2b4d6f8a0c2e4a6b` | `DELTA/subagents/agent-a2b4d6f8a0c2e4a6b.jsonl` + meta (`toolUseId` A4) | A4 by meta | ends on a user `[Request interrupted by user]` (L4); no text | 28 |

## MATE (DELTA's split-pane teammate `fixer`)

L1 `agent-setting` (no teamName), L2 user `<teammate-message teammate_id="team-lead">…Raise the audit timeout and rerun the
check.…` (a `peer` entry), L3 assistant tool_use Edit (output 80), L4 user tool_result, L5 assistant text `Raised the
audit timeout to 30s; the check passes.` (`end_turn`, output 25), L6 `last-prompt`. Every user and assistant entry
carries `teamName` `session-d5e7f9a1` and `agentName` `fixer`. Two messages: input 4, cache creation 6400, cache read
6100, output 105; model claude-opus-5-5. No human input and no title: listed with label `-`.

## ECHO (2.0.65, flat layout: agent notifications, a resume, an interrupt)

| L | Entry | Notes |
|---|---|---|
| 1 | user `Explore the schema code and the state updates in the background.` (no origin key) | H1 |
| 2, 4, 6 | assistant M1–M3: tool_use T1–T3 Task (Explore, background) | |
| 3, 5, 7 | user tool_result: `async_launched`, `agentId` `a1d2e3f`, `a4b5c6d`, `a7e8f9a` | |
| 8 | `queue-operation` enqueue: `<agent-notification>` for `a7e8f9a`, completed | the only record of that completion |
| 9 | `queue-operation` remove | |
| 10 | user (string): two `<agent-notification>` blocks, `a1d2e3f` and `a4b5c6d`, both completed; no `<tool-use-id>` or `<result>` | notification |
| 11 | assistant M4: tool_use T4 Task (general-purpose, `Summarise the schema`) | synchronous |
| 12 | user tool_result T4: completed, `agentId` `a0b1c2d`, `usage.output_tokens` 900 | |
| 13 | assistant M5: tool_use T5 Task with `resume` `a0b1c2d` (`Add the sixth rule`) | resumes it |
| 14 | user tool_result T5: completed, `agentId` `a0b1c2d`, `usage.output_tokens` 650 | |
| 15 | assistant M6: tool_use T6 Task (Explore, `Check the fixtures`) | |
| 16 | user tool_result T6 `[Request interrupted by user for tool use]`, `is_error` true | interrupted; names no agent |
| 17 | user `[Request interrupted by user for tool use]` | interrupt event |
| 18 | user `Thanks, that is enough.` | H2 |
| 19 | assistant M7: text, `stop_reason` null, `output_tokens` 2 | |

- Tool ids `toolu_01FxEcho000000000000000N` for T1–T6. Messages M1–M7: input 9, cache creation 5950, cache read 62500,
  output 347; peak context 12003 (M1, L2). Model claude-sonnet-4-5-20250929. No `entrypoint` on any entry.
- Flat agents in `projects/-tmp-sessions-fixture-echo/`, each `sessionId` ECHO, version 2.0.65, model
  claude-haiku-4-5-20251001, no meta files, no `stop_reason` on any message:

| Agent | Lines | Link | End | Output |
|---|---|---|---|---|
| `a1d2e3f` | L1 prompt, L2 tool_use Grep, L3 result, L4 text `Schema inference lives in lib/schema/infer.rb.` | T1 `agentId`; L10 block 1 | text | 30 + 2 |
| `a4b5c6d` | L1 prompt, L2 tool_use Read | T2; L10 block 2 | a pending tool call | 2 |
| `a7e8f9a` | L1 prompt, L2 text `Three migrations: create_schemas, add_defaults and add_nullable.` | T3; L8 enqueue | text | 1 |
| `a0b1c2d` | L1 prompt (T4's), L2 tool_use Read, L3 result, L4 text, L5 from-parent `Add the rule for nullable fields.` (T5's), L6 text `Six rules now: the five before, and nullable fields say so.` | T4 and T5 `agentId` | text | 40 + 3 + 2 = 45 in the transcript; T5 reports 650 for the final message, so 40 + 3 + 650 = 693 |
| `a3c4d5e` | L1 prompt (T6's), L2 tool_use Glob, L3 user `[Request interrupted by user]` | T6 by prompt text | a user entry | 1 |

## FOXTROT (2.1.312: human-input edge cases, odd tool results)

| L | Entry | Notes |
|---|---|---|
| 1 | `permission-mode` (`default`) | state |
| 2 | user tool_result for `toolu_01FxFoxtrotPrior00000001`, a call in an earlier session: rejection with feedback `Start from the fixture notes instead.`, `is_error` true, `toolDenialKind` user-rejected; parentUuid null | H1 `denied` (no call in this file) |
| 3 | user, origin human: `Sort the fixtures by era, then reload the skills.` | H2; the label |
| 4 | assistant M1: text `Reloading the skills first.` | |
| 5 | user isMeta `<local-command-caveat>…` | injected |
| 6 | user `<command-name>/reload-skills</command-name>` (empty args) | H3 `slash` |
| 7 | system `local_command` `<local-command-stdout>Reloaded skills: 12 skills available</local-command-stdout>` (`commandRun`) | output of H3 |
| 8 | system `local_command` `<command-name>/model</command-name>`, args `opus` | H4 `slash` |
| 9 | system `local_command` `<local-command-stdout>Set model to opus</local-command-stdout>` | output of H4 |
| 10 | assistant M2: tool_use P1 ExitPlanMode (plan `# Plan\n\n1. Sort the fixtures by era.`) | |
| 11 | user tool_result P1 `<tool_use_error>You are not in plan mode. …</tool_use_error>`, `is_error` true | a tool error, not a decision |
| 12 | assistant M3: tool_use P2 ExitPlanMode (same plan) | |
| 13 | user tool_result P2 `User has approved exiting plan mode. You can now proceed.` (`toolUseResult.plan`) | H5 `plan` approved |
| 14–17 | `queue-operation` enqueue `/effort`, popAll `/effort`, enqueue `/effort`, popAll `/effort` | not input: the command runs at L20 |
| 18 | assistant M4: text `Sorted the fixtures by era.` | |
| 19 | user isMeta `<local-command-caveat>…` | injected |
| 20 | user `<command-name>/effort</command-name>` (empty args) | H6 `slash` |
| 21 | user `<local-command-stdout>Set effort level to high</local-command-stdout>` | output of H6 |
| 22, 23 | `queue-operation` enqueue `Also check the screenshot.`, dequeue | not input: L24 delivers it |
| 24 | user, origin human: text block `Also check the screenshot.` + one image block | H7 `prompt` |
| 25–27 | `queue-operation` enqueue `Then tidy the notes.`, popAll of it, enqueue it again; never delivered | H8 `queued`, at L27 only |
| 28 | user, origin human: `Why does <command-name> show up in the transcript?` | H9 `prompt` |
| 29 | user, origin human: `Explain the tag <command-name>/clear</command-name> please.` | H10 `prompt`, not a slash command |
| 30 | `api-request-blob`, role assistant: a copy of the B1 tool_use | never an entry of the call |
| 31 | `api-request-blob`, role user: a copy of the B1 tool_result | never an entry of the result |
| 32 | assistant M5: tool_use B1 Bash `./progress.sh` | |
| 33 | user tool_result B1 `step 1\rstep 2\r\n\u0000\u0007done\u007f` (22 characters: CR, NUL, BEL, DEL) | |
| 34 | assistant M6: tool_use R1 Read `/tmp/sessions-fixture/foxtrot/screen.png` | |
| 35 | user tool_result R1: one image block, no text | size 0 |
| 36 | assistant M7: tool_use C1 `mcp__demo__click` `{"x":10,"y":20}` | |
| 37 | user tool_result C1: text `Clicked at (10, 20)` (19 characters) + one image block | size 19 |
| 38 | assistant M8: tool_use W1 Workflow `{"name":"fixture-missing"}` | |
| 39 | user tool_result W1 `<tool_use_error>Workflow "fixture-missing" not found</tool_use_error>`, `is_error` true; no run id | no run started |
| 40 | assistant M9: tool_use A1 Agent (Explore, `Survey the fixture eras`, `run_in_background` the **string** `"true"`) | background |
| 41 | user tool_result A1: `async_launched`, `agentId` `a0f2c4e6a8b0d2f4a` | no transcript exists |
| 42 | user `<task-notification>` for A1: `<status>killed</status>`, no `<result>` (origin `task-notification`) | notification |
| 43 | assistant M10: text `The survey agent was stopped; the eras are sorted.` | |

- Tool ids `toolu_01FxFoxtrot00000000000NN`: P1 01, P2 02, B1 03, R1 04, C1 05, W1 06, A1 07. Messages M1–M10
  `msg_01FxFoxtrot00000000000NN` (NN = 01–10), one entry each: input 13, cache creation 5800, cache read 43470, output
  368; peak context 5801 (M10, L43). Model claude-opus-5-5. Entry timestamps 2025-11-20T10:00:02Z to 10:03:05Z.
- Human input (10): L2 denied, L3 prompt, L6 slash, L8 slash, L13 plan, L20 slash, L24 prompt, L27 queued, L28 prompt,
  L29 prompt. Outputs: L7 (of L6), L9 (of L8), L21 (of L20).
- Tool calls (7; 2 errors): P1 error, P2 ok, B1 ok (22), R1 ok (0), C1 ok (19), W1 error, A1 ok. No workflow run, no
  sub-agent file, no session directory.
- Parent chain of L32: L29, L28, L24, L21, L20, L19, L18, L13, L12, L11, L10, L9, L8, L7, L6, L5, L4, L3, L2 (19
  entries; L2 has no parent).

## FORKED (2.1.333: Skill calls whose skill ran in a fork)

| L | Entry | Notes |
|---|---|---|
| 1 | user, origin human: `Digest the changelog, then sweep the lint warnings.` | H1; the label |
| 2 | assistant M1: tool_use S1 Skill `digest` (args `Summarise the changelog in three lines.`) | |
| 3 | user tool_result S1 (190 chars): the tools line, `Skill "digest" completed (forked execution).`, `Result:` and the fork's answer; no `is_error` key; `toolUseResult` `{success: true, commandName, status: "forked", agentId: "a8d0f2b4c6e8a0c2e", result, toolsUsedLine}` | a load |
| 4 | assistant M2: tool_use S2 Skill `lint-sweep` (args `Sweep the lint warnings under config/.`) | |
| 5 | user tool_result S2 `Agent terminated early due to an API error: Overloaded` (54 chars); no `is_error` key; `toolUseResult` `{success: false, commandName, status: "forked", agentId: "a9b1d3f5a7c9e1b3d", result}` | failed Skill call |
| 6 | assistant M3: text `The changelog digest is ready; the lint sweep did not finish.` | |

- Skill loads (1): L2 → L3 `digest`, how `tool`. The result does not say `Launching skill:`; `toolUseResult.status` is
  `forked` and `success` is true. No isMeta body follows a forked call.
- Failed call: S2 (L4) → L5, `status` `forked`, `success` false. Not a load, and not an error: `tools` shows both
  calls `ok` (2 calls, no errors, 244 result chars).
- Tool ids `toolu_01FxForked0000000000000N` (N = 1–2). Messages M1–M3 `msg_01FxForked0000000000000N`, one entry each:
  input 5, cache creation 4750, cache read 8700, output 88; peak context 4751 (M3, L6). Model claude-opus-5-5. Entry
  timestamps 2025-11-18T10:00:02Z to 10:01:05Z. Human input (1): L1.
- `FORKED/` holds one transcript, the fork that S1 started. S2's `agentId` names no file: the failed fork left none.

| Agent id | File | Type | Label | Link evidence | Status / result | Internal |
|---|---|---|---|---|---|---|
| `a8d0f2b4c6e8a0c2e` | `FORKED/subagents/agent-a8d0f2b4c6e8a0c2e.jsonl` + `.meta.json` | general-purpose | none in the meta (no `description`, no `name`); its call is `digest` with args `Summarise the changelog in three lines.` | S1 `toolUseResult.agentId` (L3); meta has no `toolUseId` | `success` true; last text `Three changes: a quicker importer, a fixed export flag and a renamed option.`, the same as L3's `toolUseResult.result` | no |
| `a9b1d3f5a7c9e1b3d` | none | — | its call is `lint-sweep` with args `Sweep the lint warnings under config/.` | S2 `toolUseResult.agentId` (L5) | `success` false; `toolUseResult.result` `Agent terminated early due to an API error: Overloaded` | — |

The fork's file (uuids `e8b0…`): L1 isMeta user entry, `parentUuid` null, `promptId` = FORKED L1's, content a string:
`Base directory for this skill: /tmp/sessions-fixture/forked/.claude/skills/digest`, the skill's body, and S1's args
under `## Request`; it is the fork's from-parent prompt. L2 tool_use Bash `cat CHANGELOG.md`; L3 result (117 chars,
no `toolUseResult`); L4 text (`end_turn`). L2 and L4 carry `attributionSkill` `digest`. Two messages
`msg_01FxForkedDg00000000000N`: input 4, cache creation 2280, cache read 2100, output 45; peak context 2281 (L4).
Model claude-opus-5-5. Timestamps 10:00:06Z to 10:00:38Z, between FORKED L2 and L3. The body has no
`[session-transcripts:fork]` marker.

## RECALL (2.1.333: a session whose only agent is this skill's fork)

| L | Entry | Notes |
|---|---|---|
| 1 | user, origin human: `What did my session yesterday decide about the cache TTL?` | H1; the label |
| 2 | assistant M1: tool_use R1 Skill `session-transcripts` (args `In the session from 2025-11-15 in /tmp/sessions-fixture/recall, what was decided about the cache TTL, and at which line?`) | |
| 3 | user tool_result R1 (192 chars): the tools line, `Skill "session-transcripts" completed (forked execution).`, `Result:` and the fork's answer; `toolUseResult` `{success: true, commandName, status: "forked", agentId: "ab3d5f7a9c1e3b5d7", result, toolsUsedLine}` | a load |
| 4 | assistant M2: text `Yesterday's session kept the cache TTL at one hour; you approved that at its line 14.` | |

- Skill loads (1): L2 → L3 `session-transcripts`, how `tool`.
- Tool id `toolu_01FxRecall00000000000001`. Messages M1–M2 `msg_01FxRecall0000000000000N`, one entry each: input 5,
  cache creation 4220, cache read 4100, output 88; peak context 4222 (M2, L4). Model claude-opus-5-5. Entry timestamps
  2025-11-16T10:00:02Z to 10:00:36Z. Human input (1): L1.
- `RECALL/` holds one transcript, the fork that R1 started. No agent in RECALL was started by the harness.

| Agent id | File | Type | Label | Link evidence | Status / result | Internal |
|---|---|---|---|---|---|---|
| `ab3d5f7a9c1e3b5d7` | `RECALL/subagents/agent-ab3d5f7a9c1e3b5d7.jsonl` + `.meta.json` | general-purpose | none in the meta; its call is `session-transcripts` with R1's args | R1 `toolUseResult.agentId` (L3); meta has no `toolUseId` | `success` true; last text `It kept the cache TTL at one hour; the user approved that at L14.`, the same as L3's `toolUseResult.result` | no |

The fork's file (uuids `e7b8…`): L1 isMeta user entry, `parentUuid` null, `promptId` = RECALL L1's, content a string:
`Base directory for this skill: /tmp/sessions-fixture/recall/.claude/skills/session-transcripts`, this skill's body as
2.1.316 to 2.1.333 recorded it, with the HTML comment `<!-- [session-transcripts:fork] -->` the body then carried, and
R1's args under `## Question`; it is the fork's from-parent prompt. L2 tool_use Bash
`transcripts search 'cache TTL' --since 2025-11-15`; L3 result (60 chars, no `toolUseResult`); L4 text (`end_turn`).
L2 and L4 carry `attributionSkill` `session-transcripts`. Two messages `msg_01FxRecallSt00000000000N`: input 4, cache
creation 2500, cache read 2300, output 56; peak context 2501 (L4). Model claude-opus-5-5. Timestamps 10:00:06Z to
10:00:30Z, between RECALL L2 and L3.

## STUB

One line: `{"type":"ai-title","aiTitle":"Stub session title",…}`. No user or assistant entry; skipped by listings.

## Search

`CONTENT_TERM_ALPHA` appears in exactly these entries (all in session ALPHA):

| File | Handle | Kind | Searched by default | Where in the entry |
|---|---|---|---|---|
| `ALPHA.jsonl` | L4 | prompt | yes | human prompt H1 |
| `ALPHA.jsonl` | L10 | thinking | no | thinking block |
| `ALPHA.jsonl` | L12 | tool-input | yes | Bash `input.command` and `wireToolInputs` |
| `ALPHA.jsonl` | L13 | tool-result | yes | tool_result content (and `toolUseResult.stdout`) |
| `ALPHA.jsonl` | L14 | assistant | yes | text block |
| `ALPHA.jsonl` | L47 | injected | no | `alpha-helper` skill body |
| `WF/agent-a0f1e2d3c4b5a6978.jsonl` | L1 | from-parent | yes | workflow agent delegation prompt |
| `WF/agent-a9e8d7c6b5a4f3e21.jsonl` | L3 | tool-input | yes | StructuredOutput input (and `wireToolInputs`) |
| `WF/agent-a9e8d7c6b5a4f3e21.jsonl` | L4 | agent-result | yes | `attachment.structured_output.data` |
| `WF/journal.jsonl` | L5 | agent-result | yes | journal `result` |

Default search: 8 records; adding `thinking` and `injected`: 10. Corpus search finds one session, ALPHA. The term is
absent from `invoked_skills`, `api-request-blob`, `last-prompt`, notifications and the run record.

| Term | Occurrences |
|---|---|
| `NOISE_ONLY_TERM` | ALPHA L5 (`skill_listing`), L6 (`instructions`), L7 (`api-request-blob`), GAMMA L2 (`skill_listing`), L9 (`nested_memory`) only; search finds nothing (exit 0, stderr notice) |
| `GAMMA_FILE_TERM` | GAMMA L22 only (`edited_text_file`: `attachment.snippet`, also in `rendered`); kind `file`, searched by default; corpus search finds one session, GAMMA |
| `state settled` | GAMMA L8 only: 699 times in the one 30000-character tool-result (and in `toolUseResult.file.content`) |
| `b8r2k6t4q` | GAMMA L11 (tool-result), L15 (`queue-operation`; never searched), L17 (notification; not searched by default) |
| `c7d9e1f3` | every line of GAMMA (its `sessionId`, and paths that hold it); as content only L11 (tool-result) and L17 (notification) |
| ``please run "make test" now`` | ALPHA L4 (prompt) only; on disk the quotes are `\"` |
| `make test` (fixed string) | ALPHA L4 (prompt), L15 (tool-input; also in `wireToolInputs`) |
| `--force-push-now` | ALPHA L19 (assistant) only |
| `lib.jq` (fixed string) | ALPHA L14 (assistant) only |
| `lib.jq` (regex) | ALPHA L13 (tool-result; matches `libXjq`) and L14 |
| `libXjq` | ALPHA L13 (tool-result) only |
| `[session-transcripts:fork]` | `ALPHA/subagents/agent-a3d1e5f7a9b0c2d4e.jsonl` L1 and `RECALL/subagents/agent-ab3d5f7a9c1e3b5d7.jsonl` L1 only |

Other searchable kinds present: `hook` ALPHA L3; `file` ALPHA L41 (`file`), GAMMA L22 (`edited_text_file`); `plan`
ALPHA L42; `recap` ALPHA L76.

## Schema

- Entry types across all transcripts: `user`, `assistant`, `attachment`, `system`, `ai-title`, `custom-title`,
  `agent-name`, `summary`, `last-prompt`, `permission-mode`, `mode`, `api-request`, `api-request-blob`, `cost-state`,
  `queue-operation`, `progress`, `relocated`, `fork-context-ref`. Journal types: `launched`, `started`, `result`.
- Attachment types: `hook_success`, `skill_listing`, `instructions`, `file`, `plan_file_reference`, `invoked_skills`,
  `queued_command`, `structured_output`, `ultra_effort_enter`, `nested_memory`, `edited_text_file`, and the unknown
  **`brand_new_kind`** (ALPHA L77), which `schema` must flag.
- System subtypes: `compact_boundary`, `local_command`, `informational`, `away_summary`.

## Departures from real transcripts

- FLAT (2.0.76) carries `progress`/`agent_progress` entries; real 2.0.x files have none (progress entries exist up to
  2.1.84). The shape is copied from 2.1.84.
- ALPHA (2.1.314) has a non-meta peer entry with no origin (L66), a 2.1.2xx shape; in 2.1.31x peer messages are isMeta
  with `origin.kind` peer.
- Persisted outputs are about 3 KB (Claude Code persists at roughly 30 KB). The preview is the first ≤2 KB, cut at a
  line end.
- uuids, message ids, tool ids, signatures and hashes are patterned, not random.
- GAMMA's `agent-name` (`gamma-indexer`) differs from its `ai-title` (`gamma-index-plan`) so that the label rule is
  visible in the text; in real 2.1.31x transcripts nearly every `agent-name` repeats the `ai-title` written just
  before it.
- GAMMA's entries carry a subset of the top-level keys real 2.1.316 entries have: no `session_id`, `slug`,
  `serverClassifierRequest`, `serverClassifierContext`, `permissionDecision`, `requestRef`, `requestedModel` or
  `effort`.
- DELTA and MATE (2.1.220) carry December 2025 timestamps and file times, months before that version; the times keep
  them out of the windows the other tests use. Their entries, like ECHO's, carry a subset of the real top-level keys.
- FOXTROT (2.1.312) carries November 2025 times for the same reason. Its ExitPlanMode approval (L13) has the wording
  of 2.0.69 and 2.1.37 (`User has approved exiting plan mode`); later versions write `User has approved your plan`.
- FORKED (2.1.333) carries November 2025 times for the same reason, and a subset of the real top-level keys. L3 copies
  a real 2.1.333 forked result; 2.1.316 to 2.1.318 write the same `toolUseResult` without `toolsUsedLine`, and their
  text starts at `Skill "…" completed`. L5 (`success: false`) is constructed from the harness's code: no such result
  has been observed in a transcript.
- FORKED's fork transcript copies the meta of a real 2.1.333 skill fork. Its entries carry a subset of the real keys,
  and it has none of the real file's attachments or request copies.
- RECALL (2.1.333) carries November 2025 times, like FORKED, and a subset of the real top-level keys. Its fork's
  meta is FORKED's fork's, a copy of a real 2.1.333 skill fork's; its fork's L1 cuts this skill's real body down to its
  heading, the comment, the opening sentence and the question.
