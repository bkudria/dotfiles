---
prepend: [setup.md]
---

# transcripts overview

Values come from `fixtures/FACTS.md`.

## A current-era session

ALPHA: one fact per record. `errors` counts calls with status error (L31, L33); the denied Edit (L29) is not one. The
Bash results sum to 3553: 96 and 55 characters, and the 3402 bytes of the persisted output's saved file.

```scrut
$ transcripts overview a7c3e9f | rel
path\t<root>/projects/-tmp-sessions-fixture-alpha/a7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e.jsonl (escaped)
id\ta7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e (escaped)
kind\tmain (escaped)
project\t-tmp-sessions-fixture-alpha (escaped)
cwd\t/tmp/sessions-fixture/alpha\tL3 (escaped)
label\talpha fixture session\tcustom-title\tL79 (escaped)
origin\tcli (escaped)
versions\t2.1.314 (escaped)
models\tclaude-opus-5-5 (escaped)
start\t2026-10-30T10:00:01Z\tL3 (escaped)
end\t2026-10-30T10:32:05Z\tL81 (escaped)
duration\t32m04s (escaped)
prompts\t14\tprompt=4\tslash=5\tbash=1\tqueued=1\tanswer=1\tdenied=1\tplan=1 (escaped)
messages\t17\tsynthetic=1 (escaped)
tokens\t22\t22930\t257200\t1487 (escaped)
peak_context\t21731\tL34 (escaped)
cost\tL83\t0.4321\tclaude-opus-5-5=21/22930/245300/1487\tclaude-haiku-5-5=12/6000/9000/230 (escaped)
tool\tBash\t3\t3553\t1 (escaped)
tool\tSkill\t3\t110\t1 (escaped)
tool\tAgent\t2\t577\t0 (escaped)
tool\tAskUserQuestion\t1\t153\t0 (escaped)
tool\tEdit\t1\t231\t0 (escaped)
tool\tExitPlanMode\t1\t319\t0 (escaped)
tool\tWorkflow\t1\t522\t0 (escaped)
tool\tmcp__demo__fetch\t1\t49\t0 (escaped)
largest\tL16\tBash\t3402B\t<root>/projects/-tmp-sessions-fixture-alpha/a7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e/tool-results/b4k7m2q9x.txt (escaped)
largest\tL65\tWorkflow\t522\t- (escaped)
largest\tL61\tAgent\t397\t- (escaped)
largest\tL52\tExitPlanMode\t319\t- (escaped)
largest\tL29\tEdit\t231\t- (escaped)
compaction\tL36\tmanual\t21760\t9120 (escaped)
skill\tL23\tdemo:review\tskill (escaped)
skill\tL45\talpha-helper\ttool (escaped)
skill\tL73\tdoctor\tbundled (escaped)
agents\t6\tagent=2\tteammate=1\tfork=1\tworkflow-agent=2\tinternal=2 (escaped)
workflows\t1 (escaped)
errors\t2 (escaped)
api_errors\t0 (escaped)
persisted\t1 (escaped)
skipped_lines\t0 (escaped)
duplicate_entries\t0 (escaped)
```

## Tokens on a pre-2.1.300 transcript with duplicates and a corrupt line

BETA: each message's usage is its last entry's; the six re-appended lines and the truncated line are counted but not
summed.

```scrut
$ transcripts overview b2d4 | grep -e '^tokens' -e '^messages' -e '^peak_context' -e '^skipped_lines' -e '^duplicate_entries' -e '^label'
label\tSummarise the beta build failures.\tprompt\tL2 (escaped)
messages\t5\tsynthetic=0 (escaped)
tokens\t9\t4050\t59400\t1267 (escaped)
peak_context\t13351\tL22 (escaped)
skipped_lines\t1 (escaped)
duplicate_entries\t6 (escaped)
```

## Labels, origins and agents

GAMMA's only ai-title is a single token, so the agent-name labels it; SDK's origin is sdk; a resumed copy names its
original; an agent transcript names its parent and, when internal, why.

```scrut
$ transcripts overview c7d9 | grep -e '^label'; transcripts overview d1f3 | grep -e '^origin' -e '^prompts'
> transcripts overview b9e1 | grep -e '^resumed_from'; transcripts overview acompact | grep -e '^parent' -e '^internal'
label\tgamma-indexer\tagent-name\tL14 (escaped)
origin\tsdk (escaped)
prompts\t1\tsdk=1 (escaped)
resumed_from\tb2d4f6a8-1c3e-4a5b-8d7f-9e0a1b2c3d4e\tL1\tL5 (escaped)
parent\ta7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e (escaped)
internal\tcompaction (escaped)
```

Output tokens from Claude Code 2.0.50 through 2.1.56 are lower bounds, and the overview says so on stderr.

```scrut
$ transcripts overview e2c4 2>&1 >/dev/null
transcripts: output tokens are lower bounds for messages written by Claude Code 2.0.65* (glob)
```

```scrut
$ transcripts overview a7c3e9f 2>&1 >/dev/null | wc -c | tr -d ' '
0
```

## An agent that ran a skill in a fork

RECALL: the session's only agent is this skill's fork, which its `Skill` call started: it counts, as kind `skill`.

```scrut
$ transcripts overview e7b9 | grep '^agents'
agents\t1\tskill=1 (escaped)
```

Internal agents are counted last. This document's copy of the fixtures gains ALPHA's compaction agent in RECALL for
this case only.

```scrut
$ cp "$ALPHA/subagents/agent-acompact-3f9a1c.jsonl" "$RECALL/subagents/" && transcripts overview e7b9 | grep '^agents'; rm "$RECALL/subagents/agent-acompact-3f9a1c.jsonl"
agents\t1\tskill=1\tinternal=1 (escaped)
```

## A skill that ran in a fork

FORKED: the result of a forked `Skill` call is the fork's answer, not `Launching skill:`. The call is a load when its
`toolUseResult` says `status: forked` and `success: true` (L2), and a failed call when `success` is false (L4).

```scrut
$ transcripts overview c3e5 | grep -e '^tool' -e '^skill'
tool\tSkill\t2\t244\t0 (escaped)
skill\tL2\tdigest\ttool (escaped)
```
