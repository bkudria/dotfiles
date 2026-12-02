---
prepend: [setup.md]
---

# transcripts agents

Values come from `fixtures/FACTS.md`. Columns: handle (the call that started it, `-` when none), kind, id, type,
status, model, output tokens, label, file (relative to the session directory), result.

## ALPHA: an Explore agent, a teammate, a workflow run, a fork, an agent no call links, and two internal agents

Rows follow their call's line; a run's agents come right after it; agents no call links come last, internal ones
after the others. `a3d1e5f7` is an ordinary agent although its prompt quotes `[session-transcripts:fork]`.

```scrut
$ transcripts agents a7c3e9f --full | cut -f 1,2,3,10 | rel | tr '\t' ' '
dir <root>/projects/-tmp-sessions-fixture-alpha/a7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e
L60 agent a7c3e9b2d4f6a8c01 Two tokenizer tests cover strict mode: test_strict_eof and test_strict_unknown.
L62 teammate aplanner-5e1f0a2b3c4d5e6f Rollout plan: enable strict mode behind a flag, then make it the default.
L64 workflow wf_5d1c9a7e-3b2 {"status":"ok","findings":1}
L64 workflow-agent a0f1e2d3c4b5a6978 Scanned 3 files; one parser symbol found.
L64 workflow-agent a9e8d7c6b5a4f3e21 {"finding":"CONTENT_TERM_ALPHA is parsed leniently","severity":"low"}
L72 fork adoes-the-lexer-0a1b2c3d4e5f6a7b Yes: both include tokens.h, so they share one token table.
- agent a3d1e5f7a9b0c2d4e One session loaded alpha-helper.
- internal acompact-3f9a1c * (glob)
- internal aprompt_suggestion-8d2e4b * (glob)
```

```scrut
$ transcripts agents a7c3e9f | grep -e '^L60' -e '^L64' | cut -f 2,5,6,7,8,9 | tr '\t' ' '
agent completed claude-haiku-5-5 52 Survey tokenizer tests subagents/agent-a7c3e9b2d4f6a8c01.jsonl
workflow completed claude-haiku-5-5 110 * subagents/workflows/wf_5d1c9a7e-3b2 (glob)
workflow-agent completed claude-haiku-5-5 40 scan subagents/workflows/wf_5d1c9a7e-3b2/agent-a0f1e2d3c4b5a6978.jsonl
workflow-agent completed claude-haiku-5-5 70 report subagents/workflows/wf_5d1c9a7e-3b2/agent-a9e8d7c6b5a4f3e21.jsonl
```

## DELTA: a resumed workflow, in-process and split-pane teammates, an interrupted call

The run's row stands at its first call (L2) with the last call's outcome; the split-pane teammate `fixer` is its own
session (MATE), listed by its session id; the reviewer's own sub-agent has no call in DELTA.

```scrut
$ transcripts agents d5e7 | cut -f 1,2,3,5 | sed 1d | tr '\t' ' '
L2 workflow wf_8c2e4a6b-1d3 completed
L2 workflow-agent a6d8f0b2c4e6a8b0d completed
L4 agent a1e3c5a7b9d1f3e5a completed
L6 teammate areviewer-1a2b3c4d5e6f7a8b completed
L8 teammate f3a5c7e9-1b3d-4f5a-8c7e-9a1b3c5d7e9f completed
L10 agent a2b4d6f8a0c2e4a6b killed
- agent a5c7e9a1b3c5d7e9f * (glob)
```

A finished call reports the usage of the agent's final message; the larger count wins (30 + 56 = 86).

```scrut
$ transcripts agents d5e7 | grep '^L4\b' | cut -f 7,10
86\tThe audit log's last error is a timeout at 09:58. (escaped)
```

## ECHO: flat-layout agents, agent notifications, a resume

```scrut
$ transcripts agents e2c4 | cut -f 1,2,3,5,7 | sed 1d
L2\tflat\ta1d2e3f\tcompleted\t32 (escaped)
L4\tflat\ta4b5c6d\tcompleted\t2 (escaped)
L6\tflat\ta7e8f9a\tcompleted\t1 (escaped)
L11\tflat\ta0b1c2d\tcompleted\t693 (escaped)
L15\tflat\ta3c4d5e\tkilled\t1 (escaped)
```

## FORKED: skills that ran in a fork

A `Skill` call whose skill ran in a fork started an agent, which the result's `toolUseResult.agentId` names: the row
stands at the call. The first fork left a transcript; the second failed and left none, so its row comes from the call.

```scrut
$ transcripts agents c3e5 | cut -f 1,2,3,4,6,7,9 | sed 1d
L2\tskill\ta8d0f2b4c6e8a0c2e\tgeneral-purpose\tclaude-opus-5-5\t45\tsubagents/agent-a8d0f2b4c6e8a0c2e.jsonl (escaped)
L4\tskill\ta9b1d3f5a7c9e1b3d\t-\t-\t-\t- (escaped)
```

The status is the fork's outcome, `success` in the call's result.

```scrut
$ transcripts agents c3e5 | cut -f 1,5 | sed 1d
L2\tcompleted (escaped)
L4\tfailed (escaped)
```

The label is the call as `tools` shows it: a fork's own first entry is the skill's body.

```scrut
$ transcripts agents c3e5 | cut -f 1,8 | sed 1d
L2\tdigest Summarise the changelog in three lines. (escaped)
L4\tlint-sweep Sweep the lint warnings under config/. (escaped)
```

The result is the fork's last text, or the answer in the call's result when the fork left no transcript.

```scrut
$ transcripts agents c3e5 | cut -f 1,10 | sed 1d
L2\tThree changes: a quicker importer, a fixed export flag and a renamed option. (escaped)
L4\tAgent terminated early due to an API error: Overloaded (escaped)
```

## RECALL: this skill's own fork

The fork's first entry is this skill's body, which carried the comment `<!-- [session-transcripts:fork] -->`: it is
a skill's fork the session started, not an agent the harness started.

```scrut
$ transcripts agents e7b9 | cut -f 1,2,3 | sed 1d
L2\tskill\tab3d5f7a9c1e3b5d7 (escaped)
```

## A session without agents

```scrut
$ transcripts agents c7d9 2>&1; echo "exit $?"
transcripts: no agents or workflow runs in * (glob)
exit 0
```
