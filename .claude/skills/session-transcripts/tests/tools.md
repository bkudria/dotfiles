---
prepend: [setup.md]
---

# transcripts tools

Values come from `fixtures/FACTS.md`.

## Every call of ALPHA paired with its result

Status is the call's own outcome: ok, persisted (ok, output saved to a file), error, denied (the user rejected it; not
an error) or none. Size is the result's characters, or the saved file's bytes.

```scrut
$ transcripts tools a7c3e9f | cut -f 1,3,4,5
L12\tBash\tok\t96 (escaped)
L15\tBash\tpersisted\t3402B (escaped)
L17\tmcp__demo__fetch\tok\t49 (escaped)
L26\tAskUserQuestion\tok\t153 (escaped)
L28\tEdit\tdenied\t231 (escaped)
L30\tBash\terror\t55 (escaped)
L32\tSkill\terror\t52 (escaped)
L45\tSkill\tok\t29 (escaped)
L48\tSkill\tok\t29 (escaped)
L51\tExitPlanMode\tok\t319 (escaped)
L60\tAgent\tok\t397 (escaped)
L62\tAgent\tok\t180 (escaped)
L64\tWorkflow\tok\t522 (escaped)
```

The input column describes the call; the result column shows the answer, the denial feedback, the saved file or the
result text.

```scrut
$ transcripts tools a7c3e9f --full | grep -e '^L12\b' -e '^L15\b' -e '^L26\b' -e '^L28\b' -e '^L30\b' | cut -f 6,7 | rel
rg -n CONTENT_TERM_ALPHA src\tsrc/parser.c:12:#define CONTENT_TERM_ALPHA 1\nsrc/libXjq/notes.txt:3:see libXjq for the old rules (escaped)
make test\t<root>/projects/-tmp-sessions-fixture-alpha/a7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e/tool-results/b4k7m2q9x.txt (escaped)
Which parser mode should the review target? [Strict (Recommended) | Lenient]\tWhich parser mode should the review target? → Strict (Recommended) (escaped)
/tmp/sessions-fixture/alpha/src/parser.c [12→11 chars]\tKeep lenient mode until the release. (escaped)
cat missing.txt\tExit code 1\ncat: missing.txt: No such file or directory (escaped)
```

A second successful `Skill` call for an already loaded skill is a re-invocation, not a load; the result says so.

```scrut
$ transcripts tools a7c3e9f --tool Skill --full | cut -f 1,4,7
L32\terror\t<tool_use_error>Unknown skill: nope</tool_use_error> (escaped)
L45\tok\tLaunching skill: alpha-helper (escaped)
L48\tok\tLaunching skill: alpha-helper [re-invoked: the skill was already loaded] (escaped)
```

A `Skill` call that ran its skill in a fork carries the fork's answer as its result. Status is the result's own: a
fork that failed without an error result is `ok` here, and `overview` tells the load from the failed call.

```scrut
$ transcripts tools c3e5 --tool Skill | cut -f 1,3,4,5
L2\tSkill\tok\t190 (escaped)
L4\tSkill\tok\t54 (escaped)
```

## Filters

```scrut
$ transcripts tools a7c3e9f --errors | cut -f 1,3; echo ---
> transcripts tools a7c3e9f --tool 'Skill|Edit' | cut -f 1,3; echo ---
> transcripts tools a7c3e9f --grep 'make test' | cut -f 1,3
L30\tBash (escaped)
L32\tSkill (escaped)
---
L28\tEdit (escaped)
L32\tSkill (escaped)
L45\tSkill (escaped)
L48\tSkill (escaped)
---
L15\tBash (escaped)
```

```scrut
$ transcripts tools a7c3e9f --errors --tool Agent 2>&1; echo "exit $?"
transcripts: no tool calls in * with --errors --tool Agent (glob)
exit 0
```

## Odd results

A marker quoted mid-result is not a persisted output; the saved file of a persisted output is found under the owning
session's tool-results/ when the stored path is gone; image-only results have size 0; control characters are escaped.

```scrut
$ transcripts tools e5a7 | cut -f 1,4,5; transcripts tools f0d2 | cut -f 1,3,4,5 | sed -n '3,5p'
L4\tpersisted\t2502B (escaped)
L6\tok\t154 (escaped)
L32\tBash\tok\t22 (escaped)
L34\tRead\tok\t0 (escaped)
L36\tmcp__demo__click\tok\t19 (escaped)
```

```scrut
$ transcripts tools f0d2 --full | grep '^L32\b' | cut -f 7
step 1\rstep 2\r\n\u0000\u0007done\u007f
```

A persisted result's path is the saved file's; `--full` prints the result text with its preview, not the file.

```scrut
$ transcripts tools e5a7 --full | grep '^L4\b' | cut -f 7 | rel
<root>/projects/-tmp-sessions-fixture-reloc/e5a7c9b1-3d5f-4b7d-8f9a-0c1e2a3b4c5d/tool-results/c8n2v5x1q.txt
```
