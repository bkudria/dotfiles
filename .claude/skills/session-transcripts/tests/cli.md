---
prepend: [setup.md]
---

# Dispatcher, session references and the output budget

## Help

`transcripts`, `-h` and `--help` print the index and exit 0; each command answers `--help` without reading transcripts.

```scrut
$ transcripts --help > help.txt; echo "exit $?"; transcripts > help2.txt; cmp -s help.txt help2.txt && echo same
> for c in sessions search overview prompts conversation tools agents entries entry; do grep -q "^  $c " help.txt || echo "missing $c"; done; echo indexed
exit 0
same
indexed
```

```scrut
$ for c in sessions search overview prompts conversation tools agents entries entry; do CLAUDE_CONFIG_DIR=/nonexistent transcripts $c --help > /dev/null || echo "help failed: $c"; done; echo checked
checked
```

An unknown command or option is a usage error, exit 2, naming the help.

```scrut
$ transcripts frobnicate 2>&1; echo "exit $?"
transcripts: unknown command "frobnicate"; see transcripts --help (regex)
exit 2
```

```scrut
$ transcripts overview a7c3e9f --bogus 2>&1; echo "exit $?"
transcripts: unknown option --bogus* (glob)
exit 2
```

## Session references

A unique id prefix of at least 4 characters resolves; an ambiguous one lists its candidates and exits 2.

```scrut
$ transcripts overview a7c3e9f | head -n 2 | rel
path\t<root>/projects/-tmp-sessions-fixture-alpha/a7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e.jsonl (escaped)
id\ta7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e (escaped)
```

```scrut
$ transcripts overview a7c3 2>&1 >/dev/null | rel; echo "exit ${PIPESTATUS[0]}"
transcripts: "a7c3" matches 2 transcripts; pass a longer prefix or a path:
  <root>/projects/-tmp-sessions-fixture-alpha/a7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e.jsonl
  <root>/projects/-tmp-sessions-fixture-alpha/a7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e/subagents/agent-a7c3e9b2d4f6a8c01.jsonl
exit 2
```

Agent ids resolve to the agent's own transcript, with or without the leading `a`; a flat-layout agent too.

```scrut
$ transcripts overview 7c3e9b | head -n 3 | rel
path\t<root>/projects/-tmp-sessions-fixture-alpha/a7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e/subagents/agent-a7c3e9b2d4f6a8c01.jsonl (escaped)
id\ta7c3e9b2d4f6a8c01 (escaped)
kind\tsubagent (escaped)
```

```scrut
$ transcripts overview 5f6a7b8c | sed -n '2,4p' | rel
id\t5f6a7b8c (escaped)
kind\tflat (escaped)
parent\tc4e6a8b0-2d4f-4a6c-9e8a-0b2c4d6e8f1a (escaped)
```

A path, a session directory, a workflow run id and `current` resolve too.

```scrut
$ transcripts overview "$ALPHA.jsonl" | sed -n 2p; transcripts overview "$ALPHA" | sed -n 2p
> transcripts overview wf_5d1c9a7e-3b2 | sed -n 2p
> CLAUDE_CODE_SESSION_ID=a7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e transcripts overview current | sed -n 2p
id\ta7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e (escaped)
id\ta7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e (escaped)
id\ta7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e (escaped)
id\ta7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e (escaped)
```

```scrut
$ transcripts overview e0a0 2>&1; echo "exit $?"
transcripts: no transcript matches "e0a0"* (glob)
exit 2
```

```scrut
$ transcripts overview current 2>&1; echo "exit $?"
transcripts: "current" needs CLAUDE_CODE_SESSION_ID* (glob)
exit 2
```

## Output budget

Output stops at a record boundary after `--max-chars` characters (default 20000) or `--limit` records, and a
one-line stderr notice says how many records were left out and how to continue.

```scrut
$ transcripts prompts a7c3e9f --limit 3 2> err.txt | cut -f 1 | tr '\n' ' '; echo; cat err.txt
L4 L21 L22 
transcripts: 15 more records; continue with --since L23
```

```scrut
$ transcripts prompts a7c3e9f --max-chars 230 2> err.txt | wc -l | tr -d ' '; cat err.txt
3
transcripts: 15 more records; continue with --since L23
```

`--since` and `--until` take a handle, a timestamp or an age; `--since L23 --limit 3` continues the page above.

```scrut
$ transcripts prompts a7c3e9f --since L23 --limit 3 2> /dev/null | cut -f 1 | tr '\n' ' '; echo
> transcripts prompts a7c3e9f --since 2026-10-30T10:02:00Z --until 2026-10-30T10:20:00Z | cut -f 1 | tr '\n' ' '; echo
L23 L27 L29 
L57 L58 L59 
```

```scrut
$ transcripts prompts a7c3e9f --since 2026-02-30 2>&1; echo "exit $?"
transcripts: --since 2026-02-30 is not a handle (L<n>), a timestamp or an age (30m, 2h, 7d)* (glob)
exit 2
```

A limit of 0 removes it; nothing is left out and nothing is said on stderr.

```scrut
$ transcripts prompts a7c3e9f --max-chars 0 --limit 0 2> err.txt | wc -l | tr -d ' '; wc -c < err.txt | tr -d ' '
18
0
```
