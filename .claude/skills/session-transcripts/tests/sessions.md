---
prepend: [setup.md]
---

# transcripts sessions

Values come from `fixtures/FACTS.md`. Columns: id, modified, size, origin, first cwd, label.

## Newest first, cli sessions only, stubs left out

```scrut
$ transcripts sessions | cut -f 1 | cut -c 1-4 | tr '\n' ' '; echo
a7c3 e5a7 f6b8 c7d9 b9e1 b2d4 c4e6 e2c4 d5e7 f3a5 f0d2 c3e5 e7b9 
```

```scrut
$ transcripts sessions | sed -n '1p;10p' | tr '\t' ' '
a7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e 2026-10-30T11:30:00Z * cli /tmp/sessions-fixture/alpha alpha fixture session (glob)
f3a5c7e9-1b3d-4f5a-8c7e-9a1b3c5d7e9f 2025-12-06T10:01:02Z * cli /tmp/sessions-fixture/delta - (glob)
```

`--all` admits every origin: the sdk session sits between ALPHA and RELOC.

```scrut
$ transcripts sessions --all | cut -f 1,4 | sed -n '1,3p'
a7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e\tcli (escaped)
d1f3b5d7-9e0a-4c2e-a4b6-c8d0e2f4a6b8\tsdk (escaped)
e5a7c9b1-3d5f-4b7d-8f9a-0c1e2a3b4c5d\tcli (escaped)
```

## Filters

`--cwd` matches any working directory of the session equal to or under the path; `--grep` matches the id, titles
and first input; `--skill` keeps sessions that loaded the skill (bare or namespaced name); `--since`/`--until`
compare modified times.

```scrut
$ transcripts sessions --cwd /tmp/sessions-fixture/beta | cut -f 1; echo ---
> transcripts sessions --cwd /tmp/sessions-fixture/elsewhere | cut -f 1; echo ---
> transcripts sessions --grep header | cut -f 1; echo ---
> transcripts sessions --skill review | cut -f 1; transcripts sessions --skill demo:review | cut -f 1; echo ---
> transcripts sessions --since 2026-10-28 | cut -f 1 | cut -c 1-4 | tr '\n' ' '; echo
b9e1c3a5-7d2f-4e6a-8b0c-1d3e5f7a9b2c
b2d4f6a8-1c3e-4a5b-8d7f-9e0a1b2c3d4e
---
e5a7c9b1-3d5f-4b7d-8f9a-0c1e2a3b4c5d
---
b9e1c3a5-7d2f-4e6a-8b0c-1d3e5f7a9b2c
---
a7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e
a7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e
---
a7c3 e5a7 
```

```scrut
$ transcripts sessions --skill nope 2>&1; echo "exit $?"
transcripts: no sessions * with --skill nope (glob)
exit 0
```

A `Skill` call whose skill ran in a fork is a load when the fork succeeded; a fork that failed loaded nothing.

```scrut
$ transcripts sessions --skill digest | cut -f 1
c3e5a7b9-1d3f-4b5d-8f7a-9c1e3a5b7d9f
```

```scrut
$ transcripts sessions --skill lint-sweep 2>&1; echo "exit $?"
transcripts: no sessions * with --skill lint-sweep (glob)
exit 0
```

## The budget continues by modified time

```scrut
$ transcripts sessions --limit 2 2>&1 >/dev/null
transcripts: output stopped after 2 sessions; older ones were not all examined; continue with --until 2026-10-27T12:00:00Z
```

```scrut
$ transcripts sessions --limit 2 --until 2026-10-27T12:00:00Z | cut -f 1 | cut -c 1-4 | tr '\n' ' '; echo
f6b8 c7d9 
```
