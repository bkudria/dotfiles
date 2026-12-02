---
prepend: [setup.md]
---

# transcripts search

Values come from `fixtures/FACTS.md` § Search.

## Within a session

One record per matching piece of content: handle, kind, time, the matching text. Thinking and injected text are
searched only when asked; bookkeeping entries (skill listings, request copies, titles) never are.

```scrut
$ transcripts search CONTENT_TERM_ALPHA a7c3e9f | cut -f 1,2
L4\tprompt (escaped)
L12\ttool-input (escaped)
L13\ttool-result (escaped)
L14\tassistant (escaped)
```

```scrut
$ transcripts search CONTENT_TERM_ALPHA a7c3e9f --kinds thinking,injected | cut -f 1,2
L10\tthinking (escaped)
L47\tinjected (escaped)
```

```scrut
$ transcripts search NOISE_ONLY_TERM a7c3e9f 2>&1; echo "exit $?"
transcripts: no matches for NOISE_ONLY_TERM in * (glob)
exit 0
```

Text is literal and smart-case; `--regex` makes it a regex.

```scrut
$ transcripts search lib.jq a7c3e9f | cut -f 1; echo ---; transcripts search lib.jq a7c3e9f --regex | cut -f 1; echo ---
> transcripts search content_term_alpha a7c3e9f | wc -l | tr -d ' '; transcripts search 'Content_Term_Alpha' a7c3e9f 2> /dev/null | wc -l | tr -d ' '
L14
---
L13
L14
---
4
0
```

The matching line is shown, cut to width, with the match inside it.

```scrut
$ transcripts search 'force-push' a7c3e9f | cut -f 4
Tests pass. Skipping --force-push-now; it needs your approval.
```

## Across sessions

One row per session with a match in its main transcript: id, modified, hits, label; newest first.

```scrut
$ transcripts search CONTENT_TERM_ALPHA | cut -f 1,3,4
a7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e\t4\talpha fixture session (escaped)
```

```scrut
$ transcripts search GAMMA_FILE_TERM | cut -f 1,3; transcripts search 'the header' | cut -f 1
c7d9e1f3-5a6b-4c8d-9e0f-1a2b3c4d5e6f\t1 (escaped)
c7d9e1f3-5a6b-4c8d-9e0f-1a2b3c4d5e6f
b9e1c3a5-7d2f-4e6a-8b0c-1d3e5f7a9b2c
b2d4f6a8-1c3e-4a5b-8d7f-9e0a1b2c3d4e
```

```scrut
$ transcripts search NOISE_ONLY_TERM 2>&1; echo "exit $?"
transcripts: no matches for NOISE_ONLY_TERM in * sessions (glob)
exit 0
```

```scrut
$ transcripts search 'the header' --cwd /tmp/sessions-fixture/beta --since 2026-07-18 | cut -f 1
b9e1c3a5-7d2f-4e6a-8b0c-1d3e5f7a9b2c
```
