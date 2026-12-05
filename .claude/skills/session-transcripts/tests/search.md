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
$ transcripts search NOISE_ONLY_TERM a7c3e9f 2>&1 | sed 's| /[^ ,:]*jsonl| <file>|'; echo "exit ${PIPESTATUS[0]}"
transcripts: no matches for NOISE_ONLY_TERM in <file>
transcripts: NOISE_ONLY_TERM is in 3 records this search did not read: attachment:skill_listing L5; attachment:instructions L6; api-request-blob L7; entries --grep lists them
exit 0
```

Records that hold the text but were not read are named on stderr, by the kind left out of `--kinds` or else by entry
type. A line with a hit is not named again for its other fields.

```scrut
$ transcripts search CONTENT_TERM_ALPHA a7c3e9f 2>&1 >/dev/null; transcripts search CONTENT_TERM_ALPHA a7c3e9f --kinds all 2>&1 >/dev/null
> transcripts search b8r2k6t4q c7d9 2>&1 | cut -f 1,2
transcripts: CONTENT_TERM_ALPHA is in 2 records this search did not read: thinking L10; injected L47; entries --grep lists them
transcripts: b8r2k6t4q is in 2 records this search did not read: queue-operation L15; notification L17; entries --grep lists them
L11\ttool-result (escaped)
```

At most three handles per label and six labels are named.

```scrut
$ transcripts search c7d9e1f3 c7d9 2>&1 >/dev/null
transcripts: c7d9e1f3 is in 23 records this search did not read: user L1 L4 L5 +3 more; attachment:skill_listing L2; attachment:ultra_effort_enter L3; assistant L6 L7 L10 +5 more; attachment:nested_memory L9; ai-title L13; and 4 more types; entries --grep lists them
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

A session that holds the text only in records search does not read is not a row; with no rows at all, the notice
names such sessions.

```scrut
$ transcripts search NOISE_ONLY_TERM 2>&1; echo "exit $?"; transcripts search NO_SUCH_TERM_ANYWHERE 2>&1
transcripts: no matches for NOISE_ONLY_TERM in * sessions; only records search does not read hold it, in a7c3e9f1, c7d9e1f3 (search <text> <session> names them) (glob)
exit 0
transcripts: no matches for NO_SUCH_TERM_ANYWHERE in * sessions (glob)
```

```scrut
$ transcripts search 'the header' --cwd /tmp/sessions-fixture/beta --since 2026-07-18 | cut -f 1
b9e1c3a5-7d2f-4e6a-8b0c-1d3e5f7a9b2c
```
