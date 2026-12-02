---
prepend: [setup.md]
---

# transcripts entry

## One entry in full, with its parent chain

```scrut
$ transcripts entry a7c3e9f L4 | head -n 2 | cut -f 1-5 | cut -c 1-120; transcripts entry a7c3e9f L4 | sed -n 2p | jq -r .type
entry\tL4\te0a00003-0000-4000-8000-000000000003\tuser\t2026-10-30T10:00:04Z (escaped)
{"parentUuid":"e0a00002-0000-4000-8000-000000000002",* (glob)
user
```

```scrut
$ transcripts entry a7c3e9f L4 | sed -n 2p | jq -r '.message.content | if type == "string" then . else .[0].text end'
Check the CONTENT_TERM_ALPHA parser, then please run "make test" now.
```

FOXTROT L32 has 19 ancestors, nearest first; L2 has no parent.

```scrut
$ transcripts entry f0d2 L32 | grep '^parent' | cut -f 1,2 | tr '\n' ' ' | sed 's/parent\t//g'; echo
L29 L28 L24 L21 L20 L19 L18 L13 L12 L11 L10 L9 L8 L7 L6 L5 L4 L3 L2 
```

## Other references

A tool-use id names the call's entry and its result's; a message id names every entry of the message; a uuid one.

```scrut
$ transcripts entry a7c3e9f toolu_01FxAlpha000000000000002 | grep '^entry' | cut -f 2,4
> transcripts entry a7c3e9f msg_01FxAlpha000000000000002 | grep '^entry' | cut -f 2
L15\tassistant (escaped)
L16\tuser (escaped)
L14
L15
L17
```

```scrut
$ transcripts entry b2d4 L20 2>&1; echo "exit $?"; transcripts entry b2d4 L99 2>&1; echo "exit $?"
transcripts: skipped 1 unparseable line in *: L20 (glob)
transcripts: L20 of * is an unparseable line, so it has no entry (glob)
exit 0
transcripts: skipped 1 unparseable line in *: L20 (glob)
transcripts: no entry matches L99 in *, which has 22 lines (glob)
exit 0
```

Long strings inside the JSON are cut unless `--full`; the whole entry still counts against the output budget.

```scrut
$ transcripts entry c7d9 L8 | sed -n 2p | wc -c | awk '{ print ($1 < 5000 ? "cut" : "whole") }'
> transcripts entry c7d9 L8 --full --max-chars 0 | sed -n 2p | wc -c | awk '{ print ($1 > 30000 ? "whole" : "cut") }'
cut
whole
```
