---
prepend: [setup.md]
---

# transcripts entry

## One entry in full

One record per entry: handle, time, type, then the entry's JSON.

```scrut
$ transcripts entry a7c3e9f L4 | wc -l | tr -d ' '; transcripts entry a7c3e9f L4 | cut -f 1-3; transcripts entry a7c3e9f L4 | cut -f 4 | cut -c 1-55
1
L4\t2026-10-30T10:00:04Z\tuser (escaped)
{"parentUuid":"e0a00002-0000-4000-8000-000000000002",* (glob)
```

```scrut
$ transcripts entry a7c3e9f L4 | cut -f 4 | jq -r '.message.content | if type == "string" then . else .[0].text end'
Check the CONTENT_TERM_ALPHA parser, then please run "make test" now.
```

## Several entries

Any number of refs; a range `L<a>-L<b>` names every line from a to b. Entries come in file order, each once.

```scrut
$ transcripts entry a7c3e9f L7 L4-L5 L5 | cut -f 1,3
L4\tuser (escaped)
L5\tattachment:skill_listing (escaped)
L7\tapi-request-blob (escaped)
```

A tool-use id names the call's entry and its result's; a message id names every entry of the message; a uuid one.

```scrut
$ transcripts entry a7c3e9f toolu_01FxAlpha000000000000002 | cut -f 1,3
> transcripts entry a7c3e9f msg_01FxAlpha000000000000002 L4 e0a0001e-0000-4000-8000-00000000001e | cut -f 1 | tr '\n' ' '; echo
L15\tassistant (escaped)
L16\tuser (escaped)
L4 L14 L15 L17 L34 
```

Output stops at the budget and says where to continue.

```scrut
$ transcripts entry a7c3e9f L1-L83 --limit 2 2> notice.txt | cut -f 1; cat notice.txt
L1
L2
transcripts: 81 more records; continue with --since L3
```

## Refs that name nothing

An unparseable line has no entry, and a range passes over it. A ref past the end says how long the file is; a range
that runs past the end stops at the last line and says so.

```scrut
$ transcripts entry b2d4 L20 2>&1; echo "exit $?"; transcripts entry b2d4 L99 2>&1; echo "exit $?"
transcripts: skipped 1 unparseable line in *: L20 (glob)
transcripts: L20 of * is an unparseable line, so it has no entry (glob)
exit 0
transcripts: skipped 1 unparseable line in *: L20 (glob)
transcripts: no entry matches L99 in *, which has 22 lines (glob)
exit 0
```

```scrut
$ transcripts entry b2d4 L19-L30 L4 L99 2>&1 | cut -f 1 | sed 's| /[^ ,:]*jsonl| <file>|'
transcripts: skipped 1 unparseable line in <file>: L20
transcripts: L19-L30 stops at L22, the last line of <file>
transcripts: no entry matches L99 in <file>, which has 22 lines
transcripts: L19 repeats the uuid of L7; other commands read L7
L4
L19
L21
L22
```

```scrut
$ transcripts entry a7c3e9f 2>&1; echo "exit $?"; transcripts entry a7c3e9f L9-L3 2>&1; echo "exit $?"
transcripts: pass <session> and at least one <ref>; see transcripts entry --help
exit 2
transcripts: "L9-L3" is not a handle (L<n>), a range (L<a>-L<b>), a uuid, a toolu_… id or a msg_… id; see transcripts entry --help
exit 2
```

## Long strings

Long strings inside the JSON are cut unless `--full`; the whole entry still counts against the output budget.

```scrut
$ transcripts entry c7d9 L8 | cut -f 4 | wc -c | awk '{ print ($1 < 5000 ? "cut" : "whole") }'
> transcripts entry c7d9 L8 --full --max-chars 0 | cut -f 4 | wc -c | awk '{ print ($1 > 30000 ? "whole" : "cut") }'
cut
whole
```
