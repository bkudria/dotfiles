---
prepend: [setup.md]
---

# transcripts entries

Line maps are in `fixtures/FACTS.md` § ALPHA and § FOXTROT.

## Every line of the transcript

One record per line of the file, state and request copies included: handle, time, type, kind, characters. The time
is the entry's own or the nearest earlier one. The kind is what `search` calls the line's content, `-` for a line that
holds none.

```scrut
$ transcripts entries a7c3e9f | wc -l | tr -d ' '; transcripts entries a7c3e9f | sed -n '1p;4,8p;10p;12p'
83
L1\t-\tpermission-mode\t-\t104 (escaped)
L4\t2026-10-30T10:00:04Z\tuser\tprompt\t643 (escaped)
L5\t2026-10-30T10:00:05Z\tattachment:skill_listing\t-\t763 (escaped)
L6\t2026-10-30T10:00:06Z\tattachment:instructions\t-\t647 (escaped)
L7\t2026-10-30T10:00:06Z\tapi-request-blob\t-\t342 (escaped)
L8\t2026-10-30T10:00:07Z\tapi-request\t-\t564 (escaped)
L10\t2026-10-30T10:00:09Z\tassistant\tthinking\t1471 (escaped)
L12\t2026-10-30T10:00:13Z\tassistant\ttool-input\t1634 (escaped)
```

## Filters

`--type RE` keeps the lines whose type matches.

```scrut
$ transcripts entries a7c3e9f --type '^attachment:' | cut -f 1,3
L3\tattachment:hook_success (escaped)
L5\tattachment:skill_listing (escaped)
L6\tattachment:instructions (escaped)
L41\tattachment:file (escaped)
L42\tattachment:plan_file_reference (escaped)
L43\tattachment:invoked_skills (escaped)
L69\tattachment:queued_command (escaped)
L77\tattachment:brand_new_kind (escaped)
```

```scrut
$ transcripts entries a7c3e9f --type nope 2>&1; echo "exit $?"
transcripts: no entries in * with --type nope (glob)
exit 0
```

`--grep RE` keeps the lines where a string value or a key matches, and adds where: the path of the first matching
value with the matching line of its text, or the path of the first matching key.

```scrut
$ transcripts entries a7c3e9f --grep NOISE_ONLY_TERM | cut -f 1,3,4,6
L5\tattachment:skill_listing\t-\tattachment.content: - alpha-helper: Fixture helper skill (NOISE_ONLY_TERM) (escaped)
L6\tattachment:instructions\t-\tattachment.files[0].content: Project notes mention NOISE_ONLY_TERM. (escaped)
L7\tapi-request-blob\t-\tmessage.content[0].text: Project notes mention NOISE_ONLY_TERM. (escaped)
```

```scrut
$ transcripts entries a7c3e9f --grep '^shapeHash$' | cut -f 1,3,6; transcripts entries a7c3e9f --type '^user$' --grep CONTENT_TERM_ALPHA | cut -f 1,4
L8\tapi-request\tshapeHash (escaped)
L4\tprompt (escaped)
L13\ttool-result (escaped)
L47\tinjected (escaped)
```

The match is smart-case, as in `search`: a regex with no capital letter matches any case.

```scrut
$ transcripts entries a7c3e9f --grep noise_only_term | cut -f 1 | tr '\n' ' '; echo; transcripts entries a7c3e9f --grep Noise_Only_Term 2>/dev/null | wc -l | tr -d ' '
L5 L6 L7 
0
```

## A parent chain

`--parents <ref>` lists the entries above one, nearest first, in place of the whole file. FOXTROT L32 has 19; L2 has
none.

```scrut
$ transcripts entries f0d2 --parents L32 | cut -f 1 | tr '\n' ' '; echo; transcripts entries f0d2 --parents L32 --type '^user$' | wc -l | tr -d ' '
L29 L28 L24 L21 L20 L19 L18 L13 L12 L11 L10 L9 L8 L7 L6 L5 L4 L3 L2 
12
```

```scrut
$ transcripts entries f0d2 --parents L2 2>&1; transcripts entries f0d2 --parents L999 2>&1; echo "exit $?"; transcripts entries f0d2 --parents nope 2>&1; echo "exit $?"
transcripts: no entries in * with --parents L2 (glob)
transcripts: no entry matches L999 in * (glob)
exit 0
transcripts: "nope" is not a handle (L<n>), a uuid, a toolu_… id or a msg_… id; see transcripts entries --help
exit 2
```

## The output budget

```scrut
$ transcripts entries a7c3e9f --limit 2 2> notice.txt | cut -f 1; cat notice.txt
L1
L2
transcripts: 81 more records; continue with --since L3
```
