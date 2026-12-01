---
prepend: [setup.md]
---

# The store

## Where it is

The store is `$ASK_LEDGER_DIR`. Without it the store is `ask-ledger` under `$XDG_DATA_HOME`, and without that, or
with that empty, under `~/.local/share`. The shared setup points `HOME` and `XDG_DATA_HOME` into the document's
temp directory, so none of these commands can reach a real store. Here the store under `XDG_DATA_HOME` holds only
`toolu_gate4` and the one under `HOME` only `toolu_gate5`.

```scrut
$ cp -R "$FIXTURES/store" "$XDG_DATA_HOME/ask-ledger" && mkdir -p "$HOME/.local/share" && cp -R "$FIXTURES/store" "$HOME/.local/share/ask-ledger"
> sed -n 2p "$FIXTURES/store/questions.jsonl" > "$XDG_DATA_HOME/ask-ledger/questions.jsonl"
> sed -n 1p "$FIXTURES/store/questions.jsonl" > "$HOME/.local/share/ask-ledger/questions.jsonl"
> env -u ASK_LEDGER_DIR ask-ledger list | cut -f 1
> env -u ASK_LEDGER_DIR -u XDG_DATA_HOME ask-ledger list | cut -f 1
> XDG_DATA_HOME= env -u ASK_LEDGER_DIR ask-ledger list | cut -f 1
toolu_gate4#0
toolu_gate5#0
toolu_gate5#0
```

An `ASK_LEDGER_DIR` that is set but empty does not fall back to the default: it is a usage error for every command,
and the notice names the variable. Help still prints.

```scrut
$ for c in report list "show toolu_other#0" "annotate toolu_other#0 --cause other --reason x"; do ASK_LEDGER_DIR= ask-ledger $c 2>&1; echo "exit $?"; done
> ASK_LEDGER_DIR= ask-ledger list --help | head -n 1 | cut -d ' ' -f 1-3
ask-ledger: ASK_LEDGER_DIR is set but empty: name the store's directory, or unset it for the default; see ask-ledger --help
exit 2
ask-ledger: ASK_LEDGER_DIR is set but empty: name the store's directory, or unset it for the default; see ask-ledger --help
exit 2
ask-ledger: ASK_LEDGER_DIR is set but empty: name the store's directory, or unset it for the default; see ask-ledger --help
exit 2
ask-ledger: ASK_LEDGER_DIR is set but empty: name the store's directory, or unset it for the default; see ask-ledger --help
exit 2
Usage: ask-ledger list
```

With `ASK_LEDGER_DIR`, `XDG_DATA_HOME` and `HOME` all unset, or `HOME` empty, there is no default to fall back to:
a command that needs the store exits 1. The index and each command's help still print and exit 0.

```scrut
$ for c in report list "show toolu_other#0" "annotate toolu_other#0 --cause other --reason x"; do env -u ASK_LEDGER_DIR -u XDG_DATA_HOME -u HOME ask-ledger $c 2>&1; echo "exit $?"; done
> HOME= env -u ASK_LEDGER_DIR -u XDG_DATA_HOME ask-ledger list 2>&1; echo "exit $?"
> for c in "" report list show annotate; do env -u ASK_LEDGER_DIR -u XDG_DATA_HOME -u HOME ask-ledger $c --help > usage.txt 2>&1; echo "exit $? $(head -n 1 usage.txt | cut -d ' ' -f 1-3)"; done
ask-ledger: no store: none of ASK_LEDGER_DIR, XDG_DATA_HOME and HOME is set; set ASK_LEDGER_DIR to the store's directory
exit 1
ask-ledger: no store: none of ASK_LEDGER_DIR, XDG_DATA_HOME and HOME is set; set ASK_LEDGER_DIR to the store's directory
exit 1
ask-ledger: no store: none of ASK_LEDGER_DIR, XDG_DATA_HOME and HOME is set; set ASK_LEDGER_DIR to the store's directory
exit 1
ask-ledger: no store: none of ASK_LEDGER_DIR, XDG_DATA_HOME and HOME is set; set ASK_LEDGER_DIR to the store's directory
exit 1
ask-ledger: no store: none of ASK_LEDGER_DIR, XDG_DATA_HOME and HOME is set; set ASK_LEDGER_DIR to the store's directory
exit 1
exit 0 Usage: ask-ledger <command>
exit 0 Usage: ask-ledger report
exit 0 Usage: ask-ledger list
exit 0 Usage: ask-ledger show
exit 0 Usage: ask-ledger annotate
```

A directory without `questions.jsonl` is not a store: exit 1, and the notice names the file.

```scrut
$ mkdir "$AL_TEST_TMP/empty"; ASK_LEDGER_DIR="$AL_TEST_TMP/empty" ask-ledger list 2>&1 | rel; echo "exit ${PIPESTATUS[0]}"
> ASK_LEDGER_DIR="$AL_TEST_TMP/missing" ask-ledger list --waiting 2>&1 | rel; echo "exit ${PIPESTATUS[0]}"
ask-ledger: cannot read <tmp>/empty/questions.jsonl; set ASK_LEDGER_DIR to the directory that holds the ledger
exit 1
ask-ledger: cannot read <tmp>/missing/questions.jsonl; set ASK_LEDGER_DIR to the directory that holds the ledger
exit 1
```

## Optional files

`annotations.jsonl` and `ignore` are optional. `fixtures/torn` has neither.

```scrut
$ mkdir "$AL_TEST_TMP/bare" && sed -n '1p;4p' "$FIXTURES/torn/questions.jsonl" > "$AL_TEST_TMP/bare/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/bare" ask-ledger list 2>&1 | cut -f 1,6,9
toolu_whole_a#0\taccepted\t- (escaped)
toolu_whole_b#0\tother_option\t- (escaped)
```

## A file that cannot be read

A store file that is there but cannot be read is not taken for a missing or an empty one: exit 1, and the notice
names the file.

```scrut
$ for file in ignore annotations.jsonl questions.jsonl; do
>   own_store "locked-$file" && chmod a-r "$ASK_LEDGER_DIR/$file"; ask-ledger list 2>&1 | rel; echo "exit ${PIPESTATUS[0]}"; chmod u+r "$ASK_LEDGER_DIR/$file"
> done
ask-ledger: <tmp>/locked-ignore/ignore is there but cannot be read
exit 1
ask-ledger: <tmp>/locked-annotations.jsonl/annotations.jsonl is there but cannot be read
exit 1
ask-ledger: <tmp>/locked-questions.jsonl/questions.jsonl is there but cannot be read
exit 1
```

Neither is a directory in the file's place.

```scrut
$ for file in ignore annotations.jsonl questions.jsonl; do
>   own_store "dir-$file" && rm "$ASK_LEDGER_DIR/$file" && mkdir "$ASK_LEDGER_DIR/$file"; ask-ledger report 2>&1 | rel; echo "exit ${PIPESTATUS[0]}"
> done
ask-ledger: <tmp>/dir-ignore/ignore is a directory, not a file
exit 1
ask-ledger: <tmp>/dir-annotations.jsonl/annotations.jsonl is a directory, not a file
exit 1
ask-ledger: <tmp>/dir-questions.jsonl/questions.jsonl is a directory, not a file
exit 1
```

The commands that take ids refuse such a file the same way, and `annotate` prints no id as recorded. Here `show`
and `annotate` meet a file that cannot be read.

```scrut
$ for file in ignore annotations.jsonl questions.jsonl; do
>   own_store "closed-$file" && chmod 000 "$ASK_LEDGER_DIR/$file"
>   ask-ledger show 'toolu_other#0' 2>&1 | rel; echo "exit ${PIPESTATUS[0]}"
>   ask-ledger annotate 'toolu_other#0' --cause other --reason 'A reason.' 2>&1 | rel; echo "exit ${PIPESTATUS[0]}"
>   chmod 644 "$ASK_LEDGER_DIR/$file"
> done
ask-ledger: <tmp>/closed-ignore/ignore is there but cannot be read
exit 1
ask-ledger: <tmp>/closed-ignore/ignore is there but cannot be read
exit 1
ask-ledger: <tmp>/closed-annotations.jsonl/annotations.jsonl is there but cannot be read
exit 1
ask-ledger: <tmp>/closed-annotations.jsonl/annotations.jsonl is there but cannot be read
exit 1
ask-ledger: <tmp>/closed-questions.jsonl/questions.jsonl is there but cannot be read
exit 1
ask-ledger: <tmp>/closed-questions.jsonl/questions.jsonl is there but cannot be read
exit 1
```

And here a directory in the file's place.

```scrut
$ for file in ignore annotations.jsonl questions.jsonl; do
>   own_store "folder-$file" && rm "$ASK_LEDGER_DIR/$file" && mkdir "$ASK_LEDGER_DIR/$file"
>   ask-ledger show 'toolu_other#0' 2>&1 | rel; echo "exit ${PIPESTATUS[0]}"
>   ask-ledger annotate 'toolu_other#0' --cause other --reason 'A reason.' 2>&1 | rel; echo "exit ${PIPESTATUS[0]}"
> done
ask-ledger: <tmp>/folder-ignore/ignore is a directory, not a file
exit 1
ask-ledger: <tmp>/folder-ignore/ignore is a directory, not a file
exit 1
ask-ledger: <tmp>/folder-annotations.jsonl/annotations.jsonl is a directory, not a file
exit 1
ask-ledger: <tmp>/folder-annotations.jsonl/annotations.jsonl is a directory, not a file
exit 1
ask-ledger: <tmp>/folder-questions.jsonl/questions.jsonl is a directory, not a file
exit 1
ask-ledger: <tmp>/folder-questions.jsonl/questions.jsonl is a directory, not a file
exit 1
```

## Lines that are not records

A line of `questions.jsonl` that is not valid JSON is skipped, and one stderr line names the file and the line
numbers. A blank line is skipped silently. In `fixtures/torn`, line 2 is cut off and line 3 is blank.

```scrut
$ cp -R "$FIXTURES/torn" "$AL_TEST_TMP/torn"
> ASK_LEDGER_DIR="$AL_TEST_TMP/torn" ask-ledger list 2> err.txt | cut -f 1; echo "exit ${PIPESTATUS[0]}"; rel < err.txt
toolu_whole_a#0
toolu_whole_b#0
exit 0
ask-ledger: skipped 1 line that is not a record in <tmp>/torn/questions.jsonl: line 2
```

A line that is JSON but no version-1 record is skipped and reported the same way: one that is no object (lines 2
to 5 below), or an object whose `v` is not 1 (lines 6 to 10: no `v`, 2, 0, the string `"1"`, no `v`),
whose `tool_use_id` is not a string (line 11) or whose `question_index` is not a number (lines 12 and 13).

```scrut
$ mkdir "$AL_TEST_TMP/versions" && { sed -n 8p "$FIXTURES/store/questions.jsonl"; printf '%s\n' 7 '"text"' '[1]' null '{}'
>   sed -n 9p "$FIXTURES/store/questions.jsonl" | jq -c '(.v = 2), (.v = 0), (.v = "1"), del(.v), (.tool_use_id = 9), (.question_index = "0"), (.question_index = null)'
>   sed -n 10p "$FIXTURES/store/questions.jsonl"; } > "$AL_TEST_TMP/versions/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/versions" ask-ledger list 2> err.txt | cut -f 1; echo "exit ${PIPESTATUS[0]}"; rel < err.txt
toolu_accepted#0
toolu_superset#0
exit 0
ask-ledger: skipped 12 lines that are not records in <tmp>/versions/questions.jsonl: lines 2, 3, 4, 5, 6 and 7 more
```

The same holds for `annotations.jsonl`. Here two junk lines and a blank one follow the four annotations; the
annotations still apply.

```scrut
$ own_store junk && printf '%s\n' 'not json' '' '{"id":"toolu_other#0","reviewed_at":"2026-11-29T09:00:00Z","cause":"other","reason":"Half a li' >> "$ASK_LEDGER_DIR/annotations.jsonl"
> ask-ledger list --limit 0 2> err.txt | cut -f 1,9 | grep -e reviewed -e 'toolu_other#'; rel < err.txt
toolu_other#0\t- (escaped)
toolu_reviewed#0\twrong_pick (escaped)
toolu_reviewed_typed#0\tmissing_option (escaped)
ask-ledger: skipped 2 lines that are not records in <tmp>/junk/annotations.jsonl: lines 5, 7
```

The notice lists at most five line numbers.

```scrut
$ own_store junk7 && printf '%s\n' 'not json' '' 'a' 'b' 'c' 'd' 'e' 'f' >> "$ASK_LEDGER_DIR/annotations.jsonl"
> ask-ledger list --limit 1 2>&1 > /dev/null | rel
ask-ledger: skipped 7 lines that are not records in <tmp>/junk7/annotations.jsonl: lines 5, 7, 8, 9, 10 and 2 more
ask-ledger: 35 more questions; narrow the filters or pass a larger --limit (0 removes it)
```

An annotation is a JSON object with a string `id` and one of the seven causes. Anything else that is JSON is
skipped and reported like a line that is not, and reviews nothing: below, `toolu_superset` (no cause) and
`toolu_other` (a cause that does not exist, an array, a string) still wait, and `toolu_reviewed` (a null cause)
keeps its earlier review. `{}` and a numeric id are reported too.

```scrut
$ own_store reviews && printf '%s\n' '{"id":"toolu_superset#0","reason":"No cause."}' '{"id":"toolu_other#0","cause":"made_up","reason":"x"}' '{"id":"toolu_reviewed#0","cause":null}' '{}' '{"id":7,"cause":"other"}' '["toolu_other#0","other"]' '"toolu_other#0"' >> "$ASK_LEDGER_DIR/annotations.jsonl"
> ask-ledger list --limit 0 2> err.txt | cut -f 1,9 | grep -e 'toolu_other#' -e superset -e 'toolu_reviewed#'; rel < err.txt
> ask-ledger list --waiting 2> /dev/null | cut -f 1 | head -n 2 | tr '\n' ' '; echo
> ask-ledger report 2> /dev/null | grep '^reviewed'
toolu_other#0\t- (escaped)
toolu_superset#0\t- (escaped)
toolu_reviewed#0\twrong_pick (escaped)
ask-ledger: skipped 7 lines that are not records in <tmp>/reviews/annotations.jsonl: lines 5, 6, 7, 8, 9 and 2 more
toolu_other#0 toolu_superset#0 
reviewed\twrong_pick\t1 (escaped)
reviewed\tmissing_option\t1 (escaped)
```

## The ignore file

A line whose first character, after any whitespace, is `#` is a comment even when, read as a regular expression,
it would match. The whitespace may be spaces or a tab, and a letter may follow the `#` at once. With only the four
comments below, nothing is ignored and `toolu_ignored` waits like any other question.

```scrut
$ own_store comments && printf '%s\n' '#|scratch' '  #|scratch' $'\t#|scratch' '#x|scratch' > "$ASK_LEDGER_DIR/ignore"
> ask-ledger list --waiting --limit 0 | grep -c ignored
1
```

A `#` further along makes no comment: `scratch#?` is a pattern, and it matches the two questions asked in scratch.

```scrut
$ own_store hash && printf '%s\n' 'scratch#?' > "$ASK_LEDGER_DIR/ignore"
> ask-ledger report | grep '^ignored'
ignored\t2 (escaped)
```

Whitespace at the end of a line is not part of its pattern, and neither is the carriage return of a file with
CRLF line ends: the fixture's pattern still matches the two questions asked in scratch.

```scrut
$ own_store crlf && printf '# Scratch projects\r\n\r\n^/Users/dev/scratch(/|$) \t\r\n' > "$ASK_LEDGER_DIR/ignore"
> ask-ledger report 2>&1 | grep -e '^ignored' -e skipped
ignored\t2 (escaped)
```

Whitespace at the start of a line is part of its pattern: ` notes` matches the cwd `/w/field notes` and not
`/w/notes`.

```scrut
$ mkdir "$AL_TEST_TMP/blanks" && sed -n '8p;9p' "$FIXTURES/store/questions.jsonl" | jq -c '.cwd = if .tool_use_id == "toolu_accepted" then "/w/field notes" else "/w/notes" end' > "$AL_TEST_TMP/blanks/questions.jsonl" && printf '%s\n' ' notes' > "$AL_TEST_TMP/blanks/ignore"
> ASK_LEDGER_DIR="$AL_TEST_TMP/blanks" ask-ledger show 'toolu_accepted#0' 'toolu_other#0' | jq -c '[.cwd, .ignored]'
["/w/field notes",true]
["/w/notes",false]
```

A line that is not a regular expression is skipped and reported, without the whitespace at its end; the other
lines still apply. A pattern matches anywhere in the cwd unless it is anchored: `beta$` ignores the 14 questions
asked in `/Users/dev/beta`, five of which would wait.

```scrut
$ own_store patterns && printf '%s\n' 'scratch(  ' '' 'beta$' > "$ASK_LEDGER_DIR/ignore"
> ask-ledger list --waiting --limit 0 2> err.txt | cut -f 1,3; rel < err.txt
toolu_other#0\t/Users/dev/alpha (escaped)
toolu_superset#0\t/Users/dev/alpha (escaped)
toolu_mixed#0\t/Users/dev/alpha (escaped)
toolu_dismiss_differs#0\t/Users/dev/alpha (escaped)
toolu_ignored#0\t/Users/dev/scratch/sandbox (escaped)
toolu_clarify#0\t/Users/dev/alpha (escaped)
ask-ledger: skipped line 1 of <tmp>/patterns/ignore, which is not a regular expression: scratch(
```

## A record jq cannot process

A version-1 record can hold a value that jq cannot process where a command reads it: here `chosen` is a string.
Such a record is not skipped. The command ends with exit 1, after jq's own message.

```scrut
$ mkdir "$AL_TEST_TMP/bad" && sed -n 1p "$FIXTURES/store/questions.jsonl" | jq -c '.chosen = "Continue"' > "$AL_TEST_TMP/bad/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/bad" ask-ledger list 2>&1 | rel; echo "exit ${PIPESTATUS[0]}"
jq: error * (glob)
ask-ledger: jq failed (exit 5) on the store in <tmp>/bad
exit 1
```

## An empty store

A `questions.jsonl` without records is a store with nothing in it, not an error.

```scrut
$ mkdir "$AL_TEST_TMP/none" && : > "$AL_TEST_TMP/none/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/none" ask-ledger list 2>&1; echo "exit $?"; ASK_LEDGER_DIR="$AL_TEST_TMP/none" ask-ledger report | head -n 1
ask-ledger: no questions
exit 0
acceptance\t0/0\t- (escaped)
```

## Commands that do not list

`report`, `show` and `annotate` read the store the same way: the same notice for a line that is not a record, the
same exit 1 without `questions.jsonl`.

```scrut
$ cp -R "$FIXTURES/torn" "$AL_TEST_TMP/torn-too"
> for c in report "show toolu_whole_a#0" "annotate toolu_whole_a#0 --cause other --reason x"; do ASK_LEDGER_DIR="$AL_TEST_TMP/torn-too" ask-ledger $c 2>&1 > /dev/null | rel; done
> for c in report "show toolu_whole_a#0" "annotate toolu_whole_a#0 --cause other --reason x"; do ASK_LEDGER_DIR="$AL_TEST_TMP/missing" ask-ledger $c 2>&1 | rel; echo "exit ${PIPESTATUS[0]}"; done
ask-ledger: skipped 1 line that is not a record in <tmp>/torn-too/questions.jsonl: line 2
ask-ledger: skipped 1 line that is not a record in <tmp>/torn-too/questions.jsonl: line 2
ask-ledger: skipped 1 line that is not a record in <tmp>/torn-too/questions.jsonl: line 2
ask-ledger: cannot read <tmp>/missing/questions.jsonl; set ASK_LEDGER_DIR to the directory that holds the ledger
exit 1
ask-ledger: cannot read <tmp>/missing/questions.jsonl; set ASK_LEDGER_DIR to the directory that holds the ledger
exit 1
ask-ledger: cannot read <tmp>/missing/questions.jsonl; set ASK_LEDGER_DIR to the directory that holds the ledger
exit 1
```
