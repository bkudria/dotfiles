---
prepend: [setup.md]
---

# ask-ledger annotate

Each document works on its own copy of `fixtures/store`, which starts with four annotation lines.

## One line per id

`annotate` appends one line per id to `annotations.jsonl`, stamped with the current time, and prints each id with
its cause.

```scrut
$ ask-ledger annotate 'toolu_other#0' 'toolu_subset#0' --cause wrong_pick --reason 'Wanted less: one file is enough here.'; echo "exit $?"
> tail -n 2 "$ASK_LEDGER_DIR/annotations.jsonl"; wc -l < "$ASK_LEDGER_DIR/annotations.jsonl" | tr -d ' '
toolu_other#0\twrong_pick (escaped)
toolu_subset#0\twrong_pick (escaped)
exit 0
{"id":"toolu_other#0","reviewed_at":"2026-11-30T12:00:00Z","cause":"wrong_pick","reason":"Wanted less: one file is enough here."}
{"id":"toolu_subset#0","reviewed_at":"2026-11-30T12:00:00Z","cause":"wrong_pick","reason":"Wanted less: one file is enough here."}
6
```

The two questions have left the review queue, and `list` shows their cause. A later annotation of the same
question replaces the earlier one.

```scrut
$ ask-ledger list --waiting | cut -f 1 | head -n 3 | tr '\n' ' '; echo; ask-ledger list --limit 2 2> /dev/null | cut -f 1,9
> ask-ledger annotate 'toolu_other#0' --cause not_divergence --reason 'Flat files was the recommendation in effect.' > /dev/null
> ask-ledger list --limit 2 2> /dev/null | cut -f 1,9
toolu_superset#0 toolu_typed_marked#0 toolu_mixed#0 
toolu_accepted#0\t- (escaped)
toolu_other#0\twrong_pick (escaped)
toolu_accepted#0\t- (escaped)
toolu_other#0\tnot_divergence (escaped)
```

`--` ends the options: every word after it is an id, also one that begins with a dash. The id is printed as
`list` prints it, so a tab inside it is written `\t`. Here the store holds one question, whose id has both.

```scrut
$ mkdir "$AL_TEST_TMP/dashed" && sed -n 9p "$FIXTURES/store/questions.jsonl" | jq -c '.tool_use_id = "-toolu\tdashed"' > "$AL_TEST_TMP/dashed/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/dashed" ask-ledger annotate --cause other --reason 'A reason.' -- "$(printf -- '-toolu\tdashed#0')"
> ASK_LEDGER_DIR="$AL_TEST_TMP/dashed" ask-ledger list | cut -f 1,9; jq -c '[.id, .cause]' "$AL_TEST_TMP/dashed/annotations.jsonl"
-toolu\\tdashed#0\tother (escaped)
-toolu\\tdashed#0\tother (escaped)
["-toolu\tdashed#0","other"]
```

## What annotate refuses

An id that is not in the store: exit 2, and no line is appended for any id of the call.

```scrut
$ before=$(wc -l < "$ASK_LEDGER_DIR/annotations.jsonl")
> ask-ledger annotate 'toolu_mixed#0' 'toolu_nope#0' --cause other --reason 'Not sure yet.' 2>&1; echo "exit $?"
> [ "$(wc -l < "$ASK_LEDGER_DIR/annotations.jsonl")" -eq "$before" ] && echo "nothing appended"
ask-ledger: not in the store: toolu_nope#0; see ask-ledger annotate --help
exit 2
nothing appended
```

A cause outside the seven, a missing or empty `--cause` or `--reason`, a call without an id, an unknown option:
exit 2, and nothing is appended.

```scrut
$ ask-ledger annotate 'toolu_mixed#0' --cause wrong --reason 'x' 2>&1; echo "exit $?"
> ask-ledger annotate 'toolu_mixed#0' --reason 'x' 2>&1; echo "exit $?"
> ask-ledger annotate 'toolu_mixed#0' --cause other 2>&1; echo "exit $?"
> ask-ledger annotate 'toolu_mixed#0' --cause other --reason '' 2>&1; echo "exit $?"
> ask-ledger annotate 'toolu_mixed#0' --cause other --reason 2>&1; echo "exit $?"
> ask-ledger annotate --cause other --reason 'x' 2>&1; echo "exit $?"
> ask-ledger annotate 'toolu_mixed#0' --cause other --reason 'x' --force 2>&1; echo "exit $?"
> [ "$(wc -l < "$ASK_LEDGER_DIR/annotations.jsonl")" -eq "$before" ] && echo "nothing appended"
ask-ledger: --cause wrong is not one of wrong_pick, missing_option, missing_context, bad_question, other, not_divergence, unknown; see ask-ledger annotate --help
exit 2
ask-ledger: annotate needs --cause; see ask-ledger annotate --help
exit 2
ask-ledger: annotate needs --reason; see ask-ledger annotate --help
exit 2
ask-ledger: annotate needs --reason; see ask-ledger annotate --help
exit 2
ask-ledger: --reason needs a value; see ask-ledger annotate --help
exit 2
ask-ledger: annotate needs at least one id; see ask-ledger annotate --help
exit 2
ask-ledger: unknown option --force; see ask-ledger annotate --help
exit 2
nothing appended
```

Two causes in one value are not a cause.

```scrut
$ ask-ledger annotate 'toolu_mixed#0' --cause 'wrong_pick missing_option' --reason 'x' 2>&1; echo "exit $?"
ask-ledger: --cause wrong_pick missing_option is not one of wrong_pick, missing_option, missing_context, bad_question, other, not_divergence, unknown; see ask-ledger annotate --help
exit 2
```

## The file

A store without `annotations.jsonl` gets one. A reason is stored as one JSON line whatever it contains.

```scrut
$ mkdir "$AL_TEST_TMP/fresh" && cp "$FIXTURES/store/questions.jsonl" "$AL_TEST_TMP/fresh/"
> ASK_LEDGER_DIR="$AL_TEST_TMP/fresh" ask-ledger annotate 'toolu_clarify#0' --cause missing_context --reason $'Asked before the "schema" doc\twas read.\nSecond line.'
> cat "$AL_TEST_TMP/fresh/annotations.jsonl"
toolu_clarify#0\tmissing_context (escaped)
{"id":"toolu_clarify#0","reviewed_at":"2026-11-30T12:00:00Z","cause":"missing_context","reason":"Asked before the \"schema\" doc\twas read.\nSecond line."}
```

When the file's last line has no newline, the new line still starts on its own line, so neither is lost.

```scrut
$ printf '%s' '{"id":"toolu_mixed#0","reviewed_at":"2026-11-29T08:00:00Z","cause":"unknown","reason":"Nothing follows this line, not even a newline."}' > "$AL_TEST_TMP/fresh/annotations.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/fresh" ask-ledger annotate 'toolu_subset#0' --cause other --reason 'Next line.' > /dev/null
> ASK_LEDGER_DIR="$AL_TEST_TMP/fresh" ask-ledger list --limit 0 2>&1 | cut -f 1,9 | grep -e mixed -e subset -e skipped
toolu_subset#0\tother (escaped)
toolu_mixed#0\tunknown (escaped)
```

## The lock

`annotate` appends while holding a kernel lock on the store's `lock` file, so it waits for another holder. Here a
background command takes the lock, says so by creating `held`, and keeps it for a second.

```scrut {timeout: 20s}
$ : > order.txt; lockf -k "$ASK_LEDGER_DIR/lock" sh -c 'touch held; sleep 1; echo "lock released" >> order.txt' &
> until [ -e held ]; do sleep 0.05; done
> ask-ledger annotate 'toolu_mixed#0' --cause other --reason 'Written under the lock.' > /dev/null && echo "annotation written" >> order.txt
> wait; cat order.txt
lock released
annotation written
```

## A store that cannot be written

When the line cannot be appended, the exit status is 1 and no id is printed as recorded.

```scrut
$ chmod a-w "$AL_TEST_TMP/fresh/annotations.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/fresh" ask-ledger annotate 'toolu_gate2#0' --cause other --reason 'Never written.' 2> err.txt; echo "exit $?"
> chmod u+w "$AL_TEST_TMP/fresh/annotations.jsonl"; tail -n 1 err.txt | rel
exit 1
ask-ledger: cannot append to <tmp>/fresh/annotations.jsonl
```
