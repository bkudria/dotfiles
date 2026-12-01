---
prepend: [setup.md]
---

# ask-ledger list --waiting

The review queue: the questions whose answer needs the user's reason. Values come from `fixtures/FACTS.md`.

## Which answers wait

An answer that left the recommendation (`other_option`, `partial`) or carries typed text (`typed`, `mixed`) waits,
whether or not the question recommended anything. An accepted recommendation, a plain pick and an unanswered
question do not.

```scrut
$ ask-ledger list --waiting --limit 0 | cut -f 1,6 | grep -e accepted -e 'toolu_other#' -e set -e typed_ -e mixed -e picked -e three -e gate
toolu_other#0\tother_option (escaped)
toolu_superset#0\tpartial (escaped)
toolu_subset#0\tpartial (escaped)
toolu_typed_marked#0\ttyped (escaped)
toolu_mixed#0\tmixed (escaped)
toolu_typed_plain#0\ttyped (escaped)
toolu_gate2#0\tother_option (escaped)
```

A question the user chose to talk through (`clarify`) waits. One that timed out, was never shown or has no result
does not.

```scrut
$ ask-ledger list --waiting --limit 0 | cut -f 1,6 | grep -e clarify -e timeout -e not_shown -e none
toolu_clarify#0\tclarify (escaped)
```

A dismissed question waits when the user's next message came right after it (no assistant message between, or
one) and says something other than the request that led to the question. The follow-ups of `toolu_dismiss_same`
(the request again), `_silent` (none), `_gap2` and `_late` (two and three assistant messages later) do not count,
and `_unsaid`, whose record holds a gap of 0 and no follow-up, has none to count.

```scrut
$ ask-ledger list --waiting --limit 0 | cut -f 1,6 | grep dismiss
toolu_dismiss_differs#0\tdismissed (escaped)
toolu_dismiss_gap1#0\tdismissed (escaped)
```

A follow-up whose distance from the question is not recorded does not count either.

```scrut
$ mkdir "$AL_TEST_TMP/nogap" && grep '"toolu_dismiss_differs"' "$FIXTURES/store/questions.jsonl" | jq -c '.followup_gap = null' > "$AL_TEST_TMP/nogap/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/nogap" ask-ledger list --waiting 2>&1
ask-ledger: no questions waiting for review with --since 30d
```

The follow-up and the request are compared trimmed, with every run of whitespace as one space, so the request
typed again with other spacing and line breaks is still the request. Whitespace is a space, a tab, a line feed, a
carriage return, a vertical tab or a form feed.

```scrut
$ mkdir "$AL_TEST_TMP/respaced" && grep '"toolu_dismiss_same"' "$FIXTURES/store/questions.jsonl" | jq -c '.request = "Tidy the build\n  script. " | .followup = "\tTidy  the\r\nbuild\u000bscript.\u000c"' > "$AL_TEST_TMP/respaced/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/respaced" ask-ledger list --waiting 2>&1
ask-ledger: no questions waiting for review with --since 30d
```

A follow-up that is the request in other letter case, without its final full stop, or cut short after its first
words is not the request, and its question waits. The request here is `Tidy the build script.`

```scrut
$ mkdir "$AL_TEST_TMP/near" && grep '"toolu_dismiss_same"' "$FIXTURES/store/questions.jsonl" | jq -c '({capitals: "TIDY THE BUILD SCRIPT.", unstopped: "Tidy the build script", start: "Tidy the build"} | to_entries[]) as $f | .followup = $f.value | .tool_use_id = "toolu_\($f.key)"' > "$AL_TEST_TMP/near/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/near" ask-ledger list --waiting | cut -f 1
toolu_unstopped#0
toolu_start#0
toolu_capitals#0
```

A follow-up that is empty or only whitespace is no follow-up.

```scrut
$ mkdir "$AL_TEST_TMP/blank" && grep '"toolu_dismiss_differs"' "$FIXTURES/store/questions.jsonl" | jq -c '.followup = ("", " \n\t") | .tool_use_id = "toolu_blank\(.followup | length)"' > "$AL_TEST_TMP/blank/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/blank" ask-ledger list --waiting 2>&1
ask-ledger: no questions waiting for review with --since 30d
```

## What leaves the queue

A question that has been reviewed no longer waits, whatever the review concluded.

```scrut
$ ask-ledger list --limit 0 | grep -c reviewed; ask-ledger list --waiting --limit 0 | grep -c reviewed
2
0
[1]
```

A question whose cwd matches a line of the store's `ignore` file does not wait. Each line is a regular expression
tested against the cwd; blank lines and lines starting with `#` are skipped. Plain `list` still shows the question.

```scrut
$ cat "$ASK_LEDGER_DIR/ignore"; ask-ledger list --limit 0 | grep -c ignored; ask-ledger list --waiting --limit 0 | grep -c ignored
# Scratch projects: choices made there say nothing about real work.

^/Users/dev/scratch(/|$)
1
0
[1]
```

## The window

Only questions asked in the last 30 days wait: `toolu_clarify` was asked exactly 30 days before the clock and is
the oldest in the queue; `toolu_old_other`, one second older, is left out.

```scrut
$ ask-ledger list --waiting --limit 0 | cut -f 1,2 | tail -n 1; ask-ledger list --waiting --limit 0 | grep -c old_other
toolu_clarify#0\t2026-10-31T12:00:00Z (escaped)
0
[1]
```

`--since` replaces the window, in either direction.

```scrut
$ ask-ledger list --waiting --limit 0 --since 2026-10-01 | cut -f 1 | tail -n 2
> ask-ledger list --waiting --limit 0 --since 2026-11-25 | cut -f 1 | tr '\n' ' '; echo
toolu_clarify#0
toolu_old_other#0
toolu_other#0 toolu_superset#0 toolu_subset#0 toolu_typed_marked#0 
```

## The whole queue

```scrut
$ ask-ledger list --waiting | cut -f 1 | tr '\n' ' '; echo
toolu_other#0 toolu_superset#0 toolu_subset#0 toolu_typed_marked#0 toolu_mixed#0 toolu_typed_plain#0 toolu_dismiss_differs#0 toolu_dismiss_gap1#0 toolu_gate2#0 toolu_clarify#0 
```

## An empty queue

The stderr line names the window in force as the `--since` that would set it.

```scrut
$ ask-ledger list --waiting --cwd /Users/dev/alpha/tools 2>&1; echo "exit $?"
ask-ledger: no questions waiting for review with --since 30d --cwd /Users/dev/alpha/tools
exit 0
```
