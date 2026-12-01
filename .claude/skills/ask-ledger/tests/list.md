---
prepend: [setup.md]
---

# ask-ledger list

Values come from `fixtures/FACTS.md`. Columns: id, asked, cwd, header, question, outcome, recommended labels,
answer, cause.

## One line per question, newest first

The time is UTC to the second, whether or not the record carries milliseconds.

```scrut
$ ask-ledger list --limit 0 | cut -f 1-5 | sed -n '1,3p'
toolu_accepted#0\t2026-11-29T10:00:00Z\t/Users/dev/alpha\tApproach\tWhich approach should the importer take? (escaped)
toolu_other#0\t2026-11-28T10:00:00Z\t/Users/dev/alpha\tStorage\tWhere should the search index live? (escaped)
toolu_superset#0\t2026-11-27T10:00:00Z\t/Users/dev/alpha\tTests\tWhich tests should cover the index change? (escaped)
```

The questions of one call share its time and are listed in the call's order, whatever order the store holds them
in: `toolu_three` is stored as 2, 0, 1.

```scrut
$ ask-ledger list --limit 0 | cut -f 1 | grep three
toolu_three#0
toolu_three#1
toolu_three#2
```

## The question

The question's text follows its header. A run of whitespace reads as one space, and so does a single tab, line
feed or carriage return. Text of exactly 100 characters is printed whole; with one character more, the first 99
and a closing `…` are.

```scrut
$ mkdir "$AL_TEST_TMP/asked" && sed -n 8p "$FIXTURES/store/questions.jsonl" | jq -c '.question = ("A\rreturn?", "One\ttab?", "One\nbreak?", "Which  one:\n\tthis or that?", "1234567890" * 10, "1234567890" * 10 + "1") | .tool_use_id = "toolu_chars\(.question | length)"' > "$AL_TEST_TMP/asked/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/asked" ask-ledger list | cut -f 1,5
toolu_chars9#0\tA return? (escaped)
toolu_chars8#0\tOne tab? (escaped)
toolu_chars26#0\tWhich one: this or that? (escaped)
toolu_chars101#0\t123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789… (escaped)
toolu_chars100#0\t1234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890 (escaped)
toolu_chars10#0\tOne break? (escaped)
```

Only the first 600 characters of a question are read. Here a question is one word, a run of spaces and another
word. With 592 spaces it has 600 characters, and both words print. With 593 the last letter is the 601st and is
not read, and the `…` says that more follows although what was read shrinks to fewer than 100 characters. A
question without text is `-`.

```scrut
$ mkdir "$AL_TEST_TMP/gaps" && sed -n 8p "$FIXTURES/store/questions.jsonl" | jq -c '.question = ("word" + " " * (592, 593) + "tail", null) | .tool_use_id = "toolu_chars\(.question | length)"' > "$AL_TEST_TMP/gaps/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/gaps" ask-ledger list | cut -f 1,5
toolu_chars601#0\tword tai… (escaped)
toolu_chars600#0\tword tail (escaped)
toolu_chars0#0\t- (escaped)
```

## Outcome

A question whose dialog was not answered takes its outcome from the result; a call with no recorded result reads
`unanswered`.

```scrut
$ ask-ledger list --limit 0 | cut -f 1,6 | grep -e dismiss_silent -e clarify -e timeout -e not_shown -e none
toolu_dismiss_silent#0\tdismissed (escaped)
toolu_timeout#0\ttimeout (escaped)
toolu_not_shown#0\tnot_shown (escaped)
toolu_none#0\tunanswered (escaped)
toolu_clarify#0\tclarify (escaped)
```

An answered question with recommended options is `accepted` when the picks are exactly the recommended labels and
nothing was typed. A `typed` that is an empty string, as on `toolu_accepted`, is nothing typed. The order of the
picks does not matter: `toolu_reordered` picked its two recommended labels in the other order.

```scrut
$ ask-ledger list --limit 0 | cut -f 1,6,7,8 | grep -e 'toolu_accepted#' -e 'three#0' -e reordered
toolu_accepted#0\taccepted\tReuse the parser\tReuse the parser (escaped)
toolu_three#0\taccepted\tWhole module\tWhole module (escaped)
toolu_reordered#0\taccepted\tREADME | Changelog\tChangelog | README (escaped)
```

It is `other_option` when no pick is a recommended label, and `partial` when the picks overlap the recommended
labels without equalling them: more than them (`toolu_superset`) or fewer (`toolu_subset`).

```scrut
$ ask-ledger list --limit 0 | cut -f 1,6 | grep -e 'toolu_other#' -e superset -e subset
toolu_other#0\tother_option (escaped)
toolu_superset#0\tpartial (escaped)
toolu_subset#0\tpartial (escaped)
```

Typed text with no listed pick is `typed`, whether or not an option was recommended; typed text beside listed picks
is `mixed`, even when the picks are exactly the recommended labels.

```scrut
$ ask-ledger list --limit 0 | cut -f 1,6 | grep -e typed -e mixed
toolu_typed_marked#0\ttyped (escaped)
toolu_mixed#0\tmixed (escaped)
toolu_typed_plain#0\ttyped (escaped)
toolu_reviewed_typed#0\ttyped (escaped)
```

Listed picks on a question without a recommended option are `picked`; a recommendation that appears only in an
option's description does not count (`toolu_described`). A question the answered dialog left without an answer is
`no_answer`.

```scrut
$ ask-ledger list --limit 0 | cut -f 1,6 | grep -e 'toolu_picked#' -e described -e three
toolu_picked#0\tpicked (escaped)
toolu_three#0\taccepted (escaped)
toolu_three#1\tno_answer (escaped)
toolu_three#2\tpicked (escaped)
toolu_described#0\tpicked (escaped)
```

## Recommended labels and the answer

Several labels in one column are joined with ` | `.

```scrut
$ ask-ledger list --limit 0 | cut -f 1,7,8 | grep -e 'toolu_other#' -e superset -e subset
toolu_other#0\tSQLite\tFlat files (escaped)
toolu_superset#0\tUnit tests\tUnit tests | Integration tests (escaped)
toolu_subset#0\tLint | Format\tLint (escaped)
```

An empty field is `-`: a question that recommended nothing, or one with no pick.

```scrut
$ ask-ledger list --limit 0 | cut -f 1,7,8 | grep -e 'three#' -e dismiss_silent
toolu_three#0\tWhole module\tWhole module (escaped)
toolu_three#1\tsnake_case\t- (escaped)
toolu_three#2\t-\tBehind a flag (escaped)
toolu_dismiss_silent#0\tProceed\t- (escaped)
```

A tab or a newline inside a field is written `\t` or `\n`, so a record stays on one line and its fields stay in
place.

```scrut
$ ask-ledger list --limit 0 | grep -e 'toolu_picked#' -e described | cut -f 1,8
toolu_picked#0\tTabs\\t(4 wide) (escaped)
toolu_described#0\tIn memory\\n(per run) (escaped)
```

A carriage return is written `\r`, and every other control character and DEL as `\u00XX`: none reaches the reader
raw, and the line still has its nine fields. Here the header holds a carriage return, an escape sequence, a NUL
and a DEL, and the recommended label a bell.

```scrut
$ mkdir "$AL_TEST_TMP/control" && sed -n 8p "$FIXTURES/store/questions.jsonl" | jq -c '.header = "Mo\rde\u001b[31m\u0000\u007f" | .options[0].label = "Ring\u0007 once"' > "$AL_TEST_TMP/control/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/control" ask-ledger list | awk -F '\t' '{ print NF; print $4; print $7 }'
9
Mo\rde\u001b[31m\u0000\u007f
Ring\u0007 once
```

Each is written so where it is the only such character of its field, too: here a DEL in the cwd, a NUL in the
header, a unit separator in the recommended label and a carriage return in the answer.

```scrut
$ mkdir "$AL_TEST_TMP/lone" && sed -n 8p "$FIXTURES/store/questions.jsonl" | jq -c '.cwd = "/w/del\u007f" | .header = "Nul\u0000" | .options[0].label = "Unit\u001fseparator" | .chosen = ["Carriage\rreturn"]' > "$AL_TEST_TMP/lone/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/lone" ask-ledger list | awk -F '\t' '{ print NF; print $3; print $4; print $7; print $8 }'
9
/w/del\u007f
Nul\u0000
Unit\u001fseparator
Carriage\rreturn
```

Typed text stands in double quotes after any picks, cut to 60 characters with a closing `…`. An empty `typed`
adds nothing (`toolu_accepted`).

```scrut
$ ask-ledger list --limit 0 | cut -f 1,8 | grep -e 'toolu_accepted#' -e typed_marked -e mixed -e reviewed_typed
toolu_accepted#0\tReuse the parser (escaped)
toolu_typed_marked#0\t"Leave the name alone and add an alias for the old one, so n…" (escaped)
toolu_mixed#0\tChangelog | "also tag the release" (escaped)
toolu_reviewed_typed#0\t"BSD-2-Clause" (escaped)
```

Text of exactly 60 characters is printed whole. With one character more, the first 59 and the `…` are.

```scrut
$ mkdir "$AL_TEST_TMP/sixty" && grep '"toolu_typed_plain"' "$FIXTURES/store/questions.jsonl" | jq -c '.typed = "1234567890" * 6 + ("", "1") | .tool_use_id = "toolu_chars\(.typed | length)"' > "$AL_TEST_TMP/sixty/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/sixty" ask-ledger list | cut -f 1,8
toolu_chars61#0\t"12345678901234567890123456789012345678901234567890123456789…" (escaped)
toolu_chars60#0\t"123456789012345678901234567890123456789012345678901234567890" (escaped)
```

A run of whitespace in typed text reads as one space, and a backslash anywhere in a field is doubled, so `\t` in
the output always means a tab.

```scrut
$ ask-ledger list --limit 0 | cut -f 1,8 | grep typed_plain
toolu_typed_plain#0\t"Neither: keep the layout in docs\\\\layout.md" (escaped)
```

Only the first 600 characters of typed text are read, as with a question. Here the text is one word, a run of
spaces and another word: with 592 spaces both words print, and with 593 the 601st character is not read and the
`…` says that more follows.

```scrut
$ mkdir "$AL_TEST_TMP/spaces" && grep '"toolu_typed_plain"' "$FIXTURES/store/questions.jsonl" | jq -c '.typed = "word" + " " * (592, 593) + "tail" | .tool_use_id = "toolu_chars\(.typed | length)"' > "$AL_TEST_TMP/spaces/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/spaces" ask-ledger list | cut -f 1,8
toolu_chars601#0\t"word tai…" (escaped)
toolu_chars600#0\t"word tail" (escaped)
```

## Cause

The last column is the cause recorded by the latest review of the question, `-` when it has none.

```scrut
$ ask-ledger list --limit 0 | cut -f 1,9 | grep -e reviewed -e 'toolu_other#'
toolu_other#0\t- (escaped)
toolu_reviewed#0\twrong_pick (escaped)
toolu_reviewed_typed#0\tmissing_option (escaped)
```

## Which questions are listed

Only questions a person answered in their own session: origin `cli`, in a session that did not start under `/tmp`,
`/private/tmp`, `/var/folders` or `/private/var/folders`. The review's own dialogs (header exactly `Ledger`) are
left out too. `toolu_sdk` and `toolu_sdk_stop` (origin `sdk`), `toolu_vscode` (origin `claude-vscode`: any origin
but `cli` is left out), the four sessions started under a temporary directory (`toolu_tmp_root`,
`toolu_tmp_session`, `toolu_var_folders`, `toolu_private_var_folders`) and the review dialogs `toolu_ledger` and
`toolu_ledger_batch` are missing below; a session started in `/tmpfs/alpha`, a header that only begins with
`Ledger` and a cwd in the ignore file do not hide a question.

```scrut
$ ask-ledger list --limit 0 | cut -f 1,4 | grep -e sdk -e vscode -e tmp_ -e var_folders -e Ledger -e timeout -e ignored; ask-ledger list --limit 0 | wc -l | tr -d ' '
toolu_picked#0\tLedger format (escaped)
toolu_timeout#0\tPort (escaped)
toolu_ignored#0\tEditor (escaped)
36
```

## Limit

At most 20 questions unless `--limit` says otherwise; when questions are left out, one stderr line says how many.

```scrut
$ ask-ledger list 2> err.txt | wc -l | tr -d ' '; cat err.txt
20
ask-ledger: 16 more questions; narrow the filters or pass a larger --limit (0 removes it)
```

```scrut
$ ask-ledger list --limit 3 2> err.txt | cut -f 1; cat err.txt; ask-ledger list --limit 35 2>&1 > /dev/null
toolu_accepted#0
toolu_other#0
toolu_superset#0
ask-ledger: 33 more questions; narrow the filters or pass a larger --limit (0 removes it)
ask-ledger: 1 more question; narrow the filters or pass a larger --limit (0 removes it)
```

A limit of 0 removes it; nothing is left out and nothing is said on stderr.

```scrut
$ ask-ledger list --limit 0 2> err.txt | wc -l | tr -d ' '; wc -c < err.txt | tr -d ' '
36
0
```

```scrut
$ ask-ledger list --limit many 2>&1; echo "exit $?"; ask-ledger list --limit 2>&1; echo "exit $?"
ask-ledger: --limit needs a non-negative number; see ask-ledger list --help
exit 2
ask-ledger: --limit needs a non-negative number; see ask-ledger list --help
exit 2
```

## Filters

`--cwd PATH` keeps questions asked in PATH or beneath it, at a path boundary.

```scrut
$ ask-ledger list --limit 0 --cwd /Users/dev/alpha/tools | cut -f 1,3
> ask-ledger list --limit 0 --cwd /Users/dev/alpha | wc -l | tr -d ' '
> ask-ledger list --limit 0 --cwd /Users/dev/alph 2> /dev/null | wc -l | tr -d ' '
> ask-ledger list --limit 0 --cwd / | wc -l | tr -d ' '
toolu_picked#0\t/Users/dev/alpha/tools (escaped)
19
0
36
```

A trailing slash, a path relative to the current directory and a leading `~/` are resolved first.

```scrut
$ ask-ledger list --limit 0 --cwd /Users/dev/beta/ | wc -l | tr -d ' '
> (cd / && ask-ledger list --limit 0 --cwd Users/dev/beta | wc -l | tr -d ' ')
> HOME=/Users/dev ask-ledger list --limit 0 --cwd '~/beta' | wc -l | tr -d ' '
14
14
14
```

A leading `~/` cannot be resolved without `HOME`: a usage error.

```scrut
$ env -u HOME ask-ledger list --cwd '~/beta' 2>&1; echo "exit $?"
ask-ledger: --cwd ~/beta starts at the home directory, and HOME is not set; see ask-ledger list --help
exit 2
```

`.`, `..` and a doubled slash are resolved as text, so the path need not exist: none of these does.

```scrut
$ for p in /Users/dev/./beta /Users/dev/alpha/../beta /Users/dev//beta /Users/dev/beta/. /Users/dev/beta/gone/.. /../Users/dev/beta; do ask-ledger list --limit 0 --cwd "$p" | wc -l | tr -d ' '; done | tr '\n' ' '; echo
> (cd / && ask-ledger list --limit 0 --cwd ./Users/dev/beta | wc -l | tr -d ' ')
14 14 14 14 14 14 
14
```

So `--cwd .` is the directory the command runs in. Here three questions were asked in `work/proj`, in
`work/proj/sub` and in `work/side`, and the command runs in `work/proj`.

```scrut
$ mkdir -p "$AL_TEST_TMP/dots" "$AL_TEST_TMP/work/proj/sub" && sed -n '8p;9p;10p' "$FIXTURES/store/questions.jsonl" | jq -c --arg work "$AL_TEST_TMP/work" '.cwd = $work + {toolu_accepted: "/proj", toolu_other: "/proj/sub", toolu_superset: "/side"}[.tool_use_id]' > "$AL_TEST_TMP/dots/questions.jsonl"
> (cd "$AL_TEST_TMP/work/proj" && for p in . ./ ./sub .. ../side; do ASK_LEDGER_DIR="$AL_TEST_TMP/dots" ask-ledger list --cwd "$p" | cut -f 1 | tr '\n' ' '; echo; done)
toolu_accepted#0 toolu_other#0 
toolu_accepted#0 toolu_other#0 
toolu_other#0 
toolu_accepted#0 toolu_other#0 toolu_superset#0 
toolu_superset#0 
```

A question without a cwd is beneath no path, not even `/`, however the root is written.

```scrut
$ mkdir "$AL_TEST_TMP/nowhere" && sed -n '8p;9p' "$FIXTURES/store/questions.jsonl" | jq -c 'if .tool_use_id == "toolu_accepted" then .cwd = null else . end' > "$AL_TEST_TMP/nowhere/questions.jsonl"
> for p in / /Users/..; do ASK_LEDGER_DIR="$AL_TEST_TMP/nowhere" ask-ledger list --cwd "$p" | cut -f 1,3; done
toolu_other#0\t/Users/dev/alpha (escaped)
toolu_other#0\t/Users/dev/alpha (escaped)
```

`--grep RE` keeps questions whose header, question or an option label matches the regular expression. Option
descriptions are not searched (`JSON file` appears only in one), and a label is searched without its
recommendation marker: `(Recommended)` stands on most questions as shown and matches none.

```scrut
$ ask-ledger list --limit 0 --grep 'index' | cut -f 1; echo ---
> ask-ledger list --limit 0 --grep '^Next step$' | wc -l | tr -d ' '; echo ---
> ask-ledger list --limit 0 --grep 'Flat f' | cut -f 1; echo ---
> ask-ledger list --limit 0 --grep 'JSON file' 2> /dev/null | wc -l | tr -d ' '; echo ---
> ask-ledger list --limit 0 --grep '\(recommended\)' 2>&1
toolu_other#0
toolu_superset#0
---
5
---
toolu_other#0
---
0
---
ask-ledger: no questions with --grep \(recommended\)
```

A pattern without an uppercase letter matches any case; one with an uppercase letter matches case exactly. A
backslash escape such as `\S` is not an uppercase letter.

```scrut
$ ask-ledger list --limit 0 --grep sqlite | cut -f 1; ask-ledger list --limit 0 --grep '\Sqlite' | cut -f 1
> ask-ledger list --limit 0 --grep Sqlite 2> /dev/null | wc -l | tr -d ' '
toolu_other#0
toolu_other#0
0
```

A pattern that is not a regular expression, or an option without its value, is a usage error.

```scrut
$ ask-ledger list --grep '(' 2>&1; echo "exit $?"; ask-ledger list --grep 2>&1; echo "exit $?"; ask-ledger list --cwd 2>&1; echo "exit $?"
ask-ledger: --grep ( is not a regular expression; see ask-ledger list --help
exit 2
ask-ledger: --grep needs a value; see ask-ledger list --help
exit 2
ask-ledger: --cwd needs a value; see ask-ledger list --help
exit 2
```

`--since T` and `--until T` compare the time a question was asked, inclusive. A timestamp names a day, a minute or a
second, and covers all of it: `--until 2026-09-15` reaches the end of that day.

```scrut
$ ask-ledger list --limit 0 --since 2026-11-27 | cut -f 1 | tr '\n' ' '; echo
> ask-ledger list --limit 0 --until 2026-09-15 | cut -f 1 | tr '\n' ' '; echo
> ask-ledger list --limit 0 --since 2026-10-31T12:00:00Z --until 2026-11-03T10:00Z | cut -f 1 | tr '\n' ' '; echo
toolu_accepted#0 toolu_other#0 toolu_superset#0 
toolu_gate4#0 toolu_gate5#0 
toolu_gate2#0 toolu_clarify#0 
```

Each bound includes its own second, and a minute reaches its last second: `toolu_old_other` was asked at
11:59:59, and either timestamp, as both bounds, selects it.

```scrut
$ for t in 2026-10-31T11:59:59Z 2026-10-31T11:59Z; do ask-ledger list --since $t --until $t | cut -f 1,2; done
toolu_old_other#0\t2026-10-31T11:59:59Z (escaped)
toolu_old_other#0\t2026-10-31T11:59:59Z (escaped)
```

A timestamp to the second may carry a fraction, which is dropped. A question without a time is listed last and
lies inside no bound.

```scrut
$ ask-ledger list --limit 0 --since 2026-11-28T10:00:00.750Z | cut -f 1 | tr '\n' ' '; echo
> mkdir "$AL_TEST_TMP/timeless" && sed -n '8p;9p' "$FIXTURES/store/questions.jsonl" | jq -c 'if .tool_use_id == "toolu_accepted" then .asked_at = null else . end' > "$AL_TEST_TMP/timeless/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/timeless" ask-ledger list | cut -f 1,2
> ASK_LEDGER_DIR="$AL_TEST_TMP/timeless" ask-ledger list --until 2030-01-01 | cut -f 1; ASK_LEDGER_DIR="$AL_TEST_TMP/timeless" ask-ledger list --since 2020-01-01 | cut -f 1
toolu_accepted#0 toolu_other#0 
toolu_other#0\t2026-11-28T10:00:00Z (escaped)
toolu_accepted#0\t- (escaped)
toolu_other#0
toolu_other#0
```

An age (`s`, `m`, `h`, `d` or `w` after a number) is the second that long before now. The clock is
`ASK_LEDGER_NOW` when it is set: here 2026-11-30T12:00:00Z, so 50 hours ago is the second `toolu_other` was asked,
2 weeks ago the second `toolu_moved` was, and 30 days ago the second `toolu_clarify` was. Each age, as both bounds,
selects the question asked on that second.

```scrut
$ for age in 180000s 3000m 50h 2w 30d; do ask-ledger list --since $age --until $age | cut -f 1; done
toolu_other#0
toolu_other#0
toolu_other#0
toolu_moved#0
toolu_clarify#0
```

`--since` keeps what was asked from that second on, `--until` what was asked up to it.

```scrut
$ ask-ledger list --limit 0 --since 2d | cut -f 1 | tr '\n' ' '; echo
> ask-ledger list --limit 0 --until 16w | cut -f 1 | tr '\n' ' '; echo
toolu_accepted#0 
toolu_gate5#0 
```

Anything else is a usage error: an impossible date, a word, a transcript handle, an hour past 23.

```scrut
$ for t in 2026-02-30 yesterday L5 2026-11-30T25:00Z; do ask-ledger list --since "$t" 2>&1; echo "exit $?"; done
> ask-ledger list --until 2>&1; echo "exit $?"
ask-ledger: --since 2026-02-30 is not a timestamp (2026-10-30T10:00:00Z, 2026-10-30) or an age (30m, 2h, 7d); see ask-ledger list --help
exit 2
ask-ledger: --since yesterday is not a timestamp (2026-10-30T10:00:00Z, 2026-10-30) or an age (30m, 2h, 7d); see ask-ledger list --help
exit 2
ask-ledger: --since L5 is not a timestamp (2026-10-30T10:00:00Z, 2026-10-30) or an age (30m, 2h, 7d); see ask-ledger list --help
exit 2
ask-ledger: --since 2026-11-30T25:00Z is not a timestamp (2026-10-30T10:00:00Z, 2026-10-30) or an age (30m, 2h, 7d); see ask-ledger list --help
exit 2
ask-ledger: --until needs a value; see ask-ledger list --help
exit 2
```

So is an age that reaches back further than any time: more seconds than a date can be worked out for. `report`
refuses it as `list` does.

```scrut
$ ask-ledger list --since 999999999999d 2>&1; echo "exit $?"; ask-ledger report --until 999999999999d 2>&1; echo "exit $?"
ask-ledger: --since 999999999999d is not a timestamp (2026-10-30T10:00:00Z, 2026-10-30) or an age (30m, 2h, 7d); see ask-ledger list --help
exit 2
ask-ledger: --until 999999999999d is not a timestamp (2026-10-30T10:00:00Z, 2026-10-30) or an age (30m, 2h, 7d); see ask-ledger report --help
exit 2
```

An age that a date can be worked out for is accepted, also one that reaches back before the year 0 (99999999
days) and one of ten digits (1000000000 seconds). Every question was asked after either, so `--since` keeps all 36
and `--until` none.

```scrut
$ for age in 99999999d 1000000000s; do ask-ledger list --limit 0 --since $age | wc -l | tr -d ' '; ask-ledger list --until $age 2>&1; echo "exit $?"; done
36
ask-ledger: no questions with --until 99999999d
exit 0
36
ask-ledger: no questions with --until 1000000000s
exit 0
```

## An empty answer

When no question matches, stdout stays empty, one stderr line says so with the filters that applied, and the exit
status is 0.

```scrut
$ ask-ledger list --cwd /nowhere --grep index --since 7d --limit 5 2>&1; echo "exit $?"
ask-ledger: no questions with --cwd /nowhere --grep index --since 7d
exit 0
```

## A reader that stops early

When the reader of a long listing closes the pipe, the command ends quietly with status 0. The store here is 3000
copies of one record under different ids.

```scrut
$ mkdir "$AL_TEST_TMP/big" && sed -n 8p "$FIXTURES/store/questions.jsonl" | jq -c 'range(0; 3000) as $i | .tool_use_id = "toolu_big\($i)"' > "$AL_TEST_TMP/big/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/big" ask-ledger list --limit 0 2> err.txt | head -n 1 | cut -f 1; echo "exit ${PIPESTATUS[0]}"; cat err.txt
toolu_big999#0
exit 0
```
