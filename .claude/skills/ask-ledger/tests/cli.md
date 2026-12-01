---
prepend: [setup.md]
---

# Dispatcher, help, clock and tools

## Help

`ask-ledger`, `-h` and `--help` print the index and exit 0.

```scrut
$ ask-ledger --help > help.txt; echo "exit $?"; ask-ledger > bare.txt; cmp -s help.txt bare.txt && echo same
> ask-ledger -h | cmp -s - help.txt && echo same; head -n 1 help.txt
exit 0
same
same
Usage: ask-ledger <command> [<args>] [options]
```

The index lists every command, and each command answers `-h` and `--help` with its usage and exit 0, without
reading a store or the clock.

```scrut
$ for c in report list show annotate; do grep -q "^  $c " help.txt || echo "missing $c"; done; echo indexed
indexed
```

```scrut
$ for c in report list show annotate; do for flag in -h --help; do ASK_LEDGER_DIR=/nonexistent ASK_LEDGER_NOW=noon ask-ledger $c $flag > usage.txt; echo "exit $? $(head -n 1 usage.txt | cut -d ' ' -f 1-3)"; done; done
exit 0 Usage: ask-ledger report
exit 0 Usage: ask-ledger report
exit 0 Usage: ask-ledger list
exit 0 Usage: ask-ledger list
exit 0 Usage: ask-ledger show
exit 0 Usage: ask-ledger show
exit 0 Usage: ask-ledger annotate
exit 0 Usage: ask-ledger annotate
```

```scrut
$ for c in report list show annotate; do ask-ledger $c --help | head -n 1; done
Usage: ask-ledger report [--cwd PATH] [--since T] [--until T]
Usage: ask-ledger list [--waiting] [--cwd PATH] [--grep RE] [--since T] [--until T] [--limit N]
Usage: ask-ledger show <id>...
Usage: ask-ledger annotate <id>... --cause C --reason TEXT
```

## What the help states

`--help` is the documentation, so the statements a caller depends on are pinned here.

The index gives the meaning of each exit status.

```scrut
$ ask-ledger --help | sed -n '/Exit status:/,$p'
`ask-ledger <command> --help` describes each command's fields and options. Exit status: 0
answered (an empty answer says so on stderr), 1 the store or a tool (jq, lockf) is unusable,
2 usage error.
```

`report --help` describes every key `report` prints.

```scrut
$ ask-ledger report --help > report-help.txt
> ask-ledger report | cut -f 1 | uniq | while read -r key; do grep -q "^  $key " report-help.txt && echo "$key"; done | paste -s -d ' ' -
acceptance month project projects_other gates non_gates outcome ignored waiting waiting_older reviewed
```

`list --help` describes every column of a row, in the row's order.

```scrut
$ ask-ledger list --help | sed -n '/^  id /,/^--waiting /p' | grep -o -E '^  [a-z]+ ' | tr -d ' ' | paste -s -d ' ' -
> ask-ledger list --limit 1 2> /dev/null | awk -F '\t' '{ print NF }'
id asked cwd header question outcome recommended answer cause
9
```

`list --help` describes every outcome; the fixture has a question of each of the twelve, which `report` counts.

```scrut
$ ask-ledger list --help | sed -n '/^  outcome /,/^  recommended /p' > outcomes-help.txt
> ask-ledger report | grep '^outcome' | cut -f 2 | while read -r name; do grep -q -E "^(  outcome {6}| {15})([a-z_]+, )*$name(,|  )" outcomes-help.txt && echo "$name"; done | paste -s -d ' ' -
accepted other_option partial typed mixed picked no_answer dismissed clarify timeout not_shown unanswered
```

`annotate --help` describes every cause that the `--cause` error lists.

```scrut
$ ask-ledger annotate --help > causes-help.txt
> ask-ledger annotate 'toolu_mixed#0' --cause none --reason x 2>&1 | sed -e 's/.* is not one of //' -e 's/;.*//' | tr -d ',' | tr ' ' '\n' | while read -r name; do grep -q "^ \{19\}$name  " causes-help.txt && echo "$name"; done | paste -s -d ' ' -
wrong_pick missing_option missing_context bad_question other not_divergence unknown
```

Every time is UTC, and each help that speaks of a time, a day or a month says so.

```scrut
$ for c in "" report list show annotate; do ask-ledger $c --help | grep -q UTC && echo "${c:-index} says UTC"; done
index says UTC
report says UTC
list says UTC
show says UTC
annotate says UTC
```

`report --help` says how to see the questions behind its `waiting` count.

```scrut
$ ask-ledger report --help | grep -c 'list --waiting --limit 0 prints the whole'
1
```

`annotate --help` says what a recorded review does afterwards: `show` reads it back, a later one for the same id
replaces it, and its question does not return to the queue.

```scrut
$ ask-ledger annotate --help > annotate-help.txt; for said in 'show <id> reads' 'replaces it' 'does not return'; do grep -c "$said" annotate-help.txt; done | paste -s -d ' ' -
1 1 1
```

How a field is escaped, which a caller needs to split a line and to read a field back.

```scrut
$ ask-ledger --help | grep -A 2 '^Output is'
Output is one record per line, tab-separated, "-" for an empty field. Inside a field a tab, a
newline, a carriage return and a backslash are written \t, \n, \r and \\, and any other control
character or DEL as \u00XX. show prints JSON.
```

Which lines of the store are left out, and that the caller is told.

```scrut
$ ask-ledger --help | grep -A 4 '^A line that cannot be used'
A line that cannot be used is skipped and named on stderr: one that is not a JSON object, a
question that is not a version-1 record (v is 1, tool_use_id is a string, question_index is a
number), an annotation whose id is not a string or whose cause annotate does not accept, an
ignore line that is not a regular expression. A blank line is skipped without a word, and so is
a comment in the ignore file.
```

A `--cwd` that names the wrong directory answers with nothing instead of an error, so both commands that take it
say how the path is read.

```scrut
$ for c in report list; do ask-ledger $c --help | grep -A 2 -e '^  --cwd PATH'; done
  --cwd PATH   questions asked in PATH or beneath it. A relative PATH starts at the current
               directory; . and .. are resolved in the text alone, so PATH need not exist and
               symbolic links are not followed
  --cwd PATH   questions asked in PATH or beneath it. A relative PATH starts at the current
               directory; . and .. are resolved in the text alone, so PATH need not exist and
               symbolic links are not followed
```

## Usage errors

An unknown command is a usage error: exit 2, nothing on stdout, and a notice that names the help.

```scrut
$ ask-ledger frobnicate 2> err.txt; echo "exit $?"; cat err.txt
exit 2
ask-ledger: unknown command "frobnicate"; see ask-ledger --help
```

An unknown option, or an operand a command does not take, is a usage error too, and the notice names that
command's help.

```scrut
$ ask-ledger list --bogus 2> err.txt; echo "exit $?"; cat err.txt; ask-ledger list extra 2> err.txt; echo "exit $?"; cat err.txt
exit 2
ask-ledger: unknown option --bogus; see ask-ledger list --help
exit 2
ask-ledger: list takes no operand; see ask-ledger list --help
```

```scrut
$ ask-ledger report --limit 5 2>&1; echo "exit $?"; ask-ledger report extra 2>&1; echo "exit $?"
ask-ledger: unknown option --limit; see ask-ledger report --help
exit 2
ask-ledger: report takes no operand; see ask-ledger report --help
exit 2
```

```scrut
$ ask-ledger show 'toolu_other#0' --full 2>&1; echo "exit $?"
ask-ledger: unknown option --full; see ask-ledger show --help
exit 2
```

## The clock

`ASK_LEDGER_NOW` stands in for the current time (`list.md` shows ages counted back from it). A value that is not a
timestamp to the second is a usage error, and the notice names the index help, which describes the variable.

```scrut
$ ASK_LEDGER_NOW=noon ask-ledger list 2>&1; echo "exit $?"; ASK_LEDGER_NOW=2026-11-30 ask-ledger report 2>&1; echo "exit $?"
> ask-ledger --help | grep -c 'ASK_LEDGER_NOW'
ask-ledger: ASK_LEDGER_NOW=noon is not a timestamp like 2026-10-30T10:00:00Z; see ask-ledger --help
exit 2
ask-ledger: ASK_LEDGER_NOW=2026-11-30 is not a timestamp like 2026-10-30T10:00:00Z; see ask-ledger --help
exit 2
1
```

Without it the clock is the system's. Here one question is asked as the case runs and another two hours earlier:
only the first lies between an hour ago and now.

```scrut
$ mkdir "$AL_TEST_TMP/today" && sed -n '8p;9p' "$FIXTURES/store/questions.jsonl" | jq -c '.asked_at = (now - (if .tool_use_id == "toolu_other" then 7200 else 0 end) | floor | todate)' > "$AL_TEST_TMP/today/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/today" env -u ASK_LEDGER_NOW ask-ledger list --since 1h --until 0s | cut -f 1
toolu_accepted#0
```

## Tools

Without `jq` on `PATH` no command can read the store: exit 1. Help still prints.

```scrut
$ mkdir "$AL_TEST_TMP/nojq" && for tool in bash dirname readlink cat date lockf; do ln -s "$(command -v $tool)" "$AL_TEST_TMP/nojq/"; done
> for c in report list "show toolu_other#0" "annotate toolu_other#0 --cause other --reason x"; do PATH="$AL_TEST_TMP/nojq" "$AL_TEST_TMP/bin/ask-ledger" $c 2>&1; echo "exit $?"; done
> PATH="$AL_TEST_TMP/nojq" "$AL_TEST_TMP/bin/ask-ledger" list --help | head -n 1 | cut -d ' ' -f 1-3
ask-ledger: jq is required but is not on PATH
exit 1
ask-ledger: jq is required but is not on PATH
exit 1
ask-ledger: jq is required but is not on PATH
exit 1
ask-ledger: jq is required but is not on PATH
exit 1
Usage: ask-ledger list
```

When jq fails for a reason of its own, the tool is unusable: exit 1 after jq's message, never a usage error. Each
stand-in for jq below ends with a status jq has for such a failure: 2 for a bad invocation or a file it cannot
open, 5 for an error while its program runs. The commands reach it while reading the clock, a time, a pattern
and, twice, the store.

```scrut
$ for status in 2 5; do
>   mkdir "$AL_TEST_TMP/jq$status" && printf '%s\n' '#!/bin/sh' 'echo "jq: error: cannot go on" >&2' "exit $status" > "$AL_TEST_TMP/jq$status/jq" && chmod +x "$AL_TEST_TMP/jq$status/jq"
>   PATH="$AL_TEST_TMP/jq$status:$PATH" ask-ledger report 2>&1; echo "exit $?"
>   for c in "list --since 1d" "list --grep x" "show toolu_other#0" "annotate toolu_other#0 --cause other --reason x"; do PATH="$AL_TEST_TMP/jq$status:$PATH" env -u ASK_LEDGER_NOW ask-ledger $c 2>&1 | rel; echo "exit ${PIPESTATUS[0]}"; done
> done
jq: error: cannot go on
ask-ledger: jq failed (exit 2)
exit 1
jq: error: cannot go on
ask-ledger: jq failed (exit 2)
exit 1
jq: error: cannot go on
ask-ledger: jq failed (exit 2)
exit 1
jq: error: cannot go on
ask-ledger: jq failed (exit 2) on the store in <tmp>/store
exit 1
jq: error: cannot go on
ask-ledger: jq failed (exit 2) on the store in <tmp>/store
exit 1
jq: error: cannot go on
ask-ledger: jq failed (exit 5)
exit 1
jq: error: cannot go on
ask-ledger: jq failed (exit 5)
exit 1
jq: error: cannot go on
ask-ledger: jq failed (exit 5)
exit 1
jq: error: cannot go on
ask-ledger: jq failed (exit 5) on the store in <tmp>/store
exit 1
jq: error: cannot go on
ask-ledger: jq failed (exit 5) on the store in <tmp>/store
exit 1
```

`annotate` also needs `lockf`.

```scrut
$ mkdir "$AL_TEST_TMP/nolockf" && for tool in bash dirname readlink cat date jq; do ln -s "$(command -v $tool)" "$AL_TEST_TMP/nolockf/"; done
> PATH="$AL_TEST_TMP/nolockf" "$AL_TEST_TMP/bin/ask-ledger" annotate 'toolu_other#0' --cause other --reason 'x' 2>&1; echo "exit $?"
ask-ledger: lockf is required but is not on PATH
exit 1
```
