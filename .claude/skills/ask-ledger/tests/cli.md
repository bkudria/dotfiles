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

The index lists every command, and each command answers `-h` and `--help` with its usage without reading a store
or the clock.

```scrut
$ for c in report list show annotate; do grep -q "^  $c " help.txt || echo "missing $c"; done; echo indexed
indexed
```

```scrut
$ for c in report list show annotate; do for flag in -h --help; do ASK_LEDGER_DIR=/nonexistent ASK_LEDGER_NOW=noon ask-ledger $c $flag | head -n 1 | cut -d ' ' -f 1-3; done; done
Usage: ask-ledger report
Usage: ask-ledger report
Usage: ask-ledger list
Usage: ask-ledger list
Usage: ask-ledger show
Usage: ask-ledger show
Usage: ask-ledger annotate
Usage: ask-ledger annotate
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

How a field is escaped, which a caller needs to split a line and to read a field back.

```scrut
$ ask-ledger --help | grep -A 2 '^Output is'
Output is one record per line, tab-separated, "-" for an empty field. Inside a field a tab, a
newline, a carriage return and a backslash are written \t, \n, \r and \\, and any other control
character or DEL as \u00XX. show prints JSON.
```

Which lines of the store are left out, and that the caller is told.

```scrut
$ ask-ledger --help | grep -A 2 '^A line that cannot be used'
A line that cannot be used is skipped and named on stderr: one that is not a JSON object, an
annotation whose id is not a string or whose cause annotate does not accept, an ignore line
that is not a regular expression. A blank line is skipped without a word.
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
timestamp to the second is a usage error.

```scrut
$ ASK_LEDGER_NOW=noon ask-ledger list 2>&1; echo "exit $?"; ASK_LEDGER_NOW=2026-11-30 ask-ledger list 2>&1; echo "exit $?"
ask-ledger: ASK_LEDGER_NOW=noon is not a timestamp like 2026-10-30T10:00:00Z; see ask-ledger list --help
exit 2
ask-ledger: ASK_LEDGER_NOW=2026-11-30 is not a timestamp like 2026-10-30T10:00:00Z; see ask-ledger list --help
exit 2
```

Without it the clock is the system's, which every fixture question lies more than a second behind.

```scrut
$ env -u ASK_LEDGER_NOW ask-ledger list --since 1s 2>&1; env -u ASK_LEDGER_NOW ask-ledger list --until 1s --limit 0 | wc -l | tr -d ' '
ask-ledger: no questions with --since 1s
34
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

`annotate` also needs `lockf`.

```scrut
$ mkdir "$AL_TEST_TMP/nolockf" && for tool in bash dirname readlink cat date jq; do ln -s "$(command -v $tool)" "$AL_TEST_TMP/nolockf/"; done
> PATH="$AL_TEST_TMP/nolockf" "$AL_TEST_TMP/bin/ask-ledger" annotate 'toolu_other#0' --cause other --reason 'x' 2>&1; echo "exit $?"
ask-ledger: lockf is required but is not on PATH
exit 1
```
