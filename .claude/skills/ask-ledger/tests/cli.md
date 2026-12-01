---
prepend: [setup.md]
---

# Dispatcher, help and the store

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

The index lists every command, and each command answers `-h` and `--help` with its usage without reading a store or the clock.

```scrut
$ for c in list; do grep -q "^  $c " help.txt || echo "missing $c"; done; echo indexed
indexed
```

```scrut
$ for c in list; do for flag in -h --help; do ASK_LEDGER_DIR=/nonexistent ASK_LEDGER_NOW=noon ask-ledger $c $flag | head -n 1 | cut -d ' ' -f 1-3; done; done
Usage: ask-ledger list
Usage: ask-ledger list
```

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
