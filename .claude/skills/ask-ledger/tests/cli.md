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

The index lists every command, and each command answers `-h` and `--help` with its usage without reading a store.

```scrut
$ for c in list; do grep -q "^  $c " help.txt || echo "missing $c"; done; echo indexed
indexed
```

```scrut
$ for c in list; do for flag in -h --help; do ASK_LEDGER_DIR=/nonexistent ask-ledger $c $flag | head -n 1 | cut -d ' ' -f 1-3; done; done
Usage: ask-ledger list
Usage: ask-ledger list
```

An unknown command is a usage error: exit 2, nothing on stdout, and a notice that names the help.

```scrut
$ ask-ledger frobnicate 2> err.txt; echo "exit $?"; cat err.txt
exit 2
ask-ledger: unknown command "frobnicate"; see ask-ledger --help
```
