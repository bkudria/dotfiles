---
prepend: [setup.md]
append: [teardown.md]
---

# One-off commands

`run-interactive.sh CMD` splits a pane off the caller's window, runs CMD in it, prints CMD's stdout, exits with CMD's exit code and closes the pane.

## The user's keys reach the pane and the selection reaches the caller

scrut's terminal is the attached tmux client; the gum pane splits off inside it.

```scrut {mode: interactive, timeout: 20s}
$ "$TESTDIR/attached.sh" select run-interactive.sh gum choose apple banana cherry
@ cherry
^ DOWN ENTER
```

The caller receives the selection and exit 0. The pane closed with the command, no pointer file was left behind, and the session ended with it.

```scrut
$ result select; leaked select; tmx has-session -t select 2>/dev/null || echo "session gone"
code=0 out=[banana]
no new pointer files
session gone
```

## Cancelling with Esc returns gum's own exit code

Raw gum first, so the expectation follows the installed gum rather than a pinned number.

```scrut {mode: interactive, timeout: 20s}
$ "$TESTDIR/attached.sh" raw gum choose apple banana cherry
@ cherry
^ ESC
```

```scrut {mode: interactive, timeout: 20s}
$ "$TESTDIR/attached.sh" cancel run-interactive.sh gum choose apple banana cherry
@ cherry
^ ESC
```

```scrut
$ raw=$(cat "$TMPDIR/raw.code"); echo "raw=$raw"; [ "$raw" != 0 ] && echo "raw is non-zero"; [ "$(cat "$TMPDIR/cancel.code")" = "$raw" ] && echo "wrapped matches raw"; echo "out=[$(cat "$TMPDIR/cancel.out")]"
raw=\d+ (regex)
raw is non-zero
wrapped matches raw
out=[]
```

## Stdout and the exit code pass through unchanged

A stub gum that prints two words and exits 7 stands in for the TUI; the caller sees both.

```scrut
$ STUB_OUTPUT='two words' STUB_EXIT=7 one_off plumb 100 30 gum confirm 'Really?'
```

```scrut {wait: {timeout: 10s, path: plumb.code}}
$ result plumb; cat "$TMPDIR/plumb.args"; leaked plumb
code=7 out=[two words]
confirm Really?
no new pointer files
```
