---
prepend: [setup.md]
append: [teardown.md]
---

# Help and usage errors

`drive` checks its arguments before it talks to tmux, so none of these cases starts a server.

## Bare tmux from the test shell reaches no server

The shared setup points `TMUX_TMPDIR` at the document's own temp directory, where no server runs. If a server answers here, nothing below is safe to run.

```scrut {fail_fast: true}
$ tmux display-message -p reached-a-server 2>/dev/null; echo "exit=$?"
exit=1
```

## --help lists every verb and the exit status

```scrut
$ $DRIVE --help | grep -E '^(Usage|  drive [a-z]+ |Exit status)'
Usage: drive <verb> [options] ...
  drive start [--name N] [--size WxH] [--cwd DIR] [--] CMD [ARG...]
  drive type NAME TEXT
  drive key NAME KEY...
  drive screen NAME [--all|--history]
  drive wait NAME [--channel C]... [--stable MS] [--timeout S]
  drive stop NAME
Exit status:
```

## The exit status section lists every code

```scrut
$ $DRIVE --help | sed -n '/^Exit status:/,$p'
Exit status:
  0    success; for wait, a channel was signalled or the screen was stable
  1    runtime error: no such session, name taken, tmux failed
  2    usage error
  3    wait: the program exited; its status, or signal:NAME, is printed
  124  wait: timed out
```

## -h is the same as --help

```scrut
$ diff <($DRIVE -h) <($DRIVE --help) && echo same
same
```

## A bare drive prints the help on stderr and exits 2

Nothing goes to stdout, so a caller capturing a session name gets nothing.

```scrut
$ out=$($DRIVE 2>err.txt); echo "exit=$? stdout=[$out]"; diff err.txt <($DRIVE --help) && echo "help on stderr"
exit=2 stdout=[]
help on stderr
```

## Each verb's --help prints only its own section

```scrut
$ for verb in start type key screen wait stop; do $DRIVE $verb --help | head -n 1; done
  drive start [--name N] [--size WxH] [--cwd DIR] [--] CMD [ARG...]
  drive type NAME TEXT
  drive key NAME KEY...
  drive screen NAME [--all|--history]
  drive wait NAME [--channel C]... [--stable MS] [--timeout S]
  drive stop NAME
```

```scrut
$ $DRIVE type --help | grep -c '^  drive '
1
```

## An unknown verb is a usage error

```scrut
$ $DRIVE bogus 2>&1
drive: unknown verb 'bogus'
Try 'drive --help'.
[2]
```

## An unknown option is a usage error

```scrut
$ $DRIVE start --bogus -- true 2>&1
drive: start: unknown option '--bogus'
Try 'drive --help'.
[2]
```

## Missing operands are usage errors

```scrut
$ for args in 'start' 'start --name x' 'type' 'type x' 'key x' 'stop'; do
>   $DRIVE $args 2>&1 | head -n 1; echo "exit=${PIPESTATUS[0]}"
> done
drive: start: missing command
exit=2
drive: start: missing command
exit=2
drive: type: missing session name
exit=2
drive: type: missing text
exit=2
drive: key: missing key
exit=2
drive: stop: missing session name
exit=2
```

## Extra operands are usage errors

```scrut
$ $DRIVE type x hello world 2>&1; $DRIVE stop x y 2>&1
drive: type: too many arguments
Try 'drive --help'.
drive: stop: too many arguments
Try 'drive --help'.
[2]
```

## An option missing its value is a usage error

```scrut
$ $DRIVE start --name 2>&1
drive: start: --name needs a value
Try 'drive --help'.
[2]
```

## The help warns where driving goes wrong silently

Each trap below fails without an error: the agent reads a plausible screen or a clean exit and moves on. The help is the only documentation an agent loads, so each warning is pinned here.

Stable measures output, not the program's state.

```scrut
$ $DRIVE wait --help | grep -A1 'output, not state'
    Stable measures output, not state: a long silent computation reads as stable, and
    so does a slow program right after type or key, before it has reacted.
```

Typed input is never confirmed by reading it back, because placeholder text looks the same.

```scrut
$ $DRIVE screen --help | grep -A2 'Never read typed'
    Never read typed text back from the screen to confirm it arrived: a prompt's
    placeholder or suggested completion (ghost text) looks the same. Read the program's
    response instead.
```

A misspelt key name is typed as text, not rejected.

```scrut
$ $DRIVE key --help | grep -A1 'unknown name'
    Home End PageUp PageDown F1..F12 C-c C-d M-x. tmux sends an unknown name as literal
    text instead of rejecting it; use type for text.
```

A delta screen misses rows redrawn above where it starts.

```scrut
$ $DRIVE screen --help | grep -A1 'rewritten in place'
    Rows rewritten in place above that point (spinners, redrawn dialogs) are missed:
    use --all. On the alternate screen (full-screen programs), after the scrollback is
```

A line over the terminal's line limit never reaches a program that reads whole lines, though type succeeds.

```scrut
$ $DRIVE type --help | grep -A2 'line limit'
    A program that reads whole lines gets at most the terminal's line limit per line
    (1024 bytes on macOS): a longer line loses its Enter, and the read never finishes.
    Send longer text some other way, such as through a file.
```

The program inherits the caller's environment, secrets included, unless the caller scrubs it.

```scrut
$ $DRIVE start --help | grep -A4 "caller's exported variables"
    CMD gets the caller's exported variables (not exported shell functions) plus
    DRIVE_SESSION=<name> and DRIVE_CHANNELS=<dir> (see wait); TERM, TMUX and
    TMUX_PANE are tmux's own.
    To set or hide a variable, run CMD through env, so the call still begins with drive:
    drive start -- env -u VAR NAME=VALUE CMD ...
```

A program signals a channel by appending a line to a file, and a signal answers only one input.

```scrut
$ $DRIVE wait --help | grep -A4 '^      a channel '
      a channel   the program ran: echo >> "$DRIVE_CHANNELS/C"
                  prints C, exit 0. Signals sent before wait started count.
                  Returning on a channel uses up every signal sent so far on the
                  channels this wait was given, and on no other channel.
      an exit     the program ended: prints its status or signal:NAME, exit 3
```

```scrut
$ $DRIVE wait --help | grep -A2 'uses up nothing'
    A return on an exit, stable or timeout uses up nothing. type and key first use up
    every signal already sent on every channel, so the next wait sees only answers to
    the new input.
```

```scrut
$ $DRIVE wait --help | grep -A1 -- '--channel C '
    --channel C  letters, digits, '_' and '-', up to 64, not starting with '-'.
                 Repeat to wait on several.
```

## The help says when the state root is refused

```scrut
$ $DRIVE --help | grep -A3 '^State:'
State: ${TMUX_TMPDIR:-/tmp}/drive-$UID/SERVER/NAME/, removed by stop, or by the next start
on that server once the session is gone. drive refuses a state directory that is a symlink,
is not the caller's, or has a mode other than 700, since another user could have planted it
there.
```

## No server was started

```scrut
$ leftovers
clean
```
