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

## No server was started

```scrut
$ leftovers
clean
```
