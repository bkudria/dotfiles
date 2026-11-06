---
prepend: [setup.md]
append: [teardown.md]
---

# wait

`wait` returns when the first of these happens, checked in this order on every poll: a channel the program signalled, the program exiting, or a screen that stopped changing. Every call runs under `within 20`, so a hang shows up as exit 142 instead of stalling the suite.

## Bare tmux from the test shell reaches no server

```scrut {fail_fast: true}
$ tmux display-message -p reached-a-server 2>/dev/null; echo "exit=$?"
exit=1
```

## Helpers

`run NAME CMD...` starts a session quietly. `elapsed CMD...` runs CMD and prints its exit status and how long it took in milliseconds; `ms_between LO HI` replaces a time in that range with `LO-HI`, so a case can state a bound.

```scrut
$ run() { local name=$1; shift; within 10 $DRIVE start --name "$name" -- "$@" >/dev/null 2>&1; }
> ms() { perl -MTime::HiRes=time -e 'printf "%d\n", time * 1000'; }
> elapsed() { local t0 rc; t0=$(ms); "$@"; rc=$?; echo "exit=$rc ms=$(( $(ms) - t0 ))"; }
> ms_between() { LO=$1 HI=$2 perl -pe 's/ms=(\d+)/"ms=" . ($1 >= $ENV{LO} && $1 < $ENV{HI} ? "$ENV{LO}-$ENV{HI}" : $1)/e'; }
```

## A quiet screen is stable

```scrut
$ run q sh -c 'echo ready; sleep 30' && within 20 $DRIVE wait q --stable 300
stable
```

## Without channels, stability takes 500 ms of quiet by default

```scrut
$ elapsed within 20 $DRIVE wait q | ms_between 500 1500
stable
exit=0 ms=500-1500
```

## A screen that keeps changing times out with 124 and prints nothing

```scrut
$ run busy sh -c 'i=0; while :; do i=$((i + 1)); echo "tick $i"; sleep 0.05; done' && elapsed within 20 $DRIVE wait busy --timeout 1 | ms_between 1000 1600
exit=124 ms=1000-1600
```

## A fractional timeout is honoured

```scrut
$ elapsed within 20 $DRIVE wait busy --timeout 0.3 | ms_between 300 900
exit=124 ms=300-900
```

## A program that exits makes wait exit 3 and print its status

```scrut
$ run ex sh -c 'sleep 0.3; exit 7' && within 20 $DRIVE wait ex --timeout 5
7
[3]
```

## A program killed by a signal prints the signal's name

```scrut
$ run sig sh -c 'sleep 0.3; kill -KILL $$' && within 20 $DRIVE wait sig --timeout 5
signal:kill
[3]
```

## A program that already exited is reported at once

```scrut
$ within 20 $DRIVE wait ex --timeout 5
7
[3]
```

## start gives the program a channels directory

A program signals channel C by appending a line to `$DRIVE_CHANNELS/C`.

```scrut
$ run envc sh -c 'echo "[$DRIVE_CHANNELS]"; sleep 30' && until_screen envc '^\[' && drv capture-pane -p -t =envc: | grep '^\[' | sed "s|$STATE_ROOT|STATE_ROOT|"; ls -d "$STATE_ROOT/envc/channels"
[STATE_ROOT/envc/channels]
*/envc/channels (glob)
```

## A signalled channel is printed

```scrut
$ run c sh -c 'sleep 0.3; echo >> "$DRIVE_CHANNELS/done"; sleep 30' && within 20 $DRIVE wait c --channel done --channel err --timeout 5
done
```

```scrut
$ run e sh -c 'sleep 0.3; echo >> "$DRIVE_CHANNELS/err"; sleep 30' && within 20 $DRIVE wait e --channel done --channel err --timeout 5
err
```

## A signal sent before wait is not lost

```scrut
$ run early sh -c 'echo >> "$DRIVE_CHANNELS/done"; echo signalled; sleep 30' && until_screen early signalled && elapsed within 20 $DRIVE wait early --channel done --timeout 5 | ms_between 0 500
done
exit=0 ms=0-500
```

## Two signals before wait still count

A tmux `wait-for` latch is toggled off by a second signal; counted signals are not.

```scrut
$ run two sh -c 'echo >> "$DRIVE_CHANNELS/done"; echo >> "$DRIVE_CHANNELS/done"; echo signalled; sleep 30' && until_screen two signalled && within 20 $DRIVE wait two --channel done --timeout 5
done
```

## Signals already seen are absorbed when wait returns

Every signal sent before wait returned answers the same input, so the next wait does not return on the second of a pair.

```scrut
$ within 20 $DRIVE wait two --channel done --timeout 0.5; echo "exit=$?"
exit=124
```

A signal that lands after wait returned is absorbed by the next `type`.

```scrut
$ run dup sh -c 'while read -r line; do echo >> "$DRIVE_CHANNELS/done"; sleep 0.3; echo >> "$DRIVE_CHANNELS/done"; done' && within 10 $DRIVE type dup $'go\n' && within 20 $DRIVE wait dup --channel done --timeout 5 && sleep 0.6 && within 10 $DRIVE type dup x && within 20 $DRIVE wait dup --channel done --timeout 0.5; echo "exit=$?"
done
exit=124
```

## A wait uses up signals only on the channels it waited for

A program that signals `progress` and then `done` before anyone waits keeps `done` for the wait that asks for it.

```scrut
$ run only sh -c 'echo >> "$DRIVE_CHANNELS/b"; echo >> "$DRIVE_CHANNELS/a"; echo signalled; sleep 30' && until_screen only signalled && within 20 $DRIVE wait only --channel a --timeout 5 && within 20 $DRIVE wait only --channel b --timeout 1
a
b
```

Returning on one of several channels uses up all of them.

```scrut
$ echo >> "$STATE_ROOT/only/channels/a" && echo >> "$STATE_ROOT/only/channels/b" && within 20 $DRIVE wait only --channel a --channel b --timeout 5 && within 20 $DRIVE wait only --channel b --timeout 0.3; echo "exit=$?"
a
exit=124
```

A wait that ends stable or timed out uses up nothing.

```scrut
$ echo >> "$STATE_ROOT/only/channels/c" && within 20 $DRIVE wait only --stable 200 --timeout 5 && { within 20 $DRIVE wait only --channel x --timeout 0.3; echo "exit=$?"; } && within 20 $DRIVE wait only --channel c --timeout 1
stable
exit=124
c
```

## With channels, a quiet screen is not enough unless --stable is given

```scrut
$ within 20 $DRIVE wait q --channel done --timeout 1; echo "exit=$?"
exit=124
```

```scrut
$ within 20 $DRIVE wait q --channel done --stable 300 --timeout 5
stable
```

## A channel signalled just before the program exits wins over the exit

Signalling is often the last thing a program does, so the exit and the signal land in the same poll. Repeated, since the two race.

```scrut
$ for i in 1 2 3 4 5; do
>   run "x$i" sh -c 'sleep 0.2; echo >> "$DRIVE_CHANNELS/done"; exit 0' && within 20 $DRIVE wait "x$i" --channel done --timeout 5
> done
done
done
done
done
done
```

The same when the program signalled and exited before wait started.

```scrut
$ for i in 1 2 3 4 5; do
>   run "y$i" sh -c 'echo >> "$DRIVE_CHANNELS/done"; exit 0' && until_dead "y$i" >/dev/null && within 20 $DRIVE wait "y$i" --channel done --timeout 5
> done
done
done
done
done
done
```

## An interrupted wait leaves nothing behind

```scrut
$ run t sleep 30 && { within 20 $DRIVE wait t --channel never --timeout 10 >/dev/null 2>&1 & pid=$!; }
> sleep 0.3; kill -TERM "$pid"; wait "$pid"; echo "exit=$?"; new_wait_for
> echo >> "$STATE_ROOT/t/channels/never" && within 20 $DRIVE wait t --channel never --timeout 5
exit=143
never
```

## type and key first absorb signals sent before them

A signal sent before the input answers an earlier input, so it must not end the next wait.

```scrut
$ run d cat && echo >> "$STATE_ROOT/d/channels/done" && within 10 $DRIVE type d x && within 20 $DRIVE wait d --channel done --timeout 0.5; echo "exit=$?"
exit=124
```

```scrut
$ echo >> "$STATE_ROOT/d/channels/done" && within 10 $DRIVE key d Enter && within 20 $DRIVE wait d --channel done --timeout 0.5; echo "exit=$?"
exit=124
```

## Sending during a wait leaves that wait running

```scrut
$ { within 20 $DRIVE wait d --channel done --timeout 5 > during.txt 2>&1; echo "exit=$?" >> during.txt; } &
> sleep 0.3; within 10 $DRIVE type d w && sleep 0.3 && echo "still waiting: [$(cat during.txt)]" && echo >> "$STATE_ROOT/d/channels/done"; wait; cat during.txt
still waiting: []
done
exit=0
```

## Channel names cannot collide across sessions

Session `a`'s channel `b-c` and session `a-b`'s channel `c` are different channels.

```scrut
$ run a sleep 30 && run a-b sh -c 'echo >> "$DRIVE_CHANNELS/c"; echo signalled; sleep 30' && until_screen a-b signalled && within 20 $DRIVE wait a --channel b-c --timeout 0.5; echo "exit=$?"
exit=124
```

## A new session with a stopped session's name starts clean

```scrut
$ run r cat && echo >> "$STATE_ROOT/r/channels/done" && within 10 $DRIVE stop r && run r cat && within 20 $DRIVE wait r --channel done --timeout 0.5; echo "exit=$?"
exit=124
```

## A session stopped during wait ends it with an error

```scrut
$ run v sleep 30 && { (sleep 0.3; $DRIVE stop v) & } && within 20 $DRIVE wait v --channel done --timeout 5 2>&1; echo "exit=$?"; wait
drive: no session 'v'
exit=1
```

## Usage errors

```scrut
$ for args in 'wait' 'wait q --stable abc' 'wait q --stable 0' 'wait q --timeout -1' 'wait q --timeout x' 'wait q --channel' 'wait q --channel a:b' 'wait q --channel ../c' 'wait q --channel -c' 'wait q --bogus' 'wait q r' 'wait ../x'; do
>   within 20 $DRIVE $args 2>&1 | head -n 1; echo "exit=${PIPESTATUS[0]}"
> done
drive: wait: missing session name
exit=2
drive: wait: --stable must be a whole number of milliseconds above 0, got 'abc'
exit=2
drive: wait: --stable must be a whole number of milliseconds above 0, got '0'
exit=2
drive: wait: --timeout must be a number of seconds, got '-1'
exit=2
drive: wait: --timeout must be a number of seconds, got 'x'
exit=2
drive: wait: --channel needs a value
exit=2
drive: wait: invalid channel name 'a:b'
exit=2
drive: wait: invalid channel name '../c'
exit=2
drive: wait: invalid channel name '-c'
exit=2
drive: wait: unknown option '--bogus'
exit=2
drive: wait: too many arguments
exit=2
drive: invalid session name '../x'
exit=2
```

```scrut
$ within 20 $DRIVE wait nosuch 2>&1
drive: no session 'nosuch'
[1]
```

## Nothing is left behind

```scrut
$ for n in $(drv ls -F '#S'); do within 10 $DRIVE stop "$n"; done; leftovers
clean
```
