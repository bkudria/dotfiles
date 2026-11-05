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

## A signalled channel is printed

A program signals with `tmux wait-for -S "$DRIVE_SESSION-<channel>"`; inside the pane, bare `tmux` reaches drive's server.

```scrut
$ run c sh -c 'sleep 0.3; tmux wait-for -S "$DRIVE_SESSION-done"; sleep 30' && within 20 $DRIVE wait c --channel done --channel err --timeout 5
done
```

```scrut
$ run e sh -c 'sleep 0.3; tmux wait-for -S "$DRIVE_SESSION-err"; sleep 30' && within 20 $DRIVE wait e --channel done --channel err --timeout 5
err
```

## A signal sent before wait is not lost

tmux latches a signal nobody is waiting for, so the next wait on that channel returns at once.

```scrut
$ run early sh -c 'tmux wait-for -S "$DRIVE_SESSION-done"; echo signalled; sleep 30' && until_screen early signalled && elapsed within 20 $DRIVE wait early --channel done --timeout 5 | ms_between 0 500
done
exit=0 ms=0-500
```

## wait records the channels it used

```scrut
$ cat "$STATE_ROOT/c/channels"
done
err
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

## A timed-out wait leaves no waiter behind to swallow the next signal

A waiter killed while still registered stays on the server and takes the next signal on its channel. wait releases its own waiters by signalling them instead.

```scrut
$ run g sh -c 'tmux wait-for "$DRIVE_SESSION-go"; tmux wait-for -S "$DRIVE_SESSION-done"; sleep 30' && within 20 $DRIVE wait g --channel done --timeout 0.5; echo "exit=$?"
exit=124
```

```scrut
$ drv wait-for -S g-go && within 20 $DRIVE wait g --channel done --timeout 5
done
```

## A channel signalled just before the program exits wins over the exit

Signalling is often the last thing a program does, so the exit and the signal land in the same poll. Repeated, since the two race.

```scrut
$ for i in 1 2 3 4 5; do
>   run "x$i" sh -c 'sleep 0.2; tmux wait-for -S "$DRIVE_SESSION-done"; exit 0' && within 20 $DRIVE wait "x$i" --channel done --timeout 5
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
>   run "y$i" sh -c 'tmux wait-for -S "$DRIVE_SESSION-done"; exit 0' && until_dead "y$i" >/dev/null && within 20 $DRIVE wait "y$i" --channel done --timeout 5
> done
done
done
done
done
done
```

A signal that lands just after the exit still counts: here a child of the program sends it 50 ms after the program itself has gone.

```scrut
$ for i in 1 2 3 4 5; do
>   run "z$i" sh -c 'trap "" HUP; (sleep 0.05; tmux wait-for -S "$DRIVE_SESSION-done") & exit 0' && sleep 0.03 && within 20 $DRIVE wait "z$i" --channel done --timeout 5
> done
done
done
done
done
done
```

## An interrupted wait releases its waiters

A signal to wait's whole process group, as from Ctrl-C in a terminal or a job control timeout, must neither kill the waiters while they are registered nor leave them running. A waiter killed by a signal can exit before wait sees it go and still stay registered, so the waiters run in a process group of their own.

```scrut
$ run t sleep 30 && { perl -e 'setpgrp(0, 0); exec @ARGV' $DRIVE wait t --channel never --timeout 10 >/dev/null 2>&1 & pid=$!; }
> for _ in $(seq 50); do new_wait_for | grep -q t-never && break; sleep 0.1; done; sleep 0.2
> waiter=$(new_wait_for | awk '/t-never/ { print $1 }')
> [ "$(ps -o pgid= -p "$waiter" | tr -d ' ')" != "$pid" ] && echo "waiter outside wait's process group"
> kill -TERM -- "-$pid"; wait "$pid"; echo "exit=$?"; new_wait_for; no_ghost t-never
waiter outside wait's process group
exit=143
no ghosts
```

## type and key first drain signals left over from before them

A signal that lands after wait gave up, or while wait was releasing its waiters, stays latched and would end the next wait at once, though it answers an earlier input. Here the leftover latch is made directly.

```scrut
$ run d cat && within 20 $DRIVE wait d --channel done --timeout 0.2; drv wait-for -S d-done && within 10 $DRIVE type d x && within 20 $DRIVE wait d --channel done --timeout 1; echo "exit=$?"
exit=124
```

```scrut
$ drv wait-for -S d-done && within 10 $DRIVE key d Enter && within 20 $DRIVE wait d --channel done --timeout 1; echo "exit=$?"
exit=124
```

## Draining a channel with nothing latched leaves it working

```scrut
$ elapsed within 10 $DRIVE type d y | ms_between 0 500; no_ghost d-done
exit=0 ms=0-500
no ghosts
```

## Sending during a wait leaves that wait's channels alone

A wait in progress holds a waiter on each of its channels, so nothing can be latched there, and releasing that waiter would end the wait with a signal the program never sent.

```scrut
$ { within 20 $DRIVE wait d --channel done --timeout 5 > during.txt 2>&1; echo "exit=$?" >> during.txt; } &
> for _ in $(seq 50); do new_wait_for | grep -q d-done && break; sleep 0.1; done
> within 10 $DRIVE type d w && sleep 0.3 && echo "still waiting: [$(cat during.txt)]" && drv wait-for -S d-done; wait; cat during.txt
still waiting: []
done
exit=0
```

## An empty channels file drains nothing

```scrut
$ : > "$STATE_ROOT/d/channels" && within 10 $DRIVE type d z && echo sent
sent
```

## stop drains the session's channels, so a new session with the same name starts clean

Latches live on the server, which outlives the session while another one runs.

```scrut
$ run keep sleep 30 && run r cat && within 20 $DRIVE wait r --channel done --timeout 0.2; drv wait-for -S r-done && within 10 $DRIVE stop r && run r cat && within 20 $DRIVE wait r --channel done --timeout 1; echo "exit=$?"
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
$ for args in 'wait' 'wait q --stable abc' 'wait q --stable 0' 'wait q --timeout -1' 'wait q --timeout x' 'wait q --channel' 'wait q --channel a:b' 'wait q --bogus' 'wait q r' 'wait ../x'; do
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

## No waiter or latch is left on any channel used

```scrut
$ no_ghost c-done c-err e-done e-err early-done q-done g-done x1-done y1-done z1-done
no ghosts
```

## Nothing is left behind

```scrut
$ for n in $(drv ls -F '#S'); do within 10 $DRIVE stop "$n"; done; leftovers
clean
```
