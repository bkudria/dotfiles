---
prepend: [setup.md]
append: [teardown.md]
---

# start and stop

`start` launches a program in a new detached session on the private `drive` server and prints the session name; `stop` ends it. Cases inspect the result with tmux itself (`drv`), so they do not depend on the other verbs.

## Bare tmux from the test shell reaches no server

```scrut {fail_fast: true}
$ tmux display-message -p reached-a-server 2>/dev/null; echo "exit=$?"
exit=1
```

## start prints a generated name for a live session

```scrut
$ n=$(within 10 $DRIVE start -- sh -c 'echo hi; sleep 30' 2>/dev/null); echo "$n"; drv has-session -t "=$n" && echo alive
drive-*-*-* (glob)
alive
```

## The server lives under the caller's TMUX_TMPDIR

Tests rely on this for isolation: a server anywhere else could be the user's.

```scrut
$ drv display -p -t "=$n:" '#{socket_path}' | sed "s|^$TMPDIR|TMPDIR|; s|^/private$TMPDIR|TMPDIR|"
TMPDIR/tmux-*/drive (glob)
```

## stderr tells a person how to watch

```scrut
$ within 10 $DRIVE start --name watched -- sleep 30 2>&1 >/dev/null
watch: tmux -L drive attach -t watched
```

## --name names the session

```scrut
$ within 10 $DRIVE start --name s1 -- sh -c 'echo first-s1; sleep 30' 2>/dev/null && until_screen s1 first-s1
s1
```

## A taken name fails and leaves the first session and its state alone

```scrut
$ within 10 $DRIVE start --name s1 -- sh -c 'echo second; sleep 30' 2>&1; echo "exit=$?"
> drv has-session -t =s1 && echo "s1 alive"; grep -c first-s1 "$STATE_ROOT/s1/output.log"
drive: session 's1' already exists and may be another caller's; start yours under another name
exit=1
s1 alive
1
```

## Starts racing for one name: one wins, and its state survives

```scrut
$ for i in 1 2 3 4 5 6; do
>   for j in 1 2 3 4; do { within 10 $DRIVE start --name race -- sh -c 'echo up; sleep 30' >/dev/null 2>&1; echo $? > "race.$j"; } & done; wait
>   until_screen race '^up' >/dev/null; for _ in $(seq 20); do [ -e "$STATE_ROOT/race/output.log" ] && break; sleep 0.1; done
>   echo "wins=$(grep -lx 0 race.* | wc -l | tr -d ' ') state: $(ls "$STATE_ROOT/race" | tr '\n' ' ')"
>   within 10 $DRIVE stop race; rm -f race.*
> done
wins=1 state: anchor channels consumed output.log run 
wins=1 state: anchor channels consumed output.log run 
wins=1 state: anchor channels consumed output.log run 
wins=1 state: anchor channels consumed output.log run 
wins=1 state: anchor channels consumed output.log run 
wins=1 state: anchor channels consumed output.log run 
```

## The state directory is private

```scrut
$ mode_of "$STATE_ROOT/s1"
700
```

## --size sets the terminal size

```scrut
$ within 10 $DRIVE start --name sized --size 100x30 -- sleep 30 2>/dev/null >/dev/null; drv display -p -t =sized: '#{window_width}x#{window_height}'
100x30
```

## The default size is 120x40

```scrut
$ drv display -p -t =s1: '#{window_width}x#{window_height}'
120x40
```

## A malformed --size is a usage error

```scrut
$ within 10 $DRIVE start --size 10 -- true 2>&1
drive: start: --size must be WIDTHxHEIGHT, got '10'
Try 'drive --help'.
[2]
```

## --cwd sets the working directory, even with a ';' in it

A `;` at the end of a tmux argument is a command separator, so a path like this must never reach the tmux command line.

```scrut
$ mkdir -p 'odd dir;' && within 10 $DRIVE start --name cwd --cwd 'odd dir;' -- sh -c 'pwd; sleep 30' 2>/dev/null >/dev/null && until_screen cwd 'odd dir;$' && echo found
found
```

## A missing --cwd directory is a usage error

```scrut
$ within 10 $DRIVE start --cwd no-such-dir -- true 2>&1
drive: start: --cwd 'no-such-dir' is not a directory
Try 'drive --help'.
[2]
```

## A command word ending in ';' reaches the program intact

```scrut
$ within 10 $DRIVE start --name semi -- sh -c 'echo "<$1>"; sleep 30' sh 'semi;' 2>/dev/null >/dev/null && until_screen semi '<semi;>' && echo found
found
```

## The program sees DRIVE_SESSION

```scrut
$ within 10 $DRIVE start --name envtest -- sh -c 'echo "[$DRIVE_SESSION]"; sleep 30' 2>/dev/null >/dev/null && until_screen envtest '\[envtest\]' && echo found
found
```

## The program gets the caller's environment as of this start

tmux gives every pane the environment of whichever client launched the server, so these starts run on a server of their own that a caller with `FOO=a` launches: the later starts must see their own caller's value, or none.

```scrut
$ (export TMUX_TMPDIR="$TMPDIR/env"; STATE_ROOT="$TMUX_TMPDIR/drive-$UID/drive"; mkdir -p "$TMUX_TMPDIR"
>  FOO=a within 10 $DRIVE start --name foo-a -- sh -c 'echo "FOO=[${FOO-unset}]"; sleep 30' 2>/dev/null >/dev/null
>  FOO=b within 10 $DRIVE start --name foo-b -- sh -c 'echo "FOO=[${FOO-unset}]"; sleep 30' 2>/dev/null >/dev/null
>  within 10 env -u FOO $DRIVE start --name foo-none -- sh -c 'echo "FOO=[${FOO-unset}]"; sleep 30' 2>/dev/null >/dev/null
>  for s in foo-a foo-b foo-none; do until_screen $s 'FOO=' && drv capture-pane -p -t =$s: | grep FOO=; done
>  for s in foo-a foo-b foo-none; do within 10 $DRIVE stop $s; done; leftovers)
FOO=[a]
FOO=[b]
FOO=[unset]
clean
```

## env inside the command sets and hides the program's variables

A caller whose own call must begin with drive passes `env` as the command: here `FOO` is hidden and `BAR` set although the caller exports `FOO` and not `BAR`.

```scrut
$ (export TMUX_TMPDIR="$TMPDIR/envcmd"; STATE_ROOT="$TMUX_TMPDIR/drive-$UID/drive"; mkdir -p "$TMUX_TMPDIR"
>  FOO=a within 10 $DRIVE start --name env-cmd -- env -u FOO BAR=b sh -c 'echo "FOO=[${FOO-unset}] BAR=[${BAR-unset}]"; sleep 30' 2>/dev/null >/dev/null
>  until_screen env-cmd 'FOO=' && drv capture-pane -p -t =env-cmd: | grep FOO=
>  within 10 $DRIVE stop env-cmd; leftovers)
FOO=[unset] BAR=[b]
clean
```

## A shell startup file or trace option of the caller who started the server reaches no later session

The server's environment comes from whoever started it and is visible to every later session, and would make bash run that caller's `BASH_ENV` and trace every later launch, printing its exported secrets.

```scrut
$ (export TMUX_TMPDIR="$TMPDIR/leak"; STATE_ROOT="$TMUX_TMPDIR/drive-$UID/drive"; mkdir -p "$TMUX_TMPDIR"
>  echo 'echo BASH-ENV-RAN' > "$TMPDIR/bash_env"
>  within 10 env BASH_ENV="$TMPDIR/bash_env" SHELLOPTS=xtrace $DRIVE start --name leak1 -- sleep 30 >/dev/null 2>&1
>  MY_SECRET_TOKEN=hunter2 within 10 $DRIVE start --name leak2 -- sh -c 'echo started; sleep 30' >/dev/null 2>&1
>  until_screen leak2 started >/dev/null
>  drv capture-pane -p -S - -t =leak2: | grep -c -e BASH-ENV-RAN -e hunter2
>  grep -c -e BASH-ENV-RAN -e hunter2 "$STATE_ROOT/leak2/output.log"
>  drv show-environment -g | grep -c -e BASH_ENV -e SHELLOPTS
>  for s in leak1 leak2; do within 10 $DRIVE stop $s; done; leftovers)
0
0
0
clean
```

The same holds on a server that something other than drive started.

```scrut
$ (export TMUX_TMPDIR="$TMPDIR/leak"; STATE_ROOT="$TMUX_TMPDIR/drive-$UID/drive"
>  env BASH_ENV="$TMPDIR/bash_env" SHELLOPTS=xtrace tmux -u -L drive -f /dev/null new-session -d -s other sleep 30
>  within 10 $DRIVE start --name leak3 -- sh -c 'echo started; sleep 30' >/dev/null 2>&1
>  until_screen leak3 started >/dev/null
>  drv capture-pane -p -S - -t =leak3: | grep -c -e BASH-ENV-RAN -e '^+'
>  for s in other leak3; do within 10 $DRIVE stop $s; done; leftovers)
0
clean
```

## Values with spaces, quotes and newlines arrive exactly

```scrut
$ ODD="it's a \"b\";
> c" within 10 $DRIVE start --name odd -- sh -c 'printf "%s|" "$ODD"; echo; sleep 30' 2>/dev/null >/dev/null && until_screen odd '|' && drv capture-pane -p -t =odd: | sed '/^$/d'
it's a "b";
c|
```

## Caller variables named like drive's own arrive with the caller's values

```scrut
$ names='name cwd var file size dir err channels requested verb DEFAULT_SIZE STATE_ROOT TMUX_COMMAND PANE_OWNED_VARS'
> (for v in $names; do export "$v=caller-$v"; done
>  within 10 "$DRIVE" start --name same -- sh -c 'for v in '"$names"'; do eval "echo $v=\${$v-unset}"; done; echo shown; sleep 30' 2>/dev/null >/dev/null)
> until_screen same '^shown' && drv capture-pane -p -t =same: | sed '/^$/d'
name=caller-name
cwd=caller-cwd
var=caller-var
file=caller-file
size=caller-size
dir=caller-dir
err=caller-err
channels=caller-channels
requested=caller-requested
verb=caller-verb
DEFAULT_SIZE=caller-DEFAULT_SIZE
STATE_ROOT=caller-STATE_ROOT
TMUX_COMMAND=caller-TMUX_COMMAND
PANE_OWNED_VARS=caller-PANE_OWNED_VARS
shown
```

## TMUX inside the pane points at the private server, whatever the caller's TMUX says

A program that runs `tmux` itself must reach the server drive started, not the one the caller sits in.

```scrut
$ TMUX=/elsewhere/default,1,0 within 10 $DRIVE start --name nested -- sh -c 'echo "[$TMUX]"; sleep 30' 2>/dev/null >/dev/null && until_screen nested '\[' && drv capture-pane -p -t =nested: | grep -o '\[.*/drive,'
[*/drive, (glob)
```

## history-limit is raised before any output arrives

```scrut
$ drv display -p -t =s1: '#{history_limit}'
50000
```

## A program that exits at once keeps its pane, output and exit status

tmux would otherwise write a `Pane is dead` line into the pane, which can push the first output line out of the visible area.

```scrut
$ for i in 1 2 3; do
>   within 10 $DRIVE start --name quick$i -- sh -c 'echo first; exit 7' 2>/dev/null >/dev/null && until_dead quick$i
>   drv capture-pane -p -S - -t =quick$i: | grep -c -e first -e 'Pane is dead'
> done
dead status=7
1
dead status=7
1
dead status=7
1
```

## Output is recorded raw to output.log

```scrut
$ grep -c $'^first\r$' "$STATE_ROOT/quick1/output.log"
1
```

A '#' in the state path is not taken for a tmux format.

```scrut
$ mkdir -p "$TMPDIR/h#S" && (export TMUX_TMPDIR=$TMPDIR/h#S; within 10 $DRIVE start --name hash -- sh -c 'echo recorded; sleep 30' >/dev/null 2>&1 && until_screen hash recorded >/dev/null
>  log="$TMUX_TMPDIR/drive-$UID/drive/hash/output.log"; for _ in $(seq 20); do grep -q recorded "$log" 2>/dev/null && break; sleep 0.1; done
>  grep -c $'^recorded\r$' "$log"; within 10 $DRIVE stop hash; drv kill-server 2>/dev/null; true)
1
```

## start writes a zero anchor

```scrut
$ cat "$STATE_ROOT/s1/anchor"
0
```

## A stale state directory for a name with no session is replaced

```scrut
$ mkdir -p -m 700 "$STATE_ROOT/stale" && echo old-output > "$STATE_ROOT/stale/output.log" && echo 99 > "$STATE_ROOT/stale/anchor"
> within 10 $DRIVE start --name stale -- sh -c 'echo new-output; sleep 30' 2>/dev/null && until_screen stale new-output
> grep -c old-output "$STATE_ROOT/stale/output.log"; cat "$STATE_ROOT/stale/anchor"
stale
0
0
```

## start removes state left behind by sessions that are gone

When the server dies without a stop, its sessions' state directories stay; the next start clears them out.

```scrut
$ (export TMUX_TMPDIR="$TMPDIR/prune"; STATE_ROOT="$TMUX_TMPDIR/drive-$UID/drive"; mkdir -p "$TMUX_TMPDIR"
>  for s in p1 p2; do within 10 $DRIVE start --name $s -- sleep 30 >/dev/null 2>&1; done
>  drv kill-server; ls "$STATE_ROOT" | tr '\n' ' '; echo
>  within 10 $DRIVE start --name p3 -- sleep 30 >/dev/null 2>&1; ls "$STATE_ROOT" | tr '\n' ' '; echo
>  within 10 $DRIVE stop p3; leftovers)
p1 p2 
p3 
clean
```

## A state root that someone else could control is refused

The state root sits in a shared temporary directory, where another user could plant it first. A symlink, a directory owned by someone else or one others can enter is never used.

```scrut
$ mkdir -p "$TMPDIR/sym/target" && ln -s "$TMPDIR/sym/target" "$TMPDIR/sym/drive-$UID"
> TMUX_TMPDIR=$TMPDIR/sym within 10 $DRIVE start --name x -- sleep 30 2>&1 | sed "s|$TMPDIR|TMPDIR|"; echo "exit=${PIPESTATUS[0]}"; ls -A "$TMPDIR/sym/target"
> TMUX_TMPDIR=$TMPDIR/sym drv kill-server 2>/dev/null; true
drive: unsafe state dir TMPDIR/sym/drive-* (glob)
exit=1
```

stop refuses it too, so nothing is removed through it.

```scrut
$ mkdir -p "$TMPDIR/sym/target/x" && TMUX_TMPDIR=$TMPDIR/sym within 10 $DRIVE stop x 2>&1 | sed "s|$TMPDIR|TMPDIR|"; ls "$TMPDIR/sym/target"
drive: unsafe state dir TMPDIR/sym/drive-* (glob)
x
```

```scrut
$ mkdir -p "$TMPDIR/wide/drive-$UID" && chmod 755 "$TMPDIR/wide/drive-$UID"
> TMUX_TMPDIR=$TMPDIR/wide within 10 $DRIVE start --name x -- sleep 30 2>&1 | sed "s|$TMPDIR|TMPDIR|"; echo "exit=${PIPESTATUS[0]}"; ls -A "$TMPDIR/wide/drive-$UID"
> TMUX_TMPDIR=$TMPDIR/wide drv kill-server 2>/dev/null; true
drive: unsafe state dir TMPDIR/wide/drive-* (glob)
exit=1
```

The directory for one server's state is held to the same rule.

```scrut
$ mkdir -p "$TMPDIR/wideserver" && mkdir -m 700 "$TMPDIR/wideserver/drive-$UID" && mkdir -m 755 "$TMPDIR/wideserver/drive-$UID/drive"
> TMUX_TMPDIR=$TMPDIR/wideserver within 10 $DRIVE start --name x -- sleep 30 2>&1 | sed "s|$TMPDIR|TMPDIR|"; echo "exit=${PIPESTATUS[0]}"; ls -A "$TMPDIR/wideserver/drive-$UID/drive"
> TMUX_TMPDIR=$TMPDIR/wideserver drv kill-server 2>/dev/null; true
drive: unsafe state dir TMPDIR/wideserver/drive-*/drive (glob)
exit=1
```

stop still ends a live session under such a root; it only leaves the state alone.

```scrut
$ mkdir -p "$TMPDIR/late" && TMUX_TMPDIR=$TMPDIR/late within 10 $DRIVE start --name sx -- sleep 30 >/dev/null 2>&1 && chmod 755 "$TMPDIR/late/drive-$UID"
> TMUX_TMPDIR=$TMPDIR/late within 10 $DRIVE stop sx 2>&1 | sed "s|$TMPDIR|TMPDIR|"; echo "exit=${PIPESTATUS[0]}"
> TMUX_TMPDIR=$TMPDIR/late drv has-session -t =sx 2>/dev/null && echo alive || echo gone; ls "$TMPDIR/late/drive-$UID/drive"
> TMUX_TMPDIR=$TMPDIR/late drv kill-server 2>/dev/null; true
drive: unsafe state dir TMPDIR/late/drive-* (glob)
exit=1
gone
sx
```

## A session's state that is a symlink is never removed through

```scrut
$ mkdir -p elsewhere && touch elsewhere/keep && ln -s "$PWD/elsewhere" "$STATE_ROOT/planted"
> within 10 $DRIVE stop planted 2>&1 | sed "s|$STATE_ROOT|STATE_ROOT|"; echo "exit=${PIPESTATUS[0]}"
> within 10 $DRIVE start --name planted -- true 2>&1 | sed "s|$STATE_ROOT|STATE_ROOT|"; echo "exit=${PIPESTATUS[0]}"
> ls elsewhere; rm "$STATE_ROOT/planted"
drive: unsafe state dir STATE_ROOT/planted
exit=1
drive: unsafe state dir STATE_ROOT/planted
exit=1
keep
```

## An invalid session name is a usage error in every verb, before anything is touched

```scrut
$ mkdir -p sentinel-dir && touch "$STATE_ROOT/../sentinel" && for args in 'start --name a.b -- true' 'stop ../sentinel' 'type ../x hi' 'key -x Enter' 'stop a:b'; do
>   within 10 $DRIVE $args 2>&1 | head -n 1
> done; ls "$STATE_ROOT/../sentinel"
drive: invalid session name 'a.b'
drive: invalid session name '../sentinel'
drive: invalid session name '../x'
drive: invalid session name '-x'
drive: invalid session name 'a:b'
*/sentinel (glob)
```

## stop ends the session and removes its state

```scrut
$ within 10 $DRIVE stop s1; echo "exit=$?"; drv has-session -t =s1 2>/dev/null || echo gone; ls "$STATE_ROOT/s1" 2>/dev/null || echo "no state"
exit=0
gone
no state
```

## stop on a gone or never-started session succeeds

```scrut
$ within 10 $DRIVE stop s1; echo "exit=$?"; within 10 $DRIVE stop never-existed; echo "exit=$?"
exit=0
exit=0
```

## stop leaves other sessions alone

```scrut
$ within 10 $DRIVE stop sized && drv has-session -t =sized 2>/dev/null || echo "sized gone"; drv has-session -t =watched && echo "watched alive"
sized gone
watched alive
```

## stop removes the state of a dead pane too

```scrut
$ within 10 $DRIVE stop quick1 && ls "$STATE_ROOT/quick1" 2>/dev/null || echo "no state"
no state
```

## After the last stop nothing is left, and start works again

tmux exits when its last session ends but leaves the socket file behind; the next start must replace it.

```scrut
$ for s in $(drv ls -F '#S'); do within 10 $DRIVE stop $s; done; leftovers; ls "$TMPDIR"/tmux-*/drive >/dev/null && echo "socket file remains"
clean
socket file remains
```

The start that launches a new server must not hand it the lock that starts take, or every later start would wait for it.

```scrut
$ within 10 $DRIVE start --name again -- sleep 30 2>/dev/null && within 5 $DRIVE start --name again2 -- sleep 30 2>/dev/null
> for s in again again2; do within 10 $DRIVE stop $s; done; leftovers
again
again2
clean
```
