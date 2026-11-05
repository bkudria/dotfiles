---
prepend: [setup.md]
append: [teardown.md]
---

# Ending an interaction whose runner is not reading

`end-interaction.sh` and the one-off path's EXIT trap both end a session through `destroy_session`. Ending must not depend on the runner: its pane may already be gone, or it may be in the middle of a command a human never answers. Each script below runs inside a detached 60x40 session and bounds every call that could block with `within`, which kills the call after five seconds so that a hang shows up as exit 142 instead of stalling the suite.

```scrut
$ cat > within.sh <<'SH'
> within() { perl -e 'alarm shift; exec @ARGV' "$@"; }
> SH
```

## The runner's pane was closed

The script starts an interaction, kills the runner's pane from outside, then ends the interaction.

```scrut
$ printf 'scripts=%q\n' "$IT_SCRIPTS" > dead.sh && cat within.sh >> dead.sh && cat >> dead.sh <<'SH'
> id=$("$scripts/start-interaction.sh")
> dir=$(cat "/tmp/$id.dir")
> tmux kill-pane -t "$(cat "$dir/pane_id")"
> within 5 "$scripts/end-interaction.sh" "$id"; echo "end: exit=$?"
> if [ -e "/tmp/$id.dir" ]; then echo "pointer left"; else echo "pointer removed"; fi
> if [ -e "$dir" ]; then echo "directory left"; else echo "directory removed"; fi
> SH
```

```scrut
$ in_session dead 60 40 "bash '$PWD/dead.sh'"
```

Ending returns at once and removes the pointer file and the session directory.

```scrut {wait: {timeout: 15s, path: dead.code}}
$ result dead; leaked dead
code=0 out=[end: exit=0
pointer removed
directory removed]
no new pointer files
```

## The runner is in the middle of a command

The script starts an interaction, runs one command that answers `first`, then sends a command that sleeps for 30 seconds, standing in for a prompt nobody answers. Once that command has started, it ends the interaction, then collects the caller that was waiting for it.

```scrut
$ printf 'scripts=%q\nmarker=%q\n' "$IT_SCRIPTS" "$PWD/started" > busy.sh && cat within.sh >> busy.sh && cat >> busy.sh <<'SH'
> id=$("$scripts/start-interaction.sh")
> dir=$(cat "/tmp/$id.dir")
> echo "first: $("$scripts/run-interaction.sh" "$id" echo first)"
> within 10 "$scripts/run-interaction.sh" "$id" bash -c "touch '$marker'; sleep 30" > caller.out 2> caller.err & caller=$!
> for _ in $(seq 50); do [ -e "$marker" ] && break; sleep 0.1; done
> within 5 "$scripts/end-interaction.sh" "$id"; echo "end: exit=$?"
> echo "panes=$(tmux display-message -p '#{window_panes}')"
> wait "$caller"; echo "caller: exit=$? out=[$(cat caller.out)] err=[$(cat caller.err)]"
> if [ -e "/tmp/$id.dir" ]; then echo "pointer left"; else echo "pointer removed"; fi
> SH
```

```scrut
$ in_session busy 60 40 "bash '$PWD/busy.sh'"
```

Ending returns at once and closes the pane, which ends the command, and the waiting caller is released instead of hanging. The caller never sees the earlier command's answer: it prints nothing, says on stderr that the interaction ended before its command finished, and exits 130, the code gum gives a prompt the user aborted, so a caller cannot mistake the cut-short command for an answer.

```scrut {wait: {timeout: 20s, path: busy.code}}
$ result busy; leaked busy
code=0 out=[first: first
end: exit=0
panes=1
caller: exit=130 out=[] err=[interactive-tmux: interaction interaction-* ended before the command finished] (glob)
pointer removed]
no new pointer files
```

## The runner was killed outright

A runner killed with SIGKILL never runs its EXIT trap, so it never releases a caller waiting for its command. Ending the interaction still releases the caller, which reports the cut-short command the same way.

```scrut
$ printf 'scripts=%q\nmarker=%q\n' "$IT_SCRIPTS" "$PWD/killed.started" > killed.sh && cat within.sh >> killed.sh && cat >> killed.sh <<'SH'
> id=$("$scripts/start-interaction.sh")
> within 10 "$scripts/run-interaction.sh" "$id" bash -c "touch '$marker'; sleep 30" 2> killed.err & caller=$!
> for _ in $(seq 50); do [ -e "$marker" ] && break; sleep 0.1; done
> kill -KILL "$(cat "$(cat "/tmp/$id.dir")/runner_pid")"
> within 5 "$scripts/end-interaction.sh" "$id"; echo "end: exit=$?"
> wait "$caller"; echo "caller: exit=$? err=[$(cat killed.err)]"
> if [ -e "/tmp/$id.dir" ]; then echo "pointer left"; else echo "pointer removed"; fi
> SH
```

```scrut
$ in_session killed 60 40 "bash '$PWD/killed.sh'"
```

```scrut {wait: {timeout: 20s, path: killed.code}}
$ result killed; leaked killed
code=0 out=[end: exit=0
caller: exit=130 err=[interactive-tmux: interaction interaction-* ended before the command finished] (glob)
pointer removed]
no new pointer files
```

## A human closes the pane in the middle of a command

The script starts an interaction and sends a command that waits to read a line from the terminal, standing in for an open prompt. Once that command has started, it closes the runner's pane from outside, as a human closing it would, then collects the waiting caller and ends the interaction.

```scrut
$ printf 'scripts=%q\nmarker=%q\n' "$IT_SCRIPTS" "$PWD/closed.started" > closed.sh && cat within.sh >> closed.sh && cat >> closed.sh <<'SH'
> id=$("$scripts/start-interaction.sh")
> within 10 "$scripts/run-interaction.sh" "$id" bash -c "touch '$marker'; read -r _" > closed.out 2> closed.err & caller=$!
> for _ in $(seq 50); do [ -e "$marker" ] && break; sleep 0.1; done
> tmux kill-pane -t "$(cat "$(cat "/tmp/$id.dir")/pane_id")"
> wait "$caller"; echo "caller: exit=$? out=[$(cat closed.out)] err=[$(cat closed.err)]"
> within 5 "$scripts/end-interaction.sh" "$id"; echo "end: exit=$?"
> SH
```

```scrut
$ in_session closed 60 40 "bash '$PWD/closed.sh'"
```

Closing the pane ends the terminal under the command, so the command ends and the caller is released, which reports that the interaction ended before its command finished.

```scrut {wait: {timeout: 20s, path: closed.code}}
$ result closed; leaked closed
code=0 out=[caller: exit=130 out=[] err=[interactive-tmux: interaction interaction-* ended before the command finished] (glob)
end: exit=0]
no new pointer files
```
