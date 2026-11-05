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
> within 10 "$scripts/run-interaction.sh" "$id" bash -c "touch '$marker'; sleep 30" > caller.out & caller=$!
> for _ in $(seq 50); do [ -e "$marker" ] && break; sleep 0.1; done
> within 5 "$scripts/end-interaction.sh" "$id"; echo "end: exit=$?"
> echo "panes=$(tmux display-message -p '#{window_panes}')"
> wait "$caller"; echo "caller: exit=$? out=[$(cat caller.out)]"
> if [ -e "/tmp/$id.dir" ]; then echo "pointer left"; else echo "pointer removed"; fi
> SH
```

```scrut
$ in_session busy 60 40 "bash '$PWD/busy.sh'"
```

Ending returns at once and closes the pane, which ends the command, and the waiting caller is released instead of hanging. The caller never sees the earlier command's answer. It cannot tell that its own command was cut short, though: it prints nothing and exits 0, as if the command had succeeded with no output.

```scrut {wait: {timeout: 20s, path: busy.code}}
$ result busy; leaked busy
code=0 out=[first: first
end: exit=0
panes=1
caller: exit=0 out=[]
pointer removed]
no new pointer files
```

## The runner was killed outright

A runner killed with SIGKILL never runs its EXIT trap, so it never releases a caller waiting for its command. Ending the interaction still releases the caller.

```scrut
$ printf 'scripts=%q\nmarker=%q\n' "$IT_SCRIPTS" "$PWD/killed.started" > killed.sh && cat within.sh >> killed.sh && cat >> killed.sh <<'SH'
> id=$("$scripts/start-interaction.sh")
> within 10 "$scripts/run-interaction.sh" "$id" bash -c "touch '$marker'; sleep 30" & caller=$!
> for _ in $(seq 50); do [ -e "$marker" ] && break; sleep 0.1; done
> kill -KILL "$(cat "$(cat "/tmp/$id.dir")/runner_pid")"
> within 5 "$scripts/end-interaction.sh" "$id"; echo "end: exit=$?"
> wait "$caller"; echo "caller: exit=$?"
> if [ -e "/tmp/$id.dir" ]; then echo "pointer left"; else echo "pointer removed"; fi
> SH
```

```scrut
$ in_session killed 60 40 "bash '$PWD/killed.sh'"
```

```scrut {wait: {timeout: 20s, path: killed.code}}
$ result killed; leaked killed
code=0 out=[end: exit=0
caller: exit=0
pointer removed]
no new pointer files
```
