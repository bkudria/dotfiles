---
prepend: [setup.md]
append: [teardown.md]
---

# A stale active interaction heals itself

The caller's pane names its interaction in the `@interactive-tmux-interaction` option, which outlives an agent that never ends its interaction, and an interaction pane a human closes. A call that finds the named interaction gone, either its pane closed or its runner dead, cleans that interaction up instead of failing every call after it. Each script runs inside a detached 60x40 session with the stub gum, which prints `picked` and exits 3, and writes what it observes to stdout.

```scrut
$ cat > observe.sh <<'SH'
> active() { local v; v=$(tmux show-options -pqv -t "$TMUX_PANE" @interactive-tmux-interaction); if [ -n "$v" ]; then echo "${v/$id/<id>}"; else echo unset; fi; }
> pointer() { if [ -f "/tmp/$id.dir" ]; then echo present; else echo absent; fi; }
> state() { echo "active=$(active) pointer=$(pointer) panes=$(tmux display-message -p '#{window_panes}')"; }
> SH
```

## The interaction's pane was closed

`run-interactive.sh` cleans up the stale interaction, says so on stderr, and asks through a one-off pane instead.

```scrut
$ printf 'scripts=%q\n' "$IT_SCRIPTS" > closed.sh && cat observe.sh >> closed.sh && cat >> closed.sh <<'SH'
> id=$("$scripts/start-interaction.sh")
> tmux kill-pane -t "$(cat "$(cat "/tmp/$id.dir")/pane_id")"
> out=$("$scripts/run-interactive.sh" gum choose a b c 2> err); echo "exit=$? out=[$out]"
> sed "s/$id/<id>/" err
> state
> SH
```

```scrut
$ STUB_OUTPUT=picked STUB_EXIT=3 in_session closed 60 40 "bash '$PWD/closed.sh'"
```

```scrut {wait: {timeout: 15s, path: closed.code}}
$ result closed; cat "$TMPDIR/closed.args"; leaked closed
code=0 out=[exit=3 out=[picked]
interactive-tmux: interaction <id> was gone; cleaned it up
active=unset pointer=absent panes=1]
choose --height 3 a b c
no new pointer files
```

## The interaction's runner died while its pane stayed open

With `remain-on-exit` on, a pane outlives its process, so a pane that still exists is not proof that the interaction can run commands.

```scrut
$ printf 'scripts=%q\n' "$IT_SCRIPTS" > dead.sh && cat observe.sh >> dead.sh && cat >> dead.sh <<'SH'
> tmux set-option -g remain-on-exit on
> id=$("$scripts/start-interaction.sh")
> kill -TERM -- "-$(cat "$(cat "/tmp/$id.dir")/runner_pid")"
> for _ in $(seq 50); do [ "$(tmux display-message -p -t "$(cat "$(cat "/tmp/$id.dir")/pane_id")" '#{pane_dead}')" = 1 ] && break; sleep 0.1; done
> out=$("$scripts/run-interactive.sh" gum choose a b c 2> err); echo "exit=$? out=[$out]"
> sed "s/$id/<id>/" err
> state
> SH
```

```scrut
$ STUB_OUTPUT=picked STUB_EXIT=3 in_session dead 60 40 "bash '$PWD/dead.sh'"
```

The dead pane is closed along with the rest of the interaction.

```scrut {wait: {timeout: 15s, path: dead.code}}
$ result dead; leaked dead
code=0 out=[exit=3 out=[picked]
interactive-tmux: interaction <id> was gone; cleaned it up
active=unset pointer=absent panes=1]
no new pointer files
```

## An explicit id whose pane was closed

`run-interaction.sh` was asked for that interaction, so it still fails, but it cleans up so that the next call does not find the slot stale.

```scrut
$ printf 'scripts=%q\n' "$IT_SCRIPTS" > explicit.sh && cat observe.sh >> explicit.sh && cat >> explicit.sh <<'SH'
> id=$("$scripts/start-interaction.sh")
> tmux kill-pane -t "$(cat "$(cat "/tmp/$id.dir")/pane_id")"
> out=$("$scripts/run-interaction.sh" "$id" gum choose a b c 2> err); echo "exit=$? out=[$out]"
> sed -E "s/$id/<id>/; s/'%[0-9]+'/'<pane>'/" err
> state
> SH
```

```scrut
$ STUB_OUTPUT=picked STUB_EXIT=3 in_session explicit 60 40 "bash '$PWD/explicit.sh'"
```

```scrut {wait: {timeout: 15s, path: explicit.code}}
$ result explicit; leaked explicit
code=0 out=[exit=1 out=[]
Error: Interaction pane '<pane>' is no longer alive
active=unset pointer=absent panes=1]
no new pointer files
```
