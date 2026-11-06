---
prepend: [setup.md]
append: [teardown.md]
---

# Error paths

The scripts check their arguments before they talk to tmux, so these cases run them straight from the test shell rather than inside a pane. Each case captures stderr, where the scripts write their messages. The last group runs inside a session too small for a second pane.

## Bare tmux from the test shell reaches no server

The scripts call bare `tmux`, which follows `TMUX` when the terminal running the suite is itself inside tmux and otherwise looks for a default server under `TMUX_TMPDIR`; either way the host's own server could answer. The shared setup empties `TMUX` and points `TMUX_TMPDIR` at the document's own temp directory, where no server runs. If a server answers here, nothing below is safe to run.

```scrut {fail_fast: true}
$ tmux display-message -p reached-a-server 2>/dev/null; echo "exit=$?"
exit=1
```

## run-interactive.sh without a command prints its usage

```scrut
$ "$IT_SCRIPTS/run-interactive.sh" 2>&1
Usage: run-interactive.sh <command> [args...]
[1]
```

## run-interaction.sh needs an id and a command

```scrut
$ "$IT_SCRIPTS/run-interaction.sh" interaction-0-0 2>&1
Usage: run-interaction.sh <interaction-id> <command> [args...]
[1]
```

## run-interaction.sh rejects an id that has no pointer file

```scrut
$ "$IT_SCRIPTS/run-interaction.sh" interaction-0-0 gum choose a b 2>&1
Error: Interaction 'interaction-0-0' not found
[1]
```

## end-interaction.sh without an id prints its usage

```scrut
$ "$IT_SCRIPTS/end-interaction.sh" 2>&1
Usage: end-interaction.sh <interaction-id>
[1]
```

## end-interaction.sh with an unknown id succeeds silently

Destroying is idempotent: with no pointer file there is nothing to do, and the failed lookup of the active id is swallowed, so a script can end an interaction twice or end one that never started, even with no server to ask.

```scrut
$ "$IT_SCRIPTS/end-interaction.sh" interaction-0-0 2>&1; echo "exit=$?"
exit=0
```

## Outside tmux, opening a pane fails at once and leaves nothing behind

Run with `TMUX_PANE` unset, as in a shell outside tmux, `start-interaction.sh` and a one-off `run-interactive.sh` call both stop at the first tmux call that fails, print one line naming the tool and tmux's own reason, and exit 1 without printing an id or leaving a pointer file or session directory behind.

```scrut
$ snapshot_pointers outside; out=$(env -u TMUX_PANE "$IT_SCRIPTS/start-interaction.sh" 2> start.err); echo "start: exit=$? out=[$out]"; cat start.err
> out=$(env -u TMUX_PANE "$IT_SCRIPTS/run-interactive.sh" gum choose a b 2> one-off.err); echo "one-off: exit=$? out=[$out]"; cat one-off.err
> leaked outside
start: exit=1 out=[]
interactive-tmux: could not open a pane: error connecting to * (glob)
one-off: exit=1 out=[]
interactive-tmux: could not open a pane: error connecting to * (glob)
no new pointer files
```

## A window with no room for another pane

The script runs in a detached 2x2 session, where tmux cannot split the only pane in either direction. It tries to start an interaction and then a one-off command, each bounded by `within`, which kills the call after five seconds so that a hang shows up as exit 142 instead of stalling the suite.

```scrut
$ printf 'scripts=%q\n' "$IT_SCRIPTS" > cramped.sh && cat >> cramped.sh <<'SH'
> within() { perl -e 'alarm shift; exec @ARGV' "$@"; }
> out=$(within 5 "$scripts/start-interaction.sh" 2> start.err); echo "start: exit=$? out=[$out]"; cat start.err
> echo "slot=[$(tmux show-options -pqv -t "$TMUX_PANE" @interactive-tmux-interaction)]"
> out=$(within 5 "$scripts/run-interactive.sh" gum choose a b 2> one-off.err); echo "one-off: exit=$? out=[$out]"; cat one-off.err
> echo "panes=$(tmux display-message -p '#{window_panes}')"
> SH
```

```scrut
$ in_session cramped 2 2 "bash '$PWD/cramped.sh'"
```

Both calls fail at once with tmux's reason, the caller's pane names no interaction, the window keeps its single pane and no pointer file is left behind.

```scrut {wait: {timeout: 15s, path: cramped.code}}
$ result cramped; leaked cramped
code=0 out=[start: exit=1 out=[]
interactive-tmux: could not open a pane: *no space for a new pane (glob)
slot=[]
one-off: exit=1 out=[]
interactive-tmux: could not open a pane: *no space for a new pane (glob)
panes=1]
no new pointer files
```
