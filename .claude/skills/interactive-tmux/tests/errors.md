---
prepend: [setup.md]
append: [teardown.md]
---

# Error paths

The scripts check their arguments before they talk to tmux, so these cases run them straight from the test shell rather than inside a pane. Each case captures stderr, where the scripts write their messages, except the last, which discards tmux's connection errors and looks at the files left behind instead.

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

## start-interaction.sh outside tmux fails after writing its files

Current behaviour: the pointer file, the temp directory, its fifo and runner script are written before the first tmux call, and the failing tmux calls inside `create_session` do not stop it, because it runs in a command substitution where `errexit` is off. The script prints no id and exits 1 only at its own `set-environment` call, leaving the pointer file and the directory behind, with a blank `pane_id`. stderr carries one connection error per tmux call and a bash complaint about the empty pane width. This case lists the pointer files before and after, so the residue is pinned, and removes what the start added. An interaction that another process on the host starts in the same instant would show up in the same diff; its `pane_id` names a pane, so the loop leaves it alone.

```scrut
$ ls /tmp/interaction-*.dir > before 2>/dev/null; out=$("$IT_SCRIPTS/start-interaction.sh" 2>/dev/null); echo "exit=$? out=[$out]"
> ls /tmp/interaction-*.dir 2>/dev/null | comm -13 before - | while read -r p; do
>   dir=$(cat "$p")
>   [ -f "$dir/pane_id" ] && [ -z "$(cat "$dir/pane_id")" ] || continue
>   echo "pointer left: ${p#/tmp/}"
>   echo "directory left with: $(ls "$dir" | xargs)"
>   rm -rf "$dir" "$p"
> done
exit=1 out=[]
pointer left: interaction-\d+-\d+\.dir (regex)
directory left with: cmd_fifo pane_id runner.sh runner_pid
```
