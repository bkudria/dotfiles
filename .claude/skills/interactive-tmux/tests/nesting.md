---
prepend: [setup.md]
append: [teardown.md]
---

# Nesting prevention

Scripts that build a prompt out of gum calls, such as the `ask-*.sh` scripts of the advanced-ask skill, run each gum command through `run-interactive.sh`, and the agent runs those scripts through `run-interactive.sh` as well. The inner calls therefore happen inside a pane the outer call already split off. Without a guard, every inner call would split a second pane off the first one, and the user would watch nested panes open and close for a single prompt. The guard: the runner that owns a pane exports `INTERACTIVE_TMUX_PANE=1`, and a `run-interactive.sh` that finds it set resizes the pane it is already in to fit a gum command, injects `--height` for `gum choose` and `gum filter`, and replaces itself with the command instead of opening another pane.

## An inner script stands in for a wrapped ask script

It takes the scripts directory as its argument, because the pane it will run in inherits nothing from the test shell but PATH and the session environment, and it exits with the gum command's code.

```scrut
$ cat > inner.sh <<'INNER'
> #!/bin/bash
> "$1/run-interactive.sh" gum choose a b c
> INNER
```

## The inner call reuses the outer pane

The outer call wraps a plain `bash` command, which gets no computed size, so it splits the window in half; the inner `run-interactive.sh` then finds itself inside that pane.

```scrut
$ STUB_OUTPUT='nested pick' STUB_EXIT=3 one_off nest 60 40 bash "$PWD/inner.sh" "$IT_SCRIPTS"
```

The window holds exactly two panes, the pane was resized to the 9 rows three options need, and `--height 3` was injected, exactly as a direct call would get. `nested=1` is the guard's variable as the stub saw it; since the stub always runs inside a runner pane, the proof that no second pane was opened is `panes=2` together with the 9-row size, which only the inner call could have set. The stub's output and its non-zero exit code pass through both levels unchanged, and no pointer file is left behind.

```scrut {wait: {timeout: 10s, path: nest.code}}
$ result nest; cat "$TMPDIR/nest.args"; awk '{ print $4, $6, $7 }' "$TMPDIR/nest.pane"; leaked nest
code=3 out=[nested pick]
choose --height 3 a b c
size=60x9 panes=2 nested=1
no new pointer files
```

## Beside the caller, the inner call sizes gum to the rows its pane has

In a 100x30 window the outer pane opens beside the caller and is as tall as the window, which no resize can change. An inner `gum choose` of 30 options gets a `--height` from those 30 rows, less 6 of padding, rather than from the 24 rows the 80% cap would have given it.

```scrut
$ cat > inner-long.sh <<'INNER'
> #!/bin/bash
> "$1/run-interactive.sh" gum choose $(seq 1 30)
> INNER
> one_off nestwide 100 30 bash "$PWD/inner-long.sh" "$IT_SCRIPTS"
```

```scrut {wait: {timeout: 10s, path: nestwide.code}}
$ result nestwide; cut -d' ' -f1-3 "$TMPDIR/nestwide.args"; awk '{ print $6, $7 }' "$TMPDIR/nestwide.pane"
code=0 out=[stub-choice]
choose --height 24
panes=2 nested=1
```
