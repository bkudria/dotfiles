---
prepend: [setup.md]
append: [teardown.md]
---

# Prompts open beside the caller's pane

The pane a prompt opens in belongs to the agent that asked, so it opens beside the caller's pane, `$TMUX_PANE`, even when the user has moved focus to another pane or window while the agent works. A tmux command given no target acts on the active pane of the session's current window instead, which is wherever the user last clicked. Each case below moves focus away from the caller before the prompt opens. `record` writes, for the caller's window, each pane's size, left to right and top to bottom, and its bell flag.

```scrut
$ record() { echo "tmux list-panes -t \"\$TMUX_PANE\" -F '#{pane_width}x#{pane_height}' | xargs > $1; tmux display-message -p -t \"\$TMUX_PANE\" 'bell=#{window_bell_flag}' >> $1"; }
```

## Focus on another pane in the caller's window

The caller is the left 59 columns of a 140x30 window, beside an 80-column pane that stands in for the user's editor and has focus. The caller is narrow for its height, so the prompt opens below it, as tall as three options need; the focused editor, wide for its height, would have been split beside it.

```scrut
$ in_session aside 140 30 "tmux split-window -d -h -l 80 'sleep 60'; tmux select-pane -R
> '$IT_SCRIPTS/run-interactive.sh' gum choose a b c
> $(record aside.after)"
```

The prompt sat at the caller's left edge below it, and afterwards both panes had their original sizes.

```scrut {wait: {timeout: 10s, path: aside.code}}
$ result aside; awk '{ print $2, $3, $4, $6 }' "$TMPDIR/aside.pane"; head -1 aside.after
code=0 out=[stub-choice]
top=21 left=0 size=59x9 panes=3
59x30 80x30
```

## Focus on another window

The caller is the bottom 9 rows of a 100x30 window under a 20-row editor, as when rows are borrowed. The session is detached, so no client shows any window. The user has switched to a second window, sized 100x60 so that a measurement taken there shows. The prompt still opens beside the caller, sized from the caller's window, and that window's layout is restored afterwards. tmux marks the caller's window with a bell, so the user's status line shows where the prompt is waiting.

```scrut
$ in_session away 100 30 "tmux split-window -d -bv -l 20 'sleep 60'
> tmux new-window -d 'sleep 60'; tmux resize-window -t :1 -x 100 -y 60; tmux select-window -t :1
> '$IT_SCRIPTS/run-interactive.sh' gum choose $(seq 1 30 | xargs)
> $(record away.after)"
```

```scrut {wait: {timeout: 10s, path: away.code}}
$ result away; cut -d' ' -f1-3 "$TMPDIR/away.args"; awk '{ print $4, $5, $6 }' "$TMPDIR/away.pane"; cat away.after
code=0 out=[stub-choice]
choose --height 18
size=49x24 window=100x30 panes=3
100x20 100x9
bell=1
```

## Focus moved while a wrapped script runs

An inner script, standing in for a wrapped ask script, moves focus back to the caller's pane before its own gum call, with thirty options. The nested call resizes the pane it runs in, not the focused one, to the 32 rows 80% of the window allows, and fits `--height` to those rows: 26 options, not the handful the 7-row caller would hold.

```scrut
$ cat > refocus.sh <<'INNER'
> #!/bin/bash
> tmux select-pane -t '{top}'
> "$1/run-interactive.sh" gum choose $(seq 1 30)
> INNER
> one_off refocus 60 40 bash "$PWD/refocus.sh" "$IT_SCRIPTS"
```

```scrut {wait: {timeout: 10s, path: refocus.code}}
$ result refocus; cut -d' ' -f1-3 "$TMPDIR/refocus.args"; awk '{ print $4, $6, $7 }' "$TMPDIR/refocus.pane"
code=0 out=[stub-choice]
choose --height 26
size=60x32 panes=2 nested=1
```

## No bell while the user is looking at the caller's window

The bell is for a user looking elsewhere. Here scrut's terminal is attached to the caller's session with the caller's window current, and a hook records every bell tmux sees. Enter accepts the confirmation's default answer.

```scrut
$ cat > watched.sh <<'SH'
> tmux set-hook -g alert-bell "run-shell 'echo rang >> $TMPDIR/watched.bells'"
> run-interactive.sh gum confirm "Proceed?"
> SH
```

```scrut {mode: interactive, timeout: 20s}
$ "$TESTDIR/attached.sh" watched bash watched.sh
@ Proceed?
^ ENTER
```

```scrut
$ cat "$TMPDIR/watched.code"; cat "$TMPDIR/watched.bells" 2>/dev/null || echo "no bell"
0
no bell
```

## A bell when the user is looking at another window

Here scrut's terminal is attached and the script switches it to a second window before the prompt opens, so the prompt waits out of sight. The stub gum answers at once; its settings travel as session variables, as `in_session` passes them. Afterwards the script switches back, closes the second window and prints a line on stderr, which `attached.sh` leaves on the terminal, for scrut to wait on.

```scrut
$ cat > elsewhere.sh <<SH
> tmux set-hook -g alert-bell "run-shell 'echo rang >> $TMPDIR/elsewhere.bells'"
> tmux set-environment STUB_RECORD "$TMPDIR/elsewhere"; tmux set-environment STUB_EXIT 0; tmux set-environment STUB_OUTPUT picked
> tmux new-window -d 'sleep 60'; tmux select-window -t :1
> PATH="$IT_STUB_BIN:\$PATH" run-interactive.sh gum choose a b c > elsewhere.choice
> tmux select-window -t :0; tmux kill-window -t :1; echo finished >&2; sleep 1
> SH
```

```scrut {mode: interactive, timeout: 20s}
$ "$TESTDIR/attached.sh" elsewhere bash elsewhere.sh
@ finished
```

```scrut
$ echo "$(cat elsewhere.choice)"; cat "$TMPDIR/elsewhere.bells" 2>/dev/null || echo "no bell"
picked
rang
```
