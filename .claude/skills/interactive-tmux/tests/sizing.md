---
prepend: [setup.md]
append: [teardown.md]
---

# Pane sizing

`run-interactive.sh` splits a pane off the caller's window for the command it runs. For gum commands it also decides how tall that pane should be. `gum choose` and `gum filter` get one row per visible line of their options plus six rows of padding (header, help line, prompt and margins), capped at 80% of the window, and a matching `--height` flag so gum shows exactly the options that fit. The other gum subcommands it knows (`confirm`, `input`, `write`, `file`, `table`, `spin`) get a fixed height, capped at half the window for `file` and `table`, and no flag; any other command gets tmux's default split. The height reaches the split only in a portrait window, where the new pane is stacked below the caller's; a landscape window is split side by side instead. The stub gum records the arguments it received and the geometry of the pane it ran in, which is what these cases read.

Three helpers read the stub's pane record: `geometry NAME` prints the pane's size and how many panes the window held, `placement NAME` prints where the pane sits, and `extent NAME` compares the pane with the window it is in.

```scrut
$ geometry() { awk '{ print $4, $6 }' "$IT_TMP/$1.pane"; }
> placement() { awk '{ print $2, $3 }' "$IT_TMP/$1.pane"; }
> extent() { awk '{ split($4, pane, "[=x]"); split($5, window, "[=x]")
>   print (pane[3] == window[3] ? "as tall as the window" : pane[3] " of " window[3] " rows")
>   print (pane[2] * 2 >= window[2] - 2 && pane[2] * 2 <= window[2] ? "half the window wide" : pane[2] " of " window[2] " columns") }' "$IT_TMP/$1.pane"; }
```

## The pane height follows the option count

Three options need 3 + 6 = 9 rows in a 60x40 (portrait) window.

```scrut
$ one_off three 60 40 gum choose a b c
```

The pane got those 9 rows, `--height 3` was inserted right after the subcommand so gum draws all three, and exactly one pane was added to the window.

```scrut {wait: {timeout: 10s, path: three.code}}
$ result three; cat "$TMPDIR/three.args"; geometry three
code=0 out=[stub-choice]
choose --height 3 a b c
size=60x9 panes=2
```

## An explicit --height is left alone

A caller that passes its own `--height` keeps it: the flag is not injected a second time, so gum never sees two of them.

```scrut
$ one_off explicit 60 40 gum choose --height 2 a b c
```

The arguments carry the caller's flag only, and the pane is still sized from the option count rather than from the flag.

```scrut {wait: {timeout: 10s, path: explicit.code}}
$ result explicit; cat "$TMPDIR/explicit.args"; geometry explicit
code=0 out=[stub-choice]
choose --height 2 a b c
size=60x9 panes=2
```

## Multi-line options count by the lines they draw

An option that contains a newline (a label with its description beneath it, as the advanced-ask scripts build them) takes more than one row. The pane is sized by visual lines, while `--height`, which gum counts in options, is scaled back down: two options of two lines each are 4 visual lines, 4 + 6 = 10 pane rows, and `--height` = (10 - 6) * 2 options / 4 lines = 2. The value after `--label-delimiter` is a flag argument, not an option, and is not counted.

```scrut
$ one_off multi 60 40 gum choose --label-delimiter : $'alpha\nfirst' $'beta\nsecond'
```

The stub joins its arguments with spaces, so the two embedded newlines break its recorded line in two places: `--height 2` arrived, both options kept their newline, and the pane has 10 rows.

```scrut {wait: {timeout: 10s, path: multi.code}}
$ result multi; cat "$TMPDIR/multi.args"; geometry multi
code=0 out=[stub-choice]
choose --height 2 --label-delimiter : alpha
first beta
second
size=60x10 panes=2
```

## Tall lists are clamped to 80% of the window

Thirty options would want 36 rows; the cap in a 40-row window is 32. The algorithm also has a 5-row floor, but it can never apply: a single option already needs 7 rows.

```scrut
$ one_off clamp 60 40 gum choose $(seq 1 30)
```

The pane gets the 32-row cap and `--height` becomes 32 - 6 = 26, the options that fit.

```scrut {wait: {timeout: 10s, path: clamp.code}}
$ result clamp; cut -d' ' -f1-3 "$TMPDIR/clamp.args"; geometry clamp
code=0 out=[stub-choice]
choose --height 26
size=60x32 panes=2
```

## Other gum subcommands get a fixed height and no --height

A `gum confirm` prompt always fits in 5 rows. Only `choose` and `filter` have `--height` injected; the arguments of every other subcommand pass through untouched.

```scrut
$ one_off confirm 60 40 gum confirm 'Really?'
```

The arguments arrived untouched and the pane has 5 rows.

```scrut {wait: {timeout: 10s, path: confirm.code}}
$ result confirm; cat "$TMPDIR/confirm.args"; geometry confirm
code=0 out=[stub-choice]
confirm Really?
size=60x5 panes=2
```

The editor of `gum write` gets 15 rows.

```scrut
$ one_off write 60 40 gum write --placeholder notes
```

Its arguments pass through untouched as well.

```scrut {wait: {timeout: 10s, path: write.code}}
$ result write; cat "$TMPDIR/write.args"; geometry write
code=0 out=[stub-choice]
write --placeholder notes
size=60x15 panes=2
```

## The split direction follows the window's shape

The caller's pane, here the whole window, is portrait when it is at most twice as wide as it is tall; the new pane is then stacked below the caller's (left edge at 0, pushed down from the top) and gets the computed height. A wider pane is split side by side (top edge at 0, pushed right), and the new pane takes half the width. There the computed height does not apply: no size is passed to the split, and the resize that follows cannot change the height of a side-by-side pane, so the pane spans the window's full height; `--height` is still injected.

```scrut
$ one_off wide 100 30 gum choose a b c && one_off tall 60 40 gum choose a b c
```

Landscape: the pane sits to the right of the caller's, is as tall as the window and half as wide.

```scrut {wait: {timeout: 10s, path: wide.code}}
$ placement wide; cat "$TMPDIR/wide.args"; extent wide
top=0 left=[1-9][0-9]* (regex)
choose --height 3 a b c
as tall as the window
half the window wide
```

Portrait: the pane sits below the caller's and has the computed height.

```scrut {wait: {timeout: 10s, path: tall.code}}
$ placement tall; geometry tall
top=[1-9][0-9]* left=0 (regex)
size=60x9 panes=2
```
