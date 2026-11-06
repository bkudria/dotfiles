---
prepend: [setup.md]
append: [teardown.md]
---

# screen

The driven program is `tail -f` on a feed file, so a case controls exactly what reaches the pane by appending to the file, and `until_screen` waits until the pane shows it. The pane is 40x10, so scrolling and wrapping are cheap to provoke.

## Bare tmux from the test shell reaches no server

```scrut {fail_fast: true}
$ tmux display-message -p reached-a-server 2>/dev/null; echo "exit=$?"
exit=1
```

## Helpers

`feed NAME FORMAT [ARG...]` appends printf output to NAME's feed; `shown NAME PATTERN` waits for it to appear.

```scrut
$ follow() { : > "$1.feed" && within 10 $DRIVE start --name "$1" --size 40x10 -- tail -n +1 -f "$1.feed" 2>/dev/null >/dev/null; }
> feed() { local name=$1; shift; printf "$@" >> "$name.feed"; }
> shown() { until_screen "$1" "$2" >/dev/null || until_screen "$1" "$2"; }
```

## The first screen shows everything printed so far

```scrut
$ follow s && feed s 'l1\nl2\nl3\n' && shown s '^l3' && within 10 $DRIVE screen s
l1
l2
l3
```

## The next screen shows only what came after

```scrut
$ feed s 'l4\n' && shown s '^l4' && within 10 $DRIVE screen s
l4
```

## Nothing new gives nothing

```scrut
$ within 10 $DRIVE screen s; echo "exit=$?"
exit=0
```

## The cursor row comes back, so a partial line is seen whole once finished

Each delta starts at the line the cursor was on, which is where an unfinished line or a prompt sits.

```scrut
$ feed s 'part' && shown s '^part' && within 10 $DRIVE screen s
part
```

```scrut
$ feed s 'ial\nnext\n' && shown s '^next' && within 10 $DRIVE screen s
partial
next
```

## Output that scrolls past the window comes back whole and in order

The pane has 10 rows, so most of these lines are in the scrollback by the time `screen` runs.

```scrut
$ feed s 'r%s\n' $(seq 1 60) && shown s '^r60' && within 10 $DRIVE screen s > delta.txt; wc -l < delta.txt | tr -d ' '; head -n 1 delta.txt; tail -n 1 delta.txt; diff <(sed 's/^r//' delta.txt) <(seq 1 60) && echo in-order
60
r1
r60
in-order
```

## A wrapped line comes back as one line, and the next delta still starts in the right place

A 100-character line fills three rows of a 40-column pane. A delta that counted lines instead of rows would repeat or skip output after it.

```scrut
$ long=$(printf '%0100d' 0) && feed s '%s\nafter\n' "$long" && shown s '^after' && within 10 $DRIVE screen s | awk '{ print length($0) ": " substr($0, 1, 5) }'
100: 00000
5: after
```

```scrut
$ feed s 'tail1\n' && shown s '^tail1' && within 10 $DRIVE screen s
tail1
```

## After clear, the delta holds only what came after

`clear` pushes the screen into the scrollback, so rows keep their numbers and the anchor still holds.

```scrut
$ feed s 'old\n' && shown s '^old' && within 10 $DRIVE screen s >/dev/null && feed s '\033[H\033[2Jfresh\n' && shown s '^fresh' && within 10 $DRIVE screen s
fresh
```

## Box rules are dropped, text inside a box is kept, and trailing blanks are trimmed

```scrut
$ feed s '┌────┐\n│ OK │   \n└────┘\ntrail   \n' && shown s '^trail' && within 10 $DRIVE screen s | sed 's/$/|/'
│ OK │|
trail|
```

## The filter works without a UTF-8 locale

```scrut
$ feed s '╭──╮\n│ ✓ │\n╰──╯\n' && shown s '╰' && (unset LANG LC_ALL LC_CTYPE; within 10 $DRIVE screen s)
│ ✓ │
```

## --all prints the visible pane and leaves the anchor alone

A dialog that redraws in place above the anchor never shows up in a delta; `--all` is how to see it.

```scrut
$ feed s 'a%s\n' 1 2 3 4 5 6 7 8 9 10 11 && shown s '^a11' && within 10 $DRIVE screen s --all
a3
a4
a5
a6
a7
a8
a9
a10
a11
```

```scrut
$ within 10 $DRIVE screen s | head -n 1
a1
```

## --history prints the whole scrollback and leaves the anchor alone

```scrut
$ feed s 'h1\n' && shown s '^h1' && within 10 $DRIVE screen s --history > history.txt; head -n 3 history.txt; tail -n 1 history.txt
l1
l2
l3
h1
```

```scrut
$ within 10 $DRIVE screen s
h1
```

## --all and --history do not combine

```scrut
$ within 10 $DRIVE screen s --all --history 2>&1
drive: screen: use only one of --all and --history
Try 'drive --help'.
[2]
```

## When the scrollback is cleared, screen falls back to the visible pane and starts again from there

`\e[3J` empties the scrollback, so rows lose the numbers the anchor counted on.

```scrut
$ feed s '\033[H\033[2J\033[3Jpost\n' && shown s '^post' && within 10 $DRIVE screen s
post
```

```scrut
$ feed s 'more\n' && shown s '^more' && within 10 $DRIVE screen s
more
```

## A cleared scrollback followed by more output than the anchor's distance still falls back

Here the row count grows past the old anchor again, so only the rows around the anchor tell that they now hold different text.

```scrut
$ follow clr && feed clr 'k%s\n' $(seq 30) && shown clr '^k30' && within 10 $DRIVE screen clr >/dev/null
> feed clr '\033[H\033[2J\033[3J' && feed clr 'm%s\n' $(seq 40) && shown clr '^m40' && within 10 $DRIVE screen clr
m32
m33
m34
m35
m36
m37
m38
m39
m40
```

```scrut
$ feed clr 'n1\n' && shown clr '^n1' && within 10 $DRIVE screen clr
n1
```

## An unfinished line that wrapped comes back whole once finished

The anchor sits on the first row of the line the cursor is on, not the row the cursor reached.

```scrut
$ follow wr && feed wr 'start\n' && shown wr '^start' && within 10 $DRIVE screen wr >/dev/null
> feed wr '%s' "$(printf 'x%.0s' $(seq 100))" && shown wr 'x\{100\}' && within 10 $DRIVE screen wr | awk '{ print length($0) }'
100
```

```scrut
$ feed wr 'ENDOFLINE\n' && shown wr 'ENDOFLINE' && within 10 $DRIVE screen wr | awk '{ print length($0), substr($0, 1, 3) substr($0, 101) }'
109 xxxENDOFLINE
```

The same for a line longer than the pane, reaching back into the scrollback.

```scrut
$ feed wr '%sz' "$(printf 'y%.0s' $(seq 999))" && shown wr 'yz$' && within 10 $DRIVE screen wr >/dev/null && feed wr 'END\n' && shown wr 'zEND' && within 10 $DRIVE screen wr | awk '{ print length($0), substr($0, 1, 3) substr($0, 1000) }'
1003 yyyzEND
```

## On the alternate screen, screen prints the visible pane and keeps the anchor for later

Full-screen programs draw on the alternate screen, which has no scrollback.

```scrut
$ feed s '\033[?1049h\033[Hmenu\n1\n2\n3\n4\n5\n' && shown s '^5' && within 10 $DRIVE screen s; within 10 $DRIVE screen s | head -n 1
menu
1
2
3
4
5
menu
```

```scrut
$ feed s '\033[?1049lback\n' && shown s '^back' && within 10 $DRIVE screen s
back
```

## Near the history limit, screen falls back to the visible pane

Once the scrollback is full, old rows drop off the top while the row count stops growing, so the anchor cannot place new output. drive's 50000-line limit makes this rare; the case lowers it to reach it.

```scrut
$ follow sat && drv set -g history-limit 100 && feed sat 'z%s\n' $(seq 1 150) && shown sat '^z150' && within 10 $DRIVE screen sat | sed -n '1p;$p'
z142
z150
```

## A program that has exited still has its screen read

```scrut
$ within 10 $DRIVE start --name gone -- sh -c 'echo last words; exit 4' >/dev/null 2>&1 && until_dead gone >/dev/null && within 10 $DRIVE screen gone; echo "exit=$?"
last words
exit=0
```

## Usage and runtime errors

```scrut
$ within 10 $DRIVE screen 2>&1; within 10 $DRIVE screen s extra 2>&1; within 10 $DRIVE screen s --bogus 2>&1; within 10 $DRIVE screen ../x 2>&1
drive: screen: missing session name
Try 'drive --help'.
drive: screen: too many arguments
Try 'drive --help'.
drive: screen: unknown option '--bogus'
Try 'drive --help'.
drive: invalid session name '../x'
Try 'drive --help'.
[2]
```

```scrut
$ within 10 $DRIVE screen nosuch 2>&1
drive: no session 'nosuch'
[1]
```

## Output printed while screen runs is neither lost nor repeated

Lines keep scrolling into the history between the tmux calls of one screen. The last line of a delta may come again, whole, at the start of the next, since each delta starts at the cursor's line; apart from that every line arrives once, in order.

```scrut
$ within 10 $DRIVE start --name stream --size 40x10 -- perl -e '$| = 1; for (1 .. 1500) { print "L$_\n"; select undef, undef, undef, 0.002 } print "END\n"; sleep 30' >/dev/null 2>&1
> within 60 bash -c 'until grep -qx END deltas.txt 2>/dev/null; do "$0" screen stream >> deltas.txt || exit; echo --- >> deltas.txt; done' "$DRIVE"
> awk '$0 == "---" { boundary = 1; next }
>   { if (boundary && have && index($0, last) == 1) have = 0; if (have) print last; last = $0; have = 1; boundary = 0 }
>   END { if (have) print last }' deltas.txt > joined.txt
> if diff joined.txt <(seq -f 'L%g' 1500; echo END) >/dev/null; then echo whole-and-in-order; else echo "lines: $(wc -l < joined.txt | tr -d ' ')"; diff joined.txt <(seq -f 'L%g' 1500; echo END) | head -n 5; fi
whole-and-in-order
```

## Output ending in a blank line reads cleanly

A program whose last output is an empty line leaves the cursor on a blank row; screen prints the text above it and nothing on stderr.

```scrut
$ within 10 $DRIVE start --name blank --size 40x6 -- /bin/bash -c 'echo hello; echo; sleep 20' >/dev/null 2>&1 && until_screen blank hello >/dev/null && within 10 $DRIVE screen blank 2> blank.err; echo "exit=$? stderr=[$(cat blank.err)]"
hello
exit=0 stderr=[]
```

## A caller's perl Unicode settings do not reach screen

With `PERL_UNICODE` set in the caller's environment and wide characters on the screen, screen still reads the pane and keeps its place for the next delta.

```scrut
$ within 10 $DRIVE start --name uni --size 30x6 -- /bin/bash -c 'for i in 1 2 3 4; do echo "l$i"; done; echo "漢字 l5"; read -r x; echo "got $x"; sleep 20' >/dev/null 2>&1 && until_screen uni l5 >/dev/null
> PERL_UNICODE=SD PERL5OPT=-CS within 10 $DRIVE screen uni 2> uni.err; echo "exit=$? stderr=[$(cat uni.err)]"
> within 10 $DRIVE type uni $'ok\n' && until_screen uni 'got ok' >/dev/null && PERL_UNICODE=SD within 10 $DRIVE screen uni
l1
l2
l3
l4
漢字 l5
exit=0 stderr=[]
ok
got ok
```

## Nothing is left behind

```scrut
$ for n in s sat gone clr wr stream blank uni; do within 10 $DRIVE stop $n; done; leftovers
clean
```
