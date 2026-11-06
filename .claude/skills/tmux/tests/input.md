---
prepend: [setup.md]
append: [teardown.md]
---

# type and key

The driven program is `fixtures/hexecho.pl`, which puts its terminal in raw mode and prints every byte it receives as hex, so each case sees exactly the bytes the program got. Once a case has sent its input, `received` sends the fixture a `q` straight through tmux, waits for it to exit, and prints the hex it printed.

## Bare tmux from the test shell reaches no server

```scrut {fail_fast: true}
$ tmux display-message -p reached-a-server 2>/dev/null; echo "exit=$?"
exit=1
```

## Helpers

```scrut
$ hexecho() { within 10 $DRIVE start --name "$1" -- perl "$FIXTURES/hexecho.pl" 2>/dev/null >/dev/null && until_screen "$1" '^ready'; }
> received() {
>   drv send-keys -t "=$1:" -H 71 && until_screen "$1" '^bye' >/dev/null &&
>     drv capture-pane -p -J -S - -t "=$1:" | sed -e 's/ *$//' -e '/^ready$/d' -e '/^bye$/d' -e '/^$/d'
>   within 10 $DRIVE stop "$1"
> }
```

## type sends plain text

```scrut
$ hexecho h && within 10 $DRIVE type h ab && received h
61 62
```

## A trailing ';' arrives

tmux reads an argument ending in `;` as a command separator, so text sent as a send-keys argument would lose it.

```scrut
$ hexecho h && within 10 $DRIVE type h 'foo;' && received h
66 6f 6f 3b
```

## Leading dashes, UTF-8, '$' and tmux format syntax arrive as written

```scrut
$ for text in '-n' '--x' 'é✓' '$HOME' '#{pane_id}' ';;'; do
>   hexecho h && within 10 $DRIVE type h "$text" && received h
> done
2d 6e
2d 2d 78
c3 a9 e2 9c 93
24 48 4f 4d 45
23 7b 70 61 6e 65 5f 69 64 7d
3b 3b
```

## A newline is sent as Enter

A person pressing Enter sends CR, which is what a program in raw mode expects to see.

```scrut
$ hexecho h && within 10 $DRIVE type h $'a\nb\n' && received h
61 0d 62 0d
```

## Text without a trailing newline is typed but not submitted, and type says so

The note goes to stderr and names the command that submits the text, so an agent sees it in the same call instead of waiting on a program that never got Enter.

```scrut
$ hexecho h && within 10 $DRIVE type h ab 2>&1 >/dev/null; echo "exit=$?"; received h
drive: typed without Enter; 'drive key h Enter' submits it
exit=0
61 62
```

## Text ending in a newline is submitted without a note

```scrut
$ hexecho h && within 10 $DRIVE type h $'ab\n' 2>&1 >/dev/null; echo "exit=$?"; received h
exit=0
61 62 0d
```

## Repeated bytes all arrive

```scrut
$ hexecho h && within 10 $DRIVE type h "$(printf 'a%.0s' $(seq 40))" && received h | tr ' ' '\n' | grep -c '^61$'
40
```

## Long text arrives intact and in order

tmux refuses a single command longer than about a thousand bytes.

```scrut
$ text=$(seq -f 'line %g of a long paste' 250) && echo "${#text} chars"
> hexecho h && within 10 $DRIVE type h "$text" && received h | tr -s ' ' '\n' > got.hex
> printf %s "$text" | tr '\n' '\r' | od -v -An -tx1 | tr -s ' \n' '\n' | sed '/^$/d' | diff - got.hex && echo intact
6141 chars
intact
```

## key sends named keys in order

```scrut
$ hexecho h && within 10 $DRIVE key h Enter Down Escape C-c Tab C-j && received h
0d 1b 5b 42 1b 03 09 0a
```

## A key name ending in ';' is refused rather than dropped

```scrut
$ within 10 $DRIVE key h 'x;' 2>&1
drive: key: 'x;' ends in ';', which tmux would drop; use type for text
Try 'drive --help'.
[2]
```

## An empty key name is a usage error

```scrut
$ within 10 $DRIVE key h Enter '' 2>&1
drive: key: empty key name
Try 'drive --help'.
[2]
```

## Empty text is a usage error

```scrut
$ within 10 $DRIVE type h '' 2>&1
drive: type: empty text
Try 'drive --help'.
[2]
```

## Sending to a session that does not exist fails

```scrut
$ within 10 $DRIVE type nosuch x 2>&1; echo "exit=$?"; within 10 $DRIVE key nosuch Enter 2>&1; echo "exit=$?"
drive: no session 'nosuch'
exit=1
drive: no session 'nosuch'
exit=1
```

## Nothing is left behind

```scrut
$ leftovers
clean
```
