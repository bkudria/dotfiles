---
prepend: [setup.md]
append: [teardown.md]
---

# Scopes

Each caller's sessions live on a server of their own, named for the caller's scope: `DRIVE_SCOPE`, or else `CLAUDE_CODE_SESSION_ID`, which Claude Code sets for each session. The server is `drive-` and the first 12 hex digits of the scope's SHA-256, which `server` computes. Callers with neither share the `drive` server. So two Claude Code sessions can both name a session `ledger`, and no verb from one reaches the other's.

scrut's temp directory is too long for a scoped server's socket path, so this document runs its servers under a short directory in /tmp, which teardown removes with them.

```scrut
$ export TMUX_TMPDIR=$(mktemp -d /tmp/drive-scope.XXXXXX) && STATE_ROOT=$TMUX_TMPDIR/drive-$UID/drive
```

## A scoped session lives on a server named for its scope

```scrut
$ CLAUDE_CODE_SESSION_ID=sess-a within 10 $DRIVE start --name ledger -- sh -c 'echo in-a; exec cat' 2>&1 | sed "s/$(server sess-a)/SERVER/"
ledger
watch: tmux -L SERVER attach -t ledger
```

```scrut
$ drvs sess-a display -p -t '=ledger:' '#{socket_path}' | sed "s|^$TMUX_TMPDIR|TMUX_TMPDIR|; s|^/private$TMUX_TMPDIR|TMUX_TMPDIR|; s|$(server sess-a)$|SERVER|"
TMUX_TMPDIR/tmux-*/SERVER (glob)
```

Its state sits in a private directory named for that server.

```scrut
$ ls "$TMUX_TMPDIR/drive-$UID" | sed "s/$(server sess-a)/SERVER/" && ls "$TMUX_TMPDIR/drive-$UID/$(server sess-a)" && mode_of "$TMUX_TMPDIR/drive-$UID/$(server sess-a)"
SERVER
ledger
700
```

## Another scope can take the same name

```scrut
$ CLAUDE_CODE_SESSION_ID=sess-b within 10 $DRIVE start --name ledger -- sh -c 'echo in-b; exec cat' 2>/dev/null && drvs sess-a has-session -t =ledger && echo "sess-a's ledger still runs"
ledger
sess-a's ledger still runs
```

## Input and screens reach only the caller's own session

Text typed in `sess-b` comes back from `sess-b`'s `cat` and never shows on `sess-a`'s screen.

```scrut
$ CLAUDE_CODE_SESSION_ID=sess-b within 10 $DRIVE type ledger $'from-b\n' &&
>   CLAUDE_CODE_SESSION_ID=sess-b within 10 $DRIVE wait ledger --stable 300 >/dev/null &&
>   CLAUDE_CODE_SESSION_ID=sess-b within 10 $DRIVE screen ledger --all && echo -- &&
>   CLAUDE_CODE_SESSION_ID=sess-a within 10 $DRIVE screen ledger --all
in-b
from-b
from-b
--
in-a
```

## stop ends only the caller's own session

```scrut
$ CLAUDE_CODE_SESSION_ID=sess-b within 10 $DRIVE stop ledger && drvs sess-a has-session -t =ledger && echo "sess-a's ledger still runs"
> drvs sess-b has-session -t =ledger 2>/dev/null || echo "sess-b's ledger is gone"; ls -A "$TMUX_TMPDIR/drive-$UID/$(server sess-b)"
sess-a's ledger still runs
sess-b's ledger is gone
```

## An unscoped caller sees no scoped session

```scrut {output_stream: combined}
$ within 10 $DRIVE screen ledger
drive: no session 'ledger'
[1]
```

## DRIVE_SCOPE wins over the session id

`sess-a` already holds `ledger`, so this start succeeds only on another server.

```scrut
$ DRIVE_SCOPE=mine CLAUDE_CODE_SESSION_ID=sess-a within 10 $DRIVE start --name ledger -- sleep 30 2>&1 >/dev/null | sed "s/$(server mine)/SERVER/"
watch: tmux -L SERVER attach -t ledger
```

An empty `DRIVE_SCOPE` counts as unset, so the session id applies.

```scrut
$ DRIVE_SCOPE='' CLAUDE_CODE_SESSION_ID=sess-a within 10 $DRIVE screen ledger --all
in-a
```

## A scope drive cannot use as a server name is a usage error

The message names the variable it came from.

```scrut {output_stream: combined}
$ DRIVE_SCOPE='a/b' within 10 $DRIVE screen ledger
drive: invalid scope 'a/b' in DRIVE_SCOPE: use letters, digits, '_' and '-', up to 64, not starting with '-'
Try 'drive --help'.
[2]
```

```scrut {output_stream: combined}
$ CLAUDE_CODE_SESSION_ID='x y' within 10 $DRIVE stop ledger
drive: invalid scope 'x y' in CLAUDE_CODE_SESSION_ID: use letters, digits, '_' and '-', up to 64, not starting with '-'
Try 'drive --help'.
[2]
```

Help needs no scope.

```scrut
$ DRIVE_SCOPE='a/b' within 10 $DRIVE --help >/dev/null && echo ok
ok
```

## Scopes that differ only in case get separate servers

On a case-insensitive filesystem, server names that differ only in case would name one socket.

```scrut
$ DRIVE_SCOPE=Case within 10 $DRIVE start --name x -- sleep 30 >/dev/null 2>&1 &&
>   DRIVE_SCOPE=case within 10 $DRIVE start --name x -- sleep 30 >/dev/null 2>&1 && echo both started
> DRIVE_SCOPE=Case within 10 $DRIVE stop x && DRIVE_SCOPE=case within 10 $DRIVE stop x
both started
```

## A long scope under a long TMUX_TMPDIR still fits a socket path

A socket path holds at most 103 bytes on macOS. Here the unscoped server's path is 90 bytes, which a server named for a 64-character scope would overflow. The case makes its own short directory for that, and removes it.

```scrut
$ base=$(mktemp -d /tmp/drive-scope.XXXXXX); real=$(cd "$base" && pwd -P); pad=$(printf '%*s' $((90 - ${#real} - ${#UID} - 13)) '' | tr ' ' p)
> long=$base/$pad; mkdir -p "$long"; scope=$(printf '%064d' 7)
> echo "unscoped socket path: $(( ${#real} + 1 + ${#pad} + 6 + ${#UID} + 6 ))"
> TMUX_TMPDIR=$long DRIVE_SCOPE=$scope within 10 $DRIVE start --name x -- sleep 30 >/dev/null && echo started
> TMUX_TMPDIR=$long DRIVE_SCOPE=$scope within 10 $DRIVE stop x; rm -rf "$base"
unscoped socket path: 90
started
```

## Stopping the last session of a scope ends its server

```scrut
$ DRIVE_SCOPE=sess-a within 10 $DRIVE stop ledger && DRIVE_SCOPE=mine within 10 $DRIVE stop ledger &&
>   for scope in sess-a sess-b mine; do drvs "$scope" ls >/dev/null 2>&1 && echo "$scope still has a server"; done
> find "$TMUX_TMPDIR/drive-$UID" -mindepth 2; echo done
done
```
