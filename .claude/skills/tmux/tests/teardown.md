# Shared teardown

Appended to every test document: kills every drive server the document started, scoped or not, and removes their state and any short directory the document made for them in /tmp, so a failed case cannot leave a session running.

```scrut
$ for socket in "$TMUX_TMPDIR"/tmux-*/drive*; do [ -S "$socket" ] && tmux -S "$socket" kill-server 2>/dev/null; done; rm -rf "$TMUX_TMPDIR/drive-$UID"
> case $TMUX_TMPDIR in /tmp/drive-scope.*) rm -rf "$TMUX_TMPDIR" ;; esac; true
```
