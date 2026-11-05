#!/bin/bash
# attached.sh NAME CMD...: run CMD in a new session on the document's private tmux server, attached to
# this terminal, with the skill's scripts on PATH. CMD's stdout and exit code land in $TMPDIR/NAME.out
# and $TMPDIR/NAME.code; stderr stays on the terminal, where gum draws its interface. The pointer files
# present beforehand are listed in $TMPDIR/NAME.pointers for the harness's `leaked`. Written for scrut's
# interactive mode, whose shell has only scrut's own variables, so everything derives from TESTDIR,
# TMPDIR and this file's location.
set -eu
unset TMUX TMUX_PANE
export TERM=xterm-256color
name=$1
shift
ls /tmp/interaction-*.dir > "$TMPDIR/$name.pointers" 2>/dev/null || true
scripts=$(cd "$(dirname "$0")/../scripts" && pwd -P)
q() { printf '%q' "$1"; }
exec tmux -S "$TMPDIR/tmux.sock" -f /dev/null new-session -s "$name" -c "$PWD" \
  "export PATH=$(q "$scripts"):\$PATH TMPDIR=$(q "$TMPDIR"); $(printf '%q ' "$@") > $(q "$TMPDIR/$name.out"); echo \$? > $(q "$TMPDIR/$name.code")"
