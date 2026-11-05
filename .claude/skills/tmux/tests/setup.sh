#!/bin/bash
# shellcheck disable=SC2034 # the test documents read these variables
# Sourced by setup.md, which every test document prepends. Requires scrut's TESTDIR and TMPDIR.

DRIVE=$(cd "$TESTDIR/../scripts" && pwd -P)/drive
FIXTURES=$(cd "$TESTDIR/fixtures" && pwd -P)

# Every case is a fresh shell that inherits scrut's environment, so an unset would not outlive this
# case: the variables are emptied instead. With TMUX_TMPDIR pointing at the document's temp directory,
# neither bare tmux nor drive can reach a server outside it.
export TMUX='' TMUX_PANE='' TMUX_TMPDIR="$TMPDIR"
export TERM=xterm-256color
STATE_ROOT="$TMUX_TMPDIR/drive-$UID"

drv() { tmux -u -L drive -f /dev/null "$@"; }

# within SECS CMD...: run CMD, killed by SIGALRM after SECS, so a hang exits 142 instead of stalling.
within() { perl -e 'alarm shift; exec @ARGV' "$@"; }

# until_screen NAME PATTERN [SECS]: poll the pane until a line matches the grep pattern. On timeout,
# print the screen and fail.
until_screen() {
  local name=$1 pattern=$2 tries=$(( ${3:-5} * 10 ))
  while [ "$tries" -gt 0 ]; do
    drv capture-pane -p -J -S - -t "=$name:" 2>/dev/null | grep -q -- "$pattern" && return 0
    sleep 0.1
    tries=$((tries - 1))
  done
  echo "timed out waiting for '$pattern' in $name:"
  drv capture-pane -p -J -S - -t "=$name:" 2>&1 | sed '/^$/d'
  return 1
}

# shellcheck disable=SC2009 # the full command line is the output, which pgrep -l does not print
list_wait_for() { ps -axo pid,command | grep "[w]ait-for" | grep -- "-L drive" | sort; }
# The wait-for processes running before this document started, so leftovers reports only new ones.
list_wait_for > "$TMPDIR/wait-for.before"
new_wait_for() { list_wait_for | comm -13 "$TMPDIR/wait-for.before" -; }

# leftovers: sessions, state directories and wait-for processes this document left behind, or clean.
# shellcheck disable=SC2012 # session names are restricted to [A-Za-z0-9_-]
leftovers() {
  local found=
  if drv ls >/dev/null 2>&1; then echo "sessions: $(drv ls -F '#S' | tr '\n' ' ')"; found=1; fi
  if [ -n "$(ls -A "$STATE_ROOT" 2>/dev/null)" ]; then echo "state: $(ls "$STATE_ROOT" | tr '\n' ' ')"; found=1; fi
  if [ -n "$(new_wait_for)" ]; then echo "wait-for: $(new_wait_for)"; found=1; fi
  [ -n "$found" ] || echo clean
}

# until_dead NAME [SECS]: poll until the session's program has exited, then print its exit status.
until_dead() {
  local name=$1 tries=$(( ${2:-5} * 10 ))
  while [ "$tries" -gt 0 ]; do
    [ "$(drv display -p -t "=$name:" '#{pane_dead}' 2>/dev/null)" = 1 ] && {
      drv display -p -t "=$name:" 'dead status=#{pane_dead_status}'
      return 0
    }
    sleep 0.1
    tries=$((tries - 1))
  done
  echo "timed out waiting for $name to exit"
  return 1
}

mode_of() { perl -e 'printf "%o\n", (stat shift)[2] & 07777' "$1"; }

# no_ghost CHANNEL...: signal each channel, then wait on it. A waiter left registered on the server
# would swallow the signal, and a stale latch would be toggled off by it; either way the wait blocks,
# and the channel is reported. Needs the server to be running.
no_ghost() {
  local channel bad=
  for channel in "$@"; do
    drv wait-for -S "$channel"
    within 2 tmux -u -L drive -f /dev/null wait-for "$channel" || bad="$bad $channel"
  done
  echo "${bad:+ghost or latch on:}${bad:-no ghosts}"
}
