#!/bin/bash
# shellcheck disable=SC2034 # the test documents read these variables
# Sourced by setup.md, which every test document prepends. Requires scrut's TESTDIR and TMPDIR.

IT_SCRIPTS=$(cd "$TESTDIR/../scripts" && pwd -P)
IT_TMP="$TMPDIR"
IT_SOCK="$IT_TMP/tmux.sock"
IT_STUB_BIN="$IT_TMP/stub-bin"

# The suite may run from inside tmux. Every case is a fresh shell that inherits scrut's environment, so
# an unset would not outlive this case: the variables are emptied instead, and bare tmux is pointed at a
# directory where no server runs, so a script run straight from the test shell cannot reach the host's.
export TMUX='' TMUX_PANE='' TMUX_TMPDIR="$IT_TMP"
export TERM=xterm-256color

# tmux against this document's private server, ignoring the host's configuration.
tmx() { tmux -S "$IT_SOCK" -f /dev/null "$@"; }

# Pointer files, /tmp/interaction-*.dir, are the scripts' only global state. Their session directories
# come from mktemp, which on macOS ignores TMPDIR, so a run's own pointer files can only be told apart by
# listing the directory before the run starts.
list_pointers() { ls /tmp/interaction-*.dir 2>/dev/null; }
# snapshot_pointers NAME: record the pointer files that exist before run NAME.
snapshot_pointers() { list_pointers > "$IT_TMP/$1.pointers"; }
# leaked NAME: the pointer files that appeared since run NAME was snapshotted, or a line saying none did.
leaked() {
  [ -f "$IT_TMP/$1.pointers" ] || { echo "no pointer snapshot for $1"; return; }
  local new
  new=$(list_pointers | comm -13 "$IT_TMP/$1.pointers" -)
  if [ -n "$new" ]; then echo "$new"; else echo "no new pointer files"; fi
}
snapshot_pointers setup

# Stub gum: appends its arguments to $STUB_RECORD.args and the geometry of the pane it runs in to
# $STUB_RECORD.pane, prints $STUB_OUTPUT and exits $STUB_EXIT.
mkdir -p "$IT_STUB_BIN"
cat > "$IT_STUB_BIN/gum" <<'STUB'
#!/bin/bash
printf '%s\n' "$*" >> "$STUB_RECORD.args"
tmux display-message -p -t "$TMUX_PANE" "#{pane_id} top=#{pane_top} left=#{pane_left} size=#{pane_width}x#{pane_height} window=#{window_width}x#{window_height} panes=#{window_panes} nested=${INTERACTIVE_TMUX_PANE:-0}" >> "$STUB_RECORD.pane"
printf '%s\n' "$STUB_OUTPUT"
exit "$STUB_EXIT"
STUB
chmod +x "$IT_STUB_BIN/gum"

# in_session NAME WIDTH HEIGHT CODE: run shell CODE in a detached session of that size with the stub gum
# first on PATH. stdout, stderr and the exit code land in $TMPDIR/NAME.out, NAME.err and NAME.code; the
# stub records to $TMPDIR/NAME.args and NAME.pane. STUB_OUTPUT and STUB_EXIT set at call time reach the
# stub. Wait for the run with a `wait: {timeout: 10s, path: NAME.code}` test case configuration.
# The stub runs in a pane the scripts split off, which inherits the session environment and the
# caller's PATH but nothing else from the caller, so the stub's settings travel as session variables.
in_session() {
  local name=$1 width=$2 height=$3 code=$4
  cat > "$IT_TMP/$name.sh" <<SCRIPT
export PATH="$IT_STUB_BIN:\$PATH"
cd "$PWD"
{
$code
} > "$IT_TMP/$name.out" 2> "$IT_TMP/$name.err"
echo \$? > "$IT_TMP/$name.code"
SCRIPT
  snapshot_pointers "$name"
  tmx new-session -d -s "$name" -x "$width" -y "$height" \
    -e "TMPDIR=$IT_TMP" -e "STUB_RECORD=$IT_TMP/$name" \
    -e "STUB_OUTPUT=${STUB_OUTPUT:-stub-choice}" -e "STUB_EXIT=${STUB_EXIT:-0}" \
    "bash '$IT_TMP/$name.sh'"
}

# one_off NAME WIDTH HEIGHT CMD...: in_session running CMD through run-interactive.sh.
one_off() {
  local name=$1 width=$2 height=$3
  shift 3
  in_session "$name" "$width" "$height" "'$IT_SCRIPTS/run-interactive.sh' $(printf '%q ' "$@")"
}

# result NAME: the recorded exit code and stdout of a run, on one line.
result() { echo "code=$(cat "$IT_TMP/$1.code") out=[$(cat "$IT_TMP/$1.out")]"; }
