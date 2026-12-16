#!/bin/bash
# Regression test: ask-choose.sh and ask-multi.sh must not wait on stdin when
# options are passed as arguments. Claude Code can hand a command a stdin that
# is not a TTY yet never reaches EOF, which made the scripts hang before gum ran.
#
# Usage: tests/stdin-test.sh

set -uo pipefail

SKILL="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"

root=$(mktemp -d)
trap 'rm -rf "$root"' EXIT
SCRIPTS="$root/skills/advanced-ask/scripts"
stub_dir="$root/skills/interactive-tmux/scripts"
mkdir -p "${SCRIPTS%/*}" "$stub_dir"
cp -R "$SKILL/scripts" "${SCRIPTS%/*}/"
cat > "$stub_dir/run-interactive.sh" <<'STUB'
#!/bin/bash
# Stand-in for the tmux runner: answer with the first option after "--".
while [[ $# -gt 0 && "$1" != "--" ]]; do shift; done
echo "$2"
STUB
chmod +x "$stub_dir/run-interactive.sh"

failures=0

# Runs the command with a stdin pipe held open for 30s; passes if it answers within 3s.
expect_answer() {
    local name="$1" expected="$2"
    shift 2
    local out="$root/out"
    : > "$out"
    (sleep 30 | "$@" > "$out" 2>&1) 2>/dev/null &
    local pid=$!
    for _ in $(seq 30); do
        [[ -s "$out" ]] && break
        sleep 0.1
    done
    pkill -P "$pid" 2>/dev/null
    kill "$pid" 2>/dev/null
    wait "$pid" 2>/dev/null
    if [[ ! -s "$out" ]]; then
        echo "FAIL $name: still waiting on stdin after 3s"
        failures=$((failures + 1))
    elif [[ "$(cat "$out")" != "$expected" ]]; then
        echo "FAIL $name: expected '$expected', got '$(cat "$out")'"
        failures=$((failures + 1))
    else
        echo "ok   $name"
    fi
}

expect_answer "ask-choose with args ignores open stdin" "Red" \
    "$SCRIPTS/ask-choose.sh" --header "Pick" Red Green
expect_answer "ask-multi with args ignores open stdin" "Red" \
    "$SCRIPTS/ask-multi.sh" --header "Pick" Red Green

piped=$(printf '%s\n' Blue Green | "$SCRIPTS/ask-choose.sh" --header "Pick")
if [[ "$piped" == "Blue" ]]; then
    echo "ok   ask-choose still reads piped options when given no args"
else
    echo "FAIL ask-choose piped options: got '$piped'"
    failures=$((failures + 1))
fi

exit "$failures"
