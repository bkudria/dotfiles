#!/bin/bash
# Every ask-*.sh script prints its usage for --help, without opening a prompt.
#
# Usage: tests/help-test.sh

set -uo pipefail

SCRIPTS="$(cd "$(dirname "${BASH_SOURCE[0]}")/../scripts" && pwd)"

fake_home=$(mktemp -d)
trap 'rm -rf "$fake_home"' EXIT
stub_dir="$fake_home/.claude/skills/interactive-tmux/scripts"
mkdir -p "$stub_dir"
cat > "$stub_dir/run-interactive.sh" <<'STUB'
#!/bin/bash
# Stand-in for the tmux runner: say that a prompt opened, with its arguments.
echo "PROMPT OPENED: $*"
STUB
chmod +x "$stub_dir/run-interactive.sh"

failures=0
report() {
    local name="$1" problem="$2"
    if [[ -z "$problem" ]]; then
        echo "ok   $name"
    else
        echo "FAIL $name: $problem"
        failures=$((failures + 1))
    fi
}

for script in "$SCRIPTS"/ask-*.sh; do
    name=$(basename "$script")
    for flag in --help -h; do
        output=$(HOME="$fake_home" "$script" "$flag" < /dev/null 2>/dev/null)
        status=$?
        problem=""
        if [[ "$output" == *"PROMPT OPENED"* ]]; then
            problem="opened a prompt"
        elif [[ $status -ne 0 ]]; then
            problem="exited $status"
        elif [[ "$output" != "$name - "* || "$output" != *"Usage: $name"* ]]; then
            problem="printed no usage"
        elif [[ "$output" == *"set -"* ]]; then
            problem="printed code after the usage"
        fi
        report "$name $flag" "$problem"
    done
done

offered=$(HOME="$fake_home" "$SCRIPTS/ask-choose.sh" --header "Which flag?" --version --help < /dev/null 2>&1)
problem=""
[[ "$offered" == *"PROMPT OPENED"*"--version"*"--help"* ]] || problem="got '$offered'"
report "ask-choose.sh still offers an option named --help after other arguments" "$problem"

exit "$failures"
