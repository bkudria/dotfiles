#!/bin/bash
# Every ask-*.sh script prints its usage for --help, without opening a prompt.
#
# Usage: tests/help-test.sh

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
        output=$("$script" "$flag" < /dev/null 2>/dev/null)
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

offered=$("$SCRIPTS/ask-choose.sh" --header "Which flag?" --version --help < /dev/null 2>&1)
problem=""
[[ "$offered" == *"PROMPT OPENED"*"--version"*"--help"* ]] || problem="got '$offered'"
report "ask-choose.sh still offers an option named --help after other arguments" "$problem"

exit "$failures"
