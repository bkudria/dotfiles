#!/bin/bash
# The ask-*.sh scripts run prompts through interactive-tmux, which they must
# find beside their own skill directory, wherever HOME points.
#
# Usage: tests/runner-path-test.sh

set -uo pipefail

SKILL="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"

root=$(mktemp -d)
trap 'rm -rf "$root"' EXIT
mkdir -p "$root/home" "$root/skills/advanced-ask" "$root/skills/interactive-tmux/scripts"
cp -R "$SKILL/scripts" "$root/skills/advanced-ask/"
for runner in run-interactive start-interaction end-interaction; do
    cat > "$root/skills/interactive-tmux/scripts/$runner.sh" <<STUB
#!/bin/bash
echo "$runner" >> "$root/calls"
echo answer
STUB
    chmod +x "$root/skills/interactive-tmux/scripts/$runner.sh"
done

failures=0
expect_calls() {
    local expected="$1" script="$2"
    shift 2
    : > "$root/calls"
    local errors
    errors=$(HOME="$root/home" "$root/skills/advanced-ask/scripts/$script" "$@" 2>&1 >/dev/null < /dev/null)
    local calls
    calls=$(tr '\n' ' ' < "$root/calls")
    if [[ "$calls" == "$expected " ]]; then
        echo "ok   $script"
    else
        echo "FAIL $script: expected '$expected', called '${calls% }' ${errors:+($errors)}"
        failures=$((failures + 1))
    fi
}

expect_calls "run-interactive" ask-choose.sh Red Green
expect_calls "run-interactive" ask-multi.sh Red Green
expect_calls "run-interactive" ask-filter.sh Red Green
expect_calls "run-interactive" ask-input.sh --header Name
expect_calls "run-interactive" ask-write.sh --header Notes
expect_calls "run-interactive" ask-confirm.sh "Proceed?"
expect_calls "run-interactive" ask-file.sh "$root"
expect_calls "start-interaction run-interactive end-interaction" ask-form.sh \
    --inline '{"questions": [{"question": "Name?", "type": "input", "key": "name"}]}'

exit "$failures"
