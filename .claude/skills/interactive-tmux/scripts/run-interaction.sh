#!/bin/bash
# run-interaction.sh - Run a command in an existing interaction pane
#
# Usage: run-interaction.sh <interaction-id> <command> [args...]
# Returns: command output to stdout
# Exit: same exit code as the command
#
# For gum choose/filter commands, automatically resizes the interaction pane
# and injects --height to match the number of options.
#
# Example:
#   result=$(run-interaction.sh "$id" gum choose "a" "b" "c")

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
source "$SCRIPT_DIR/gum-sizing.sh"
source "$SCRIPT_DIR/session-lib.sh"

if [[ $# -lt 2 ]]; then
    echo "Usage: run-interaction.sh <interaction-id> <command> [args...]" >&2
    exit 1
fi

interaction_id="$1"
shift

# Get interaction directory
if [[ ! -f "/tmp/$interaction_id.dir" ]]; then
    echo "Error: Interaction '$interaction_id' not found" >&2
    exit 1
fi

interaction_dir=$(cat "/tmp/$interaction_id.dir")

if [[ ! -d "$interaction_dir" ]]; then
    echo "Error: Interaction directory not found" >&2
    exit 1
fi

pane_id=$(cat "$interaction_dir/pane_id" 2>/dev/null || true)
if ! session_alive "$interaction_id"; then
    release_session "$interaction_id"
    echo "Error: Interaction pane '$pane_id' is no longer alive" >&2
    exit 1
fi

# Dynamic sizing for gum commands: resize pane + inject --height
cmd_args=("$@")
if calculate_gum_sizing "$@"; then
    # Resize the interaction pane
    tmux resize-pane -t "$pane_id" -y "$pane_lines" 2>/dev/null || true
    fit_gum_height "$(tmux display-message -p -t "$pane_id" '#{pane_height}' 2>/dev/null || echo "$pane_lines")"
    # Inject --height for choose/filter commands
    if [[ -n "${gum_height:-}" ]]; then
        inject_gum_height "$gum_height" "$@"
        cmd_args=("${injected_args[@]}")
    fi
fi

# Build the command string with proper quoting
cmd=""
for arg in "${cmd_args[@]}"; do
    cmd+="$(printf '%q ' "$arg")"
done

# Send command to the FIFO
echo "$cmd" > "$interaction_dir/cmd_fifo"

# Wait for completion
tmux wait-for "${interaction_id}-done"

# The runner writes exit_code only when the command finishes, so without it
# the interaction ended under the command. 130 is gum's code for an aborted
# prompt, which callers already treat as no answer.
if [[ ! -f "$interaction_dir/exit_code" ]]; then
    echo "interactive-tmux: interaction $interaction_id ended before the command finished" >&2
    exit 130
fi

cat "$interaction_dir/result"
exit "$(cat "$interaction_dir/exit_code")"
