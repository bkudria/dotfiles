#!/bin/bash
# session-lib.sh - Shared session lifecycle (create/destroy pane + runner)
#
# Source this file to get: create_session, destroy_session, release_session,
# session_alive, runner_alive, active_interaction, set_active_interaction
#
# Usage:
#   source "$(dirname "${BASH_SOURCE[0]}")/session-lib.sh"
#   id=$(create_session "-l 15")   # optional size_flag
#   destroy_session "$id"

# The pane option naming the caller's active interaction. It lives on the
# caller's pane, not the server, so each Claude Code session in one tmux
# server keeps its own interaction.
INTERACTION_OPTION=@interactive-tmux-interaction

# Run a pane-option command against the caller's pane. Without -t, tmux picks
# the window's active pane, which becomes the interaction pane once it opens.
caller_pane_option() {
    local command="$1"
    shift
    tmux "$command" -p ${TMUX_PANE:+-t "$TMUX_PANE"} "$@"
}

# Print the id of the caller's active interaction, or nothing.
active_interaction() {
    caller_pane_option show-options -qv "$INTERACTION_OPTION" 2>/dev/null || true
}

# Record <id> as the caller's active interaction.
set_active_interaction() {
    caller_pane_option set-option "$INTERACTION_OPTION" "$1"
}

# Run a tmux command that opening a pane depends on. On failure, print one
# line naming this tool and tmux's first complaint, and return 1.
pane_step() {
    local output
    if ! output=$(tmux "$@" 2>&1); then
        echo "interactive-tmux: could not open a pane: ${output%%$'\n'*}" >&2
        return 1
    fi
    printf '%s\n' "$output"
}

# Create a new interactive session: tmux pane + runner loop + FIFO.
# Args: [size_flag] - optional tmux split-window size flag (e.g. "-l 15")
# Stdout: session ID
# Returns 0 on success, 1 on error.
create_session() {
    local size_flag="${1:-}"

    # Generate unique ID ($BASHPID is the actual subshell PID, unlike $$ which is inherited)
    local id="interaction-${BASHPID:-$$}-$RANDOM"

    # Determine split direction from terminal aspect ratio
    local width height char_ratio=2 split_flag
    width=$(pane_step display-message -p ${TMUX_PANE:+-t "$TMUX_PANE"} '#{pane_width}') || return 1
    height=$(pane_step display-message -p ${TMUX_PANE:+-t "$TMUX_PANE"} '#{pane_height}') || return 1
    if [ "$width" -gt $((height * char_ratio)) ]; then
        split_flag="-h"
    else
        split_flag="-v"
    fi

    # Create temp dir and pointer
    local dir
    dir=$(mktemp -d)
    echo "$dir" > "/tmp/$id.dir"
    save_layout "$dir"

    # Create command FIFO
    mkfifo "$dir/cmd_fifo"

    # Write runner script
    cat > "$dir/runner.sh" << 'RUNNER_EOF'
#!/bin/bash
export INTERACTIVE_TMUX_PANE=1
interaction_dir="$1"
interaction_id="$2"

# If the pane dies unexpectedly, signal done so callers don't hang
trap 'tmux wait-for -S "${interaction_id}-done" 2>/dev/null' EXIT

# Signal that we're ready
tmux wait-for -S "${interaction_id}-ready"

window_in_view() {
    [[ "$(tmux display-message -p -t "$TMUX_PANE" '#{window_active_clients}')" -gt 0 ]]
}

# Main loop - read and execute commands from FIFO
while true; do
    if ! read -r cmd < "$interaction_dir/cmd_fifo"; then
        break  # FIFO EOF
    fi

    clear
    window_in_view || printf '\a'
    rm -f "$interaction_dir/result" "$interaction_dir/exit_code"

    set +e
    __result=$(eval "$cmd")
    exit_code=$?
    set -e

    printf '%s' "$__result" > "$interaction_dir/result"
    echo "$exit_code" > "$interaction_dir/exit_code"

    # Signal completion (clear EXIT trap signal so we don't double-signal)
    tmux wait-for -S "${interaction_id}-done"
done

# Disable the EXIT trap since we're exiting cleanly
trap - EXIT
RUNNER_EOF
    chmod +x "$dir/runner.sh"

    # Create the pane
    local pane
    # shellcheck disable=SC2086
    if ! pane=$(pane_step split-window ${TMUX_PANE:+-t "$TMUX_PANE"} $split_flag $size_flag -P -F '#{pane_id} #{pane_pid}' "$dir/runner.sh" "$dir" "$id"); then
        rm -rf "$dir" "/tmp/$id.dir"
        return 1
    fi
    echo "${pane% *}" > "$dir/pane_id"
    echo "${pane#* }" > "$dir/runner_pid"

    # Wait for the runner to be ready
    tmux wait-for "${id}-ready"

    echo "$id"
}

# Destroy a session: end the runner, kill pane, clean up files.
# Args: <id>
# Returns 0 always (idempotent).
destroy_session() {
    local id="$1"

    # Look up dir
    if [[ ! -f "/tmp/$id.dir" ]]; then
        return 0  # already cleaned up
    fi

    local dir
    dir=$(cat "/tmp/$id.dir")

    # End the runner's whole process group, not just its pane: bash defers a
    # hangup until its foreground command returns, so a prompt nobody answers
    # would keep the runner alive.
    if runner_alive "$dir"; then
        kill -TERM -- "-$(cat "$dir/runner_pid")" 2>/dev/null || true
    fi

    # Kill the pane
    if [[ -f "$dir/pane_id" ]]; then
        local pane_id
        pane_id=$(cat "$dir/pane_id")
        tmux kill-pane -t "$pane_id" 2>/dev/null || true
    fi
    restore_layout "$dir"

    # Clean up
    rm -f "/tmp/$id.dir"
    rm -rf "$dir" 2>/dev/null || true

    # Release a caller still waiting for a command. The runner's EXIT trap
    # does this too, but a runner killed outright never runs it, and killing
    # the pane can cut the trap short.
    tmux wait-for -S "${id}-done" 2>/dev/null || true

    return 0
}

# Clear the caller's active interaction if it is <id>, then destroy the
# session.
# Args: <id>
release_session() {
    local id="$1"
    if [[ "$(active_interaction)" == "$id" ]]; then
        caller_pane_option set-option -u "$INTERACTION_OPTION" 2>/dev/null || true
    fi
    destroy_session "$id"
}

# Succeeds when session <id> can still run commands: its pane exists and its
# runner is running. A pane alone is not enough, since remain-on-exit keeps a
# pane open after its process dies.
# Args: <id>
session_alive() {
    local id="$1" dir
    [[ -f "/tmp/$id.dir" ]] || return 1
    dir=$(cat "/tmp/$id.dir")
    [[ -d "$dir" ]] && runner_alive "$dir" &&
        tmux list-panes -t "$(cat "$dir/pane_id")" &>/dev/null
}

# Record the window the session's pane will split, its layout and its panes,
# so the rows the pane borrows from other panes can be given back.
# Args: <dir>
save_layout() {
    local dir="$1" window
    window=$(tmux display-message -p ${TMUX_PANE:+-t "$TMUX_PANE"} '#{window_id}' 2>/dev/null) || return 0
    {
        echo "$window"
        tmux display-message -p -t "$window" '#{window_layout}'
        tmux list-panes -t "$window" -F '#{pane_id}' | xargs
    } > "$dir/layout" 2>/dev/null
}

# Put back the layout save_layout recorded. A window whose panes have changed
# since is left as it is, because tmux would apply the old layout to whichever
# panes now hold those positions.
# Args: <dir>
restore_layout() {
    local dir="$1" window layout panes
    { read -r window && read -r layout && read -r panes; } < "$dir/layout" 2>/dev/null || return 0
    [[ "$(tmux list-panes -t "$window" -F '#{pane_id}' 2>/dev/null | xargs)" == "$panes" ]] || return 0
    tmux select-layout -t "$window" "$layout" 2>/dev/null || true
}

# Succeeds when <dir>'s runner is still running. Matching the command line
# guards against the pid having been reused by another process.
# Args: <dir>
runner_alive() {
    local dir="$1" pid
    pid=$(cat "$dir/runner_pid" 2>/dev/null || true)
    [[ -n "$pid" && "$(ps -o command= -p "$pid" 2>/dev/null)" == *"$dir/runner.sh"* ]]
}
