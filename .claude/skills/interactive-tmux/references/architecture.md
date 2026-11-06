# Architecture

## Three-Path Design in run-interactive.sh

`run-interactive.sh` handles three mutually exclusive execution paths, checked in order:

### Path 1: Nesting Prevention (INTERACTIVE_TMUX_PANE)

When the `INTERACTIVE_TMUX_PANE` environment variable is set to `1`, the script is already running inside an interactive-tmux pane. This happens when an outer script (like `~/.claude/skills/advanced-ask/scripts/ask-choose.sh`) calls `run-interactive.sh` internally, and the outer script was itself wrapped in `run-interactive.sh`.

Instead of creating a nested pane, this path:
1. Calls `calculate_gum_sizing` to determine the correct pane size
2. Resizes its own pane, `$TMUX_PANE`, via `tmux resize-pane -y`
3. Injects `--height` for `gum choose`/`gum filter` commands, fitted by `fit_gum_height` to the rows the pane has after the resize
4. Runs the command directly via `exec` (replaces the current process)

The `INTERACTIVE_TMUX_PANE=1` variable is set by `runner.sh` (written by `session-lib.sh`) when the pane is created.

### Path 2: Active Interaction Delegation (@interactive-tmux-interaction)

When a persistent interaction is active (started via `start-interaction.sh`), the pane option `@interactive-tmux-interaction` on the caller's pane (`$TMUX_PANE`) holds the interaction ID. The slot lives on the caller's pane rather than in the server's global environment, so each Claude Code session in one tmux server has its own: a call from another pane never reaches this interaction, where its command would share one FIFO and one result file with this caller's. The scripts target `$TMUX_PANE` explicitly, because tmux would otherwise resolve the window's active pane, which is the interaction pane once it opens. The option disappears with the caller's pane. Subagents of one Claude Code session share its pane and therefore its slot.

This path reads that option and, if the interaction is still alive (`session_alive`: its pane exists and its runner is running), delegates to `run-interaction.sh` with the active interaction ID. This allows any script that calls `run-interactive.sh` to transparently reuse the existing pane. If the interaction is gone, for example because a human closed its pane or its agent never ended it, the call releases it (`release_session`), prints one line on stderr saying so, and continues as a one-off (Path 3), so a stale slot never breaks later calls.

### Path 3: One-Off Session Creation

When neither of the above conditions is met, a fresh tmux pane is created for this single command:
1. Calls `calculate_gum_sizing` to determine sizing (if applicable)
2. Detects the caller pane's orientation (landscape vs portrait) for split direction
3. Calls `create_session` from `session-lib.sh` to create the pane
4. Delegates to `run-interaction.sh` for command execution
5. Calls `destroy_session` to clean up (also registered as a trap)

## Gum Sizing (gum-sizing.sh)

### Pane Height Calculation

For `gum choose` and `gum filter` commands, the sizing logic dynamically calculates pane height based on the number and visual size of items:

1. **Count items**: Parse arguments after `gum choose/filter`, skipping flags and their values, to count the number of selectable items.
2. **Count visual lines**: For each item, count embedded newlines (multi-line items rendered with `--label-delimiter` occupy more than one terminal line). Use `printf '%s' "$item" | wc -l` for correct newline counting.
3. **Calculate desired height**: `visual_lines + padding` (padding = 6 lines for header, help line, prompt, and margins).
4. **Clamp**: Enforce a maximum of 80% of the caller's `#{window_height}`. No minimum is needed: one item plus padding is already 7 lines.

For other gum subcommands (`confirm`, `input`, `write`, `file`, `table`, `spin`), fixed or percentage-based pane heights are used. Commands other than gum get no sizing, and neither does gum when tmux cannot report the window height; opening the pane then reports the tmux failure.

This is the height the pane is resized toward. In a portrait split it is also passed to `split-window -l`. The pane can end up with a different height: a pane beside the caller is as tall as the caller's row, and tmux clamps a split to the rows the caller has before the resize grows it.

Growing a pane can take rows from panes the user arranged: a stacked pane takes them from the panes above it, and a side-by-side pane grows its whole row. The rows are only borrowed: `destroy_session` puts the window's layout back when the pane closes (see below).

### gum --height Conversion

The `gum --height` flag specifies the number of visible **items**, not terminal lines. `fit_gum_height` computes it from the rows the pane has after the resize, read back from tmux, rather than from the height it asked for. When items span multiple lines (e.g., items with descriptions via `--label-delimiter`):

```
gum_height = available_lines * item_count / visual_lines
```

Where `available_lines = pane_rows - padding`. For single-line items, `gum_height = available_lines` (1:1 mapping). The result is capped at the item count and is at least 1.

### inject_gum_height

After calculating `gum_height`, `inject_gum_height` inserts `--height <N>` into the argument list at position 2 (after `gum choose`/`gum filter`). If `--height` is already present in the arguments, the existing value is preserved.

## Session Lifecycle (session-lib.sh)

### Targeting the caller's pane

Every tmux call that measures, splits or resizes names its pane with `-t`: the caller's pane, `$TMUX_PANE`, which inside a prompt pane is the prompt pane itself, or, for a persistent interaction's commands, the interaction pane by its recorded id. Without a target, tmux acts on the active pane of the session's current window, which is wherever the user last moved focus, so a prompt would open beside the user's editor or in another window, sized from that pane. When `TMUX_PANE` is unset, as in a shell outside tmux, the calls carry no target.

### create_session

1. Generate a unique session ID: `interaction-${BASHPID}-$RANDOM`
2. Detect the caller pane's orientation: landscape (width > height * 2) splits horizontally (`-h`), portrait splits vertically (`-v`). These are the first tmux calls, made before anything is written, so outside tmux the call fails here with nothing to clean up
3. Create a temp directory and register it at `/tmp/<id>.dir`, then record the caller's window, its `#{window_layout}` and its pane ids in `<dir>/layout`
4. Create a FIFO at `<dir>/cmd_fifo` for command dispatch
5. Write `runner.sh` into the temp directory -- this script:
   - Sets `INTERACTIVE_TMUX_PANE=1` (enables Path 1 nesting prevention)
   - Signals readiness via `tmux wait-for -S <id>-ready`
   - Loops reading commands from the FIFO
   - Executes each command via `eval` (necessary because the command string arrives serialized through the FIFO with `printf '%q'` quoting applied by `run-interaction.sh`)
   - Rings the terminal bell before each command unless a client is showing its window (`#{window_active_clients}`, which also counts clients of grouped sessions), so a user looking at another window sees tmux flag this one in the status line
   - Removes the previous command's `<dir>/result` and `<dir>/exit_code` before each command, so a caller released early never reads an earlier answer
   - Writes stdout to `<dir>/result` and exit code to `<dir>/exit_code`
   - Signals completion via `tmux wait-for -S <id>-done`
   - Has an EXIT trap to signal `-done` if the pane dies unexpectedly
6. Open the tmux pane beside the caller's via `tmux split-window`, passing the runner script. If tmux refuses, for example because the window has no room for another pane, remove the temp directory and pointer file
7. Store the pane ID at `<dir>/pane_id` and the runner's pid (its pane's process, which leads its own process group) at `<dir>/runner_pid`
8. Wait for the runner's ready signal

When a tmux call in steps 2 or 6 fails, `create_session` prints one line, `interactive-tmux: could not open a pane: <tmux's first error line>`, and returns 1, so `start-interaction.sh` and a one-off `run-interactive.sh` exit 1 at once instead of waiting for a runner that never started.

### destroy_session

1. Send TERM to the runner's process group (the pid in `<dir>/runner_pid`, checked to still be this session's `runner.sh`). This ends the command it is running too: closing the pane alone would not, because bash defers a hangup until its foreground command returns. The runner's EXIT trap signals `-done`, which releases a waiting `run-interaction.sh`.
2. Kill the tmux pane via `tmux kill-pane -t <pane_id>`
3. Put back the recorded layout with `select-layout`, returning any rows the pane borrowed. If the window's panes have changed since, the layout is left as it is: tmux would apply the old layout to whichever panes now hold those positions. A resize the user made while the pane was open is undone too
4. Remove `/tmp/<id>.dir` and the temp directory
5. Signal `-done` itself, so a waiting caller is released even when the runner never ran its EXIT trap (killed outright, or cut short by the pane kill)

Idempotent: returns 0 if the session is already cleaned up.

### eval Usage

The runner script uses `eval "$cmd"` to execute commands received via the FIFO. This is required because `run-interaction.sh` serializes command arguments using `printf '%q'` quoting (shell-escaped), which must be re-interpreted by the shell to reconstruct the original argument list. The FIFO transports a single string, not an argument array, so `eval` is the correct mechanism to restore the original quoting.

## Interaction Lifecycle

Persistent interactions allow multiple commands to share a single pane:

1. **Start**: `start-interaction.sh` calls `create_session` and records the id in the caller's pane option `@interactive-tmux-interaction`
2. **Run commands**: Each call to `run-interactive.sh` from the same pane finds the option (Path 2) and delegates to `run-interaction.sh`, which:
   - Fails with exit 1 if the interaction is no longer alive, after releasing it
   - Resizes the pane if gum sizing applies
   - Serializes and sends the command through the FIFO
   - Waits for the `-done` signal
   - Reads result and exit code from the temp directory. With no exit code, the interaction ended before the command finished, because the runner removes it before each command and writes it only when the command returns: the caller prints `interactive-tmux: interaction <id> ended before the command finished` on stderr and exits 130, gum's code for an aborted prompt, so the cut-short command never reads as an answer
3. **End**: `end-interaction.sh` calls `release_session`, which clears the caller's pane option (only if it names this id) and calls `destroy_session`
