# Ideas

Candidate future directions for this skill and for a sibling `tmux` skill it
would build on — under consideration, not commitments. SKILL.md and
references/architecture.md describe what is built today; this file holds what
might come next. Most entries trace back to a hand-driven probe of Claude Code
2.1.318 on 2026-11-04, in which an agent drove a second Claude Code TUI from a
detached tmux session with a twelve-line driver written on the spot. Nothing
here is ordered by priority.

## Decided, not yet built

- **Split into a `tmux` skill and this one.** Decided 2026-11-04. The scripts
  here exist so a human can type into a TUI and the agent gets its stdout: a
  pane split off the user's window, a FIFO and runner loop, gum sizing, one
  active interaction. Driving a TUI the other way round — the agent types and
  reads against a detached session nobody is attached to — had no home. The
  `tmux` skill at ~/.claude/skills/tmux holds the `drive` script, with start,
  type, key, screen, wait and stop on a private `tmux -L drive` server, plus a
  scrut suite, a short tmux-for-scripting reference and two craboodle
  scenarios (run unsandboxed, since the sandbox denies PTYs and tmux's
  socket): an agent drives an arrow-key wizard to its result, and wires a
  terminal-only shell's ready hook to a channel so it reads a total only after
  a silent step ends. interactive-tmux depends on it in prose only: its
  runtime scripts do not change, and its own test suite needs no driver.

  The dependency graph stays acyclic (advanced-ask depends on
  interactive-tmux, which depends on tmux), and advanced-ask's hard-coded path
  into this skill keeps working. One consumer is waiting: the hook-probe
  fixture recorded in scuttlerun's IDEAS.md.

## interactive-tmux

- **Landscape sizing.** In a landscape window the computed height never
  applies: `-l` is passed only in portrait and `resize-pane -y` is a silent
  no-op on a side-by-side pane, so gum gets a full-height pane with a
  `--height` meant for a short one; the 5-row floor in gum-sizing.sh is
  unreachable, since padding alone is 6 (tests/sizing.md pins both). A fix
  starts from a failing case in tests/, which otherwise pins current
  behaviour only.
- **Rejected for the session lifecycle.** An owner-PID file with dead-owner
  reaping (heuristic for subshell callers) and timeouts on the `-done` wait
  (a human taking minutes is correct; timeouts belong in the driver).
  Also rejected: moving session-lib.sh's lifecycle code into the tmux skill.
  drive signals through files on its own private server, not with `wait-for`
  on the user's, so only an id generator and a pid check would be shared, and
  sharing them would turn a dependency stated in prose into one these scripts
  load at runtime.

## tmux skill (driver primitives)

- **Claude Code knowledge stays in the fixture.** `drive wait` returns when
  the driven program signals a channel by appending a line to
  `$DRIVE_CHANNELS/<channel>`, falling back to silence. Signals are counted in
  files rather than sent over tmux `wait-for`, whose latch a second signal
  clears and whose killed waiters swallow later signals. For Claude Code the
  signals come from the fixture's own hooks (Stop for
  idle; PreToolUse on AskUserQuestion or ExitPlanMode, and PermissionRequest,
  for attention), and a short settle after Stop remains because Stop fires
  before the final repaint. Silence reads a repainting prompt as busy, so
  measure the idle prompt's repaint rate before trusting a `--stable`
  threshold. The UserPromptSubmit hook's prompt, not the screen, confirms
  what was typed. Scrubbing the environment for a nested Claude Code (`env -u
  ... drive start`) also belongs to the fixture.
- **Session names agents make up collide.** Every caller shares one
  `-L drive` server, and SKILL.md asks for a specific name with a few random
  characters. In eval runs agents picked suffixes such as k4z, k4q and k4x,
  reused k4z across scenarios, and once copied the example name verbatim.
  `start` refuses a taken name, so a clash costs a retry, not a wrong session,
  as long as the commands after `start` are chained with `&&`. Letting drive
  add the random part would end clashes, but like generated names it means
  later commands must use the name `start` prints, so one-call
  `start && wait && screen` chains would have to capture it first.
- **Agents hold drive's path in a variable.** Every eval rep wrote
  `D=<path>; $D start ...` although SKILL.md says a path in a variable does
  not match the skill's `allowed-tools` rule. Evals run with permissions
  bypassed, so they cannot see the prompt a real session would show.
- **A composed `step` verb** (type, wait, screen) is a fixture helper, not a
  tmux primitive.
