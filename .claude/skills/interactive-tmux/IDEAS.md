# Ideas

Candidate future directions for this skill and for a sibling `tmux` skill it
would build on — under consideration, not commitments. SKILL.md and
references/architecture.md describe what is built today; this file holds what
might come next. Most entries trace back to a hand-driven probe of Claude Code
2.1.318 on 2026-11-04, in which an agent drove a second Claude Code TUI from a
detached tmux session with a twelve-line driver written on the spot. Nothing
here is ordered by priority.

## interactive-tmux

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
  what was typed. Scrubbing the environment for a nested Claude Code (`drive start --
  env -u ...`, which keeps the call matching the tmux skill's `allowed-tools`
  rule) also belongs to the fixture.
- **A composed `step` verb** (type, wait, screen) is a fixture helper, not a
  tmux primitive.
