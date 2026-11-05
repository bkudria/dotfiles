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
  active interaction. Driving a TUI the other way round — the agent types with
  `send-keys` and reads with `capture-pane`, against a detached session nobody
  is attached to — has no home. The probe loaded this skill and could not use
  it: it splits the current window and blocks until the wrapped command exits,
  which a Claude TUI never does. Shape: a `tmux` skill holding a curated
  tmux-for-scripting reference (sessions, `send-keys -l`, `capture-pane -p
  -S`, `wait-for`, `pipe-pane`, `remain-on-exit`, pane options, gotchas) plus
  generic detached-session driver scripts — start, send, type, key, screen,
  wait, stop — with no Claude Code knowledge. interactive-tmux would depend on
  it in prose only: its runtime scripts do not change, and its test suite
  (tests/, added 2026-11-05) needs no driver, because scrut's interactive mode
  supplies the keystrokes and waits and a stub gum covers the rest. One
  consumer from day one: the hook-probe fixture (recorded in scuttlerun's
  IDEAS.md). Not chosen: a detached mode inside session-lib.sh (an inverse
  contract bolted onto a skill built for user-facing TUIs) and a fixture-local
  script (copied by every future probe). Moving the genuinely shared lifecycle
  code (unique ids, pointer files, pane liveness, wait-for signalling,
  kill-before-cleanup — about thirty lines of session-lib.sh) into the tmux
  skill waits until the lifecycle fixes below land. Constraints for the build:
  skillcraft's Create flow wants craboodle evals before a skill counts as
  created, and craboodle's sandbox denies PTYs and tmux's socket, so the tmux
  skill's scenarios run with the sandbox disabled, decided per scenario. The
  dependency graph stays acyclic (advanced-ask depends on interactive-tmux,
  which depends on tmux), and advanced-ask's hard-coded path into this skill
  keeps working.
## interactive-tmux

- **Self-healing lifecycle.** Each fix starts from a failing case in tests/,
  which today pins current behaviour only. (a) destroy_session writes
  `__EXIT__` into the FIFO with a plain redirect after only a `-p` check; when
  the runner has already died the open blocks forever and the trailing `||
  true` cannot help. This is the root cause of the leak the one-off path's
  EXIT trap cannot prevent (bash runs that trap on SIGTERM; only SIGKILL or a
  hang inside destroy_session leaks): kill the pane first, then close the
  FIFO, or guard the write with the runner's PID. A stale
  `/tmp/interaction-13667-9090.dir` from 2026-10-31 is the evidence. (b) The
  active-interaction slot is `set-environment -g`, server-wide, so two Claude
  Code sessions in one tmux server share one slot; key it by a pane option on
  `$TMUX_PANE` instead, derivable inside advanced-ask's scripts since their
  auto-detection relies on it. (c) run-interactive.sh's delegation path checks
  only that the pointer file exists, never pane liveness (run-interaction.sh
  does), so a stale slot makes every call fail instead of self-healing: reap
  pointers whose pane is gone. (d) Fail fast on an empty `split-window`
  result. (e) The SKILL.md reference table's "eval rationale" row refers to
  bash `eval`, not an eval suite; rename it. (f) Outside tmux, create_session
  writes the pointer file, directory and FIFO before its first tmux call, and
  errexit is off inside the `$(...)` that calls it, so the failing tmux calls
  do not stop it: start-interaction.sh exits 1 only at its own set-environment
  and leaves the residue behind (tests/errors.md pins this). (g) In a
  landscape window the computed height never applies: `-l` is passed only in
  portrait and `resize-pane -y` is a silent no-op on a side-by-side pane, so
  gum gets a full-height pane with a `--height` meant for a short one; the
  5-row floor in gum-sizing.sh is unreachable, since padding alone is 6
  (tests/sizing.md pins both). Rejected on review: an owner-PID file with
  dead-owner reaping (heuristic for subshell callers) and timeouts on the
  `-done` wait (a human taking minutes is correct; timeouts belong in the
  driver).
## tmux skill (driver primitives)

- **A real wait verb.** The probe's driver had a `wait` that polled every two
  seconds for spinner words; it was never used, and every step slept a fixed 4
  to 30 seconds for turns the footer reported as 2 to 8 seconds, about 290 of
  626 seconds. Shape: `wait [--channel NAME] [--stable MS] [--timeout S]` with
  distinct exit codes for idle, attention and timeout. Primary path: block on
  a `tmux wait-for` channel the driven program signals (run with a deadline,
  since wait-for has no timeout); verified on tmux 3.7b that a signal sent
  before any waiter latches, so an early signal is never lost. For Claude Code
  the signal comes from the fixture's own hooks (Stop for idle; PreToolUse on
  AskUserQuestion or ExitPlanMode, and PermissionRequest, for attention), which
  is fixture knowledge, not tmux's. Fallback, and the default without a
  channel: silence detection with no UI strings — a capture-pane hash
  unchanged for `--stable` ms, or `#{window_activity}` stable across two
  polls. Silence measures output, not state: a long quiet Bash tool reads as
  idle and a repainting prompt as busy, so measure the idle prompt's repaint
  rate before trusting a threshold; a dialog waiting for input is also silent,
  which is the state the driver wants. Drain channels before each send; a
  short settle after the signal remains because Stop fires before the final
  repaint.
- **Screen as new lines since the last call.** The probe retuned its tail
  size nineteen times by trial, captured mostly chrome at six lines, needed a
  45-line full-pane capture for one long dialog, and fell back to the child's
  JSONL when content scrolled off. Shape: capture the whole scrollback
  (`capture-pane -p -J -S -`, history limit raised at start) anchored on the
  stored `#{history_size}`; strip trailing whitespace, blank lines and rule
  lines made only of box-drawing characters; print the new tail. `--all`
  prints the visible pane (dialogs redraw in place, so a delta can miss them);
  `--history` the whole scrollback. Filtering stays structural, never
  wording-based. Never read typed input from the screen: prompt-suggestion
  ghost text was indistinguishable from typed input in four captures; the
  driven program's own record (for Claude Code, the UserPromptSubmit hook's
  prompt) is the truth. A composed `step` verb (send, wait, delta) is a
  fixture helper, not a tmux primitive.
- **Launch conventions the driver should carry.** Unique session names instead
  of a fixed name with kill-on-start; `remain-on-exit on` chained in the same
  `new-session` call (a separate call races a fast exit) so the final screen
  survives the program's exit, replacing a `; sleep 600` keep-alive;
  `#{pane_dead}` and `#{pane_dead_status}` to learn that the child exited and
  how; `pipe-pane -o` recording into a per-session state dir; a stop that
  kills only its own session and is idempotent; an EXIT-trap contract like
  run-interactive.sh's; all verb docs in `--help`, with the skill stating only
  when an agent should drive a TUI itself. Scrubbing the environment for a
  nested Claude Code is not tmux's concern; it lives with the hook-probe
  fixture.
