This file describes the dotfiles repo rooted at `~`. It also loads in the projects beneath `~`, where none of it applies.

## Committing and pushing

Commit in place on `develop`: no worktree, no PR. Push only when asked; an explicit ask to push is the confirmation a push to `develop` needs.

Stage by explicit path, never `git add -A` or `git add .`: the tree usually carries unrelated modifications, and untracked dotfiles are not ignored by default.

## What git tracks

`.gitignore` is an allowlist for everything except top-level dotfiles. A new file at a non-hidden top-level path, under `.claude/` outside `skills/`, or in a new directory under `.config/` stays ignored until `.gitignore` gains an exception for it.

## Tests

A skill's `tests/setup.md` says how to run its suite (advanced-ask: each `tests/*-test.sh`). Hammerspoon: `.hammerspoon/run_tests.sh`. SurfingKeys: `npm test` in `.surfingkeys.d`. The statusline: `scrut test .config/ccstatusline/tests`.
