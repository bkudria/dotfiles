This file describes the dotfiles repo rooted at `~`. It also loads in the projects beneath `~`, where none of it applies.

## The repo is public

It is published at https://github.com/bkudria/dotfiles, so every commit is a publication. Before each commit, screen what it would publish: file contents, file names and the commit message. Never commit:

- credentials or secrets;
- personal or work details, and work-specific tools or configuration;
- anything that would help an attacker, a social engineer or an identity thief;
- internal hostnames;
- throwaway scripts, work in progress and experimental changes;
- ephemeral or constantly changing data, such as caches.

`~/CLAUDE.local.md`, untracked, names the specifics to keep out. When the user says something is private, add it there and say so. When unsure whether something is on the list, or when a file can't be screened (binary, too large, blocked by a read rule), ask before committing it.

What stays out goes here instead:

- Never publishable, or ephemeral: ignore it, in `.gitignore`, or in `.git/info/exclude` when the entry's name itself gives something away.
- Throwaway, in progress or experimental: leave it untracked or unstaged.
- A private detail a tracked file needs: put it in an ignored file the tracked one loads, as `.gitconfig` loads `~/.gitconfigs/`. Where the format can't load another file, leave the change unstaged and ask.

Report anything on the list that is already tracked or committed, and change nothing. Undoing is the user's: never revert, discard or rewrite a change unless explicitly asked.

## Committing and pushing

Commit in place on `develop`: no worktree, no PR.

Ask before the first commit that adds something new: a new standalone thing, such as a script, a skill or a tool's configuration, or a new capability in something already tracked. New means new to the repo, so a file that has sat untracked counts. A yes covers later commits to that thing in the same task; a different new thing, or a later task, asks again. A request that already says to commit it is the answer. On a no, leave it uncommitted, or ignore it if the user says it should never be published. Tests, evals, fixes, documentation and refactors of what is already tracked need no question. When unsure whether a change counts as new, ask.

Push only when asked; an explicit ask to push is the confirmation a push to `develop` needs. Before pushing, screen the outgoing commits against the list above; if any fails, report it and don't push.

Stage by explicit path, never `git add -A` or `git add .`: the tree usually carries unrelated modifications, and untracked dotfiles are not ignored by default.

## What git tracks

`.gitignore` is an allowlist for everything except top-level dotfiles. A new file at a non-hidden top-level path, under `.claude/` outside `skills/`, or in a new directory under `.config/` stays ignored until `.gitignore` gains an exception for it.

## Tests

A skill's `tests/setup.md` says how to run its suite (advanced-ask: each `tests/*-test.sh`). Hammerspoon: `.hammerspoon/run_tests.sh`. SurfingKeys: `npm test` in `.surfingkeys.d`. The statusline: `scrut test .config/ccstatusline/tests`.
