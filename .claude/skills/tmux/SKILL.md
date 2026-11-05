---
name: tmux
description: Drive an interactive program or TUI in a private tmux server - start it, type text, send keys, stop it. Use when a program needs a terminal, prompts for input, or must be driven by keyboard.
allowed-tools: Bash(${CLAUDE_SKILL_DIR}/scripts/drive *)
---

# Tmux

Drive an interactive terminal program directly: launch it in a detached session on a private tmux server, send it exact text and named keys, and stop it. The user never sees the pane unless they attach to watch.

## Dependencies

| Dependency | Version | Notes |
|---|---|---|
| `tmux` | 3.3 or later | Runs a private server (`tmux -L drive`); the default server is never touched |
| `bash` | 3.2 or later | `drive` runs under `/bin/bash` |
| `perl` | any | Ships with macOS and most Linux distributions |

## When to Use

- A program prompts for input (wizards, menus, `y/n` confirmations, REPLs) and has no non-interactive flag
- A command misbehaves without a TTY and must run in a real terminal
- Testing or reproducing what a TUI does when keys arrive

To show the user a picker and collect their choice, use `interactive-tmux` instead: there the person answers, here the agent does.

## drive

Every operation goes through `${CLAUDE_SKILL_DIR}/scripts/drive`. Its help is the reference:

```!
${CLAUDE_SKILL_DIR}/scripts/drive --help
```

## Example

```bash
drive=${CLAUDE_SKILL_DIR}/scripts/drive
name=$("$drive" start --name release -- bin/release-wizard)
"$drive" type "$name" '2'
"$drive" key "$name" Enter
"$drive" stop "$name"
```

Always `stop` a started session, including after a failure.
