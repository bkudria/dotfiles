---
name: tmux
description: Drive an interactive program or TUI in a private tmux server: start, type, send keys, read the screen, wait, stop. Use when a program needs a terminal, prompts for input, or must be driven by keys.
allowed-tools: Bash(${CLAUDE_SKILL_DIR}/scripts/drive *)
---

# Tmux

Drive an interactive terminal program directly: launch it in a detached session on a private tmux server, send it exact text and named keys, wait for it to answer, read what it printed, and stop it. The user never sees the pane unless they attach to watch.

## Dependencies

| Dependency | Version | Notes |
|---|---|---|
| `tmux` | 3.3 or later | Runs a private server (`tmux -L drive`); the default server is never touched |
| `bash` | 3.2 or later | `drive` runs under `/bin/bash` |
| `perl` | any | Ships with macOS and most Linux distributions |

---

## When to Use

- A program prompts for input (wizards, menus, `y/n` confirmations, REPLs) and has no non-interactive flag
- A command misbehaves without a TTY and must run in a real terminal
- Testing or reproducing what a TUI does when keys arrive

To show the user a picker and collect their choice, use `interactive-tmux` instead: there the person answers, here the agent does.

---

## drive

Every operation goes through `${CLAUDE_SKILL_DIR}/scripts/drive`. Its help documents every verb and its caveats:

```!
${CLAUDE_SKILL_DIR}/scripts/drive --help
```

---

## Example

Write `drive`'s full path, as shown here, at the start of every command, even though it repeats: the skill's `allowed-tools` rule matches only commands that begin with it, and any other form stops to ask the user's permission. That rules out holding the path in a variable (`D=...; $D start`) and putting `cd`, `export` or `NAME=value` in front of it. To set or hide the program's variables, run it through `env` after `--`: `start --name x -- env NAME=value prog`. Name the session with `--name`, so no command has to capture the generated name. Other agents may be driving programs on the same server, so make the name specific, such as the task plus a few random characters; a name already in use fails. Chain the commands that follow `start` in the same call with `&&`, so none of them reaches another caller's session when `start` fails.

```bash
${CLAUDE_SKILL_DIR}/scripts/drive start --name release-q7x -- bin/release-wizard &&
  ${CLAUDE_SKILL_DIR}/scripts/drive wait release-q7x &&
  ${CLAUDE_SKILL_DIR}/scripts/drive screen release-q7x
${CLAUDE_SKILL_DIR}/scripts/drive type release-q7x '2'
${CLAUDE_SKILL_DIR}/scripts/drive key release-q7x Enter
${CLAUDE_SKILL_DIR}/scripts/drive wait release-q7x
${CLAUDE_SKILL_DIR}/scripts/drive screen release-q7x
${CLAUDE_SKILL_DIR}/scripts/drive stop release-q7x
```

`type` does not press Enter: end the text with a newline, or follow it with `key NAME Enter`. Wait after every input before reading the screen. Always `stop` a started session, including after a failure.

A program that can say when it is done, such as a script the agent wrote or a wrapper around one, signals a channel by appending a line to a file, and `wait --channel` returns the moment it does instead of waiting for the screen to settle:

```bash
${CLAUDE_SKILL_DIR}/scripts/drive start --name tests-k2m -- sh -c 'make test; echo >> "$DRIVE_CHANNELS/done"; exec sh'
${CLAUDE_SKILL_DIR}/scripts/drive wait tests-k2m --channel done --timeout 600
${CLAUDE_SKILL_DIR}/scripts/drive screen tests-k2m
```

---

## Reference Files

| File | Read when |
|---|---|
| [references/tmux-for-scripting.md](references/tmux-for-scripting.md) | Scripting tmux directly instead of through `drive`, changing `drive`, or explaining why `drive` behaves as it does |
