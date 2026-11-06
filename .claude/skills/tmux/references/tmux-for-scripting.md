# tmux for Scripting

Traps met when scripting tmux from outside a pane, each observed on tmux 3.7b. Most fail silently: a lost character, a missed signal, a stale environment. `drive` avoids every one, partly by not using tmux for the job at all; read this when driving tmux directly or changing `drive`.

---

## wait-for Channels

| Behaviour | Consequence |
|---|---|
| `wait-for -S C` with no waiter latches C; the next `wait-for C` returns at once | A signal sent before the waiter starts is not lost |
| The latch serves one waiter; a second `wait-for C` blocks | Each signal answers one wait |
| A second `-S` on a latched channel clears it (signals 1 and 3 latch; 2 and 4 unlatch) | Never clear a channel with a bare `-S`: drain it by waiting with a deadline instead |
| One `-S` releases every pending waiter and leaves nothing latched | Several watchers of one channel all wake |

### Ghost Waiters

Killing a blocked `wait-for` client (SIGTERM, SIGKILL or a `perl` alarm) leaves its registration on the server. That ghost swallows the next `-S` on the channel, so the next real waiter blocks. A ghost goes away after absorbing exactly one signal.

| Rule | How |
|---|---|
| Never enforce a deadline by killing `wait-for` | Poll the waiter's pid; at the deadline, release it with `wait-for -S C` and `wait` on its pid |
| Redirect each background waiter's stdio and wait on explicit pids | A waiter holding stdout open hangs a surrounding `$(...)` |
| Put waiters in their own process group | A signal to the script's group then cannot kill a waiter mid-wait and leave a ghost |

### Why drive Counts Signals in Files

`drive` does not use `wait-for`. Its programs append a line to `$DRIVE_CHANNELS/C`, and `wait` compares each channel's line count with the count it last used up.

| `wait-for` problem | With counted lines |
|---|---|
| Two signals before a wait toggle the latch off, so the wait misses both | Any count above the used-up one returns the channel |
| A deadline needs background waiters that must be released, never killed, or they turn into ghosts | Polling a file holds nothing on the server; an interrupted wait leaves nothing behind |
| Clearing a stale latch takes a timed drain, which races a signal arriving mid-drain | Using up signals is writing the current count |
| Channel names are global to the server, so `a` + `b-c` and `a-b` + `c` collide | Each session's channels live in its own state directory |

---

## send-keys

| Input | Result |
|---|---|
| Any argument ending in `;` | Parsed as a command separator, even after `-l --`: `foo;` sends `foo`, `;` sends nothing, `x;;` sends `x;` |
| `-l '-n'` | Fails: `unknown flag -n`. `-l -- '-n'` sends it |
| A newline inside `-l` text | Arrives as LF (0x0a), not Enter (CR, 0x0d) |
| An unknown key name such as `Entr` | Sent as the literal text `Entr`, exit 0 |
| `-H` followed by hex bytes | Sends exactly those bytes; no parsing of `;`, `-` or key names |

Send text as hex: `send-keys -t =NAME: -H $(printf %s "$text" | od -v -An -tx1)`. Converting LF to `0d` first makes a newline press Enter.

| Trap | Fix |
|---|---|
| Without `-v`, `od` prints a repeated 16-byte row as `*` | Always pass `-v` |
| A command line over about 1000 bytes fails with `command too long` | Send the hex in chunks of a few hundred bytes |

### Key Names

| Key | Bytes | Key | Bytes |
|---|---|---|---|
| `Enter`, `C-m` | `0d` | `C-c` | `03` |
| `C-j`, `KPEnter` | `0a` | `C-d` | `04` |
| `Tab` | `09` | `Escape` | `1b` |
| `BSpace` | `7f` | `M-x` | `1b 78` |
| `Space` | `20` | `F1` | `1b 4f 50` |
| `Up` | `1b 5b 41` | `Down` | `1b 5b 42` |

---

## Targets

| Form | Behaviour |
|---|---|
| `-t NAME` | Prefix match: `-t work` finds a session named `worker` |
| `-t =NAME` | Exact session match; use for `has-session`, `kill-session` |
| `-t =NAME:` | Exact match for pane commands; `send-keys -t =NAME` fails with `can't find pane` |
| `display -p -t =missing:` | Prints an empty line and exits 0; test existence with `has-session -t =NAME` |
| `kill-session -t =missing` | Exit 1, `can't find session` |

---

## Dead Panes

| Setting or format | Behaviour |
|---|---|
| `set -g remain-on-exit on` chained before `new-session` in one invocation | Keeps the pane even when the command exits at once |
| `#{pane_dead}` | `1` once the command has exited |
| `#{pane_dead_status}` | The exit status; empty when killed by a signal |
| `#{pane_dead_signal}` | The signal name, such as `kill` |
| Default `remain-on-exit-format` | Writes `Pane is dead (status N, <date>)` on the bottom row, which can scroll the first output line into history |
| `set -g remain-on-exit-format ''` | Writes nothing; the formats above still work |

---

## Scrollback and Capture

| Behaviour | Consequence |
|---|---|
| History beyond `history-limit` is trimmed as output arrives | Set `history-limit` before the session prints anything; raising it later cannot bring trimmed lines back |
| `capture-pane -J` joins wrapped rows: a 100-column line in a 40-column pane is 1 line, not 3 | Line counts of a `-J` capture are not row numbers |
| `-S N` is a row offset from the top of the visible area; negative reaches into history | Slice by row: store `history_size + cursor_y`, later capture `-J -S (stored - history_size)` |
| `\e[3J` resets `history_size` to 0 | A stored row position goes backwards, or, after enough new output, lands on unrelated text: keep a checksum of the rows above it and compare |
| `capture-pane -J -S R -E R+1` gives one line when row R wrapped into R+1, two otherwise | One tmux call per row probed; slow for long lines |
| `capture-pane -N` prints one line per row; its rows, whitespace removed, concatenate to the `-J` line they belong to | Captured together, the two give every line's first and last row |
| Output keeps arriving between separate tmux calls, so a `history_size` read in one call no longer fits a capture made in the next | Read the state and capture in one call (`display -p ... \; capture-pane ...`): the server runs its commands without taking in pane output between them |
| On the alternate screen (`#{alternate_on}` = 1), capture shows the alternate grid and adds no history | Row anchoring does not apply there |
| At the limit, `history_size` stops growing while output continues | Row anchoring stalls |

---

## Environment

| Behaviour | Consequence |
|---|---|
| The server keeps the environment of the client that started it; a later `FOO=b tmux new-session ...` still runs the command with the first `FOO` | A later caller's environment does not reach its program |
| Every session can read the server's environment (`show-environment -g`), and a `BASH_ENV` or `SHELLOPTS=xtrace` in it makes a bash launcher run that file or trace its exports, secrets included | Start tmux clients under `env -i` with only `HOME`, `PATH`, the locale, `TMUX_TMPDIR` and `TERM`, and launch through `env -u BASH_ENV -u ENV -u SHELLOPTS -u BASHOPTS -u PS4 bash --noprofile --norc`, which also covers a server something else started |
| `new-session -e VAR=value` sets a variable for that session | Works, but puts the value on the tmux command line, where a trailing `;` splits it |
| A trailing `;` on a command argument to `new-session` splits the tmux command line, and the words after it run as a new tmux command | User text must never reach tmux's argv |
| Inside the pane, `TMUX` names the private server's socket | A bare `tmux` command from the program reaches the driver's server |

`drive start` therefore writes a launch file (`STATE/run`) that exports the caller's environment and `exec`s the command, and tmux runs only `/bin/bash STATE/run`.
