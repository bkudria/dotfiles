# Execution model

How scrut runs a test document: processes, shell state, directories, environment, streams, exit codes, timeouts and custom shells. The `scrut` blocks in this file run top to bottom as one test document, so later test cases rely on state set by earlier ones.

## Contents

- Shell state between test cases
- Working directory and TMPDIR
- Environment variables
- stdin, stdout and stderr
- Exit codes
- Timeouts
- Newlines
- Custom shell
- Fixtures, setup and teardown
- Cram documents

## Shell state between test cases

In a Markdown test document, each shell expression runs in a new bash process. Before the expression runs, bash sources a state file written when the previous test case ended, so these carry forward:

- exported and unexported shell variables
- functions and aliases (scrut turns on `shopt -s expand_aliases`)
- `set -o` and `shopt` options
- the current directory and the `pushd` stack

The state is written from an `EXIT` trap, so it is saved even when the expression ends with `exit N`.

```scrut
$ export GREETING=hello; count=0
> shout() { printf '%s!\n' "$1"; }
> alias greet='shout "$GREETING"'
> set -o pipefail
> mkdir sub && cd sub && touch made-in-sub
```

```scrut
$ count=$((count + 1)); echo "$count $(basename "$PWD")"
> greet
> [[ -o pipefail ]] && echo pipefail
> cd ..
1 sub
hello!
pipefail
```

Exceptions:

| Test case | Reads earlier state | Passes state on | Notes |
|---|---|---|---|
| `detached: true` | yes | no | stdout and stderr are discarded; output and exit code are not validated |
| `mode: interactive` | no | no | Runs `<shell> -c <expression>` in a terminal, in the document's working directory, ignoring earlier `cd` |
| Cram document | n/a | n/a | One bash process runs every test case (see Cram documents) |

```scrut {detached: true}
$ export LEAKED=yes; touch "$TMPDIR/detached-ran"
```

```scrut {wait: {timeout: 5s, path: detached-ran}}
$ echo "LEAKED=${LEAKED-unset} GREETING=$GREETING"
LEAKED=unset GREETING=hello
```

```scrut {mode: interactive}
$ echo "GREETING=${GREETING-unset}"
@ GREETING=unset
```

Scrut's own variables (`TESTDIR`, `TMPDIR`, `SCRUT_TEST` and the fixed ones below) are set in interactive test cases as usual. Pass other values an interactive test case needs through its `environment` test case configuration or set them inside its shell expression. Values set through `environment` on a non-interactive test case also enter the shell state and carry forward (see configuration.md).

## Working directory and TMPDIR

Each test document gets a fresh, empty working directory under the system temp directory (`execution.XXXX/<document file name>`). All its test cases share it, and scrut deletes it after the document finishes, whether it passed or failed. `$TMPDIR` is a second per-document directory (`execution.XXXX/__tmp`), also deleted afterwards; `mktemp` uses it automatically. By default, different documents do not share either directory.

```scrut
$ ls; ls "$TMPDIR"
sub
detached-ran
```

Two flags change this (both on `scrut test` and `scrut update`):

| Flag | Effect |
|---|---|
| `--work-directory DIR` | Every document runs directly in DIR, so documents see each other's files. DIR is not cleaned up. `$TMPDIR` becomes a per-document `DIR/temp.XXXX`, which is removed |
| `--keep-temporary-directories` | Keeps the `execution.*` and `temp.*` directories under the system temp directory for inspection. Conflicts with `--work-directory` |

## Environment variables

Set by scrut for every test case:

| Variable | Value |
|---|---|
| `TESTDIR` | Absolute directory of the test document (of the including document for prepended and appended test cases) |
| `TESTFILE` | File name of the test document |
| `TESTSHELL` | Canonical path of the shell running the expressions, symlinks resolved (default bash: `/bin/bash`) |
| `TMPDIR` | Per-document scratch directory, removed after the document |
| `SCRUT_TEST` | `<document path>:<line of the $ line>`, where the document path starts with the path passed to scrut (`docs/one.md:4` for `scrut test docs`); the intended way for a CLI to detect it runs under scrut. Empty in Cram documents |
| `SHELL` | Same as `TESTSHELL` |
| `LANG`, `LANGUAGE`, `LC_ALL` | `C` |
| `TZ` | `GMT` |
| `COLUMNS` | `80` |
| `CDPATH`, `GREP_OPTIONS` | empty |
| `CRAMTMP`, `TMP`, `TEMP` | Cram documents and `--cram-compat` only: `CRAMTMP` is the parent of the working directory (or the `--work-directory` DIR); `TMP` and `TEMP` equal `TMPDIR` |

```scrut
$ echo "$TESTFILE"; echo "$LANG $LANGUAGE $LC_ALL $TZ $COLUMNS"
> [[ $SHELL == "$TESTSHELL" ]] && echo same-shell
execution-model.md
C C C GMT 80
same-shell
```

```scrut
$ echo "$SCRUT_TEST"
.*execution-model\.md:[0-9]+ (regex)
```

A test case's `environment` test case configuration cannot override the fixed values above:

```scrut {environment: {TZ: EST}}
$ echo "$TZ"
GMT
```

An `export` inside a shell expression does override them, and the new value then persists through the shell state into later test cases (only `SCRUT_TEST` is reset each time). Scope such changes to one command, `TZ=UTC date`, or restore the value afterwards:

```scrut
$ export TZ=UTC
```

```scrut
$ echo "$TZ"; export TZ=GMT
UTC
```

Scrut itself reads `SCRUT_DEFAULT_SHELL`: it replaces `/bin/bash` as the default shell, for bash installed in a non-standard location.

## stdin, stdout and stderr

Beyond the stream rule in SKILL.md: Cram documents default to `combined`, and the `output_stream` values behave as follows.

```scrut {output_stream: stderr}
$ echo to-stdout; echo to-stderr >&2
to-stderr
```

```scrut {output_stream: combined}
$ echo first; echo second >&2
first
second
```

With `combined`, both streams go into one pipe in the order the program writes them, and that order is not guaranteed: a program that buffers stdout can emit it after later stderr lines. Match such output with quantified glob or regex lines, or test the streams in separate test cases.

Scrut feeds the expression to bash through stdin, so stdin of a test case is not a terminal and is not empty: a command that reads stdin consumes the remaining lines of the expression. Give such commands explicit input (`printf 'y\n' | cmd`, `cmd < "$TESTDIR/input.txt"`, `cmd < /dev/null`), or use `mode: interactive` for programs that prompt (see modes.md).

## Exit codes

Beyond the exit code rules in SKILL.md: in Markdown, `set -e` makes the expression stop at the first failure, but the option is part of the shell state and stays on for every later test case in the document. Prefer `&&` chains, or confine `set -e` to a subshell. In a Cram document a failing command under `set -e` ends the shell instead (see Cram documents).

```scrut
$ ( set -e; false; echo unreachable )
[1]
```

When a test case exits with the skip code from SKILL.md (80), the test cases of that document that already ran are reported as skipped too, and scrut still exits 0. The code is configurable with the test case configuration key `skip_document_code` (see configuration.md).

Exit codes of `scrut` itself:

| Code | Meaning |
|---|---|
| 0 | Success, including when every document was skipped and when no documents were found (an empty directory, a path filtered out by the suffix globs) |
| 50 | `scrut test` found at least one failed test case (output mismatch, wrong exit code, timeout) |
| 1 | Error: parse error, missing path, Cram document aborted, `scrut update --replace` prompt without a terminal |
| 2 | Command-line usage error |

`scrut update` exits 0 whether or not it rewrote anything.

## Timeouts

| Limit | Set with | Default | Scope |
|---|---|---|---|
| `total_timeout` | front matter `total_timeout: 30s`, or `--timeout-seconds N` (overrides it; `0` = unlimited) | 15m | All test cases of one document, including prepended and appended ones and `wait` time |
| Per test case | test case configuration `timeout: 10s` | none | One shell expression; Markdown only |

A test case runs for at most the smaller of its `timeout` and what remains of `total_timeout`. When either runs out, that test case fails with `timeout in execution`, the rest of its document is skipped, and other documents still run; `scrut test` exits 50.

````markdown
```scrut {timeout: 2s}
$ my-cli --wait-for-server
```
````

## Newlines

With the Markdown default `keep_crlf: false`, scrut turns CRLF into LF in the output before matching. With `keep_crlf: true` (the Cram default), the carriage return stays and has to be matched with an `(escaped)` line.

```scrut
$ printf 'one\r\ntwo\r\n'
one
two
```

```scrut {keep_crlf: true}
$ printf 'one\r\n'
one\r (escaped)
```

## Custom shell

Scrut supports bash 3.2 or later only. The shell is chosen, highest precedence first, by `--shell PATH`, the front matter key `shell: PATH` (whole document), `SCRUT_DEFAULT_SHELL`, then `/bin/bash`. A bare name such as `bash` is looked up in `PATH`.

Scrut starts the shell without arguments and writes a script to its stdin; the script restores the shell state, runs the expression and saves the state again. A custom shell is therefore usually a bash wrapper that does its own setup and then runs stdin in the same process:

```bash
#!/bin/bash
export PATH="/opt/my-cli/bin:$PATH"
source /dev/stdin
```

Functions and variables the wrapper defines are available to every test case. The wrapper does not suit `mode: interactive` test cases, which run `<shell> -c <expression>` in a terminal: `source /dev/stdin` then waits for terminal input until the test case times out.

## Fixtures, setup and teardown

- Read fixtures from `$TESTDIR`, the directory of the test document: `my-cli parse "$TESTDIR/fixtures/input.json"`. Fixtures next to the documents keep tests off the network.
- Write scratch files to `$TMPDIR` or the working directory; both start empty and are removed afterwards.
- For setup shared within a document, use a first test case that defines functions, aliases or exported variables (as the first test case in this file does), or sources a script: `source "$TESTDIR/setup.sh"`.
- For setup or teardown shared across documents, list the shared documents under the `prepend` and `append` front matter keys; their semantics and traps are in configuration.md.

```scrut
$ test -f "$TESTDIR/$TESTFILE" && echo "document found through TESTDIR"
document found through TESTDIR
```

## Cram documents

A Cram document runs all its test cases in one bash process, so state flows without a state file, and:

- There is no per-test-case timeout; only `total_timeout` applies.
- `set -e` followed by a failing command, or a bare `exit N` (other than the skip code), ends the shell: scrut reports `aborted executions` for the document and exits 1. Write `(exit 3)` to produce an exit code, and leave `set -e` out.
- `expand_aliases` is off; run `shopt -s expand_aliases` before relying on aliases.
- Output defaults to `combined` with CRLF kept; `SCRUT_TEST` is empty and `CRAMTMP`, `TMP`, `TEMP` are set.
- `--cram-compat` makes Markdown documents run the same way and sets the Cram variables.
