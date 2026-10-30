---
name: scrut
description: "Scrut CLI snapshot-testing reference for writing, running, and debugging scrut test documents: Markdown files whose scrut code blocks pair a shell command with its expected output. Use when creating or editing scrut tests (.md, .markdown, or .scrut files containing scrut blocks), adding CLI tests to a project whose test suite runs scrut test, reading scrut test failure diffs, updating expectations with scrut update, generating tests with scrut create, choosing output expectations (equal, glob, regex, escaped, no-eol, quantifiers, interpolated variables), setting front matter or test case configuration (timeouts, environment, output_stream, fail_fast, detached, wait), testing interactive prompts or TUIs with interactive mode, validating JSON output against a schema, producing JUnit reports from scrut in CI, or editing Cram .t files in projects that run scrut."
---

# Scrut

Scrut tests CLI programs by running shell commands from Markdown documents and comparing their output with the expected lines written below them. Documents scrut 0.5.0; run `scrut --version` — modes, `interpolated`, `%` test case configuration lines and the junit renderer need 0.5.0.

## When to Use

- Writing, editing, or debugging scrut test documents
- Interpreting `scrut test` failures or regenerating expectations with `scrut update`
- Testing interactive programs or JSON output with scrut's validation modes
- Maintaining Cram `.t` files in a project that runs scrut

## Terms

- Test document: a file of test cases (Markdown `.md`/`.markdown`/`.scrut`, or Cram `.t`/`.cram`).
- Test case: one fenced block tagged `scrut`, optionally titled by the paragraph or heading just above it (only lines starting with a letter, or `#` headings, count as titles).
- Shell expression: the command on the `$ ` line, plus any `> ` continuation lines (a bare `>` is an empty continuation line).
- Test document configuration: the YAML front matter. Test case configuration: one block's settings, on the fence line or in `%` lines.
- Output expectation: each line after the shell expression other than an `[N]` exit code; an optional `(kind)` or `(kind+quantifier)` suffix sets how it matches.

## Workflow

1. Start a new suite with a smoke test that the binary runs (`mytool --version > /dev/null`), then add one test document per behavior, with a title above each test case, since titles name test cases in failure output and JUnit reports.
2. Write new tests as Markdown, since Cram is scrut's legacy format and its blank expected lines need two-space indentation that editors strip. Edit existing `.t` files in place, in Cram syntax; convert them with `scrut update --convert markdown` only when asked.
3. Run `scrut test <path>` after every edit to a test document. Check the `Result:` line's counts, since a run that finds no test cases still exits 0.
4. Read each failure block: `-` lines were expected but missing, `+` lines are unexpected output, unmarked lines matched. An exit code mismatch is reported instead of the output diff.
5. Decide which side is wrong. A regression means fixing the program; an intended behavior change means fixing the output expectation.
6. Edit the output expectation by hand when only a line or two change, or when the document has `%` lines, `mode: jsonschema` or `mode: interactive` test cases, or `prepend`. Otherwise run `scrut update --replace --assume-yes <document>` on the affected documents only, because it bakes the current output, bugs included, into the expectations.
7. Review `git diff` of each updated document and restore anything `scrut update` rewrote or dropped (scrut 0.5.0 behavior: `% key: value` lines, `mode: jsonschema` schemas, `mode: interactive` directives, `interpolated` variable references, and exit code failures rewritten with stdout plus `[N]` even under `output_stream: stderr`; see `references/cli-workflows.md`).
8. Run `scrut test` again until it reports 0 failed.

## Rules for every test case

- Put one shell expression in each block; a second `$ ` line becomes an output expectation. Join steps with `&&` or `> ` continuation lines instead.
- Markdown test cases check stdout only. To check stderr, set `output_stream: stderr` (or `combined`), or append `2>&1` to the shell expression, not both, since `2>&1` leaves stderr empty.
- Write a non-zero expected exit code as `[N]` on its own line. Only digits are accepted, so there is no "any exit code" form; end the expression with `|| true` to accept any.
- The exit code is that of the last command in the shell expression (`false; true` exits 0); chain with `&&` so earlier failures count.
- Test cases in a document run in order and share shell state (variables, functions, aliases, current directory) and one temporary working directory. Interactive-mode test cases share the working directory and scrut's variables such as `TESTDIR`, but neither inherit nor pass on shell state; detached test cases do not pass on shell state either.
- Tag every fenced block in a test document with a language; a bare fence is a parse error that aborts the whole scrut run (exit 1), including other documents.
- Write `#` comments only above the `$ ` line; below it they are output expectations.
- Put test case configuration on the fence line, as in `scrut {timeout: 10s}`; it survives `scrut update`, while `% key: value` lines do not in 0.5.0.
- In output mode, glob and regex output expectations match the whole line (regex is anchored as `^…$`); in Markdown, glob has no escape for literal `*` or `?`.
- Exit with code 80 to skip every test case in the document, e.g. `[ "$(uname)" = Darwin ] || exit 80` to run a document only on macOS.

## Quick reference

| Output expectation | Matches |
|---|---|
| `text` or `text (equal)` | the line exactly |
| `text* (glob)` | `*` any characters, `?` one character |
| `v\d+\.\d+ (regex)` | Rust regex, whole line, no look-around or backreferences |
| `a\tb (escaped)` | escapes such as `\t`, `\x1b`; trailing newline optional |
| `prompt> (no-eol)` | last line with no trailing newline |
| `(?)`, `(*)`, `(+)` suffix, e.g. `item* (glob+)` | 0–1, 0 or more, 1 or more consecutive lines |
| `[2]` | expected exit code 2 (default 0) |

| Test case configuration key | Use |
|---|---|
| `output_stream: stderr` / `combined` | check stderr, or both streams (Markdown default `stdout`) |
| `timeout: 10s` | per test case limit; a timeout ends the document |
| `environment: {NAME: value}` | env vars, set literally with no `$VAR` expansion |
| `interpolated: true` | expand `$VAR` in output expectations (scrut 0.5.0 behavior: `${VAR}` works only for names of letters and digits, not `_`) |
| `fail_fast: true` | skip the rest of the document if this test case fails |
| `mode: output` (default) / `interactive` / `jsonschema` | match output lines; drive a PTY with directives; or check stdout against a JSON Schema written as YAML |
| `detached: true` | background process; output and exit code not checked |

## Example

This document's own test cases run with `scrut test SKILL.md`. A shell function stands in for the program under test; real tests call the project's binary, e.g. `"$TESTDIR"/../bin/tool`.

Define the stand-in CLI.

```scrut
$ greet() {
>   [ $# -gt 0 ] || { echo "usage: greet NAME" >&2; return 2; }
>   printf 'Hello, %s!\n' "$1"
>   date '+sent %Y-%m-%d'
> }
```

Greets by name, with a date that changes every day.

```scrut
$ greet Alice
Hello, Alice!
sent \d{4}-\d{2}-\d{2} (regex)
```

Accepts any name.

```scrut
$ greet "$(uname -s)" | head -n 1
Hello, *! (glob)
```

Prints usage on stderr and exits 2 without a name.

```scrut {output_stream: stderr}
$ greet
usage: greet NAME
[2]
```

Files written by one test case are visible to the next.

```scrut
$ greet Bob > greeting.txt && head -n 1 greeting.txt
Hello, Bob!
```

```scrut
$ cat greeting.txt
Hello, Bob!
sent * (glob)
```

## CLI

Run `scrut <create|test|update> --help` for options. Traps the help text does not reveal:

- `-r` means `--renderer` on `scrut test` but `--replace` on `scrut update`; write the long names.
- `scrut update --replace` without `--assume-yes` fails with `not a terminal` in non-interactive shells.
- `-P`/`-A` (prepend/append) consume every following path, leaving 0 tests and exit 0; use the `prepend`/`append` front matter keys instead.
- `scrut test` exits 0 when it finds no documents and 50 when a test case fails (all codes in `references/execution-model.md`); `scrut update` exits 0 even when it rewrote files.
- `scrut create` executes its command; put `--` before a command that has flags (`scrut create -- mytool --version`).
- `scrut update --convert markdown dir/old.t` writes `old.md` into the current directory, not next to the source.

## Reference files

| File | Contents | Read when |
|---|---|---|
| `references/output-expectations.md` | kinds, quantifiers, escaping, multi-line matching, interpolation, reading failure output | writing non-trivial output expectations or decoding a failure |
| `references/configuration.md` | front matter and test case keys with types and defaults, both syntaxes, precedence | setting any configuration key |
| `references/execution-model.md` | shell state, working directory, `TESTDIR`/`TMPDIR` and other env vars, streams, exit codes, timeouts, custom shell | tests interfere with each other, need fixtures, or depend on environment |
| `references/modes.md` | `mode: interactive` directives and keys; `mode: jsonschema` | testing prompts, TUIs, or JSON output |
| `references/cli-workflows.md` | update/create behavior and the 0.5.0 update hazards, renderers, JUnit in CI, file discovery, install, completions | running scrut beyond a plain `scrut test`, or setting it up |
| `references/cram.md` | Cram syntax and traps, editing `.t` in place, `--cram-compat`, conversion | a scrut project has `.t`/`.cram` documents, or runs `scrut test --cram-compat` |

## Dependencies

- `scrut` 0.5.0 or later on `PATH`. Install a prebuilt binary from the GitHub releases page, the upstream install script, or `cargo install scrut` (crates.io can lag GitHub releases; `cargo install --git https://github.com/facebookincubator/scrut --tag v0.5.0 scrut` builds a specific tag). Details in `references/cli-workflows.md`.
