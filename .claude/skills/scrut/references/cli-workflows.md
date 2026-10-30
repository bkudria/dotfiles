# Scrut CLI workflows

The workflow loop and CLI traps in SKILL.md apply; for flags, run `scrut <create|test|update> --help`. This file adds what neither shows: what `scrut update` rewrites and loses, how `scrut create` builds an expression, which renderer fits which job, workarounds for the greedy prepend/append flags, and install details. scrut's exit codes are listed in execution-model.md.

## Contents

- Using scrut update
- scrut update semantics
- scrut 0.5.0 update hazards
- Live check of the update behavior
- scrut create
- Renderers and CI
- File discovery
- Flag traps
- Install and shell completions

## Using scrut update

- Name only the documents that failed, not a whole directory: update rewrites each document it is given as a whole, and every rewrite can trigger the 0.5.0 hazards below.
- An `unexpected exit code` failure block shows expected vs. actual code plus the captured STDOUT and STDERR, not an output diff.
- The `diff` renderer plus `patch` is a narrower alternative to update (see Renderers and CI).
- Generated output expectations are literal. Before committing, generalize lines that vary between runs (versions, timestamps, temp paths) with glob or regex output expectations.

## scrut update semantics

- Without flags, `scrut update doc.md` writes `doc.md.new` next to the original and leaves `doc.md` alone. The suffix is appended after the existing extension; `--output-suffix` changes it. `.new` files match neither discovery glob, so a later directory run ignores them.
- `--replace` (`-r`) writes back to the original file. Writing over any existing file asks `Overwrite existing document …? (y/n)`: always with `--replace`, and without it once a `.new` file exists. `--assume-yes` (`-y`) answers yes.
- Without a TTY that prompt fails with `ERROR scrut: Error: IO error: not a terminal`, exit 1, and nothing is written.
- A document whose regenerated content equals the original is not written and counts as unchanged. A document holding `%` lines, schemas or interactive directives never counts as unchanged, because regeneration drops them (see the hazards below). The changes are printed to stderr as failure blocks; stdout gets `Result: N document(s) of which U updated, S skipped and C unchanged`.
- The exit code is 0 whether or not files changed. A wrong output expectation is not an error for update; a timeout or parse error is (exit 1).
- Prose, headings, front matter, non-scrut code blocks and fence-line `{…}` test case configuration are kept verbatim.
- A passing test case is regenerated from its parsed output expectations, so glob, regex, escaped and quantified lines survive.
- In a failing test case, output expectations that still match are kept, including glob, regex and quantified ones. Each unmatched expectation and each unexpected output line is replaced with a literal line (with `(escaped)` or `(no-eol)` where needed).
- A changed exit code adds or updates the `[N]` line.

## scrut 0.5.0 update hazards

Each item is scrut 0.5.0 behavior, verified against the 0.5.0 binary; re-check after upgrading. Items 1 and 2 hit passing test cases too, and they fire even when no test case in the document failed: update regenerates every document it is given, so a document holding `%` lines, schemas or interactive directives is rewritten (and counted as updated) on every run.

1. `% key: value` test case configuration lines are dropped from every test case in the document, passing ones included. A test case that relied on `% output_stream: stderr` then checks stdout and fails. Fence-line `{…}` configuration survives, which is why it is the default for documents maintained with update.
2. In passing test cases, the `---` line and schema of `mode: jsonschema` and the directives (`@`, `|`, `^`, `!` lines) of `mode: interactive` are deleted.
3. A failing `mode: jsonschema` or `mode: interactive` test case aborts the update: `cannot generate json_schema testcase` (or `interactive`), exit 1, nothing written.
4. In an `interpolated: true` test case, lines that still match keep their `$VAR` references, but rewritten lines are literal output, so `$HOME/x` becomes `/Users/me/x`.
5. When a test case fails on its exit code, update discards all its output expectations and writes raw stdout plus `[N]`, even if the test case has `output_stream: stderr`. The test case still fails afterwards.
6. A document with `prepend` in its front matter is skipped (counted in `S skipped`; the reason only shows on a TTY). A document with only `append` is updated, but its appended test cases are not run during the update. Update the prepended or appended documents separately.

## Live check of the update behavior

The test cases below run when this file is tested, so they confirm the semantics and hazard 1 on the installed scrut. They use 4-backtick ````scrut fences because the embedded document contains its own 3-backtick fences; scrut treats either fence length as a test case.

````scrut
$ cat > stale.md <<'DOC'
> ```scrut
> % timeout: 10s
> $ printf 'v1.2\nok\n'
> v* (glob)
> fine
> ```
> DOC
````

`scrut update` without `--replace` leaves the original alone, keeps the matching glob line, rewrites the unmatched one, and drops the `%` line:

````scrut
$ scrut update stale.md && cat stale.md.new
Result: 1 document(s) of which 1 updated, 0 skipped and 0 unchanged
```scrut
$ printf 'v1.2\nok\n'
v* (glob)
ok
```
````

Without a TTY, the overwrite prompt fails and the file stays untouched:

````scrut
$ scrut update --replace stale.md
[1]
````

````scrut
$ grep -c '^% timeout' stale.md
1
````

## scrut create

`scrut create` executes the shell expression in a temporary directory, with the same environment variables as a test run, and prints a test document with one test case to stdout. For a multi-case document, concatenate several outputs or write the rest by hand.

- The generated test case records stdout only; pass `--combine-output` (or add `output_stream: stderr` by hand) when stderr matters.
- Arguments are joined with single spaces, so shell quoting is lost: `scrut create -- printf "%s\n" a b` records `$ printf %s\n a b` with output `anbn (no-eol)`. Pass the whole expression as one quoted string instead.
- A literal `exit N` in the expression aborts creation (`Error: aborted executions with exit code=N…`, exit 1). Use `(exit N)` or a command that fails; the generated test case gets `[N]`.
- `-` reads the expression from STDIN; several lines become one `$` line plus `>` continuation lines.
- `--output <path>` overwrites an existing file without a prompt.
- `--title` sets the `#` heading (default `Command executes successfully`), `--format cram` emits Cram, and `--combine-output` adds `{output_stream: combined}` to the fence.

```bash
scrut create --title 'jq prints its version' --output tests/smoke.md -- jq --version
scrut create 'printf "a b" | tr a z; (exit 2)' >> tests/edge.md
printf 'mycli init demo\nmycli status demo\n' | scrut create - > tests/status.md
```

Converting Cram documents with `scrut update --convert markdown` (on request only) is covered in cram.md.

## Renderers and CI

`scrut test --renderer <name>` (`-r` on test only) picks the stdout format:

| Renderer | Output | Use for |
|---|---|---|
| `auto`, `pretty` | failure blocks, then the `Result:` line (`auto` = `pretty`) | reading failures |
| `diff` | one unified diff per document, `--- doc.md` / `+++ doc.md.new` | reviewing or applying output expectation changes with `patch` |
| `json`, `yaml` | array of outcomes; failures carry `output` (`exit_code`, `stdout`, `stderr`, `duration_ms`), `testcase` and `result.kind` | scripts; upstream calls these experimental |
| `junit` | JUnit XML, one `<testsuite>` per document, one `<testcase>` per test case | CI test reports |

`duration_ms` is absent for Cram documents and under `--cram-compat`.

The `diff` output is `patch`-compatible and has hunks only for failing test cases, so passing test cases keep their `%` lines and schemas, which update would drop:

```bash
scrut test --renderer diff tests/cli.md > expectations.diff
patch -p0 < expectations.diff
```

scrut 0.5.0 behavior: when the diff adds a new `[N]` line (the test case had no exit code line), the hunk inserts it after the closing fence, so move it inside the block by hand. Hunks that change an existing `[N]` are placed correctly.

JUnit goes to stdout, so redirect it. scrut still exits 50 when a test case fails, so the report upload step needs `if: always()` (or `if: failure()`):

```yaml
- run: scrut test --renderer junit tests/ > report.xml
- uses: actions/upload-artifact@v4
  if: always()
  with:
    name: scrut-report
    path: report.xml
```

Progress and status lines (`🔎 Found N test document(s)`, per-document `❌`/`✅`/`⏩` lines, including those added by `--verbose`) go to stderr and only appear when stderr is a TTY. In agent shells and CI only the renderer output appears. Add `--log-level info` to get per-document progress as log lines on stderr.

## File discovery

- Paths can be files or directories; directories are walked recursively. Markdown documents match `*.{md,markdown,scrut}` and Cram documents match `*.{t,cram}`; `--match-markdown` and `--match-cram` change the globs.
- Every matching file counts, including READMEs and docs. A file without scrut blocks is a document with zero test cases and is left out of the `Result:` counts, but a code fence without a language tag in any discovered Markdown file is a parse error that stops the run (exit 1). Point scrut at the test directory rather than the repository root, or tag every fence.
- A path that does not exist is an error (exit 1). No paths at all, or a directory without matching files, gives `Result: 0 document(s) with 0 testcase(s)` and exit 0, so a green run in CI can mean nothing ran.

## Flag traps

- When the prepend/append flags are needed despite the trap in SKILL.md (`scrut test -P tests/setup.md tests/cli.md` runs 0 documents and exits 0), write `-P=tests/setup.md`, put `--` before the test paths, or list the test paths first. Front-matter `prepend`/`append` avoids the flag entirely (see configuration.md).
- Global flags apply to every document, and most override the matching test document or test case configuration, which breaks the encapsulation of test documents. Know them by name and read `--help` before using one: `--work-directory` (replaces the per-document temporary directory), `--timeout-seconds` (per document; overrides `total_timeout`, default 15m; `0` for unlimited), `--combine-output`, `--cram-compat`, `--shell`, `--escaping`.

## Install and shell completions

Any of these installs scrut; check the result with `scrut --version` (this skill documents `scrut 0.5.0`).

- Prebuilt binaries for Linux, macOS and Windows: <https://github.com/facebookincubator/scrut/releases/latest>.
- Install script (Linux, macOS; installs into `~/bin` or `~/.local/bin`, `sh -s -- -p <dir>` picks another directory):

  ```bash
  curl --proto '=https' --tlsv1.2 -sSf https://facebookincubator.github.io/scrut/install.sh | sh
  ```

- Cargo: `cargo install scrut`. crates.io can lag GitHub releases, so build a specific tag when the version matters: `cargo install --git https://github.com/facebookincubator/scrut --tag v0.5.0 scrut`. scrut 0.5.0 needs Rust 1.91 or newer.
- Upstream also publishes a Docker image (`ghcr.io/facebookexternal/scrut:<version>`) and a DotSlash file on each release for pinned CI installs.

Shell completions come from the binary itself. `_SCRUT_COMPLETE` accepts `bash_source`, `zsh_source`, `fish_source`, `powershell_source` and `elvish_source`; any other value is an error (exit 1).

```bash
_SCRUT_COMPLETE=zsh_source scrut > /usr/local/share/zsh/site-functions/_scrut
_SCRUT_COMPLETE=bash_source scrut > /usr/local/etc/bash_completion.d/scrut
```
