# Cram test documents

Scrut reads two test document formats: Markdown (`.md`, `.markdown`, `.scrut`) and Cram (`.t`, `.cram`). Cram is supported for legacy reasons; upstream recommends Markdown for new tests. This file covers Cram documents in projects that run scrut, recognizable by `scrut test` in the project's test scripts, Makefile or CI config. Other `.t` files, such as Perl tests run by `prove`, are unrelated to scrut.

## Contents

- Policy
- Syntax
- Syntax traps
- Differences from Markdown
- `--cram-compat`
- Editing a Cram document in place
- Converting to Markdown on request

## Policy

A project whose existing tests are all Cram still gets new tests as Markdown test documents, because Markdown adds test case configuration, per-test-case timeouts and process isolation, and has no whitespace-only lines. Editing a `.t` document is not a reason to convert it; mentioning conversion as an option in a summary is fine.

## Syntax

Cram has no fences. Indentation by exactly two spaces separates test cases from prose:

```text
Greeting goes to stdout, the warning to stderr
  $ printf 'hello\n'; echo 'warning: none' >&2
  hello
  warning: none

Consecutive commands are separate test cases
  $ greet() { printf 'hi %s\n' "$1"; }
  $ greet world
  hi world
  $ printf 'a\n\nb\n'
  a
  
  b
  $ greet x | grep -q nobody
  [1]
```

That document holds five test cases. The line between `a` and `b` is two spaces.

| Line | Meaning |
| --- | --- |
| `  $ cmd` | First line of a shell expression: two spaces, `$`, space |
| `  > more` | Continuation line of the shell expression (heredocs, multi-line commands) |
| `  text` | Output expectation; the two-space indent is stripped, any further indentation is expected output |
| `  ` (two spaces only) | Expected empty output line |
| `  [N]` | Expected non-zero exit code, at most once per test case (conventionally last) |
| Empty line | Ends the current test case |
| Non-indented text | Ends the current test case and titles the next one; when several lines precede it, the closest one wins |
| `#` at column 0 | Comment, ignored by the parser |

- Each `  $ ` line starts a new test case, so consecutive commands without a blank line are separate test cases. A title belongs only to the first of them; the rest are untitled (JUnit reports them as `line N`).
- Output expectations take the same suffixes as in Markdown: `(glob)`, `(regex)`, `(escaped)`, `(no-eol)` and the quantifiers. Matching rules are the same, with one extension: a Cram glob accepts `\*` and `\?` for a literal `*` or `?`.
- Cram has no test case configuration and no test document configuration (no front matter, no `prepend`/`append`).

## Syntax traps

- A line indented by fewer than two spaces, or by a tab, is not an output expectation: it ends the test case and becomes the next title. Followed by further indented lines, it causes the parse error `testcase output expectation(s) given, but no shell expression specified`; as the last line, the expectation is lost and the test case fails with an unexpected `+` line.
- An expected empty line written as a truly empty line ends the test case. The following indented expectation lines then fail to parse: `testcase output expectation(s) given, but no shell expression specified. Did you forget to prefix the command with '$'?`. Editors and formatters that strip trailing whitespace cause this; keep them off `.t` files.
- A second `  [N]` line in one test case is a parse error: `exit code provided multiple times`.

## Differences from Markdown

| Aspect | Markdown | Cram |
| --- | --- | --- |
| Output checked by default | stdout | stdout and stderr combined (`output_stream: combined`) |
| CRLF line endings | converted to LF (`keep_crlf: false`) | kept (`keep_crlf: true`); match with `line\r (escaped)` |
| Escaping in failure output and generated expectations | `unicode` | `ascii`: `é` becomes `\xc3\xa9 (escaped)` |
| Processes | one `bash` per test case; state carried over through a state file | one `bash` process runs the whole document |
| `exit N`, `set -e` failure | ends that test case | ends the shell for the whole document (see below) |
| Timeouts | per test case (`timeout`) and per document | per document only (`--timeout-seconds`) |
| `SCRUT_TEST` | `path:line` of the test case | empty |
| `CRAMTMP`, `TMP`, `TEMP` | unset | `CRAMTMP` = parent of the document's working directory; `TMP` and `TEMP` = `$TMPDIR` |
| `shopt -s expand_aliases` | preset | not set |
| Escaped glob wildcards (`\*`, `\?`) | not supported | supported |
| Duration in junit (`time`) and json/yaml (`duration_ms`) | reported | omitted |

Both formats share shell state and the working directory across the test cases of a document, and both set `TESTDIR` and `TMPDIR`.

Consequences of the single shell process:

- `exit N` or a command failing under `set -e` kills the shell, so scrut gets fewer results than test cases. It reports `aborted executions with exit code=N: expected 3 execution result(s) but found 1` and the whole `scrut test` run exits 1 without reporting any document. Produce a non-zero exit code with `(exit 3)` or a failing command instead, and leave `set -e` out of Cram documents.
- `exit 80` (the skip code) still skips the document: every test case counts as skipped.
- When `total_timeout` expires, scrut reports `timeout in execution` on the first test case and skips the rest, whichever test case was slow.
- Aliases need `shopt -s expand_aliases` in an earlier test case than the one that uses the alias:

```text
  $ shopt -s expand_aliases
  $ alias hi='echo hi'
  $ hi
  hi
```

The Markdown counterpart of the syntax example above runs as written. Fence-line configuration restores the Cram output semantics; everything else carries over unchanged:

```scrut {output_stream: combined, keep_crlf: true}
$ printf 'hello\n'; echo 'warning: none' >&2
hello
warning: none
```

```scrut
$ greet() { printf 'hi %s\n' "$1"; }
```

```scrut
$ greet world
hi world
```

```scrut
$ printf 'a\n\nb\n'
a

b
```

```scrut
$ greet x | grep -q nobody
[1]
```

## `--cram-compat`

`scrut test --cram-compat` (`-C`) runs Markdown documents the Cram way: one shell process per document, `CRAM*` variables injected, `SCRUT_TEST` empty, escaped glob wildcards, and combined output with CRLF kept as defaults. Fence-line configuration still wins over those defaults (`{output_stream: stdout}` checks stdout only under `-C`). When a Markdown document passes alone but fails in CI, or the reverse, check whether the project's test command passes `-C`.

The single shell process limits configuration under `-C`:

- Every test case in a document needs the same `output_stream`, `keep_crlf`, `detached`, `wait`, `skip_document_code` and `environment`; otherwise the document errors with `inconsistent configuration value for output_stream` (or `inconsistent value for environment`). A document mixing `{output_stream: stdout}` blocks with default blocks passes without `-C` and errors with it.
- A fence-line `timeout` errors with `timeout per execution not supported in bash-script execution`.
- `expand_aliases` is off, as in Cram.

## Editing a Cram document in place

Follow the same loop as for Markdown: edit, `scrut test path.t`, read the diff, fix the program or the output expectation, run again. `scrut update` handles `.t` documents and writes Cram syntax, including two-space empty lines and `[N]`.

scrut 0.5.0 behavior: `scrut update` regenerates every `.t` document it is given and writes it back whenever the text differs, passing documents included. The regenerated text drops every `#` comment line and puts two empty lines after each test case, which splits runs of consecutive commands apart, so a single comment or single blank line between test cases is enough to trigger a rewrite. Run `scrut update` only on the `.t` documents that fail, review `git diff`, and restore comments by hand.

## Converting to Markdown on request

1. Run `scrut test path/to/legacy.t` and make it pass first. Conversion executes the document and writes the actual output into the expectations of failing test cases, and a document that aborts (`exit`, `set -e`) produces no file.
2. Change into the source directory and convert: `cd path/to && scrut update --convert markdown legacy.t`. The output is named after the source's file stem and written into the current working directory, so running from elsewhere puts `legacy.md` in the wrong place. `--output-suffix` and `--replace` have no effect, and the `.t` stays in place.
3. When the target `.md` already exists, scrut asks before overwriting; in a non-TTY shell that fails with `IO error: not a terminal` unless `--assume-yes` is given.
4. Review the result:
   - Every block carries `{output_stream: combined, keep_crlf: true}`, which keeps the Cram output semantics. Remove them only where stdout-only checking is intended, and re-run.
   - Titles become `# Title` headings, `#` comments are dropped, and consecutive commands become separate blocks.
   - The Markdown execution model applies from now on: `SCRUT_TEST` is set, `CRAMTMP`/`TMP`/`TEMP` are gone, aliases work without `shopt`, and `exit N` ends only its own test case. Output expectations that depended on these change or fail.
5. Run `scrut test path/to/legacy.md`. Remove the `.t` (for example `git rm`) once the Markdown document passes; otherwise a directory run executes both.

The conversion runs as described, including the working-directory placement:

```scrut
$ mkdir legacy out && printf '%s\n' 'Greeting' '  $ echo hello; echo oops >&2' '  hello' '  oops' > legacy/greet.t
```

```scrut
$ (cd out && scrut update --convert markdown ../legacy/greet.t 2>&1) && ls legacy out
Result: 1 document(s) of which 1 updated, 0 skipped and 0 unchanged
legacy:
greet.t

out:
greet.md
```

```scrut
$ head -n 1 out/greet.md; grep -c '^```scrut {output_stream: combined, keep_crlf: true}$' out/greet.md
# Greeting
1
```

```scrut
$ scrut test out/greet.md 2>&1
Result: 1 document(s) with 1 testcase(s): 1 succeeded, 0 failed and 0 skipped
```
