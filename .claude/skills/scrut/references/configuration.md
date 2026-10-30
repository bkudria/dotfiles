# Configuration

Test document configuration lives in YAML front matter; test case configuration sits on each `scrut` code block. Both exist only in Markdown documents. Cram documents accept neither and differ from Markdown only in two built-in defaults (`output_stream`, `keep_crlf`).

This file is itself a test document: every `scrut` block below runs and passes under `scrut test`.

## Contents

- Test document configuration
- Included documents (`prepend`, `append`)
- Test case configuration syntax
- Precedence
- Test case configuration keys
- Examples: `environment`, both syntaxes, `detached` + `wait`, ANSI escapes, document-ending keys
- Gotchas

## Test document configuration

Front matter opens with a `---` line placed before any other non-blank line and closes at the next `---`.

| Key | Type | Default | CLI flag | Semantics |
|---|---|---|---|---|
| `append` | list of paths | `[]` | `--append-test-file-paths` (extends the list) | Documents whose test cases run after this document's (shared teardown). |
| `defaults` | mapping of test case keys | `{}` | none | Test case configuration applied to every test case in the document. |
| `prepend` | list of paths | `[]` | `--prepend-test-file-paths` (extends the list) | Documents whose test cases run before this document's (shared setup). |
| `shell` | string | `$SCRUT_DEFAULT_SHELL`, else `/bin/bash` (`bash` on Windows) | `--shell` | Shell that runs the shell expressions. Must be bash-compatible; a bare name is looked up in `PATH`. A relative path such as `./wrap.sh` resolves against the current working directory, not the document directory, so use an absolute path or a name on `PATH`. |
| `total_timeout` | duration | `15m` | `--timeout-seconds <N>` (`0` = unlimited) | Budget for the whole document, including prepended and appended test cases and `wait` time. When it runs out, the running test case fails with `timeout in execution` and the rest are skipped. |

Durations use humantime syntax: `500ms`, `5s`, `2m`, `1m30s`.

````markdown
---
total_timeout: 2m
prepend: [setup/start-server.md]
append: [setup/stop-server.md]
defaults:
  timeout: 10s
  environment:
    NO_COLOR: "1"
---

# my-cli fetch

```scrut
$ my-cli fetch --id 1
id: 1
```
````

## Included documents (`prepend`, `append`)

- Paths resolve relative to the directory of the document that names them, so `setup/start-server.md` above sits next to the test document, wherever `scrut test` runs from. The CLI flags add to the front matter lists rather than replace them (CLI prepends run first), resolve their paths against the current working directory, and apply to every document tested; prefer front matter (see cli-workflows.md).
- Included test cases run as part of the including document: same shell state, working directory and `$TMPDIR`. `$TESTDIR`, `$TESTFILE` and `$SCRUT_TEST` name the including document (`$SCRUT_TEST` carries the included file's line number).
- A failure in an included test case is reported under the including document's path with the line number from the included file (`main.md:9` for line 9 of `setup/start-server.md`).
- The included document's own `prepend`, `append`, `shell` and `total_timeout` are ignored.
- scrut 0.5.0 behavior: the included document's `defaults` still apply to its own test cases, and the including document's `defaults` apply to them as well.
- scrut 0.5.0 behavior: `scrut update` skips a document that has `prepend` (counted as skipped, exit code 0, file untouched). A document with only `append` is updated without running the appended test cases. Included documents are never updated through the including one; fix such documents by hand, or run `scrut update` on each included document separately.
- A directory run also executes any included document it finds as a document of its own, where a teardown that depends on setup fails. Keep included documents outside the directories passed to `scrut test`, or write them so they also pass alone.

## Test case configuration syntax

Fence-line syntax, the default choice: a YAML flow mapping in braces after `scrut` on the opening fence line.

````markdown
```scrut {timeout: 10s, output_stream: stderr}
$ my-cli --bad-flag
error: unknown flag * (glob)
[2]
```
````

`%` syntax: lines starting with `% ` (percent and space) before the `$` line form one YAML block mapping. `#` comment lines may sit between them. Suits long or nested values.

````markdown
```scrut
% timeout: 10s
% environment:
%   API_URL: http://127.0.0.1:8080
$ my-cli fetch --id 1
id: 1
```
````

scrut 0.5.0 behavior: `scrut update` removes the `%` lines from every test case of a document it rewrites, passing test cases included, while fence-line configuration survives. Write fence-line configuration in any document maintained with `scrut update`, and keep `%` lines for hand-maintained documents.

A block may use both syntaxes; per key, the `%` value wins (except `environment`, see Precedence). A value of the wrong type is a parse error that aborts the whole run with exit code 1 before any test case executes, including other documents passed to the same `scrut test` (`keep_crlf: invalid type: integer `42`, expected a boolean`). An unknown key is ignored without a warning, so `{timout: 5s}` sets nothing.

## Precedence

1. CLI flag
2. Test case configuration (`%` over fence line)
3. Document `defaults`
4. Built-in default

Four settings have overriding CLI flags: `--combine-output` / `--no-combine-output` force `output_stream` to `combined` / `stdout`, `--keep-output-crlf` / `--no-keep-output-crlf` force `keep_crlf`, and `--shell` and `--timeout-seconds` override the document keys. The prepend and append flags extend the front matter lists instead. They apply to every document tested, which breaks the encapsulation of the test documents; prefer configuration.

scrut 0.5.0 behavior: `environment` inverts this order. The mappings from all levels merge, and when two levels set the same variable the lower-precedence value wins: document `defaults` beat the test case, and the fence line beats `%`. Give each variable a single source.

## Test case configuration keys

| Key | Type | Default (Markdown / Cram) | Semantics |
|---|---|---|---|
| `detached` | bool | `false` | Start the shell expression and continue without waiting. No output or exit code validation, not counted in the summary's test cases, and its shell state does not reach later test cases. |
| `detached_kill_signal` | signal name (`SIGTERM`, `term`), number (`15`), or `disabled` | `term` | Sent to the detached process after all test cases of the document finish. Ignored on Windows. |
| `environment` | mapping string → string | `{}` | Environment variables for this test case. Values are literal; numbers are stringified. |
| `fail_fast` | bool | `false` | If this test case fails for any reason, skip the rest of the document. |
| `interpolated` | bool | `false` | Substitute `$VAR` / `${VAR}` in output expectations; see output-expectations.md. |
| `keep_crlf` | bool | `false` / `true` | `false` converts CRLF to LF before matching; `true` keeps the CR, matched as `\r (escaped)`. |
| `mode` | `output`, `jsonschema`, `interactive` | `output` | Validation mode; see modes.md. |
| `output_stream` | `stdout`, `stderr`, `combined` | `stdout` / `combined` | Stream the output expectations apply to. |
| `skip_document_code` | positive integer | `80` | When this test case exits with this code, every test case of the document counts as skipped and scrut exits 0. |
| `strip_ansi_escaping` | bool | `false` | Remove ANSI escape sequences before matching. |
| `timeout` | duration | none | Limit for this test case; the effective limit is the smaller of `timeout` and what remains of `total_timeout`. Exceeding it fails the test case and skips the rest of the document. In interactive mode it also sets the default `WAIT` timeout (see modes.md). |
| `wait` | duration, or `{timeout: <duration>, path: <path>}` | none | Sleep before running the test case; with `path`, stop early once `$TMPDIR/<path>` exists. Never fails on its own. |

## Examples

### `environment`

```scrut {environment: {GREETING: hello, RETRIES: 3}}
$ echo "$GREETING, retries=$RETRIES"
hello, retries=3
```

Values are not expanded by the shell, so `$PATH` stays literal:

```scrut {environment: {TOOL_PATH: "/opt/tool/bin:$PATH"}}
$ echo "$TOOL_PATH"
/opt/tool/bin:$PATH
```

To extend `PATH`, export it in an earlier test case; later test cases inherit it through shell state:

```scrut
$ mkdir -p bin && printf '#!/bin/sh\necho mytool ran\n' > bin/mytool && chmod +x bin/mytool
```

```scrut
$ export PATH="$PWD/bin:$PATH"
```

```scrut
$ mytool
mytool ran
```

scrut 0.5.0 behavior: a value set through `environment` stays in the shell state for later test cases, and an inherited value beats a later `environment` setting of the same variable:

```scrut {environment: {STAGE: one}}
$ echo "$STAGE"
one
```

```scrut
# no configuration, yet STAGE is still set
$ echo "$STAGE"
one
```

```scrut {environment: {STAGE: two}}
# the inherited value wins over the configured one
$ echo "$STAGE"
one
```

Workaround: `unset` the variable in a test case before the one that sets a new value, or assign it in the shell expression itself.

```scrut
$ unset STAGE
```

```scrut {environment: {STAGE: three}}
$ echo "$STAGE"
three
```

### Both syntaxes on one block

`%` wins per key, except in `environment`, where the fence line wins (scrut 0.5.0 behavior) and the mappings merge:

```scrut {output_stream: stdout, environment: {SOURCE: fence}}
% output_stream: stderr
% environment:
%   SOURCE: percent
%   ONLY_PERCENT: merged
$ echo "to stdout"; echo "$SOURCE $ONLY_PERCENT" >&2
fence merged
```

### `detached` + `wait`: start a server, then talk to it

A fixture script stands in for a server: it becomes ready after a second and signals readiness by creating a file in `$TMPDIR`.

```scrut
$ printf '%s\n' '#!/bin/sh' 'sleep 1' 'echo serving > "$TMPDIR/server.state"' 'touch "$TMPDIR/server.ready"' 'exec sleep 300' > fake-server && chmod +x fake-server
```

scrut sends `detached_kill_signal` only to the shell that runs the shell expression, not to its children. Start the server with `exec` so the server is that process; without `exec`, even a single command such as `./fake-server` keeps running after the document ends.

```scrut {detached: true}
$ exec ./fake-server
```

`wait.path` is relative to `$TMPDIR`, not the working directory. `wait` never fails: if the path does not appear, it sleeps the full timeout and runs the test case anyway, so the shell expression asserts readiness itself.

```scrut {wait: {timeout: 10s, path: server.ready}}
$ cat "$TMPDIR/server.state"
serving
```

A plain duration only sleeps: `{wait: 2s}`. Polling for a readiness file beats a fixed sleep, which is either slow or flaky.

### ANSI escapes

Examples for `output_stream` and `keep_crlf` are in execution-model.md.

```scrut {strip_ansi_escaping: true}
$ printf '\033[31mred\033[0m\n'
red
```

### Keys that end the document early

These examples fail or skip on purpose, so they are shown rather than run.

`timeout`:

````markdown
```scrut {timeout: 500ms}
$ sleep 2
```

```scrut
$ echo never runs
never runs
```
````

```text
timeout in execution
...
Result: 1 document(s) with 2 testcase(s): 0 succeeded, 1 failed and 1 skipped
```

`fail_fast` on a test case that fails produces the same summary (`1 failed and 1 skipped`, exit code 50), whatever the failure.

`skip_document_code` applies to the test case that carries it, so set it in `defaults` to change it for a whole document. A test case that exits 80 under `{skip_document_code: 3}` fails. A skip turns every test case of the document into a skip, including ones that already ran or failed. When docker is not installed:

````markdown
```scrut {skip_document_code: 3}
$ command -v docker >/dev/null || exit 3
```

```scrut
$ docker --version
Docker version * (glob)
```
````

```text
Result: 1 document(s) with 2 testcase(s): 0 succeeded, 0 failed and 2 skipped
```

## Gotchas

- `wait` time counts against `total_timeout`, not the test case's `timeout`.
- A `timeout` ends the document, not just the test case. Give slow commands their own document when later test cases should still run.
- A detached process gets its signal only after the last test case of the document, including appended ones, and nothing follows the signal, so make the process exit on it.
