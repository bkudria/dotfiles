# Validation modes

The `mode` test case configuration chooses how scrut validates a test case. Modes `interactive` and `jsonschema` need scrut 0.5.0 and work in Markdown test documents only. The `scrut` blocks in this file run as one test document; interactive examples need an environment where scrut can allocate a pseudo-terminal, but no attached terminal. Sandboxed shells that deny `openpty` fail with `Failed to open PTY`; run such documents outside the sandbox.

## Contents

- Choosing a mode
- Interactive mode: enabling, directives, a first example
- SEND_KEYS tokens
- Conditional key sending and `%` modifier lines
- Matching rules for WAIT and ASSERT
- Timeouts
- Execution model and body restrictions
- Interactive failures and `scrut update`
- JSON Schema mode

## Choosing a mode

| Mode | Use for | Body after the `$` line |
|---|---|---|
| `output` (default) | Programs that print and exit | Output expectations, one per line |
| `interactive` | Prompts (`read`, `select`, `fzf`), single-key or arrow-key UIs, output that depends on input | Directives |
| `jsonschema` | Programs that print one JSON document whose shape matters more than its exact values | `---`, then a JSON Schema written as YAML |

Every mode checks the exit code, and `[N]` works in all of them.

## Interactive mode

Scrut runs the shell expression as `<shell> -c "<expression>"` in a pseudo-terminal and works through the directives in order. Enable it on the fence line (`{mode: interactive}`) or with a `% mode: interactive` line before the `$` line. Either form is fine here: `scrut update` cannot maintain interactive test cases at all (see the last interactive section).

| Long form | Short form | Effect |
|---|---|---|
| `WAIT: <pattern>` | `@ <pattern>` | Block until the terminal output matches, or fail at the timeout |
| `WRITE: <text>` | `\| <text>` | Type the text followed by a newline (a line plus Enter) |
| `SEND_KEYS: <tokens>` | `^ <tokens>` | Send keystrokes, no newline added |
| `ASSERT: <pattern>` | `! <pattern>` | Check the output received so far, without waiting |

Syntax rules:

- A short form is the symbol followed by one space. A long form is the keyword followed directly by `:`, or by ` {params}: ` as in `WAIT {timeout: 5s}: Ready`.
- Long and short forms mix freely in one body.
- Inline `{params}` work only with long forms; after a short form such as `@ {timeout: 5s}: x` they become part of the pattern. Use a `%` line before a short-form directive instead.
- `WAIT` accepts only the `timeout` parameter, `SEND_KEYS` only `if_match` or `unless_match`, and `WRITE` and `ASSERT` none; anything else is a parse error.
- A parse error in any directive fails the whole test document (scrut exits 1 before running it).

```scrut {mode: interactive, timeout: 10s}
$ bash -c 'read -p "Name: " name && echo "Hello $name"'
WAIT: Name:
WRITE: Alice
WAIT: Hello Alice
```

The same test case in short form:

```scrut {mode: interactive, timeout: 10s}
$ bash -c 'read -p "Name: " name && echo "Hello $name"'
@ Name:
| Alice
@ Hello Alice
```

## SEND_KEYS tokens

Tokens are separated by spaces. Each token is one of:

- a single character: `y`, `2`, `/`
- a hex byte, `#` or `0x` followed by one or two hex digits: `#0a`, `0x1b` (sent as that raw byte)
- a named key, uppercase, from the table below

| Named keys | Notes |
|---|---|
| `ENTER` | Sends a carriage return (`\r`); the terminal turns it into a newline for line-reading programs |
| `SPACE`, `TAB`, `BACKSPACE`, `ESCAPE` or `ESC` | `BACKSPACE` sends 0x7f |
| `UP`, `DOWN`, `LEFT`, `RIGHT` | Arrow keys |
| `HOME`, `END`, `PAGEUP` or `PAGE_UP`, `PAGEDOWN` or `PAGE_DOWN`, `INSERT` or `INS`, `DELETE` or `DEL` | Editing keys |
| `F1` to `F12` | Function keys |
| `CTRL+A` to `CTRL+Z` | Except `CTRL+I`, `CTRL+J`, `CTRL+M`, `CTRL+Q`, `CTRL+T`, `CTRL+V`; send those as hex (`CTRL+Q` is `0x11`) |

- A lowercase word such as `^ yes` is a parse error whose message suggests `WRITE:` or spelling the characters out (`^ y e s`).
- An uppercase token that is not a known name (`ENTR`, `CTRL+Q`) passes parsing but fails the test case when scrut reaches it.
- Scrut pauses 50 ms after each key.

A `select` menu reads a line, so send the choice and `ENTER`:

```scrut {mode: interactive, timeout: 10s}
$ bash -c 'PS3="Pick: "; select f in apple banana cherry; do echo "picked $f"; break; done'
@ 3) cherry
@ Pick:
^ 2 ENTER
@ picked banana
```

Single-key and arrow-key input, against a fixture script written by an output-mode test case into the shared working directory:

```scrut
$ cat > keys.sh <<'SH'
> read -rsn1 -p "Continue? [y/n] " answer; echo; echo "answer=$answer"
> read -rsn3 -p "Move: " key
> case "$key" in
>   $'\e[A') echo "moved up" ;;
>   $'\e[B') echo "moved down" ;;
> esac
> SH
```

```scrut {mode: interactive, timeout: 10s}
$ bash keys.sh
@ Continue?
^ y
@ answer=y
@ Move:
^ DOWN
@ moved down
```

## Conditional key sending and `%` modifier lines

`if_match` sends the keys only when the output so far matches; `unless_match` only when it does not. A skipped `SEND_KEYS` is reported as skipped, not failed. One condition per directive.

The matcher syntax differs from `WAIT` and `ASSERT`: a plain string is a substring match, and `/.../` (slashes around it) is a regex. The `(regex)` and `(glob)` suffixes do not apply. Parameter values are YAML, so surrounding quotes are optional and are removed.

A `% key: value` line inside the body applies to the next directive: `% timeout:` before a `WAIT`, `% if_match:` or `% unless_match:` before a `SEND_KEYS`. An unknown key is an error, and so is a `%` line with no directive after it (`trailing parameter lines without a following directive`).

The condition is checked at once, so `WAIT` first for output that settles which branch the program took. This program asks for confirmation only when the file already exists:

```scrut
$ touch existing.txt
```

```scrut {mode: interactive, timeout: 10s}
$ bash -c 'if [ -e existing.txt ]; then read -rsn1 -p "Overwrite existing.txt? [y/n] " k; echo; [ "$k" = y ] && echo overwritten; else echo created; fi'
@ (Overwrite|created) (regex)
% if_match: Overwrite
^ y
SEND_KEYS {unless_match: /Overwrite.*\?/}: n
@ (overwritten|created) (regex)
```

## Matching rules for WAIT and ASSERT

| Pattern | Match |
|---|---|
| plain text | Substring of the terminal output |
| `<pattern> (regex)` or `(re)` | Regex, unanchored: it may match anywhere |
| `<pattern> (glob)` or `(gl)` | Glob (`*` any sequence, `?` one character), unanchored; `*` also crosses lines |

Output mode anchors regex and glob to a whole line; interactive mode does not. Other kinds (`escaped`, `no-eol`) are a parse error (`unknown pattern kind "escaped"`). Quantifier suffixes such as `(*)` or `(glob+)` are accepted but ignored, so a pattern with `(*)` must still match. An invalid regex fails the parse of the whole document.

What the patterns see:

- Output since the session started, not just output since the previous directive. A `WAIT` for text that appeared earlier passes at once, so a repeated prompt (`> ` twice) does not wait for its second appearance. Wait for text unique to each step.
- The terminal echoes typed input. After `| Alice`, `@ Alice` passes on the echo alone; wait for text only the program prints (`@ Hello Alice`).
- ANSI escape sequences are removed and leading and trailing whitespace is trimmed.
- `WAIT` sees only output after the last screen clear (form feed or `ESC[2J`); `ASSERT`, `if_match` and `unless_match` see all output since the session started.
- Lines end in `\r\n`. A regex spanning lines needs `\r\n` or `\s+`; `^` and `$` anchor to the whole output unless the regex starts with `(?m)`, and even then `$` matches after the `\r`, so write `\r?$`.

`ASSERT` does not wait. Placed straight after `WRITE` or `SEND_KEYS` it can run before the program has responded, so `WAIT` for the response first and `ASSERT` what else should already be on screen:

```scrut {mode: interactive, timeout: 10s}
$ bash -c 'echo "Version 1.2.3 loaded"; read -p "> " cmd; printf "ran %s\nstatus: ok\n" "$cmd"'
@ [0-9]+\.[0-9]+\.[0-9]+ (regex)
! Version*loaded (glob)
| build
@ ran build
! (?m)^status: ok\r?$ (regex)
```

## Timeouts

- The test case `timeout` is the default for every `WAIT`. Override it per directive with `WAIT {timeout: 30s}: …` or a `% timeout: 30s` line.
- Without a `timeout`, a `WAIT` waits for whatever remains of `total_timeout` (default 15m, or `--timeout-seconds`). Only when `total_timeout` is unlimited (`--timeout-seconds 0`) does the built-in 1 minute apply. Set `timeout` on every interactive test case so a missed prompt fails in seconds rather than minutes.
- A `WAIT` that times out fails the test case and marks its remaining directives skipped; later test cases still run.
- After the last directive the process must exit within the test case timeout. If it does not, the test case errors with `interactive process did not exit within …` and the rest of the document is skipped (scrut 0.5.0 behavior: the Result line then over-counts test cases; a 3-test-case document reports 5). End the session explicitly: answer the last prompt, send `q`, or send `CTRL+D` to a program reading lines.

```scrut {mode: interactive, timeout: 10s}
$ cat
| first line
@ first line
^ CTRL+D
```

## Execution model and body restrictions

- The process starts in the document's working directory, so files written by earlier test cases are there. Scrut-provided variables (`TESTDIR`, `TMPDIR`, `SCRUT_TEST`, `LANG` and the rest) are set as usual; only shell state from earlier test cases is missing, so other values reach it only through the test case's `environment` configuration or the shell expression itself.
- With `interpolated: true`, `$VAR` in `WAIT`, `ASSERT`, `WRITE` and condition text takes its value from the shell state of earlier output-mode test cases (such as an `export WHO=Carol`). Values from the test case's own `environment` are not interpolated, and `SEND_KEYS` tokens never are.
- The body holds only directives, `%` lines and `[N]`. A blank line or a `#` line between directives is a parse error (`unrecognized interactive directive: ""`).
- A custom `--shell` wrapper that reads the expression from stdin never runs it here, because the expression arrives as `-c`. The first `WAIT` then times out.

```scrut
$ export FROM_EARLIER=set
```

```scrut {mode: interactive, timeout: 10s, environment: {GREETING: hi}}
# Shell state does not reach this test case; environment config does
$ echo "earlier=[$FROM_EARLIER] greeting=[$GREETING]"; exit 3
@ earlier=[] greeting=[hi]
[3]
```

## Interactive failures and `scrut update`

A failing test case lists each directive with a mark (`✓` passed, `✗` failed, `⊘` skipped or not reached), the error, and the terminal output so far:

```text
    12  |   ✓ WAIT: Word:
    13  | - ✗ SEND_KEYS: ENTR #0a
        | -   SEND_KEYS at line 13
    14  |   ⊘ WAIT: got=ENTR

terminal output:
  Word:
```

`scrut update` cannot write interactive test cases (scrut 0.5.0 behavior, re-check after upgrading): a failing one aborts the update of its document with `cannot generate interactive testcase`, and in a passing one the directives are deleted. Fix interactive test cases by hand and keep `scrut update` away from documents that contain them.

## JSON Schema mode

The body is a `---` line followed by a JSON Schema written in YAML. Scrut parses the schema, parses stdout as one JSON document, and validates it. Properties not listed in the schema are allowed unless `additionalProperties: false`; `"$schema"` may name a draft. `output_stream: stderr` validates stderr instead, and `[N]` works as in output mode.

```scrut {mode: jsonschema}
$ printf '{"name": "scrut", "version": 5, "tags": ["cli"]}\n'
---
"$schema": http://json-schema.org/draft-04/schema#
type: object
properties:
  name: {type: string}
  version: {type: integer, minimum: 1}
  tags: {type: array, items: {type: string}}
required: [name, version]
```

```scrut {mode: jsonschema, output_stream: stderr}
$ echo '{"error": "not found", "code": 404}' >&2; exit 2
---
type: object
properties:
  error: {type: string}
  code: {type: integer}
required: [error, code]
additionalProperties: false
[2]
```

Failure kinds, with the JUnit failure type for each:

| Kind | Cause | JUnit type |
|---|---|---|
| `invalid schema` | The YAML does not parse or is not a valid schema | `json_schema_invalid_schema` |
| `invalid JSON output` | Output is empty, not JSON, or several JSON values (JSON Lines) | `json_schema_invalid_json` |
| `schema validation errors` | The JSON violates the schema; every violation is listed | `json_schema_validation_errors` |

```text
JSON Schema validation failed: schema validation errors

  - 7 is not of type "string"
  - Additional properties are not allowed ('extra' was unexpected)

actual output:
  {"id": 7, "extra": true}
```

`scrut update` deletes the `---` line and schema of every passing jsonschema test case and aborts with `cannot generate json_schema testcase` on a failing one (scrut 0.5.0 behavior, re-check after upgrading). Edit these test cases by hand.
