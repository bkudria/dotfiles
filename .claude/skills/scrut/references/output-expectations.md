# Output expectations

In `mode: output` (the default), every line after the shell expression is an output expectation. Scrut matches the expectations, in order, against the lines the shell expression printed to the selected stream (stdout unless `output_stream` says otherwise).

## Contents

- Syntax
- Kinds
- Quantifiers and multi-line matching
- Glob
- Regex
- Escaped
- Output that looks like a suffix
- Interpolated expectations
- Choosing a kind
- Reading failure output

## Syntax

An output expectation is the expected text, optionally followed by one space and a modifier in parentheses at the very end of the line: `TEXT`, `TEXT (KIND)`, `TEXT (QUANTIFIER)` or `TEXT (KINDQUANTIFIER)`.

- Only a recognized modifier counts. `foo (bar)` is an equal expectation for the text `foo (bar)`.
- Only the last modifier on the line is parsed. The one exception is `(escaped)` followed by `(glob…)`, covered under Escaped.
- An empty line in the block is an expectation for an empty output line, so a blank line left before the closing fence makes the test case fail.

## Kinds

| Kind | Shorthand | Matches | Notes |
| --- | --- | --- | --- |
| `equal` | `eq` | the line exactly, followed by a newline | default when no kind is given |
| `no-eol` | none | the line exactly, with no trailing newline | only the last output line can lack a newline |
| `glob` | `gl` | the whole line against a `*`/`?` pattern | no escaping, no character classes |
| `regex` | `re` | the whole line against a Rust `regex` pattern | implicitly anchored as `^…$` |
| `escaped` | `esc` | the line exactly, after `\t`, `\xNN` and similar escapes in the text are decoded | ignores whether the line ends in a newline |

`equal` and `no-eol` care about the trailing newline; `glob`, `regex` and `escaped` strip it before matching, so they also match a last line printed without one.

```scrut
$ printf 'Hello\n'
Hello
```

```scrut
$ printf 'Done'
Done (no-eol)
```

```scrut
$ printf 'Done'
Do* (glob)
```

## Quantifiers and multi-line matching

| Quantifier | Lines matched |
| --- | --- |
| `?` | 0 or 1 (optional line) |
| `*` | 0 or more |
| `+` | 1 or more |

A quantifier attaches to the kind: `(glob+)`, `(regex*)`, `(equal?)`. A bare `(?)`, `(*)` or `(+)` is an equal expectation with that quantifier. Quantifiers on `no-eol` make little sense, since only the last line can lack a newline.

Matching rules:

- Each expectation matches one output line, or a run of consecutive lines when quantified. A pattern never spans a line break.
- Expectations are consumed in document order, and every output line has to be covered. An extra output line fails the test case just like a missing one.
- A quantified expectation stops at the first line the following expectation matches, with no backtracking. `* (glob*)` followed by `end` therefore fails when an earlier output line is also `end`.

```scrut
$ printf 'warn: a\nwarn: b\nresult: 3\n'
warn: * (glob+)
result: [0-9]+ (regex)
```

```scrut
$ printf 'start\nnoise 1\nnoise 2\nend\n'
start
* (glob*)
end
```

```scrut
$ printf 'ready\n'
deprecated (?)
ready
```

`* (glob*)` accepts anything, including nothing; reserve it for a varying stretch between lines that are checked, and redirect output that does not matter at all.

## Glob

- `*` matches any run of characters (including none); `?` matches exactly one character.
- The pattern has to match the whole line: `Hello* (glob)` does not match `say Hello`; write `*Hello* (glob)` for "contains".
- There is no escaping. A backslash is a literal backslash, so `Hello\* * (glob)` does not match `Hello* x`. Brackets are literal too: `a[b]c (glob)` matches only the text `a[b]c`. To match a literal `*` or `?` at a varying position, use `regex`.

```scrut
$ printf 'Built app in 412ms\n'
Built app in *ms (glob)
```

## Regex

- Every pattern is wrapped as `^PATTERN$`, so it always matches the full line. Write `.*` at either end to loosen it: `.*error.* (regex)` for "contains".
- The engine is Rust's `regex` crate (RE2-like). `\d`, `\w`, `\s`, character classes, alternation, `{n,m}` counts, `\t` and `\x1b` all work.
- Look-around (`(?=…)`, `(?!…)`, `(?<=…)`) is not supported. The test document then fails to parse: scrut reports a `regex parse error` and exits 1 before running any test case, in that document or any other document in the same run.
- Backreferences are not supported either, and fail silently: scrut drops the backslash, so `(a)\1` matches the text `a1`.
- Braces that do not form a valid `{n}` or `{n,m}` count are taken literally, so JSON-like text such as `{"id": \d+}` works without escaping the braces. The open-ended count `{n,}` is not recognized either and is matched literally; write `{n,999}` or `aa+` instead.

```scrut
$ printf 'version 1.24.3\n'
version \d+\.\d+\.\d+ (regex)
```

```scrut
$ printf '{"id": 42}\n'
{"id": \d+} (re)
```

## Escaped

`escaped` decodes escape sequences in the expected text and compares the resulting bytes with the line. Use it for tabs, ANSI color codes, NUL and other non-printable output.

| Sequence | Byte |
| --- | --- |
| `\t` | tab |
| `\xNN` | the byte with hex value `NN` |
| `\0NN` | the byte with octal value `0NN` (`\033` is ESC) |
| `\e` | ESC (`\x1b`) |
| `\r`, `\a`, `\b`, `\f`, `\v` | the usual control characters |
| `\\` | a single backslash |

The trailing newline is ignored: `x\ty (escaped)` matches both `x<TAB>y` with and without a newline.

```scrut
$ printf 'name\tage\n'
name\tage (escaped)
```

```scrut
$ printf '\033[1;31mred\033[0m\n'
\x1b[1;31mred\x1b[0m (esc)
```

```scrut
$ printf 'foo\000bar\n'
foo\x00bar (escaped)
```

To combine escaping with wildcards, write `(escaped)` followed by a glob modifier. The quantifier goes on the glob part: `(escaped) (glob+)` works, `(escaped+) (glob)` does not match. Shorthands work in both positions.

```scrut
$ printf 'row\t1\nrow\t2\ntotal\t2\n'
row\t* (escaped) (glob+)
total\t2 (esc)
```

`escaped` cannot be combined with `regex`; a regex handles `\t` and `\xNN` on its own.

## Output that looks like a suffix

When the output line itself ends in something that parses as a modifier, add an explicit kind. Only the last modifier is parsed, so `Hello (equal) (equal)` is an equal expectation for the text `Hello (equal)`.

```scrut
$ printf 'Hello (equal)\n'
Hello (equal) (equal)
```

## Interpolated expectations

With `interpolated: true` (a test case configuration key, also usable under `defaults` in front matter; see configuration.md), scrut substitutes environment variables in the expectation text before matching.

| Written | Becomes |
| --- | --- |
| `$NAME` | the value of `NAME` |
| `${NAME}` | the value of `NAME` |
| `$$` | a literal `$` |
| `$UNSET` | left as `$UNSET` when the variable is not set |

- Values come from the shell environment after the shell expression ran: variables exported by earlier test cases, by the same shell expression, by `environment` config, and the scrut-provided ones such as `TMPDIR` and `TESTDIR`.
- Interpolation happens before the kind applies, and values are inserted raw. `$PREFIX* (glob)` works; a value containing `.` or `*` acts as a pattern character inside `regex` or `glob`.
- An unbraced name extends over letters, digits and underscores, so `$NAME_suffix` looks up `NAME_suffix`. Put a non-name character after the variable, or use braces for names without underscores.
- Without `interpolated: true`, `$NAME` in an expectation is literal text.

```scrut
$ export TOOL=scrut PRICE=5
```

```scrut {interpolated: true}
$ printf 'scrut ok\n'
$TOOL ok
```

```scrut {interpolated: true}
$ printf 'scrut-cli\n'
${TOOL}-cli
```

```scrut {interpolated: true}
$ printf 'cost $5\n'
cost $$$PRICE
```

```scrut {interpolated: true}
$ printf '%s/out.txt\n' "$TMPDIR"
$TMPDIR/out.txt
```

scrut 0.5.0 behavior:

- `${NAME}` is only recognized when the name has no underscore. `${MY_VAR}` stays literal text; write `$MY_VAR` instead.
- `scrut update` keeps interpolated lines that still match, but rewrites every line that no longer matches as literal output. A reference such as `$TMPDIR/out.txt` comes back as the expanded path of that one run, which differs on the next run. Restore the variable by hand after the update.

## Choosing a kind

1. Start with `equal`. It is exact, reads like the real output, and `scrut update` reproduces it.
2. Generalize only the part that varies: `Built app in *ms (glob)`, not `* (glob)`. A looser pattern lets regressions through.
3. Prefer `glob` over `regex`. Reach for `regex` when the varying part needs a shape (digits only, a fixed count, alternation) or the text contains a literal `*` or `?` at a varying position.
4. Use `interpolated: true` when the varying part is a known environment value, such as a path under `$TMPDIR`; it stays exact where a glob would not.
5. Use `escaped` for non-printable bytes, and `(escaped) (glob)` when such a line also varies.
6. Use quantifiers when the number of lines varies. When the content does not matter to the test case at all, redirect it away in the shell expression instead of matching it with `* (glob*)`.

## Reading failure output

The default renderer (`auto`, which renders as `pretty`) prints one block per failed test case, then a summary line, and `scrut test` exits 50 when any test case failed. For this test document,

````markdown
# One conjunct expression

```scrut
$ echo Foo && echo Bar && echo Baz
Foo
BAR
Bar
```
````

saved as `fail.md`, scrut 0.5.0 prints:

```text
// =============================================================================
// @ fail.md:4
// -----------------------------------------------------------------------------
// # One conjunct expression
// -----------------------------------------------------------------------------
// $ echo Foo && echo Bar && echo Baz
// =============================================================================

1  1  |   Foo
2     | - BAR
3  2  |   Bar
   3  | + Baz


Result: 1 document(s) with 1 testcase(s): 0 succeeded, 1 failed and 0 skipped
```

Header (lines starting with `//`):

- `// @ path:LINE` is the test document and the line of the `$` line.
- `// # title` is the test case title: the nearest paragraph or `#` heading above the block, where only lines starting with a letter count (list items, code and lines starting with a digit or punctuation do not), and consecutive title lines are joined. Without a title this line is omitted and the JUnit renderer names the test case `line N`.
- `// $ …` is the shell expression.

Body rows read `EXPECTATION OUTPUT | MARKER TEXT`:

- The left column is the expectation's number within the test case, the right column the output line's number. With `--absolute-line-numbers` both columns are offset by the line number of the line before the first expectation: the left column then equals the expectation's line in the file, and the right column is the output line number plus that same offset.
- No marker, both numbers: the expectation matched that output line.
- `-` with only a left number: the expectation found no matching output line.
- `+` with only a right number: the output line was not covered by any expectation.
- Matched rows more than 5 rows away from a `-` or `+` row are omitted, so the first row shown need not be number 1; a `...` row marks such a gap after a mismatch.
- A `+` row is written as a ready-to-use expectation: output with no trailing newline shows as `foo (no-eol)`, and non-printable output as `a\t1 (escaped)`.

A quantified expectation that matched several lines shows as one row with the expectation, followed by continuation rows:

```text
   1  | + foo
1+ 2  |   bar1  // bar* (glob+)
 + 3  |   bar2
 + 4  |   bar3
   5  | + baz
```

`1+ 2` means expectation 1 started matching at output line 2 (the expectation text follows `//`); each ` + N` row is another output line it consumed. `--max-multiline-matched-lines N` (default 100) caps how many such rows are printed, eliding the middle with `…`.

When the exit code differs from the expected one (`[N]`, default 0), output expectations are not checked at all. The body shows both codes and the captured streams, each line prefixed with `#> `:

```text
unexpected exit code
  expected: 2
  actual:   3

## STDOUT
#> Foo
## STDERR
#> err
```

Fix the exit code mismatch first; the output diff appears on the next run.
