# Shared test setup

Run the suite with `scrut test tests/` from the skill directory (needs scrut 0.5, jq 1.7+, ripgrep).

Every test document prepends this one: it installs the fixture tree as a private `CLAUDE_CONFIG_DIR` and puts the
dispatcher on `PATH` as `transcripts`.

```scrut
$ source "$TESTDIR/setup.sh"
```
