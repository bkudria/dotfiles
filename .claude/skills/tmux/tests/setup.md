# Shared test setup

Run the suite with `scrut test tests/` from the skill directory. It needs scrut 0.5, tmux 3.3 or later, perl and a shell that can allocate a pseudo-terminal, so it runs outside the eval sandbox.

Every test document prepends this one. It points the tests at `drive` and isolates the document: `TMUX_TMPDIR` becomes the document's own temp directory, so drive's `-L drive` server and its state directories live there and nowhere else.

```scrut
$ source "$TESTDIR/setup.sh"
```
