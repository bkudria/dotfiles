# Shared test setup

Run the suite with `scrut test tests/` from the skill directory. It needs scrut 0.5, tmux and gum on the host and a shell that can allocate a pseudo-terminal, so it runs outside the eval sandbox.

Every test document prepends this one. It points the tests at the scripts next to them, gives the document a private tmux server (its own socket, no configuration) and installs a stub `gum` that records how it was called. Documents that drive real gum use `attached.sh` under scrut's interactive mode, with scrut's terminal as the attached tmux client.

```scrut
$ source "$TESTDIR/setup.sh"
```
