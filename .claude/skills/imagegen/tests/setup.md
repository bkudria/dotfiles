# Shared test setup

Run the suite with `scrut test tests/` from the skill directory. It needs scrut 0.5 and bash; it never runs the real Codex, so it spends no ChatGPT quota and needs no login.

Every test document prepends this one. It points the tests at the script, gives the document a private `CODEX_HOME`, sets an `OPENAI_API_KEY` the script must not pass on, and puts a stub `codex` first on `PATH` that records how it was called and writes fake images where real Codex would.

```scrut
$ source "$TESTDIR/setup.sh"
```
