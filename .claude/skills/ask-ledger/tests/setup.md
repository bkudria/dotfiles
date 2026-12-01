# Shared test setup

Run the suite with `scrut test tests/` from the skill directory (needs scrut 0.5, jq 1.7+ and lockf).

Every test document prepends this one. It copies `fixtures/store` into the document's own temp directory and
points `ASK_LEDGER_DIR` at the copy, fixes the clock with `ASK_LEDGER_NOW=2026-11-30T12:00:00Z`, moves `HOME` and
`XDG_DATA_HOME` into the temp directory, and puts the dispatcher on `PATH` as `ask-ledger`.
`fixtures/FACTS.md` describes the records. A case that changes the store first takes a copy of its own with
`own_store NAME`, so that every case starts from the fixture.

```scrut
$ source "$TESTDIR/setup.sh"
```
