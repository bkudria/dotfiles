#!/bin/bash
# shellcheck disable=SC2034 # the test documents read these variables
# Sourced by setup.md, which every test document prepends. Requires scrut's TESTDIR and TMPDIR.

export TZ=UTC LC_ALL=C

AL_TEST_ROOT=$(cd "$TESTDIR/.." && pwd -P)
AL_TEST_TMP=$(cd "$TMPDIR" && pwd -P)
FIXTURES=$TESTDIR/fixtures

# A command that falls back to the default store location must land inside the document's own
# directory, never in the real ~/.local/share/ask-ledger.
export HOME="$AL_TEST_TMP/home"
export XDG_DATA_HOME="$AL_TEST_TMP/xdg"
mkdir -p "$HOME" "$XDG_DATA_HOME"

export ASK_LEDGER_DIR="$AL_TEST_TMP/store"
cp -R "$FIXTURES/store" "$ASK_LEDGER_DIR"
export ASK_LEDGER_NOW=2026-11-30T12:00:00Z

mkdir -p "$AL_TEST_TMP/bin"
ln -sf "$AL_TEST_ROOT/scripts/ask-ledger" "$AL_TEST_TMP/bin/ask-ledger"
export PATH="$AL_TEST_TMP/bin:$PATH"

# own_store <name>: points ASK_LEDGER_DIR at a new copy of fixtures/store, named <name> in the document's temp
# directory, for a case that changes the store.
own_store() {
  export ASK_LEDGER_DIR="$AL_TEST_TMP/$1"
  cp -R "$FIXTURES/store" "$ASK_LEDGER_DIR"
}

# Prints its input with the document's temp directory replaced by "<tmp>", so expectations stay
# independent of TMPDIR.
rel() {
  awk -v root="$AL_TEST_TMP" '{ while ((i = index($0, root)) > 0) $0 = substr($0, 1, i - 1) "<tmp>" substr($0, i + length(root)); print }'
}
