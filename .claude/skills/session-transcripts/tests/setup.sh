#!/bin/bash
# shellcheck disable=SC2034 # the test documents read the fixture path variables
# Sourced by setup.md, which every test document prepends. Requires scrut's TESTDIR and TMPDIR.

export TZ=UTC LC_ALL=C
# Exported empty rather than unset: scrut's saved shell state cannot unset an inherited variable.
export CLAUDE_CODE_SESSION_ID=

TS_TEST_ROOT=$(cd "$TESTDIR/.." && pwd -P)
TS_TEST_TMP=$(cd "$TMPDIR" && pwd -P)

export HOME="$TS_TEST_TMP/homedir"
mkdir -p "$HOME/.claude"
cp -R "$TESTDIR/fixtures/config/." "$HOME/.claude/"
while IFS=$'\t' read -r rel stamp; do
  [ -n "$rel" ] && touch -t "$stamp" "$HOME/.claude/$rel"
done < "$TESTDIR/fixtures/mtimes.tsv"
export CLAUDE_CONFIG_DIR="$HOME/.claude"

mkdir -p "$TS_TEST_TMP/bin"
ln -sf "$TS_TEST_ROOT/scripts/transcripts" "$TS_TEST_TMP/bin/transcripts"
export PATH="$TS_TEST_TMP/bin:$PATH"

P=$CLAUDE_CONFIG_DIR/projects
ALPHA=$P/-tmp-sessions-fixture-alpha/a7c3e9f1-2b4d-4c6e-8f0a-1b3d5f7a9c2e
STUB=$P/-tmp-sessions-fixture-alpha/b5a7c9e1-0d2f-4a4b-9c6e-8f0a2b4c6d8e
BETA=$P/-tmp-sessions-fixture-beta/b2d4f6a8-1c3e-4a5b-8d7f-9e0a1b2c3d4e
RESUMED=$P/-tmp-sessions-fixture-beta/b9e1c3a5-7d2f-4e6a-8b0c-1d3e5f7a9b2c
FLAT=$P/-tmp-sessions-fixture-flat/c4e6a8b0-2d4f-4a6c-9e8a-0b2c4d6e8f1a
SDK=$P/-tmp-sessions-fixture-scuttlerun-project-Xy12/d1f3b5d7-9e0a-4c2e-a4b6-c8d0e2f4a6b8
RELOC=$P/-tmp-sessions-fixture-reloc/e5a7c9b1-3d5f-4b7d-8f9a-0c1e2a3b4c5d
UNDER=$P/-tmp-sessions-fixture-under-score/f6b8d0e2-4a6c-4e8a-b0c2-d4e6f8a0b2c4
GAMMA=$P/-tmp-sessions-fixture-gamma/c7d9e1f3-5a6b-4c8d-9e0f-1a2b3c4d5e6f
DELTA=$P/-tmp-sessions-fixture-delta/d5e7f9a1-3b5c-4d7e-9f1a-2b4c6d8e0f13
ECHO=$P/-tmp-sessions-fixture-echo/e2c4a6b8-0d2f-4b4d-8e6f-1a3b5c7d9e0f
FOXTROT=$P/-tmp-sessions-fixture-foxtrot/f0d2b4c6-8e0a-4b2c-9d4e-6f8a0b2c4d6e
FORKED=$P/-tmp-sessions-fixture-forked/c3e5a7b9-1d3f-4b5d-8f7a-9c1e3a5b7d9f
RECALL=$P/-tmp-sessions-fixture-recall/e7b9d1f3-5a7c-4e9b-8d1f-3a5c7e9b1d3f
WF=$ALPHA/subagents/workflows/wf_5d1c9a7e-3b2

# Prints its input with the data root replaced by "<root>", so expectations stay independent of TMPDIR.
rel() {
  awk -v root="$CLAUDE_CONFIG_DIR" '{ while ((i = index($0, root)) > 0) $0 = substr($0, 1, i - 1) "<root>" substr($0, i + length(root)); print }'
}
