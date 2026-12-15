#!/bin/bash
# shellcheck disable=SC2034 # the test documents read these variables
# Sourced by setup.md, which every test document prepends. Requires scrut's TESTDIR and TMPDIR.

IG="$(cd "$TESTDIR/../scripts" && pwd -P)/imagegen"
IG_TMP="$TMPDIR"
IG_STUB_BIN="$IG_TMP/stub-bin"

# A private CODEX_HOME, so the stub writes images where the script looks and the real one is untouched.
export CODEX_HOME="$IG_TMP/codex-home"
mkdir -p "$CODEX_HOME/generated_images" "$IG_STUB_BIN"

# A key in the environment would bill the API instead of the ChatGPT plan; the script must drop it.
export OPENAI_API_KEY=sk-test-should-not-reach-codex

# Stub codex: records its arguments (one per line), its working directory, whether it saw
# OPENAI_API_KEY and its stdin (the prompt); writes STUB_IMAGES images (default 1) into a fresh
# session folder under CODEX_HOME, writes STUB_MESSAGE to the -o file and exits STUB_EXIT.
cat > "$IG_STUB_BIN/codex" <<'STUB'
#!/bin/bash
log="${CODEX_HOME}/../codex"
printf '%s\n' "$@" > "$log.args"
pwd -P > "$log.pwd"
if [ -n "${OPENAI_API_KEY+set}" ]; then echo set; else echo unset; fi > "$log.key"
cat > "$log.prompt"
out=""
while [ $# -gt 0 ]; do
  case "$1" in -o|--output-last-message) out="$2"; shift ;; esac
  shift
done
session="$CODEX_HOME/generated_images/session-$RANDOM$RANDOM"
mkdir -p "$session"
for ((n = 1; n <= ${STUB_IMAGES:-1}; n++)); do printf 'PNG %s\n' "$n" > "$session/ig_$n.png"; done
[ -n "$out" ] && printf '%s\n' "${STUB_MESSAGE:-Done.}" > "$out"
exit "${STUB_EXIT:-0}"
STUB
chmod +x "$IG_STUB_BIN/codex"
export PATH="$IG_STUB_BIN:$PATH"

# codex_args: the arguments the stub last received, one per line.
codex_args() { cat "$IG_TMP/codex.args"; }
# codex_prompt: the prompt the stub last read from stdin.
codex_prompt() { cat "$IG_TMP/codex.prompt"; }
# codex_opt FLAG: the value the stub last received after FLAG.
codex_opt() { codex_args | awk -v f="$1" 'prev == f { print; exit } { prev = $0 }'; }
