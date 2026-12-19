#!/usr/bin/env bash
set -euo pipefail

input=$(cat)
pct=0 session_id="" session_name="" model_id="" transcript="" project_dir=""
# Unit separator, not tab: whitespace IFS characters collapse runs, so an
# empty field would shift every field after it.
IFS=$'\x1f' read -r pct session_id session_name model_id transcript project_dir < <(
  printf '%s' "$input" | jq -r '[((.context_window.used_percentage // 0) | floor), .session_id, .session_name, .model.id, .transcript_path,
    (.workspace.project_dir // .cwd)] | map(. // "" | tostring) | join("\u001f")'
) || true

cache_root="${XDG_CACHE_HOME:-$HOME/.cache}/claude-statusline"

# The input gives the live effort level but not the model's default, which
# Claude Code keeps in its cached model catalog. Looked up once per model and
# again only when a catalog file changes.
model_default_effort() {
  local model="${model_id%%\[*}"
  [[ $model =~ ^[A-Za-z0-9._-]+$ && $model != *..* ]] || return 0
  local catalog="$HOME/.claude/cache/model-catalog"
  local cache="$cache_root/default-effort/$model" f stale=0
  if [ -f "$cache" ]; then
    for f in "$catalog"/*.json; do
      [ "$f" -nt "$cache" ] && stale=1 && break
    done
  else
    stale=1
  fi
  if ((stale)); then
    local files=()
    for f in "$catalog"/*-cc.json "$catalog"/published-*.json; do
      [ -f "$f" ] && files+=("$f")
    done
    mkdir -p "${cache%/*}"
    { ((${#files[@]})) && jq -rn --arg id "$model" '
        [inputs | .document.surfaces.cc.model_selector_config[]?.models[]?
          | select(.id == $id) | .runtime.default_effort // empty] | first // ""
      ' "${files[@]}"; } >"$cache" 2>/dev/null || true
  fi
  local effort=""
  read -r effort <"$cache" || true
  echo "$effort"
}

# The input says nothing about ultracode, so this reads its markers from the
# transcript: /effort's own output, and the attachment Claude Code adds to each
# turn it is on and to the first turn after it goes off. The last marker wins.
# Anchoring on the JSON around each marker keeps quoted mentions, such as tool
# output, from matching. A per-session offset means each tick reads only what
# the transcript gained since the last one.
# Remove once the input reports it: https://github.com/anthropics/claude-code/issues/114937
ultracode_state() {
  [[ $session_id =~ ^[A-Za-z0-9-]+$ ]] && [ -f "$transcript" ] || { echo false; return; }
  local cache="$cache_root/ultracode/$session_id" offset=0 state=false size marker=""
  if [ -f "$cache" ]; then
    read -r offset state <"$cache" || true
    [[ $offset =~ ^[0-9]+$ && $state =~ ^(true|false)$ ]] || offset=0 state=false
    if [ ! "$transcript" -nt "$cache" ]; then
      echo "$state"
      return
    fi
  fi
  size=$(wc -c <"$transcript")
  size=$((size))
  ((size < offset)) && offset=0 state=false
  ((size > offset)) && marker=$(
    tail -c +$((offset + 1)) "$transcript" | head -c $((size - offset)) |
      grep -oE '"type":"ultra_effort_(enter|exit)"|"role":"user","content":"<local-command-stdout>(Set effort level to ultracode|[^"<]*Ultracode o(n|ff))' |
      tail -n 1
  ) || true
  case "$marker" in
    *exit* | *off) state=false ;;
    ?*) state=true ;;
  esac
  mkdir -p "${cache%/*}"
  printf '%s %s\n' "$size" "$state" >"$cache"
  echo "$state"
}

# Posts the OTLP JSON on stdin to okubo's Prometheus, which requires the
# bearer token from the login Keychain. The header goes through a file
# descriptor so the token stays out of the process list.
push_otlp() {
  local token
  token=$(/usr/bin/security find-generic-password -s otel.kudria.net -a access-token -w) || return 1
  curl -sf -m 5 -o /dev/null -H 'Content-Type: application/json' \
    -H @<(printf 'Authorization: Bearer %s\n' "$token") --data-binary @- \
    https://prometheus.kudria.net/api/v1/otlp/v1/metrics
}

# The name of the git repository holding the session's project directory:
# its origin remote's, else its main checkout's directory, so a session in a
# linked worktree names the repository rather than the worktree. Claude
# Code's own vcs.repository.name comes from the remote and is absent in
# $HOME, so this covers repositories without a remote and the dotfiles.
repository_name() {
  local remote common
  if remote=$(git -C "$project_dir" remote get-url origin 2>/dev/null) && [ -n "$remote" ]; then
    remote=${remote%/}
    remote=${remote##*[/:]}
    printf '%s' "${remote%.git}"
  elif common=$(git -C "$project_dir" rev-parse --path-format=absolute --git-common-dir 2>/dev/null); then
    common=${common%/.git}
    common=${common##*/}
    printf '%s' "${common%.git}"
  fi
}

# No metric carries a session's name, so the statusline pushes it to the
# Prometheus that takes Claude Code's metrics, as
# claude_code_session_info{session_id, session_name, repository_name} valued
# at the push's epoch second, for the dashboards to label sessions by;
# repository_name is left out outside a repository. It pushes when the name
# changes and hourly otherwise, so a view of any hour finds a sample; a
# failed push retries after five minutes. This runs on every refresh, so the
# common path reads one cache file with builtins and forks nothing.
report_session_name() {
  [[ $session_id =~ ^[A-Za-z0-9-]+$ ]] && [ -n "$session_name" ] || return 0
  local dir="${XDG_CACHE_HOME:-$HOME/.cache}/claude-session-names"
  local cache="$dir/$session_id" now=${EPOCHSECONDS:-$(date +%s)}
  local pushed_at=0 pushed_name=""
  if [ -f "$cache" ]; then
    { read -r pushed_at && read -r pushed_name; } <"$cache" || true
    [[ $pushed_at =~ ^[0-9]+$ ]] || pushed_at=0
  fi
  if [ "$pushed_name" = "$session_name" ] && ((now - pushed_at < 3600)); then
    return 0
  fi
  mkdir -p "$dir"
  printf '%s\n%s\n' "$now" "$session_name" >"$cache"
  (
    jq -cn --arg id "$session_id" --arg name "$session_name" --arg repository "$(repository_name)" --argjson now "$now" '{
      resourceMetrics: [{
        resource: {attributes: [{key: "service.name", value: {stringValue: "claude-code-statusline"}}]},
        scopeMetrics: [{metrics: [{
          name: "claude_code.session.info",
          gauge: {dataPoints: [{
            asDouble: $now,
            timeUnixNano: "\($now)000000000",
            attributes: [
              {key: "session.id", value: {stringValue: $id}},
              {key: "session.name", value: {stringValue: $name}}
            ] + if $repository == "" then [] else [{key: "repository.name", value: {stringValue: $repository}}] end
          }]}
        }]}]
      }]
    }' | push_otlp ||
      printf '%s\n%s\n' "$((now - 3300))" "$session_name" >"$cache"
  ) </dev/null >/dev/null 2>&1 &
}
report_session_name || true

# The subscription's quotas, from the copy of /usage that Claude Code saves
# to ~/.claude.json, since the input's rate_limits carry no model's own
# quota and an idle session's are those of its last response. While any
# session is open, /usage is refreshed every five minutes by a headless run,
# one for all sessions, without hooks or telemetry, in the cache directory so
# no project's settings apply. Telemetry is turned off in the run's own
# settings, since the env block of ~/.claude/settings.json outranks the shell.
# The session's own credentials are dropped: any of them outranks the claude.ai
# login in a headless run, which then exits 0 without fetching the quotas.
refresh_usage() {
  local stamp="$cache_root/usage-refresh" now=${EPOCHSECONDS:-$(date +%s)}
  [ -f "$stamp" ] && (( now - $(stat -f %m "$stamp") < 300 )) && return 0
  mkdir -p "$cache_root" && touch "$stamp"
  (
    cd "$cache_root" &&
      env -u ANTHROPIC_API_KEY -u ANTHROPIC_AUTH_TOKEN -u CLAUDE_CODE_OAUTH_TOKEN \
        timeout 60 claude -p --no-session-persistence \
        --settings '{"disableAllHooks":true,"env":{"CLAUDE_CODE_ENABLE_TELEMETRY":"0"}}' /usage
  ) </dev/null >/dev/null 2>"$cache_root/usage-refresh.err" &
}
refresh_usage || true

# Each fetch is pushed once, by quota-otlp.jq, as
# claude_code_rate_limit_used_ratio{window} and
# claude_code_rate_limit_resets_at{window} timed by when /usage fetched it,
# so a quota that falls, as at a reset, is believed. The stamp holds the
# last fetch pushed and is read only once ~/.claude.json changes after it; a
# failed push removes it, so the next tick tries again.
report_usage() {
  local claude="$HOME/.claude.json" stamp="$cache_root/usage-pushed" pushed=0 usage fetched otlp
  [ -f "$claude" ] || return 0
  [ -f "$stamp" ] && { [ "$claude" -nt "$stamp" ] || return 0; pushed=$(<"$stamp"); }
  [[ $pushed =~ ^[0-9]+$ ]] || pushed=0
  usage=$(jq -c '.cachedUsageUtilization // empty' "$claude" 2>/dev/null) || return 0
  otlp=$(jq -c --argjson pushed "$pushed" -f "$HOME/.config/ccstatusline/scripts/quota-otlp.jq" <<<"$usage") || return 0
  if [ -z "$otlp" ]; then
    touch "$stamp" 2>/dev/null
    return 0
  fi
  fetched=$(jq -r '.fetchedAtMs' <<<"$usage")
  mkdir -p "$cache_root" && printf '%s\n' "$fetched" >"$stamp"
  (
    printf '%s' "$otlp" | push_otlp || rm -f "$stamp"
  ) </dev/null >/dev/null 2>&1 &
}
report_usage || true

# The quotas in Claude Code's copy of /usage, as usage-windows.jq lists them,
# for the weekly segment: the input has no model's own quota, and in an idle
# session none newer than its last response. Every refresh hands them over,
# so they are kept in a file of their own, made again only once
# ~/.claude.json changes.
usage_windows="$cache_root/usage-windows.json"
extract_usage_windows() {
  local claude="$HOME/.claude.json" tmp="$usage_windows.$$"
  [ -f "$claude" ] || return 0
  [ -f "$usage_windows" ] && [ ! "$claude" -nt "$usage_windows" ] && return 0
  mkdir -p "$cache_root"
  jq -c -L "$(dirname "${BASH_SOURCE[0]}")" \
    'include "usage-windows"; [.cachedUsageUtilization // {} | usage_windows]' "$claude" >"$tmp" 2>/dev/null &&
    mv "$tmp" "$usage_windows" || rm -f "$tmp"
}
extract_usage_windows || true
[ -f "$usage_windows" ] || usage_windows=/dev/null

if [ "${pct:-0}" -ge 20 ]; then
  config="$HOME/.config/ccstatusline/settings-20.json"
elif [ "${pct:-0}" -ge 15 ]; then
  config="$HOME/.config/ccstatusline/settings-15.json"
elif [ "${pct:-0}" -ge 10 ]; then
  config="$HOME/.config/ccstatusline/settings-10.json"
else
  config="$HOME/.config/ccstatusline/settings.json"
fi

default_effort=$(model_default_effort) || default_effort=""
ultracode=$(ultracode_state) || ultracode=false

printf '%s' "$input" |
  jq -c --arg effort "$default_effort" --argjson ultracode "${ultracode:-false}" \
    --slurpfile usage_windows "$usage_windows" \
    '. + {derived: {default_effort: (if $effort == "" then null else $effort end), ultracode: $ultracode,
      usage_windows: ($usage_windows[0] // [])}}' |
  ccstatusline --config "$config"
