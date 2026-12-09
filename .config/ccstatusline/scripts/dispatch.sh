#!/usr/bin/env bash
set -euo pipefail

input=$(cat)
pct=0 session_id="" session_name="" model_id="" transcript="" project_dir="" rate_limits=""
# Unit separator, not tab: whitespace IFS characters collapse runs, so an
# empty field would shift every field after it.
IFS=$'\x1f' read -r pct session_id session_name model_id transcript project_dir rate_limits < <(
  printf '%s' "$input" | jq -r '[((.context_window.used_percentage // 0) | floor), .session_id, .session_name, .model.id, .transcript_path,
    (.workspace.project_dir // .cwd),
    ([.rate_limits // {} | to_entries[] | select(.value.used_percentage != null and .value.resets_at != null)
      | "\(.key) \(.value.used_percentage) \(.value.resets_at)"] | join(";"))] | map(. // "" | tostring) | join("\u001f")'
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
# failed push retries after five minutes. This runs every second, so the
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

# The subscription's usage, from the input's rate_limits, pushed the same way
# as claude_code_rate_limit_used_ratio{window} and
# claude_code_rate_limit_resets_at{window}, for the dashboard's pacing. The
# quota is the account's, so every session reports the same figures, but an
# idle one keeps those of its last response: a window is pushed only when its
# usage rises or a new window starts (a reset more than an hour later), never
# when a session reports less than was last pushed. The cache, one line per
# window, is shared by every session; a failed push restores it, so the next
# tick tries again.
report_rate_limits() {
  [ -n "$rate_limits" ] || return 0
  local cache="$cache_root/rate-limits" previous="" line window used reset
  local -A cached_used=() cached_reset=()
  if [ -f "$cache" ]; then
    previous=$(<"$cache")
    while read -r window used reset; do
      [[ $window =~ ^[a-z0-9_]+$ && $used =~ ^[0-9]+$ && $reset =~ ^[0-9]+$ ]] || continue
      cached_used[$window]=$used cached_reset[$window]=$reset
    done <<<"$previous"
  fi
  local changed=() tenths whole fraction
  local -a windows
  IFS=';' read -ra windows <<<"$rate_limits"
  for line in "${windows[@]}"; do
    read -r window used reset <<<"$line"
    [[ $window =~ ^[a-z0-9_]+$ && $used =~ ^[0-9]+(\.[0-9]+)?$ && $reset =~ ^[0-9]+$ ]] || continue
    whole=${used%%.*} fraction=0
    [[ $used == *.* ]] && fraction=${used#*.} && fraction=${fraction:0:1}
    tenths=$((10#$whole * 10 + 10#$fraction))
    if [ -n "${cached_reset[$window]:-}" ] && ((reset < cached_reset[$window] + 3600)) &&
      ((tenths <= cached_used[$window])); then
      continue
    fi
    cached_used[$window]=$tenths cached_reset[$window]=$reset
    changed+=("$window $used $reset")
  done
  ((${#changed[@]})) || return 0
  mkdir -p "$cache_root"
  for window in "${!cached_used[@]}"; do
    printf '%s %s %s\n' "$window" "${cached_used[$window]}" "${cached_reset[$window]}"
  done >"$cache"
  local now=${EPOCHSECONDS:-$(date +%s)}
  (
    printf '%s\n' "${changed[@]}" | jq -Rn --argjson now "$now" '
      [inputs | split(" ") | {window: .[0], used: (.[1] | tonumber), reset: (.[2] | tonumber)}] as $windows
      | def point($value; $window): {asDouble: $value, timeUnixNano: "\($now)000000000",
          attributes: [{key: "window", value: {stringValue: $window}}]};
      {resourceMetrics: [{
        resource: {attributes: [{key: "service.name", value: {stringValue: "claude-code-statusline"}}]},
        scopeMetrics: [{metrics: [
          {name: "claude_code.rate_limit.used_ratio",
           gauge: {dataPoints: [$windows[] | point(.used / 100; .window)]}},
          {name: "claude_code.rate_limit.resets_at",
           gauge: {dataPoints: [$windows[] | point(.reset; .window)]}}
        ]}]
      }]}' | push_otlp ||
      printf '%s\n' "$previous" >"$cache"
  ) </dev/null >/dev/null 2>&1 &
}
report_rate_limits || true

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
    '. + {derived: {default_effort: (if $effort == "" then null else $effort end), ultracode: $ultracode}}' |
  ccstatusline --config "$config"
