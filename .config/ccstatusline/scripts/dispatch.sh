#!/usr/bin/env bash
set -euo pipefail

input=$(cat)
pct=0 session_id="" session_name="" model_id="" transcript=""
# Unit separator, not tab: whitespace IFS characters collapse runs, so an
# empty field would shift every field after it.
IFS=$'\x1f' read -r pct session_id session_name model_id transcript < <(
  printf '%s' "$input" | jq -r '[((.context_window.used_percentage // 0) | floor), .session_id, .session_name, .model.id, .transcript_path] | map(. // "" | tostring) | join("\u001f")'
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

# No metric carries a session's name, so the statusline pushes it to the
# Prometheus that takes Claude Code's metrics, as
# claude_code_session_info{session_id, session_name} valued at the push's
# epoch second, for the dashboards to label sessions by. It pushes when the
# name changes and hourly otherwise, so a view of any hour finds a sample; a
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
    jq -cn --arg id "$session_id" --arg name "$session_name" --argjson now "$now" '{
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
            ]
          }]}
        }]}]
      }]
    }' | curl -sf -m 5 -o /dev/null -H 'Content-Type: application/json' --data-binary @- \
      https://prometheus.kudria.net/api/v1/otlp/v1/metrics ||
      printf '%s\n%s\n' "$((now - 3300))" "$session_name" >"$cache"
  ) </dev/null >/dev/null 2>&1 &
}
report_session_name || true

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
