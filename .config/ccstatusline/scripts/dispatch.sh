#!/usr/bin/env bash
set -euo pipefail

input=$(cat)
pct=0 session_id="" session_name=""
IFS=$'\t' read -r pct session_id session_name < <(
  printf '%s' "$input" | jq -r '[((.context_window.used_percentage // 0) | floor), (.session_id // ""), (.session_name // "")] | @tsv'
) || true

# No metric carries a session's name, so the statusline pushes it to the
# Prometheus that takes Claude Code's metrics, as
# claude_code_session_info{session_id, session_name} valued at the push's
# epoch second, for the dashboards to label sessions by. It pushes when the
# name changes and hourly otherwise, so a view of any hour finds a sample; a
# failed push retries after five minutes. This runs every second, so the
# common path reads one cache file with builtins and forks nothing.
report_session_name() {
  [ -n "$session_id" ] && [ -n "$session_name" ] || return 0
  local dir="${XDG_CACHE_HOME:-$HOME/.cache}/claude-session-names"
  local cache="$dir/$session_id" now=${EPOCHSECONDS:-$(date +%s)}
  local pushed_at=0 pushed_name=""
  if [ -f "$cache" ]; then
    { read -r pushed_at && read -r pushed_name; } <"$cache" || true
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

printf '%s' "$input" | ccstatusline --config "$config"
