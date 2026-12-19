# The quotas in the copy of /usage that Claude Code saves to ~/.claude.json
# (its cachedUsageUtilization), as OTLP for okubo's Prometheus:
# claude_code.rate_limit.used_ratio and .resets_at, one point per window,
# timed by when /usage fetched them. Nothing when the fetch is no newer than
# $pushed, the last one pushed, or when the copy holds no figures.

include "usage-windows" {search: "./"};

select((.fetchedAtMs // 0) > $pushed)
| .fetchedAtMs as $fetched
| [usage_windows]
| select(length > 0)
| def point($value; $window): {asDouble: $value, timeUnixNano: "\($fetched)000000",
    attributes: [{key: "window", value: {stringValue: $window}}]};
  {resourceMetrics: [{
    resource: {attributes: [{key: "service.name", value: {stringValue: "claude-code-statusline"}}]},
    scopeMetrics: [{metrics: [
      {name: "claude_code.rate_limit.used_ratio",
       gauge: {dataPoints: [.[] | point(.used; .window)]}},
      {name: "claude_code.rate_limit.resets_at",
       gauge: {dataPoints: [.[] | point(.reset; .window)]}}
    ]}]
  }]}
