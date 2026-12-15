# The quotas in the copy of /usage that Claude Code saves to ~/.claude.json
# (its cachedUsageUtilization), as OTLP for okubo's Prometheus:
# claude_code.rate_limit.used_ratio and .resets_at, one point per window,
# timed by when /usage fetched them. Windows: five_hour and seven_day, and
# seven_day_<model> for each model with a weekly quota of its own. Nothing
# when the fetch is no newer than $pushed, the last one pushed, or when the
# copy holds no figures. The copy is undocumented, so a row of another shape
# is skipped.

def epoch: sub("\\.[0-9]+"; "") | sub("(\\+00:00|Z)$"; "Z") | fromdateiso8601;
def window($name; $percent; $resets):
  select($percent | type == "number")
  | select($resets | type == "string")
  | {window: $name, used: ($percent / 100), reset: ($resets | epoch)};

select((.fetchedAtMs // 0) > $pushed)
| .fetchedAtMs as $fetched
| (.utilization // {}) as $usage
| [
    ($usage.five_hour | objects | window("five_hour"; .utilization_precise; .resets_at)),
    ($usage.seven_day | objects | window("seven_day"; .utilization_precise; .resets_at)),
    (
      ($usage.limits // [])[]
      | select(.kind == "weekly_scoped")
      | (.scope.model.display_name // empty | ascii_downcase | gsub("[^a-z0-9]+"; "_")) as $model
      | window("seven_day_\($model)"; .percent_precise; .resets_at)
    )
  ]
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
