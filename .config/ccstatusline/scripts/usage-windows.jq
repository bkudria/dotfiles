# The quotas in a copy of /usage, in the shape Claude Code saves to
# ~/.claude.json as cachedUsageUtilization: one {window, used, reset} for each
# open window, used as a ratio and reset in epoch seconds. Windows: five_hour
# and seven_day, and seven_day_<model> for each model with a weekly quota of
# its own. The copy is undocumented, so a row of another shape is skipped.

def epoch: sub("\\.[0-9]+"; "") | sub("(\\+00:00|Z)$"; "Z") | fromdateiso8601;
def window($name; $percent; $resets):
  select($percent | type == "number")
  | select($resets | type == "string")
  | {window: $name, used: ($percent / 100), reset: ($resets | epoch)};

def usage_windows:
  (.utilization // {}) as $usage
  | ($usage.five_hour | objects | window("five_hour"; .utilization_precise; .resets_at)),
    ($usage.seven_day | objects | window("seven_day"; .utilization_precise; .resets_at)),
    (
      ($usage.limits // [])[]
      | select(.kind == "weekly_scoped")
      | (.scope.model.display_name // empty | ascii_downcase | gsub("[^a-z0-9]+"; "_")) as $model
      | window("seven_day_\($model)"; .percent_precise; .resets_at)
    );
