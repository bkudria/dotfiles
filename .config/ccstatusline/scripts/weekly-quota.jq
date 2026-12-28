#!/usr/bin/jq -rf
# The week's quota, each model's own after it, and the time until the week
# resets. Two sources report the week: the input, as of this session's last
# response, and the copy of /usage that dispatch.sh adds as
# derived.usage_windows, as of its last fetch. Usage only rises until a window
# resets, so of the weeks still under way the higher figure is the newer.
# Only the copy has a model's own quota.
# Empty output hides the segment until a week under way is reported.
now as $now |
def under_way: select(.reset > $now);
# A symbol drawn wider than a cell covers the space after it, so it brings another.
def model_label: {fable: "◈ "}[.] // (.[:1] | ascii_upcase) + .[1:];
(.derived.usage_windows // [] | map(under_way | .used = (.used * 1000 | round / 10))) as $copy |
[ (.rate_limits.seven_day // {} | select(.used_percentage != null and .resets_at != null)
    | {used: .used_percentage, reset: .resets_at} | under_way),
  ($copy[] | select(.window == "seven_day"))
] | max_by(.used) // empty |
(.reset - $now | floor) as $left |
(if $left >= 86400 then "\($left / 86400 | floor)d\($left % 86400 / 3600 | floor)h"
 elif $left >= 3600 then "\($left / 3600 | floor)h\($left % 3600 / 60 | floor)m"
 else "\($left / 60 | floor)m"
 end) as $reset |
[ "7d \(.used | floor)%",
  ($copy[] | select(.window | startswith("seven_day_"))
    | "\(.window | ltrimstr("seven_day_") | model_label) \(.used | floor)%"),
  # The space after ↻ takes the overflow of fonts that draw it wider than a cell.
  "↻ \($reset)"
] | join(" ")
