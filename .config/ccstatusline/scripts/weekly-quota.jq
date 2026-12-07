#!/usr/bin/jq -rf
# Empty output hides the segment until Claude Code reports the weekly window.
.rate_limits.seven_day // {} |
select(.used_percentage != null and .resets_at != null) |
([.resets_at - now, 0] | max | floor) as $left |
(if $left >= 86400 then "\($left / 86400 | floor)d\($left % 86400 / 3600 | floor)h"
 elif $left >= 3600 then "\($left / 3600 | floor)h\($left % 3600 / 60 | floor)m"
 else "\($left / 60 | floor)m"
 end) as $reset |
# The space after ↻ takes the overflow of fonts that draw it wider than a cell.
"7d \(.used_percentage | floor)% ↻ \($reset)"
