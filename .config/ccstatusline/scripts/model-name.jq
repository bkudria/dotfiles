#!/usr/bin/jq -rf
.model.id as $id |
(if ($id | test("fable")) then "Fable"
 elif ($id | test("sonnet")) then "Sonnet"
 elif ($id | test("opus")) then "Opus"
 elif ($id | test("haiku")) then "Haiku"
 else null end) as $family |
# Array-wrapped because capture emits an empty stream on no match, which would
# silently blank the whole segment rather than reaching the display_name fallback.
([$id | capture("claude-(?:fable|sonnet|opus|haiku)-(?<maj>[0-9]+)(?:-(?<min>[0-9]+))?")] | first) as $ver |
(if $family and $ver then
  $family + " " + $ver.maj + (if $ver.min then "." + $ver.min else "" end)
else
  .model.display_name // $id // "Unknown"
end) as $name |
# Effort relative to the model's default (derived by dispatch.sh): a circle at
# the default, polygons with fewer edges below it, stars with more points above.
["low", "medium", "high", "xhigh", "max"] as $levels |
(.effort.level // "") as $live |
(.derived.default_effort // "high") as $model_default |
($levels | index($live)) as $level |
($levels | index($model_default)) as $default |
(if $level == null or $default == null then ""
 else ["▲", "◆", "⬢", "●", "✦", "✶", "✷"][[[$level - $default, -3] | max, 3] | min + 3]
 end) as $effort |
([$effort, (if .derived.ultracode == true then "⋔" else empty end)]
  | map(select(. != "")) | join(" ")) as $badges |
# A trailing braille blank (\u2800) pads the badges from the segment edge. It
# draws as an empty cell without being whitespace, which ccstatusline trims, or
# an invisible character, which Claude Code spells out as its code point.
if $badges == "" then $name else $name + " " + $badges + "\u2800" end
