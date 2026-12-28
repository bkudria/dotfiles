# weekly-quota.jq

The weekly segment: how much of the week's quota is used, and how long until
the week resets. `segment` prints it for an input written as a jq object, in
which `$now` is the current time, so a reset can be an offset from it.

```scrut
$ segment() { jq -n "(now | floor) as \$now | $1" | jq -rf "$TESTDIR/../scripts/weekly-quota.jq"; }
```

Claude Code reports the week with each response, in the input's `rate_limits`.

```scrut
$ segment '{rate_limits: {seven_day: {used_percentage: 38.2, resets_at: ($now + 185400)}}}'
7d 38% ↻ 2d3h
```

`dispatch.sh` adds the quotas from Claude Code's copy of `/usage`, which is
refreshed while any session is open. The segment shows the week from there
before the session's first response, when the input has none.

```scrut
$ segment '{derived: {usage_windows: [{window: "seven_day", used: 0.38, reset: ($now + 185400)}]}}'
7d 38% ↻ 2d3h
```

A quota in the copy is a ratio, and shows as the percent it was made from.

```scrut
$ segment '{derived: {usage_windows: [{window: "seven_day", used: 0.29, reset: ($now + 185400)}]}}'
7d 29% ↻ 2d3h
```

Usage only rises until the week resets, so when both report the week, the
higher figure is the newer one. In a session left idle that is the copy's,
while other sessions spend the quota.

```scrut
$ segment '{rate_limits: {seven_day: {used_percentage: 31, resets_at: ($now + 185400)}},
>   derived: {usage_windows: [{window: "seven_day", used: 0.38, reset: ($now + 185401)}]}}'
7d 38% ↻ 2d3h
```

In a session at work it is the input's, since the copy can be minutes old.

```scrut
$ segment '{rate_limits: {seven_day: {used_percentage: 40.5, resets_at: ($now + 185400)}},
>   derived: {usage_windows: [{window: "seven_day", used: 0.38, reset: ($now + 185401)}]}}'
7d 40% ↻ 2d3h
```

A week that has reset says nothing about the one under way, so it is left out,
and the other source's week shows.

```scrut
$ segment '{rate_limits: {seven_day: {used_percentage: 90, resets_at: ($now - 60)}},
>   derived: {usage_windows: [{window: "seven_day", used: 0.02, reset: ($now + 185400)}]}}'
7d 2% ↻ 2d3h
```

With no week under way in either, the segment is empty, which hides it.

```scrut
$ segment '{derived: {usage_windows: [{window: "seven_day", used: 0.9, reset: ($now - 60)}]}}' | wc -c | tr -d ' '
0
```

A model with a weekly quota of its own follows the week, under its symbol. Only
the copy has these.

```scrut
$ segment '{rate_limits: {seven_day: {used_percentage: 38.2, resets_at: ($now + 185400)}},
>   derived: {usage_windows: [{window: "five_hour", used: 0.115, reset: ($now + 7200)},
>     {window: "seven_day", used: 0.38, reset: ($now + 185400)},
>     {window: "seven_day_fable", used: 0.422, reset: ($now + 185400)}]}}'
7d 38% ◈  42% ↻ 2d3h
```

A model without a symbol goes by its name.

```scrut
$ segment '{derived: {usage_windows: [{window: "seven_day", used: 0.38, reset: ($now + 185400)},
>     {window: "seven_day_opus", used: 0.422, reset: ($now + 185400)}]}}'
7d 38% Opus 42% ↻ 2d3h
```

A model's week that has reset is left out, like the week itself.

```scrut
$ segment '{derived: {usage_windows: [{window: "seven_day", used: 0.38, reset: ($now + 185400)},
>     {window: "seven_day_fable", used: 0.9, reset: ($now - 60)}]}}'
7d 38% ↻ 2d3h
```
