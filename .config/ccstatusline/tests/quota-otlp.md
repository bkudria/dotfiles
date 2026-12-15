# quota-otlp.jq

The quotas in the copy of `/usage` that Claude Code saves to `~/.claude.json`
(`cachedUsageUtilization`), as the OTLP the statusline pushes to okubo's
Prometheus. `fixtures/usage.json` is a real copy, trimmed and with its account
id blanked. `points` lists each data point as metric, window, value and time.

```scrut
$ points() {
>   jq -c --argjson pushed "${2:-0}" -f "$TESTDIR/../scripts/quota-otlp.jq" "$1" |
>     jq -r '.resourceMetrics[].scopeMetrics[].metrics[] | .name as $name
>       | .gauge.dataPoints[] | "\($name) \(.attributes[0].value.stringValue) \(.asDouble) \(.timeUnixNano)"'
> }
```

Each quota is pushed under its window: the week for all models, each model's
own week from its scoped row, and the five-hour window, timed by when `/usage`
fetched them.

```scrut
$ points "$TESTDIR/fixtures/usage.json"
claude_code.rate_limit.used_ratio five_hour 0.115 1797310938711000000
claude_code.rate_limit.used_ratio seven_day 0.38 1797310938711000000
claude_code.rate_limit.used_ratio seven_day_fable 0.42200000000000004 1797310938711000000
claude_code.rate_limit.resets_at five_hour 1797325200 1797310938711000000
claude_code.rate_limit.resets_at seven_day 1797418800 1797310938711000000
claude_code.rate_limit.resets_at seven_day_fable 1797418800 1797310938711000000
```

The points come from the statusline's own service, as before.

```scrut
$ jq -c --argjson pushed 0 -f "$TESTDIR/../scripts/quota-otlp.jq" "$TESTDIR/fixtures/usage.json" |
>   jq -r '.resourceMetrics[].resource.attributes[] | "\(.key)=\(.value.stringValue)"'
service.name=claude-code-statusline
```

Nothing is pushed for a fetch no newer than the last one pushed.

```scrut
$ points "$TESTDIR/fixtures/usage.json" 1797310938711 | wc -l | tr -d ' '
0
```

A window that is not open is skipped, not pushed as nothing used.

```scrut
$ jq '.utilization.five_hour = null' "$TESTDIR/fixtures/usage.json" > closed.json &&
>   points closed.json | cut -d' ' -f2 | sort -u
seven_day
seven_day_fable
```

A model's name becomes its window's suffix in lower case, any run of other
characters an underscore.

```scrut
$ jq '.utilization.limits[1].scope.model.display_name = "Opus 5.5"' "$TESTDIR/fixtures/usage.json" > renamed.json &&
>   points renamed.json | cut -d' ' -f2 | sort -u
five_hour
seven_day
seven_day_opus_5_5
```

A copy without the figures, as when Claude Code changes its shape, pushes
nothing rather than failing.

```scrut
$ printf '{"fetchedAtMs": 1797310938711}' > bare.json && points bare.json | wc -l | tr -d ' '
0
```
