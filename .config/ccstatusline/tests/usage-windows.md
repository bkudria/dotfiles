# The quotas handed to the segments

`dispatch.sh` adds the quotas in Claude Code's copy of `/usage` to the input it
hands ccstatusline, as `derived.usage_windows`, for the weekly segment. Each
test runs the statusline in an empty home, with a stand-in `ccstatusline` that
keeps the input it was given, and stand-ins for `claude` and `curl` that do
nothing. `copy` saves `fixtures/usage.json` as Claude Code's copy, changed by a
jq filter and without its fetch time, so there is no fetch to push. `windows`
runs the statusline and lists the quotas it handed over.

```scrut
$ export HOME="$TMPDIR/home" XDG_CACHE_HOME="$TMPDIR/cache" INPUT="$TMPDIR/input.json"
> mkdir -p "$HOME" "$TMPDIR/bin"
> printf '#!/bin/sh\ncat >"$INPUT"\n' >"$TMPDIR/bin/ccstatusline"
> printf '#!/bin/sh\n' >"$TMPDIR/bin/claude"
> cp "$TMPDIR/bin/claude" "$TMPDIR/bin/curl"
> chmod +x "$TMPDIR"/bin/*
> export PATH="$TMPDIR/bin:$PATH"
> copy() { jq "{cachedUsageUtilization: (del(.fetchedAtMs) | $1)}" "$TESTDIR/fixtures/usage.json" >"$HOME/.claude.json"; }
> windows() { echo '{}' | "$TESTDIR/../scripts/dispatch.sh" && jq -c '.derived.usage_windows[]' "$INPUT"; }
```

Before Claude Code has saved a copy, there are none.

```scrut
$ echo '{}' | "$TESTDIR/../scripts/dispatch.sh" && jq -c '.derived.usage_windows' "$INPUT"
[]
```

Each quota in the copy is handed over under its window, as a ratio and the
second it resets.

```scrut
$ copy . && windows
{"window":"five_hour","used":0.115,"reset":1797325200}
{"window":"seven_day","used":0.38,"reset":1797418800}
{"window":"seven_day_fable","used":0.42200000000000004,"reset":1797418800}
```

When Claude Code saves a newer copy, its quotas replace them.

```scrut
$ sleep 1 && copy '.utilization.seven_day.utilization_precise = 39.5' && windows | grep -F '"seven_day"'
{"window":"seven_day","used":0.395,"reset":1797418800}
```
