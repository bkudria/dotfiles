# The /usage refresh

While a session is open, `dispatch.sh` refreshes the copy of `/usage` that
Claude Code saves with a headless `claude -p`. Each test runs the statusline
in an empty home, with a stand-in `claude` that records its environment and the
arguments it was given, and a stand-in `ccstatusline` that prints nothing.

```scrut
$ export HOME="$TMPDIR/home" XDG_CACHE_HOME="$TMPDIR/cache" ARGS="$TMPDIR/claude-args" ENVIRONMENT="$TMPDIR/claude-env"
> mkdir -p "$HOME" "$TMPDIR/bin"
> printf '#!/bin/sh\nenv >"$ENVIRONMENT"\nprintf "%%s\\n" "$@" >"$ARGS"\n' >"$TMPDIR/bin/claude"
> printf '#!/bin/sh\ncat >/dev/null\n' >"$TMPDIR/bin/ccstatusline"
> chmod +x "$TMPDIR/bin/claude" "$TMPDIR/bin/ccstatusline"
> export PATH="$TMPDIR/bin:$PATH"
> refresh() {
>   rm -f "$ARGS" "$XDG_CACHE_HOME/claude-statusline/usage-refresh"
>   echo '{}' | "$TESTDIR/../scripts/dispatch.sh"
>   for _ in $(seq 50); do [ -s "$ARGS" ] && break; sleep 0.1; done
> }
```

The refresh exports no telemetry. The shell's `CLAUDE_CODE_ENABLE_TELEMETRY`
would lose to the `env` block of `~/.claude/settings.json`, which turns it on,
so the run passes it in its own settings, which take precedence; otherwise
every refresh would arrive on okubo as a new headless session.

```scrut
$ refresh
> sed -n '/^--settings$/{n;p;}' "$ARGS" | jq -c '{hooks: .disableAllHooks, telemetry: .env.CLAUDE_CODE_ENABLE_TELEMETRY}'
{"hooks":true,"telemetry":"0"}
```

The refresh signs in with the claude.ai login whatever the session's
environment holds. An API key or a token there outranks the login in a headless
run, which then reports API costs without fetching the quotas, and exits 0.

```scrut
$ export ANTHROPIC_API_KEY=key ANTHROPIC_AUTH_TOKEN=token CLAUDE_CODE_OAUTH_TOKEN=token
> refresh
> grep -cE '^HOME=' "$ENVIRONMENT"
> grep -oE '^(ANTHROPIC_API_KEY|ANTHROPIC_AUTH_TOKEN|CLAUDE_CODE_OAUTH_TOKEN)=' "$ENVIRONMENT" || echo no other credential
1
no other credential
```
