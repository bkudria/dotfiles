---
prepend: [setup.md]
append: [teardown.md]
---

# Persistent interactions

`start-interaction.sh` opens one pane and records its id in the `@interactive-tmux-interaction` option of the caller's pane. From then on every `run-interactive.sh` call made from that pane runs its command in that pane instead of opening a pane of its own, until `end-interaction.sh` closes it. The first group drives a whole lifecycle with the stub gum from a script inside a detached session; the second drives real gum with keys from scrut's terminal.

## An agent script drives a whole lifecycle with the stub gum

The script runs inside a detached 60x40 session, where bare `tmux` addresses the document's private server, and appends everything it observes to `observed`, writing `<id>` for the interaction id where the caller's pane names it. It starts an interaction, runs two commands through `run-interactive.sh`, ends a different id, ends its own id and finally runs one more command with no interaction active. The stub gum prints `picked` and exits 3 so that a default of empty output or exit 0 cannot pass by accident.

```scrut
$ printf 'scripts=%q\n' "$IT_SCRIPTS" > agent.sh && cat >> agent.sh <<'SH'
> note() { printf '%s\n' "$*" >> observed; }
> active() {
>   local value
>   value=$(tmux show-options -pqv -t "$TMUX_PANE" @interactive-tmux-interaction)
>   if [ -n "$value" ]; then echo "${value/$id/<id>}"; else echo unset; fi
> }
> panes() { tmux display-message -p '#{window_panes}'; }
> pointer() { if [ -f "/tmp/$id.dir" ]; then echo present; else echo absent; fi; }
> pointer_files() { ls /tmp/interaction-*.dir 2>/dev/null | xargs; }
>
> id=$("$scripts/start-interaction.sh")
> note "id=$id"
> note "started: active=$(active) panes=$(panes) pointer=$(pointer)"
> out=$("$scripts/run-interactive.sh" gum choose a b c); rc=$?
> note "choose: exit=$rc out=[$out]"
> out=$("$scripts/run-interactive.sh" gum input --placeholder x); rc=$?
> note "input: exit=$rc out=[$out]"
> "$scripts/end-interaction.sh" interaction-0-0; rc=$?
> note "ended another id: exit=$rc active=$(active) panes=$(panes) pointer=$(pointer)"
> "$scripts/end-interaction.sh" "$id"; rc=$?
> note "ended own id: exit=$rc active=$(active) panes=$(panes) pointer=$(pointer)"
> before=$(pointer_files)
> out=$("$scripts/run-interactive.sh" gum choose x y z); rc=$?
> note "one-off after end: exit=$rc out=[$out] panes=$(panes)"
> if [ "$(pointer_files)" = "$before" ]; then note "one-off left no pointer"; else note "one-off left a pointer"; fi
> SH
```

The session is detached, so the script runs to completion on its own and the next case waits for its exit code.

```scrut
$ STUB_OUTPUT=picked STUB_EXIT=3 in_session life 60 40 "bash '$PWD/agent.sh'"
```

The id has the shape `interaction-<pid>-<random>` and is what the caller's pane names while the interaction lives. Both commands return the stub's output and exit code through the shared pane. Ending a different id changes nothing; ending the real id closes the pane, clears the pane's option and removes the pointer file, after which a further call falls back to a one-off pane that cleans up after itself.

```scrut {wait: {timeout: 10s, path: life.code}}
$ result life; cat "$TMPDIR/life.err"; cat observed
code=0 out=[]
id=interaction-\d+-\d+ (regex)
started: active=<id> panes=2 pointer=present
choose: exit=3 out=[picked]
input: exit=3 out=[picked]
ended another id: exit=0 active=<id> panes=2 pointer=present
ended own id: exit=0 active=unset panes=1 pointer=absent
one-off after end: exit=3 out=[picked] panes=1
one-off left no pointer
```

## The two interaction commands share one pane that is resized per command

The stub records the pane it ran in each time. The first two records name the same pane, resized to 9 rows for a three-item `gum choose` and to 5 rows for `gum input`, while the one-off after the interaction ended runs in a new pane. Every pane is the only one beside the caller's, and every command runs under the runner's nesting marker.

```scrut
$ awk '{ if (!($1 in pane)) pane[$1] = ++n; sub(/size=[0-9]+x/, "rows=", $4); print "pane" pane[$1], $4, $6, $7 }' "$TMPDIR/life.pane"
pane1 rows=9 panes=2 nested=1
pane1 rows=5 panes=2 nested=1
pane2 rows=9 panes=2 nested=1
```

Inside the interaction, `gum choose` gets the same `--height` injection as a one-off, and a command the sizing table lists without an item count is passed through unchanged.

```scrut
$ cat "$TMPDIR/life.args"
choose --height 3 a b c
input --placeholder x
choose --height 3 x y z
```

## Real gum answers two prompts in one interaction

`flow.sh` starts an interaction, asks for a choice and a confirmation through `run-interactive.sh`, and ends the interaction. It records in the working directory the id, what the caller's pane named after the start, the window's pane count after the start, after the prompts and after the end, the choice and the confirmation's exit code. Bare `tmux` inside the attached session addresses the document's private server.

```scrut
$ cat > flow.sh <<'SH'
> id=$(start-interaction.sh)
> echo "$id" > id
> tmux show-options -pqv -t "$TMUX_PANE" @interactive-tmux-interaction > active 2>&1
> tmux display-message -p '#{window_panes}' > panes.started
> run-interactive.sh gum choose apple banana cherry > choice
> run-interactive.sh gum confirm "Proceed?"
> echo $? > confirmed
> tmux display-message -p '#{window_panes}' > panes.prompted
> end-interaction.sh "$id"
> tmux display-message -p '#{window_panes}' > panes.ended
> SH
```

scrut's terminal is the attached client. Down and Enter pick the second item; a bare Enter accepts the confirmation's default answer, Yes.

```scrut {mode: interactive, timeout: 20s}
$ "$TESTDIR/attached.sh" flow bash flow.sh
@ cherry
^ DOWN ENTER
@ Proceed?
^ ENTER
```

The interaction started and was the active one: the id has its shape, the caller's pane named it, and the window held the interaction pane beside the caller's from the start until the end, through both prompts, so neither prompt opened a pane of its own. Without these lines the case would also pass with a broken start, because each prompt would silently fall back to a one-off pane. The choice and the confirmation reached the script, which exited 0. Ending the interaction removed its pointer file, and the session ended with the script.

```scrut
$ id=$(cat id); echo "id=$id"; [ "$(cat active)" = "$id" ] && echo "the caller's pane named the id"
> echo "panes: started=$(cat panes.started) prompted=$(cat panes.prompted) ended=$(cat panes.ended)"
> echo "choice=$(cat choice) confirmed=$(cat confirmed) flow=$(cat "$TMPDIR/flow.code")"
> [ -e "/tmp/$id.dir" ] && echo "pointer remains" || echo "pointer removed"; tmx has-session -t flow 2>/dev/null || echo "session gone"
id=interaction-\d+-\d+ (regex)
the caller's pane named the id
panes: started=2 prompted=2 ended=1
choice=banana confirmed=0 flow=0
pointer removed
session gone
```
