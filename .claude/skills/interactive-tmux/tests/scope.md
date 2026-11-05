---
prepend: [setup.md]
append: [teardown.md]
---

# An interaction belongs to the pane that started it

Two Claude Code sessions in one tmux server each run in a pane of their own. An interaction one of them starts must not catch the other's prompts: the two would write into one runner's FIFO, one command would be lost, and both callers would read the same answer. `start-interaction.sh` records the interaction on the caller's own pane, and only calls made from that pane reuse it.

Caller A runs in one detached session and starts an interaction; caller B runs in another session of the same server and asks a question while A's interaction is open. The stub gum answers `from-a` in A's session and `from-b` in B's, so the answer B receives shows which pane asked its question. A ends its interaction only after B is done.

```scrut
$ printf 'scripts=%q\n' "$IT_SCRIPTS" > a.sh && cat >> a.sh <<'SH'
> id=$("$scripts/start-interaction.sh")
> echo "$id" > a.id
> for _ in $(seq 100); do [ -e b.done ] && break; sleep 0.1; done
> slot=$(tmux show-options -pqv -t "$TMUX_PANE" @interactive-tmux-interaction)
> echo "A's slot=[${slot/$id/<id>}]"
> out=$("$scripts/run-interactive.sh" gum choose x y); echo "A asked: exit=$? out=[$out]"
> "$scripts/end-interaction.sh" "$id"; echo "A ended: exit=$?"
> echo "A's slot after end=[$(tmux show-options -pqv -t "$TMUX_PANE" @interactive-tmux-interaction)]"
> SH
```

```scrut
$ printf 'scripts=%q\n' "$IT_SCRIPTS" > b.sh && cat >> b.sh <<'SH'
> for _ in $(seq 100); do [ -s a.id ] && break; sleep 0.1; done
> echo "B's slot=[$(tmux show-options -pqv -t "$TMUX_PANE" @interactive-tmux-interaction)]"
> out=$("$scripts/run-interactive.sh" gum choose a b c); echo "B asked: exit=$? out=[$out]"
> touch b.done
> SH
```

```scrut
$ STUB_OUTPUT=from-a in_session a 60 40 "bash '$PWD/a.sh'" && STUB_OUTPUT=from-b in_session b 60 40 "bash '$PWD/b.sh'"
```

B's question is asked in a one-off pane of B's own, so B receives its own answer, while A's pane names the interaction and A's own prompt still reuses it. Ending the interaction clears A's slot.

```scrut {wait: {timeout: 15s, path: a.code}}
$ result b; result a; leaked a
code=0 out=[B's slot=[]
B asked: exit=0 out=[from-b]]
code=0 out=[A's slot=[<id>]
A asked: exit=0 out=[from-a]
A ended: exit=0
A's slot after end=[]]
no new pointer files
```
