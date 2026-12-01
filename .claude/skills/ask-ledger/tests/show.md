---
prepend: [setup.md]
---

# ask-ledger show

Values come from `fixtures/FACTS.md`.

## The record in full

One JSON object on one line: every fact of the stored record, unchanged, beside the keys `show` adds (`id`,
`outcome`, `human`, `review_dialog`, `ignored`, `marked`, `gate`, `annotation`, `siblings`).

```scrut
$ ask-ledger show 'toolu_other#0' > shown.json; wc -l < shown.json | tr -d ' '; jq -r .id shown.json
> grep '"tool_use_id":"toolu_other"' "$FIXTURES/store/questions.jsonl" | jq -S . > stored.json
> jq -S 'del(.id, .outcome, .human, .review_dialog, .ignored, .marked, .gate, .annotation, .siblings)' shown.json | diff - stored.json && echo "facts unchanged"
1
toolu_other#0
facts unchanged
```

## What show derives

`outcome` as `list` prints it; `human`, `review_dialog` and `ignored` say why a question does or does not count;
`marked` says whether an option was recommended. `show` prints any stored question, counted or not.

```scrut
$ ask-ledger show 'toolu_other#0' 'toolu_sdk#0' 'toolu_tmp_session#0' 'toolu_ledger#0' 'toolu_ignored#0' | jq -c '[.id, .outcome, .human, .review_dialog, .ignored, .marked]'
["toolu_other#0","other_option",true,false,false,true]
["toolu_sdk#0","other_option",false,false,false,true]
["toolu_tmp_session#0","other_option",false,false,false,true]
["toolu_ledger#0","picked",true,true,false,false]
["toolu_ignored#0","other_option",true,false,true,true]
```

`gate` is true when the question's option labels, as a set and whatever their case or order, appear on five or
more questions that count: Continue, Skip, Pause is on five (`toolu_gate2` lists them in another order,
`toolu_gate3` in lower case). Proceed, Stop is on six stored questions, but only four of them count:
`toolu_sdk_stop` was not asked of a person and `toolu_ledger_batch` is a review dialog. Neither they nor the four
are gates.

```scrut
$ ask-ledger show 'toolu_gate1#0' 'toolu_gate2#0' 'toolu_gate3#0' 'toolu_dismiss_same#0' 'toolu_sdk_stop#0' 'toolu_ledger_batch#0' 'toolu_other#0' | jq -c '[.id, .gate]'
["toolu_gate1#0",true]
["toolu_gate2#0",true]
["toolu_gate3#0",true]
["toolu_dismiss_same#0",false]
["toolu_sdk_stop#0",false]
["toolu_ledger_batch#0",false]
["toolu_other#0",false]
```

A question asked in a cwd the ignore file matches counts toward the five like any other a person answered. With a
fifth Proceed, Stop question, asked in scratch, that menu is a gate: for the fifth question, for the four, and for
the two that do not count themselves, whose labels are on five questions that do.

```scrut
$ cp -R "$FIXTURES/store" "$AL_TEST_TMP/fifth" && grep '"toolu_dismiss_same"' "$FIXTURES/store/questions.jsonl" | jq -c '.cwd = "/Users/dev/scratch" | .tool_use_id = "toolu_stop_scratch"' >> "$AL_TEST_TMP/fifth/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/fifth" ask-ledger show 'toolu_stop_scratch#0' 'toolu_dismiss_same#0' 'toolu_sdk_stop#0' 'toolu_ledger_batch#0' | jq -c '[.id, .human, .review_dialog, .ignored, .gate]'
["toolu_stop_scratch#0",true,false,true,true]
["toolu_dismiss_same#0",true,false,false,true]
["toolu_sdk_stop#0",false,false,false,true]
["toolu_ledger_batch#0",true,true,false,true]
```

A menu of a single label is a menu like any other: here five questions offer `Reuse the parser` and nothing else,
and each is a gate.

```scrut
$ mkdir "$AL_TEST_TMP/single" && sed -n 8p "$FIXTURES/store/questions.jsonl" | jq -c 'range(0; 5) as $i | .tool_use_id = "toolu_single\($i)" | .options |= .[:1]' > "$AL_TEST_TMP/single/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/single" ask-ledger show 'toolu_single0#0' 'toolu_single4#0' | jq -c '[.id, [.options[].label], .gate]'
["toolu_single0#0",["Reuse the parser"],true]
["toolu_single4#0",["Reuse the parser"],true]
```

A question without option labels is never a gate, however many such questions the store holds: here five.

```scrut
$ mkdir "$AL_TEST_TMP/bare" && sed -n 8p "$FIXTURES/store/questions.jsonl" | jq -c 'range(0; 5) as $i | .tool_use_id = "toolu_bare\($i)" | .options = []' > "$AL_TEST_TMP/bare/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/bare" ask-ledger show 'toolu_bare0#0' 'toolu_bare4#0' | jq -c '[.id, .gate]'
["toolu_bare0#0",false]
["toolu_bare4#0",false]
```

## The review

`annotation` is the question's latest review, or null.

```scrut
$ ask-ledger show 'toolu_reviewed#0' 'toolu_other#0' | jq -c .annotation
{"id":"toolu_reviewed#0","reviewed_at":"2026-11-08T09:00:00Z","cause":"wrong_pick","reason":"Wanted less: a second service is too much for one worker."}
null
```

## The other questions of the call

`siblings` holds the other questions the same call asked, in call order (the store holds `toolu_three` as 2, 0,
1), each cut down to what was asked, what was recommended and what was answered. A call with one question has
none.

```scrut
$ ask-ledger show 'toolu_three#1' 'toolu_other#0' | jq -c '.siblings[], "--"'
{"id":"toolu_three#0","header":"Scope","question":"How much of the module should the refactor touch?","recommended":["Whole module"],"chosen":["Whole module"],"typed":null,"outcome":"accepted"}
{"id":"toolu_three#2","header":"Rollout","question":"How should the refactor roll out?","recommended":[],"chosen":["Behind a flag"],"typed":null,"outcome":"picked"}
"--"
"--"
```

## Ids

Several ids print in the order given. An id that is not in the store is a usage error: nothing is printed, and
the notice names every such id. So is a call without an id.

```scrut
$ ask-ledger show 'toolu_gate5#0' 'toolu_accepted#0' 'toolu_three#2' | jq -r .id
toolu_gate5#0
toolu_accepted#0
toolu_three#2
```

```scrut
$ ask-ledger show 'toolu_accepted#0' 'toolu_nope#0' 'toolu_three#7' toolu_other 2>&1; echo "exit $?"; ask-ledger show 2>&1; echo "exit $?"
ask-ledger: not in the store: toolu_nope#0, toolu_three#7, toolu_other; see ask-ledger show --help
exit 2
ask-ledger: show needs at least one id; see ask-ledger show --help
exit 2
```

`--` ends the options: every word after it is an id, also one that begins with a dash. Here the store holds one
question, whose id does.

```scrut
$ mkdir "$AL_TEST_TMP/dashed" && sed -n 9p "$FIXTURES/store/questions.jsonl" | jq -c '.tool_use_id = "-toolu_dashed"' > "$AL_TEST_TMP/dashed/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/dashed" ask-ledger show -- '-toolu_dashed#0' | jq -r .id
> ASK_LEDGER_DIR="$AL_TEST_TMP/dashed" ask-ledger show -- '-toolu_dashed#0' --full 2>&1; echo "exit $?"
> ASK_LEDGER_DIR="$AL_TEST_TMP/dashed" ask-ledger show '-toolu_dashed#0' 2>&1; echo "exit $?"
> ASK_LEDGER_DIR="$AL_TEST_TMP/dashed" ask-ledger show -- 2>&1; echo "exit $?"
-toolu_dashed#0
ask-ledger: not in the store: --full; see ask-ledger show --help
exit 2
ask-ledger: unknown option -toolu_dashed#0; see ask-ledger show --help
exit 2
ask-ledger: show needs at least one id; see ask-ledger show --help
exit 2
```
