# model-name.jq

The model segment: the model's family and version, then a badge for the effort
level and one for ultracode. `segment` prints it as ASCII JSON, so every
character outside ASCII shows as its code point.

```scrut
$ segment() { jq -rf "$TESTDIR/../scripts/model-name.jq" <<<"$1" | jq -Ra .; }
```

A segment with badges ends in a blank cell, which keeps them off the segment's
edge. The cell is a braille blank (U+2800), which both programs the segment
passes through leave alone: ccstatusline trims whitespace from the end of a
command's output, and Claude Code spells out an invisible character that joins
nothing, drawing a zero-width non-joiner as `<U+200C>`.

```scrut
$ segment '{"model":{"id":"claude-fable-5-2"},"effort":{"level":"xhigh"},"derived":{"default_effort":"high"}}'
"Fable 5.2 \u2726\u2800"
```

Without a badge there is nothing to pad.

```scrut
$ segment '{"model":{"id":"claude-fable-5-2"}}'
"Fable 5.2"
```
