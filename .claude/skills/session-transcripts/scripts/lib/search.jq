import "sessions" as s;

def _searched($o): .kind as $k | any($o.kinds[]; . == $k);

# Content records whose text matches, of every kind, inside the bounds.
def _matching($o): [s::content | select(.text | test($o.re; $o.flags)) | select(s::within($o.since; $o.until))];

def _hits($o): s::memo | _matching($o) | map(select(_searched($o)));

# Entries that hold the text on a line without a hit, as {l, label}: the label is the line's matching content
# kinds, which the search left out, or else the entry's type.
def _unread($o; $matching):
  ($matching | map(select(_searched($o)) | {key: "\(.l)", value: true}) | from_entries) as $hit
  | (reduce ($matching[] | select(_searched($o) | not)) as $c ({}; .["\($c.l)"] += [$c.kind])) as $left
  | [s::entries[]
     | select($hit["\(.l)"] | not)
     | select(s::within($o.since; $o.until))
     | select(.e | any(.. | strings; test($o.re; $o.flags)))
     | {l, label: ($left["\(.l)"] | if . then unique | join(",") else null end) // (.e | s::entry_type)}];

# "<label> L5 L6 L7 +2 more" per label in first-seen order, at most six labels.
def _unread_text:
  (reduce .[] as $r ({order: [], by: {}}; (if .by[$r.label] then . else .order += [$r.label] end) | .by[$r.label] += [$r.l])) as $g
  | [$g.order[:6][] | . as $label | $g.by[$label]
     | "\($label) \(.[:3] | map("L\(.)") | join(" "))\(if length > 3 then " +\(length - 3) more" else "" end)"]
    + (if ($g.order | length) > 6 then ["and \(($g.order | length) - 6) more types"] else [] end)
  | join("; ");

#: Matching content records of the transcript: handle, kind, time, snippet. A stderr line names the entries that hold the text but were not read.
def records($o):
  s::transcripts
  | s::memo
  | _matching($o) as $matching
  | ($matching | map(select(_searched($o)))) as $hits
  | _unread($o; $matching) as $unread
  | (if $hits == [] then "transcripts: no matches for \($o.text) in \($o.what)\(if $o.filters != "" then " with\($o.filters)" else "" end)\n" | stderr | empty else empty end),
    (if $unread != [] then
       "transcripts: \($o.text) is in \($unread | length) record\(if ($unread | length) == 1 then "" else "s" end) this search did not read: \($unread | _unread_text); entries --grep lists them\n"
       | stderr | empty
     else empty end),
    ($hits[] | [s::handle, .kind, (.ts | s::ts), (.text | s::snippet($o.re; $o.flags; $o.width))] | s::tsv);

#: The number of matching content records of the transcript.
def count($o): s::transcripts | _hits($o) | length;
