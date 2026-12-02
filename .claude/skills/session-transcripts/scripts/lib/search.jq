import "sessions" as s;

# The first line of the text that matches, cut around the match so that it stays inside the cut.
def _snippet($re; $flags; $w):
  (split("\n") | map(select(test($re; $flags))) | first // .) as $line
  | if $w == 0 or ($line | length) <= $w then $line
    else
      ($line | [match($re; $flags)][0].offset // 0) as $at
      | ([$at - ($w / 2 | floor), 0] | max) as $from
      | (if $from > 0 then "…" else "" end) + ($line[$from:$from + $w - 2]) + "…"
    end;

def _hits($o):
  s::memo
  | [s::content($o.kinds) | select(.text | test($o.re; $o.flags)) | select(s::within($o.since; $o.until))];

#: Matching content records of the transcript: handle, kind, time, snippet.
def records($o):
  s::transcripts
  | _hits($o)
  | if length == 0 then ("transcripts: no matches for \($o.text) in \($o.what)\(if $o.filters != "" then " with\($o.filters)" else "" end)\n" | stderr | empty)
    else .[] | [s::handle, .kind, (.ts | s::ts), (.text | _snippet($o.re; $o.flags; $o.width))] | s::tsv end;

#: The number of matching content records of the transcript.
def count($o): s::transcripts | _hits($o) | length;
