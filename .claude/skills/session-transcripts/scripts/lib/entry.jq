import "sessions" as s;

def _notice($text): "transcripts: \($text)\n" | stderr | empty;

def _clip($width):
  if $width > 0 then
    walk(if type == "string" and length > $width then .[:$width] + "…[+\(length - $width) chars]" else . end)
  else . end;

# The lines a handle or a range of handles names, as {from, to}; null for any other ref.
def _span:
  if test("^L[0-9]+$") then (.[1:] | tonumber) as $n | {from: $n, to: $n}
  elif test("^L[0-9]+-L[0-9]+$") then (split("-") | map(.[1:] | tonumber)) as [$from, $to] | {from: $from, to: $to}
  else null end;

def _nothing($t; $ref; $bounds):
  ($ref | s::line_of) as $n
  | if $n != null and ($t.skipped | index([$n])) != null then
      _notice("L\($n) of \($t.file) is an unparseable line, so it has no entry")
    else
      _notice("no entry matches \($ref) in \($t.file)"
        + (if ($ref | _span | .from // 0) > $t.lines then ", which has \($t.lines) lines" else "" end)
        + (if $bounds != "" then " with\($bounds)" else "" end))
    end;

#: The entries of the transcript that $refs name, in file order, each once: handle, time, type, then the entry's JSON. A ref is a handle, a range of handles L<a>-L<b>, or what s::lookup takes.
def entry($refs; $since; $until; $width; $bounds):
  s::transcripts
  | s::memo
  | . as $t
  | ([s::all_rows | {key: "\(.l)", value: .}] | from_entries) as $by
  | [$refs[] as $ref
     | ($ref | _span) as $span
     | {ref: $ref, span: $span,
        rows: [(if $span then range($span.from; ([$span.to, $t.lines] | min) + 1) | $by["\(.)"] // empty
                else s::lookup($ref) | $by["\(.l)"] end)
               | select(s::within($since; $until))]}] as $found
  | ([$t | s::duplicates | {key: "\(.l)", value: .first}] | from_entries) as $repeats
  | ([$found[].rows[]] | unique_by(.l)) as $rows
  | ($found[]
     | (if .span != null and .span.from <= $t.lines and .span.to > $t.lines then
          _notice("\(.ref) stops at L\($t.lines), the last line of \($t.file)")
        else empty end),
       (if .rows == [] then _nothing($t; .ref; $bounds) else empty end)),
    ($rows[] | select(.repeat) | _notice("L\(.l) repeats the uuid of L\($repeats["\(.l)"]); other commands read L\($repeats["\(.l)"])")),
    ($rows[] | ([s::handle, (.t | s::ts), (.e | s::entry_type)] | s::tsv) + "\t" + (.e | _clip($width) | tojson));
