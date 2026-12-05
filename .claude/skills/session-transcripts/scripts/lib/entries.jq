import "sessions" as s;

def _path_text: map(if type == "number" then "[\(.)]" else ".\(.)" end) | join("") | ltrimstr(".");

# Where $re first matches in an entry: a string value with its matching line, else a key; null for neither.
def _where($re; $flags; $w):
  first(
    (paths(strings) as $p | getpath($p) | select(test($re; $flags)) | "\($p | _path_text): \(s::snippet($re; $flags; $w))"),
    (paths | select(.[-1] | strings | test($re; $flags)) | _path_text)
  ) // null;

#: Every line of the transcript, or with $o.parents the entries above that one nearest first, that passes the filters: handle, time, type, kind, characters, and with a grep filter where it matched.
def main($o):
  s::transcripts
  | s::memo
  | (if $o.parents == "" then null else first(s::lookup($o.parents)) // null end) as $from
  | if $o.parents != "" and $from == null then ("transcripts: no entry matches \($o.parents) in \(.file)\n" | stderr | empty) else . end
  | (if $o.grep | s::smart_insensitive(true) then "i" else "" end) as $flags
  | (reduce s::content as $c ({}; .["\($c.l)"] += [$c.kind])) as $kinds
  | [(if $from then s::ancestors($from) else s::all_rows end)
     | select(s::within($o.since; $o.until) and ($o.type == "" or (.e | s::entry_type | test($o.type))))
     | if $o.grep == "" then . else . + {where: (.e | _where($o.grep; $flags; $o.width))} | select(.where != null) end]
  | if length == 0 then ("transcripts: no entries in \($o.what)\(if $o.filters != "" then " with\($o.filters)" else "" end)\n" | stderr | empty)
    else .[] | [s::handle, (.t | s::ts), (.e | s::entry_type), ($kinds["\(.l)"] // [] | unique | join(",")), (.e | tojson | length)]
      + (if $o.grep == "" then [] else [.where] end)
      | s::tsv
    end;
