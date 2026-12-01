# ledger.jq: the rules for reading the ask ledger, as one jq module (import "ledger" as l).
# A program runs as: jq -n -R -L <this dir>, reading questions.jsonl on stdin.
# Lines starting with "#:" document a public function.

#: Prints "ask-ledger: <text>" on stderr; emits nothing.
def notice($text): "ask-ledger: \($text)\n" | stderr | empty;

#: One TSV field: "-" for null or "", otherwise the string with backslash, TAB and newline written \\, \t and \n.
def field:
  if . == null or . == "" then "-"
  else split("\\") | join("\\\\") | split("\t") | join("\\t") | split("\n") | join("\\n") end;

#: An array of values as one TSV record (each through l::field).
def tsv: map(field) | join("\t");

#: The labels of a fact record's options that carry a recommendation.
def recommended: [.options[]? | select(.recommended) | .label];

#: The outcome of a fact record.
def outcome:
  if .result == "none" then "unanswered"
  elif .result != "answered" then .result
  elif (.typed // "") != "" then (if (.chosen | length) > 0 then "mixed" else "typed" end)
  elif (.chosen | length) == 0 then "no_answer"
  elif (recommended | length) == 0 then "picked"
  else
    (recommended | unique) as $marked | (.chosen | unique) as $picks
    | if $picks == $marked then "accepted"
      elif ($picks - $marked) == $picks then "other_option"
      else "partial" end
  end;

#: A --since/--until value as {from, to}: the first and last second it covers, each as YYYY-MM-DDTHH:MM:SSZ. The value is a timestamp naming a day, a minute or a second, or an age: the instant that long before $now (epoch seconds). Anything else is an error.
def bound($spec; $now):
  if $spec | test("^[0-9]+[smhdw]$") then
    ($now - ($spec[:-1] | tonumber) * {s: 1, m: 60, h: 3600, d: 86400, w: 604800}[$spec[-1:]] | floor | todate)
    | {from: ., to: .}
  else
    # fromdateiso8601 rolls an impossible date or time over (2026-02-30 is 2 March), so the time is
    # printed back and must be the one written.
    (try (
      if $spec | test("^[0-9]{4}-[0-9]{2}-[0-9]{2}$") then {from: ($spec + "T00:00:00Z" | fromdateiso8601), digits: 10, span: 86399}
      elif $spec | test("^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}Z$") then {from: ($spec[:16] + ":00Z" | fromdateiso8601), digits: 16, span: 59}
      elif $spec | test("^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}(\\.[0-9]+)?Z$") then {from: ($spec[:19] + "Z" | fromdateiso8601), digits: 19, span: 0}
      else null end
    ) catch null) as $b
    | if $b and ($b.from | todate)[:$b.digits] == $spec[:$b.digits] then {from: ($b.from | todate), to: ($b.from + $b.span | todate)}
      else error("not a timestamp or an age: \($spec)") end
  end;

#: True when a question was asked inside both bounds from l::bound (null for none), inclusive.
def within($since; $until):
  .asked as $t
  | ($since == null or ($t != null and $t >= $since.from)) and ($until == null or ($t != null and $t <= $until.to));

#: True when the input path is $root or lies under it at a path boundary.
def under($root): type == "string" and (. == $root or startswith($root | sub("/$"; "") + "/"));

#: True when a person answered the fact record's question in their own session: origin cli, in a session that did not start under a temporary directory.
def human:
  .session_cwd as $start
  | .origin == "cli"
    and all("/tmp", "/private/tmp", "/var/folders", "/private/var/folders"; . as $root | $start | under($root) | not);

#: True when the fact record is one of the review's own dialogs.
def review_dialog: .header == "Ledger";

#: The latest annotation of each question, from the text of annotations.jsonl: {<id>: {id, reviewed_at, cause, reason}}.
def annotations($text):
  reduce ($text | split("\n")[] | select(length > 0) | fromjson) as $a ({}; .[$a.id] = $a);

#: Every stored question as {id, asked, outcome, human, review_dialog, annotation, r}: id is <tool_use_id>#<question_index>, asked is the UTC second it was asked (null when unknown), annotation its latest annotation or null, r the fact record. $annotations is the text of annotations.jsonl.
def questions($annotations):
  annotations($annotations) as $notes
  | [inputs | fromjson
     | "\(.tool_use_id)#\(.question_index)" as $id
     | {id: $id, asked: (.asked_at | if type == "string" then .[:19] + "Z" else null end),
        outcome: outcome, human: human, review_dialog: review_dialog, annotation: $notes[$id], r: .}];

#: True for a question that counts: a person answered it, and it is not a review dialog.
def counted: .human and (.review_dialog | not);

#: The questions newest first; the questions of one call stay in index order.
def newest_first: sort_by([.asked, .r.tool_use_id, -(.r.question_index)]) | reverse;
