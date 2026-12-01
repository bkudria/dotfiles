# ledger.jq: the rules for reading the ask ledger, as one jq module (import "ledger" as l).
# A program runs as: jq -n -R -L <this dir> --arg dir <store directory> --rawfile annotations <annotations.jsonl> --rawfile ignore <ignore> -f <program>,
# reading questions.jsonl on stdin.
# Lines starting with "#:" document a public function.

#: Prints "ask-ledger: <text>" on stderr; emits nothing.
def notice($text): "ask-ledger: \($text)\n" | stderr | empty;

#: One TSV field: "-" for null or "", otherwise the string (a number as its digits) with backslash, TAB and newline written \\, \t and \n.
def field:
  if . == null or . == "" then "-"
  else tostring | split("\\") | join("\\\\") | split("\t") | join("\\t") | split("\n") | join("\\n") end;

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

#: The JSON objects among a stream of raw lines, as {rows: [<object>...], skipped: [<line number>...]}; a blank line is neither.
def parse(lines):
  reduce (foreach lines as $text (0; . + 1; {l: ., $text})) as $line ({rows: [], skipped: []};
    ($line.text | try fromjson catch null) as $e
    | if ($e | type) == "object" then .rows += [$e]
      elif $line.text | test("\\S") then .skipped += [$line.l]
      else . end);

#: Prints the notice of the lines of $file that l::parse skipped; emits nothing. Input: the skipped line numbers.
def skipped_notice($file):
  if length == 0 then empty
  elif length == 1 then notice("skipped 1 line that is not a record in \($file): line \(.[0])")
  else
    notice("skipped \(length) lines that are not records in \($file): lines \(.[:5] | map(tostring) | join(", "))"
      + (if length > 5 then " and \(length - 5) more" else "" end))
  end;

#: The ignore file's lines, from its text, as {l, re, valid}: blank lines and lines starting with "#" left out; valid says whether re is a regular expression.
def ignore_lines($text):
  $text | split("\n") | to_entries
  | map({l: (.key + 1), re: .value} | select(.re | test("\\S") and (startswith("#") | not))
        | .valid = (.re as $re | try ("" | test($re) | true) catch false));

#: A fact record's option labels as a set, whatever their case and order: the key that questions with the same menu share.
def menu: [.options[]?.label | strings | ascii_downcase] | unique | tojson;

#: Every stored question as {id, asked, outcome, marked, gate, human, review_dialog, ignored, annotation, r}: id is <tool_use_id>#<question_index>, asked is the UTC second it was asked (null when unknown), marked says whether an option carries a recommendation, gate whether five or more stored questions share its menu, ignored whether its cwd matches a pattern of the ignore file, annotation is the last line of annotations.jsonl with its id or null, r the fact record. Lines of the store's files that cannot be used are reported on stderr.
def questions:
  $ARGS.named as $store
  | parse($store.annotations | split("\n")[]) as $reviews
  | (reduce ($reviews.rows[] | select(.id | type == "string")) as $a ({}; .[$a.id] = $a)) as $notes
  | ignore_lines($store.ignore) as $ignore
  | [$ignore[] | select(.valid) | .re] as $patterns
  | parse(inputs) as $parsed
  | (reduce $parsed.rows[] as $r ({}; .[$r | menu] += 1)) as $menus
  | ($parsed.skipped | skipped_notice("\($store.dir)/questions.jsonl")),
    ($reviews.skipped | skipped_notice("\($store.dir)/annotations.jsonl")),
    ($ignore[] | select(.valid | not)
     | notice("skipped line \(.l) of \($store.dir)/ignore, which is not a regular expression: \(.re)")),
    [$parsed.rows[]
     | "\(.tool_use_id)#\(.question_index)" as $id
     | .cwd as $cwd
     | {id: $id, asked: (.asked_at | if type == "string" then .[:19] + "Z" else null end),
        outcome: outcome, marked: (recommended | length > 0), gate: ($menus[menu] >= 5),
        human: human, review_dialog: review_dialog,
        ignored: any($patterns[]; . as $re | $cwd | strings | test($re)), annotation: $notes[$id], r: .}];

#: The input ids when each is a key of $by_id; otherwise ends the program as a usage error of command $command (exit status 2) that names the ids that are not.
def known($by_id; $command):
  map(select($by_id[.] == null)) as $unknown
  | if $unknown == [] then .
    else "ask-ledger: not in the store: \($unknown | join(", ")); see ask-ledger \($command) --help\n" | halt_error(2) end;

#: True for a question that counts: a person answered it, and it is not a review dialog.
def counted: .human and (.review_dialog | not);

#: True for a counted question asked in $cwd or beneath it ("" for anywhere) and inside the bounds from l::bound (null for none).
def selected($cwd; $since; $until): counted and ($cwd == "" or (.r.cwd | under($cwd))) and within($since; $until);

#: True for a question that waits for review.
def waiting:
  .annotation == null and (.ignored | not)
  and ((.outcome | IN("other_option", "partial", "typed", "mixed", "clarify"))
       or (.outcome == "dismissed" and .r.followup != null and .r.followup_gap <= 1 and .r.followup != .r.request));

#: The questions newest first; the questions of one call stay in index order.
def newest_first: sort_by([.asked, .r.tool_use_id, -(.r.question_index)]) | reverse;
