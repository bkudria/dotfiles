# The rules for reading the ask ledger, as one jq module (import "ledger" as l). A program that calls
# l::questions runs as: jq -n -R -L <this dir> --arg dir <store directory> --arg causes <the causes annotate
# accepts, space-separated> --rawfile annotations <file> --rawfile ignore <file> -f <program>, with
# questions.jsonl on stdin.

def notice($text): "ask-ledger: \($text)\n" | stderr | empty;

# Ends the program with $text on stderr and the exit status the dispatcher reads as a usage error. jq ends
# with no status above 5 by itself.
def refuse($text): $text | halt_error(64);

def two_hex_digits: [(. / 16 | floor), . % 16] | map("0123456789abcdef"[.:. + 1]) | join("");

def control_characters_escaped:
  explode
  | map(if . == 13 then "\\r" elif . < 32 or . == 127 then "\\u00" + two_hex_digits else [.] | implode end)
  | join("");

def escaped:
  split("\\") | join("\\\\") | split("\t") | join("\\t") | split("\n") | join("\\n")
  | if test("[\\x00-\\x1f\\x7f]") then control_characters_escaped else . end;

# Few fields hold a character to escape, and one test for any of them costs less than the splits.
def field:
  if . == null or . == "" then "-"
  else tostring | if test("[\\\\\\x00-\\x1f\\x7f]") then escaped else . end
  end;

def tsv: map(field) | join("\t");

def recommended: [.options[]? | select(.recommended) | .label];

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

# A --since/--until value as {from, to}: the first and last second it covers, as YYYY-MM-DDTHH:MM:SSZ, which
# compare as strings with a question's asked time. $now is in epoch seconds.
def bound($spec; $now):
  if $spec | test("^[0-9]+[smhdw]$") then
    # todate fails for a second too far from the epoch, which an age of many digits reaches.
    (try ($now - ($spec[:-1] | tonumber) * {s: 1, m: 60, h: 3600, d: 86400, w: 604800}[$spec[-1:]] | floor | todate)
     catch refuse(""))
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
      else refuse("") end
  end;

# A question without a time lies inside no bound. null sorts below every string, so only the upper bound has
# to check for it.
def within($since; $until):
  .asked as $t
  | ($since == null or $t >= $since.from) and ($until == null or ($t != null and $t <= $until.to));

def under($root): type == "string" and (. == $root or startswith(if $root == "/" then "/" else $root + "/" end));

def human:
  .session_cwd as $start
  | .origin == "cli"
    and all("/tmp", "/private/tmp", "/var/folders", "/private/var/folders"; . as $root | $start | under($root) | not);

def review_dialog: .header == "Ledger";

def parse(lines; usable):
  [foreach lines as $text (0; . + 1;
     . as $l | $text | try fromjson catch null
     | if type == "object" and usable then {e: .} elif $text | test("\\S") then {$l} else empty end)]
  | {rows: map(.e | objects), skipped: map(.l | numbers)};

def annotation($causes): (.id | type) == "string" and (.cause | IN($causes[]));

def version_1_question: .v == 1 and (.tool_use_id | type) == "string" and (.question_index | type) == "number";

def skipped_notice($file):
  if length == 0 then empty
  elif length == 1 then notice("skipped 1 line that is not a record in \($file): line \(.[0])")
  else
    notice("skipped \(length) lines that are not records in \($file): lines \(.[:5] | map(tostring) | join(", "))"
      + (if length > 5 then " and \(length - 5) more" else "" end))
  end;

def ignore_lines($text):
  $text | split("\n") | to_entries
  | map({l: (.key + 1), re: (.value | sub("\\s+$"; ""))} | select(.re | test("^\\s*(#|$)") | not)
        | .valid = (.re as $re | try ("" | test($re) | true) catch false));

def counted: .human and (.review_dialog | not);

# null for a question without option labels, which shares its menu with no other.
def menu: [.options[]?.label | strings | ascii_downcase] | unique | if . == [] then null else tojson end;

def questions:
  $ARGS.named as $store
  | parse($store.annotations | split("\n")[]; annotation($store.causes | split(" "))) as $reviews
  | (reduce $reviews.rows[] as $a ({}; .[$a.id] = $a)) as $notes
  | ignore_lines($store.ignore) as $ignore
  | [$ignore[] | select(.valid) | .re] as $patterns
  | parse(inputs; version_1_question) as $parsed
  | [$parsed.rows[] | {menu: menu, human: human, review_dialog: review_dialog, r: .}] as $rows
  | (reduce ($rows[] | select(counted) | .menu | strings) as $menu ({}; .[$menu] += 1)) as $menus
  | ($parsed.skipped | skipped_notice("\($store.dir)/questions.jsonl")),
    ($reviews.skipped | skipped_notice("\($store.dir)/annotations.jsonl")),
    ($ignore[] | select(.valid | not)
     | notice("skipped line \(.l) of \($store.dir)/ignore, which is not a regular expression: \(.re)")),
    [$rows[]
     | . as {$menu, $human, $review_dialog}
     | .r
     | "\(.tool_use_id)#\(.question_index)" as $id
     | .cwd as $cwd
     | {id: $id, asked: (.asked_at | if type == "string" then .[:19] + "Z" else null end),
        outcome: outcome, marked: (recommended | length > 0), gate: ($menu != null and $menus[$menu] >= 5),
        $human, $review_dialog,
        ignored: any($patterns[]; . as $re | $cwd | strings | test($re)), annotation: $notes[$id], r: .}];

def known($by_id; $command):
  map(select($by_id[.] == null)) as $unknown
  | if $unknown == [] then .
    else refuse("ask-ledger: not in the store: \($unknown | join(", ")); see ask-ledger \($command) --help\n") end;

def selected($cwd; $since; $until): counted and ($cwd == "" or (.r.cwd | under($cwd))) and within($since; $until);

# Trimmed, with every run of spaces, tabs, line feeds, carriage returns, vertical tabs and form feeds as one
# space. Splitting and joining takes linear time, where jq's gsub takes time quadratic in the number of matches.
def squeezed:
  reduce ("\t", "\n", "\r", "\u000b", "\u000c") as $blank (.; split($blank) | join(" "))
  | split(" ") | map(select(. != "")) | join(" ");

def followup_says_more: (.followup // "" | squeezed) as $said | $said != "" and $said != (.request // "" | squeezed);

# Holds for a question of any age: the window is the caller's to apply.
def waiting:
  .annotation == null and (.ignored | not)
  and ((.outcome | IN("other_option", "partial", "typed", "mixed", "clarify"))
       or (.outcome == "dismissed" and (.r.followup_gap | IN(0, 1)) and (.r | followup_says_more)));

# The index is negated so that, after the reversal, the questions of one call stay in index order.
def newest_first: sort_by([.asked, .r.tool_use_id, -(.r.question_index)]) | reverse;
