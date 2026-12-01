import "ledger" as l;

def labels: join(" | ");

# Only the first 600 characters are scanned for whitespace runs: jq's gsub takes time quadratic in the
# number of matches. It is also slow to start, so text whose every run is one space already goes around it.
def start($most):
  (.[:600] | if test("[^\\S ]|  ") then gsub("\\s+"; " ") else . end) as $text
  | if ($text | length) > $most or length > 600 then $text[:$most - 1] + "…" else $text end;

def answer: .chosen + [.typed | select(. != null and . != "") | start(60) | "\"\(.)\""] | labels;

def row:
  [.id, .asked, .r.cwd, .r.header, (.r.question // "" | start(100)), .outcome, (.r | l::recommended | labels), (.r | answer),
   .annotation.cause]
  | l::tsv;

def any_case: gsub("\\\\."; "") | test("\\p{Lu}") | not;

def matches($re):
  (if $re | any_case then "i" else "" end) as $flags
  | any(.header, .question, .options[]?.label; strings | test($re; $flags));

def wanted:
  l::selected($cwd; $since; $until)
  and ($grep == "" or (.r | matches($grep)))
  and (($waiting | not) or l::waiting);

(l::questions | map(select(wanted)) | l::newest_first) as $found
| (if $limit == 0 then $found | length else $limit end) as $shown
| ($found[:$shown][] | row),
  (select($found == [])
   | l::notice("no questions\(if $waiting then " waiting for review" else "" end)\(if $filters != "" then " with\($filters)" else "" end)")),
  (($found | length) - $shown | select(. > 0)
   | l::notice("\(.) more question\(if . == 1 then "" else "s" end); narrow the filters or pass a larger --limit (0 removes it)"))
