import "ledger" as l;

def labels: join(" | ");

# Only the first 600 characters are scanned for whitespace runs: jq's gsub takes time quadratic in the
# number of matches.
def typed_start:
  (.[:600] | gsub("\\s+"; " ") | sub("^ "; "") | sub(" $"; "")) as $text
  | if ($text | length) > 60 or length > 600 then $text[:59] + "…" else $text end
  | "\"\(.)\"";

def answer: .chosen + [.typed | select(. != null and . != "") | typed_start] | labels;

def row: [.id, .asked, .r.cwd, .r.header, .outcome, (.r | l::recommended | labels), (.r | answer), .annotation.cause] | l::tsv;

def any_case: gsub("\\\\."; "") | test("\\p{Lu}") | not;

def matches($re):
  (if $re | any_case then "i" else "" end) as $flags
  | any(.header, .question, .options[]?.label; strings | test($re; $flags));

def wanted:
  l::counted
  and ($cwd == "" or (.r.cwd | l::under($cwd)))
  and ($grep == "" or (.r | matches($grep)))
  and l::within($since; $until)
  and (($waiting | not) or l::waiting);

(l::questions | map(select(wanted)) | l::newest_first) as $found
| (if $limit == 0 then $found | length else $limit end) as $shown
| ($found[:$shown][] | row),
  (select($found == [])
   | l::notice("no questions\(if $waiting then " waiting for review" else "" end)\(if $filters != "" then " with\($filters)" else "" end)")),
  (($found | length) - $shown | select(. > 0)
   | l::notice("\(.) more question\(if . == 1 then "" else "s" end); narrow the filters or pass a larger --limit (0 removes it)"))
