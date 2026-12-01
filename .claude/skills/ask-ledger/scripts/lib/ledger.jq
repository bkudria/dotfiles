# ledger.jq: the rules for reading the ask ledger, as one jq module (import "ledger" as l).
# A program runs as: jq -n -R -L <this dir>, reading questions.jsonl on stdin.
# Lines starting with "#:" document a public function.

#: An array of values as one TSV record.
def tsv: join("\t");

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

#: Every stored question as {id, asked, outcome, r}: id is <tool_use_id>#<question_index>, asked is the UTC second it was asked (null when unknown), r the fact record.
def questions:
  [inputs | fromjson
   | {id: "\(.tool_use_id)#\(.question_index)", asked: (.asked_at | if type == "string" then .[:19] + "Z" else null end),
      outcome: outcome, r: .}];

#: The questions newest first; the questions of one call stay in index order.
def newest_first: sort_by([.asked, .r.tool_use_id, -(.r.question_index)]) | reverse;
