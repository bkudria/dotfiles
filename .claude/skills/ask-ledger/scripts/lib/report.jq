import "ledger" as l;

# The acceptance of a list of questions as {k, n}: n counts those that recommended an option and got an
# answer, k those whose answer was exactly the recommendation.
def acceptance:
  map(select(.marked and (.outcome | IN("accepted", "other_option", "partial", "typed", "mixed")))) as $answered
  | {k: ($answered | map(select(.outcome == "accepted")) | length), n: ($answered | length)};

def cells: ["\(.k)/\(.n)", (if .n > 0 then "\(.k * 100 / .n | round)%" else null end)];

# One {key, k, n} per value of f among the questions, for the values with an answered recommendation.
def acceptance_by(f): group_by(f) | map({key: (.[0] | f)} + acceptance | select(.n > 0));

def count(f): map(select(f)) | length;

def has_own_line: .n >= 10;

def together: {k: (map(.k) | add // 0), n: (map(.n) | add // 0)};

(l::questions | map(select(l::selected($cwd; $since; $until)))) as $human
| ($human | map(select(.ignored | not))) as $counted
| ($counted | map(select(l::waiting))) as $waiting
| ($counted | acceptance_by(.r.cwd)) as $projects
| ["acceptance"] + ($counted | acceptance | cells),
  ($counted | acceptance_by(.asked[:7]) | sort_by(.key) | reverse | .[] | ["month", .key] + cells),
  ($projects | map(select(has_own_line)) | sort_by([-.n, .key]) | .[] | ["project", .key] + cells),
  ($projects | map(select(has_own_line | not)) | ["projects_other"] + (together | cells) + [length]),
  ["gates"] + ($counted | map(select(.gate)) | acceptance | cells),
  ["non_gates"] + ($counted | map(select(.gate | not)) | acceptance | cells),
  (["accepted", "other_option", "partial", "typed", "mixed", "picked", "no_answer", "dismissed", "clarify", "timeout",
    "not_shown", "unanswered"] as $known
   | ($known + ($counted | map(.outcome) | unique - $known))[] as $outcome
   | ["outcome", $outcome, ($counted | count(.outcome == $outcome))] | select(.[2] > 0)),
  ["ignored", ($human | count(.ignored))],
  ["waiting", ($waiting | count(l::within($window; null)))],
  ["waiting_older", ($waiting | count(l::within($window; null) | not))],
  (($causes | split(" "))[] as $cause
   | ["reviewed", $cause, ($counted | count(.annotation.cause == $cause))] | select(.[2] > 0))
| l::tsv
