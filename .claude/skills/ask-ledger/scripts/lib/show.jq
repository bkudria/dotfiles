import "ledger" as l;

def compact: {id, header: .r.header, question: .r.question, recommended: (.r | l::recommended), chosen: .r.chosen, typed: .r.typed, outcome};

l::questions as $all
| ($all | INDEX(.id)) as $by_id
| ($ARGS.positional | l::known($by_id; "show"))[] | $by_id[.] as $q
| ([$all[] | select(.r.tool_use_id == $q.r.tool_use_id and .id != $q.id)] | sort_by(.r.question_index) | map(compact)) as $siblings
| $q | {id, outcome, human, review_dialog, ignored, marked, gate, annotation, siblings: $siblings} + .r | tojson
