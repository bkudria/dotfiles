import "ledger" as l;

def compact: {id, header: .r.header, question: .r.question, recommended: (.r | l::recommended), chosen: .r.chosen, typed: .r.typed, outcome};

l::questions as $all
| ($all | INDEX(.id)) as $by_id
| ($all | group_by(.r.tool_use_id) | INDEX(.[0].r.tool_use_id)) as $by_call
| ($ARGS.positional | l::known($by_id; "show"))[] | $by_id[.] as $q
| ($by_call[$q.r.tool_use_id] | map(select(.id != $q.id)) | sort_by(.r.question_index) | map(compact)) as $siblings
| $q | {id, outcome, human, review_dialog, ignored, marked, gate, annotation, siblings: $siblings} + .r | tojson
