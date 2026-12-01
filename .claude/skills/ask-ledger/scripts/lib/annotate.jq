import "ledger" as l;

# One line per id: the id and the cause as annotate prints them, then, as a third field, the line for
# annotations.jsonl. tojson writes no tab of its own, so the third field is the whole line.
(l::questions | INDEX(.id)) as $by_id
| ($ARGS.positional | l::known($by_id; "annotate"))[]
| [([., $cause] | l::tsv), ({id: ., reviewed_at: ($now | todate), cause: $cause, reason: $reason} | tojson)] | join("\t")
