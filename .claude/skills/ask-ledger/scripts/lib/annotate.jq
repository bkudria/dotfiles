import "ledger" as l;

(l::questions | INDEX(.id)) as $by_id
| ($ARGS.positional | l::known($by_id; "annotate"))[]
| {id: ., reviewed_at: ($now | todate), cause: $cause, reason: $reason} | tojson
