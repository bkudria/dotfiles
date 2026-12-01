import "ledger" as l;

l::questions | l::newest_first | .[]
| [.id, .asked, .r.cwd, .r.header, .outcome] | l::tsv
