# Fixture facts

Synthetic version-1 fact records. The tests run with the clock at `2026-11-30T12:00:00Z`, so the 30-day review
window starts at `2026-10-31T12:00:00Z`.

## store/questions.jsonl

Every record has origin `cli` and a `session_cwd` equal to its `cwd` unless the notes say otherwise. Ids are
`<tool_use_id>#<question_index>`; the index is 0 unless shown. Lines are not in time order.

| id | asked (UTC) | cwd | header | recommended | answer | outcome | notes |
|---|---|---|---|---|---|---|---|
| toolu_accepted | 11-29 10:00 | alpha | Approach | Reuse the parser | Reuse the parser | accepted | `typed` is an empty string |
| toolu_other | 11-28 10:00 | alpha | Storage | SQLite | Flat files | other_option | waiting; times carry no milliseconds |
| toolu_superset | 11-27 10:00 | alpha | Tests | Unit tests | Unit tests, Integration tests | partial | multi-select; waiting |
| toolu_subset | 11-26 10:00 | beta | Checks | Lint, Format | Lint | partial | multi-select; waiting |
| toolu_typed_marked | 11-25 10:00 | beta | Rename | Rename now | typed, 83 characters | typed | waiting |
| toolu_mixed | 11-24 10:00 | alpha | Release | Changelog | Changelog and typed text | mixed | multi-select; waiting |
| toolu_picked | 11-23 10:00 | alpha/tools | Ledger format | none | `Tabs<TAB>(4 wide)` | picked | session_cwd alpha; the label holds a tab |
| toolu_typed_plain | 11-22 10:00 | beta | Layout | none | typed | typed | the text holds a newline, a run of spaces and a backslash; waiting |
| toolu_three#0 | 11-21 10:00 | alpha | Scope | Whole module | Whole module | accepted | one call, three questions, stored in the order 2, 0, 1 |
| toolu_three#1 | 11-21 10:00 | alpha | Naming | snake_case | no answer | no_answer | |
| toolu_three#2 | 11-21 10:00 | alpha | Rollout | none | Behind a flag | picked | carries a note |
| toolu_described | 11-20 10:00 | beta | Cache | none | `In memory<LF>(per run)` | picked | a description says "recommended"; the label holds a newline |
| toolu_dismiss_differs | 11-19 10:00 | alpha | Retries | Exponential backoff | | dismissed | follow-up at gap 0, differs from the request; waiting |
| toolu_dismiss_same | 11-18 10:00 | alpha | Build | Proceed | | dismissed | follow-up at gap 0, equal to the request |
| toolu_dismiss_silent | 11-17 10:00 | beta | Deploy | Proceed | | dismissed | no follow-up |
| toolu_moved | 11-16 12:00:00 | beta | Hook | Pre-commit | Pre-commit | accepted | session_cwd alpha; asked exactly 2 weeks before the clock |
| toolu_dismiss_gap1 | 11-16 10:00 | beta | Logging | Structured logs | | dismissed | follow-up at gap 1; waiting |
| toolu_dismiss_gap2 | 11-15 10:00 | beta | Cleanup | Proceed | | dismissed | follow-up at gap 2 |
| toolu_dismiss_unsaid | 11-14 11:00 | alpha | Backup | Nightly | | dismissed | gap 0 without a follow-up |
| toolu_dismiss_late | 11-14 10:00 | alpha | Upgrade | Proceed | | dismissed | follow-up at gap 3 |
| toolu_timeout | 11-13 10:00 | alpha | Port | 8080 | | timeout | session_cwd `/tmpfs/alpha`, which is not under `/tmp` |
| toolu_reordered | 11-12 11:00 | alpha | Docs | README, Changelog | Changelog, README | accepted | multi-select; picked in the other order |
| toolu_not_shown | 11-12 10:00 | beta | Theme | none | | not_shown | |
| toolu_none | 11-11 10:00 | beta | Locale | en-US | | unanswered | result `none` |
| toolu_vscode | 11-10 11:00 | alpha | Sidebar | Left | Right | other_option | origin `claude-vscode`: not human |
| toolu_sdk | 11-10 10:00 | alpha | Format | Markdown | HTML | other_option | origin `sdk`: not human |
| toolu_sdk_stop | 11-10 09:00 | alpha | Slow tests | Proceed | Stop | other_option | origin `sdk`: not human; the labels Proceed, Stop |
| toolu_private_var_folders | 11-09 13:00 | /private/var/folders/zz/T/run | Commas | Always | Never | other_option | session under `/private/var/folders`: not human |
| toolu_var_folders | 11-09 12:00 | /var/folders/zz/T/run | Quotes | Double | Single | other_option | session under `/var/folders`: not human |
| toolu_tmp_root | 11-09 11:00 | /tmp/throwaway-2 | Indent | Two | Four | other_option | session under `/tmp`: not human |
| toolu_tmp_session | 11-09 10:00 | alpha | Driver | Postgres | MySQL | other_option | session_cwd `/private/tmp/throwaway-1`: not human |
| toolu_ledger_batch | 11-08 10:05 | alpha | Ledger | none | Proceed | picked | a review dialog; the labels Proceed, Stop |
| toolu_ledger | 11-08 10:00 | alpha | Ledger | none | No new dependency | picked | a review dialog |
| toolu_scratch_root | 11-07 11:00 | scratch | Shell | Bash | Zsh | other_option | session_cwd alpha; cwd matches the ignore file; annotated `not_divergence` |
| toolu_ignored | 11-07 10:00 | scratch/sandbox | Editor | Vim | Emacs | other_option | cwd matches the ignore file |
| toolu_reviewed | 11-06 10:00 | alpha | Queue | Redis | In-process | other_option | annotated `unknown`, then `wrong_pick` |
| toolu_reviewed_typed | 11-05 10:00 | beta | License | none | typed | typed | annotated `missing_option` |
| toolu_gate1 | 11-04 10:00 | alpha | Next step | Continue | Continue | accepted | gate |
| toolu_gate2 | 11-03 10:00 | beta | Next step | Continue | Skip | other_option | gate, options in another order; waiting |
| toolu_clarify | 10-31 12:00:00 | alpha | Schema | v2 | | clarify | on the window's first second; waiting |
| toolu_old_other | 10-31 11:59:59 | beta | Runner | Make | Just | other_option | one second before the window |
| toolu_acme | 10-25 10:00 | acme | Bundler | esbuild | esbuild | accepted | |
| toolu_gate3 | 10-20 10:00 | alpha | Next step | continue | continue | accepted | gate, labels in lower case |
| toolu_gate4 | 09-15 10:00 | alpha | Next step | Continue | Continue | accepted | gate |
| toolu_gate5 | 08-01 10:00 | beta | Next step | Continue | Continue | accepted | gate |

`alpha` is `/Users/dev/alpha`, `beta` is `/Users/dev/beta`, `acme` is `/Users/dev/acme`, `scratch` is
`/Users/dev/scratch`.

The option labels Continue, Skip, Pause appear on five records (the gate). Proceed, Stop appear on six, of which
four count (`toolu_dismiss_same`, `_silent`, `_gap2`, `_late`), one short of a gate: `toolu_sdk_stop` is not human
and `toolu_ledger_batch` is a review dialog.

## Derived totals

45 records. Human records that are not review dialogs: 36 (19 asked in alpha or beneath it, 14 in beta, 1 in
acme, 2 in scratch or beneath it). The two in scratch are ignored, leaving 34.

| Figure | Value | Records |
|---|---|---|
| acceptance | 9/17 | accepted: accepted, three#0, reordered, moved, acme, gate1, gate3, gate4, gate5; the other 8: other, reviewed, gate2, old_other, superset, subset, typed_marked, mixed |
| 2026-11 | 5/12 | |
| 2026-10 | 2/3 | acme, gate3, old_other |
| 2026-09 | 1/1 | gate4 |
| 2026-08 | 1/1 | gate5 |
| /Users/dev/alpha | 6/10 | the only project with 10 or more |
| /Users/dev/beta | 2/6 | moved among them |
| /Users/dev/acme | 1/1 | acme |
| projects with fewer than 10 | 3/7 | beta and acme, 2 projects; `/Users/dev/alpha/tools` has none and is not one |
| gates | 4/5 | |
| other questions | 5/12 | |
| outcomes | accepted 9, other_option 4, partial 2, typed 3, mixed 1, picked 3, no_answer 1, dismissed 7, clarify 1, timeout 1, not_shown 1, unanswered 1 | |
| ignored | 2 | ignored, scratch_root |
| waiting inside the window | 10 | other, superset, subset, typed_marked, mixed, typed_plain, dismiss_differs, dismiss_gap1, gate2, clarify |
| waiting, older | 1 | old_other |
| reviewed | wrong_pick 1, missing_option 1 | reviewed, reviewed_typed; the review of scratch_root is left out with its question |

## store/annotations.jsonl

Four lines: `toolu_reviewed#0` as `unknown`, `toolu_reviewed_typed#0` as `missing_option`, `toolu_reviewed#0`
again as `wrong_pick`, then `toolu_scratch_root#0` as `not_divergence`.

## store/ignore

A comment, a blank line, and `^/Users/dev/scratch(/|$)`.

## torn/questions.jsonl

Line 1 `toolu_whole_a#0` (accepted), line 2 cut off mid-record, line 3 blank, line 4 `toolu_whole_b#0`
(other_option). No annotations and no ignore file.
