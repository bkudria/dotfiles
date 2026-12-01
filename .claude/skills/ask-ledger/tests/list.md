---
prepend: [setup.md]
---

# ask-ledger list

Values come from `fixtures/FACTS.md`. Columns: id, asked, cwd, header, outcome, recommended labels, answer, cause.

## One line per question, newest first

The time is UTC to the second, whether or not the record carries milliseconds.

```scrut
$ ask-ledger list | cut -f 1-4 | sed -n '1,3p'
toolu_accepted#0\t2026-11-29T10:00:00Z\t/Users/dev/alpha\tApproach (escaped)
toolu_other#0\t2026-11-28T10:00:00Z\t/Users/dev/alpha\tStorage (escaped)
toolu_superset#0\t2026-11-27T10:00:00Z\t/Users/dev/alpha\tTests (escaped)
```

The questions of one call share its time and keep their order.

```scrut
$ ask-ledger list | cut -f 1 | grep three
toolu_three#0
toolu_three#1
toolu_three#2
```

## Outcome

A question whose dialog was not answered takes its outcome from the result; a call with no recorded result reads
`unanswered`.

```scrut
$ ask-ledger list | cut -f 1,5 | grep -e dismiss_silent -e clarify -e timeout -e not_shown -e none
toolu_dismiss_silent#0\tdismissed (escaped)
toolu_timeout#0\ttimeout (escaped)
toolu_not_shown#0\tnot_shown (escaped)
toolu_none#0\tunanswered (escaped)
toolu_clarify#0\tclarify (escaped)
```

An answered question with recommended options is `accepted` when the picks are exactly the recommended labels and
nothing was typed.

```scrut
$ ask-ledger list | cut -f 1,5 | grep -e 'toolu_accepted#' -e 'three#0'
toolu_accepted#0\taccepted (escaped)
toolu_three#0\taccepted (escaped)
```

It is `other_option` when no pick is a recommended label, and `partial` when the picks overlap the recommended
labels without equalling them: more than them (`toolu_superset`) or fewer (`toolu_subset`).

```scrut
$ ask-ledger list | cut -f 1,5 | grep -e 'toolu_other#' -e superset -e subset
toolu_other#0\tother_option (escaped)
toolu_superset#0\tpartial (escaped)
toolu_subset#0\tpartial (escaped)
```

Typed text with no listed pick is `typed`, whether or not an option was recommended; typed text beside listed picks
is `mixed`, even when the picks are exactly the recommended labels.

```scrut
$ ask-ledger list | cut -f 1,5 | grep -e typed -e mixed
toolu_typed_marked#0\ttyped (escaped)
toolu_mixed#0\tmixed (escaped)
toolu_typed_plain#0\ttyped (escaped)
toolu_reviewed_typed#0\ttyped (escaped)
```

Listed picks on a question without a recommended option are `picked`; a recommendation that appears only in an
option's description does not count (`toolu_described`). A question the answered dialog left without an answer is
`no_answer`.

```scrut
$ ask-ledger list | cut -f 1,5 | grep -e 'toolu_picked#' -e described -e three
toolu_picked#0\tpicked (escaped)
toolu_three#0\taccepted (escaped)
toolu_three#1\tno_answer (escaped)
toolu_three#2\tpicked (escaped)
toolu_described#0\tpicked (escaped)
```
