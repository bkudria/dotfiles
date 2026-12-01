---
prepend: [setup.md]
---

# ask-ledger report

Values come from the "Derived totals" of `fixtures/FACTS.md`. Each line is a key, then its values.

## Acceptance

The headline: of the questions that recommended an option and got an answer, how many answers were exactly the
recommendation. Questions that were not asked of a person, review dialogs and ignored questions are left out. The
second line counts the questions not asked of a person and the ignored ones too: it reads the same records with
every origin `cli`, every session started in `/Users/dev` and no ignore file. The review dialogs recommend
nothing, so they would add to neither figure.

```scrut
$ ask-ledger report | head -n 1
> mkdir "$AL_TEST_TMP/everyone" && jq -c '.origin = "cli" | .session_cwd = "/Users/dev"' "$FIXTURES/store/questions.jsonl" > "$AL_TEST_TMP/everyone/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/everyone" ask-ledger report | head -n 1
acceptance\t9/17\t53% (escaped)
acceptance\t9/26\t35% (escaped)
```

The same figure by the month the question was asked, newest first. The months add up to the headline.

```scrut
$ ask-ledger report | grep '^month'
month\t2026-11\t5/12\t42% (escaped)
month\t2026-10\t2/3\t67% (escaped)
month\t2026-09\t1/1\t100% (escaped)
month\t2026-08\t1/1\t100% (escaped)
```

By project. The project is the cwd of the call, not the directory its session started in: `toolu_moved` was asked
in beta by a session started in alpha and counts for beta. A project has a line of its own from 10 such questions
on, as alpha has. The smaller ones, beta (2/6) and acme (1/1), are counted together on the `projects_other` line,
whose last value is how many projects it holds. A cwd where no question recommended an option and got an answer
(`/Users/dev/alpha/tools`) is no project and is not among them.

```scrut
$ ask-ledger report | grep '^project'
project\t/Users/dev/alpha\t6/10\t60% (escaped)
projects_other\t3/7\t43%\t2 (escaped)
```

The project with the most such questions comes first, whatever its name, and 9 questions are one too few for a
line. Here zebra has 12, apple 10 and mango 9.

```scrut
$ mkdir "$AL_TEST_TMP/projects" && sed -n '8p;9p' "$FIXTURES/store/questions.jsonl" | jq -c '
>   (if .tool_use_id == "toolu_accepted" then {zebra: 12, mango: 9} else {apple: 10} end | to_entries[]) as $project
>   | range(0; $project.value) as $i | .cwd = "/w/\($project.key)" | .tool_use_id = "toolu_\($project.key)\($i)"' > "$AL_TEST_TMP/projects/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/projects" ask-ledger report | grep '^project'
project\t/w/zebra\t12/12\t100% (escaped)
project\t/w/apple\t0/10\t0% (escaped)
projects_other\t9/9\t100%\t1 (escaped)
```

For gates (a repeating menu: the same option labels on five or more of the questions a person answered outside
the review's own dialogs) and for all other questions. The two add up to the headline.

```scrut
$ ask-ledger report | grep gates
gates\t4/5\t80% (escaped)
non_gates\t5/12\t42% (escaped)
```

## Counts

Questions by outcome, in a fixed order; an outcome no question has is left out. The review dialogs
(`toolu_ledger` and `toolu_ledger_batch`, both plain picks) are not among the three `picked`.

```scrut
$ ask-ledger report | grep '^outcome' | cut -f 2,3 | tr '\t\n' '= '; echo
accepted=9 other_option=4 partial=2 typed=3 mixed=1 picked=3 no_answer=1 dismissed=7 clarify=1 timeout=1 not_shown=1 unanswered=1 
```

How many questions the ignore file leaves out of every other line, how many wait for review inside the 30-day
window (what `list --waiting` lists) and how many would wait but are older. The ignore file is matched against
the cwd of the call: `toolu_scratch_root`, asked in `/Users/dev/scratch` by a session started in alpha, is one of
the two ignored.

```scrut
$ ask-ledger report | grep -e '^ignored' -e '^waiting'; ask-ledger list --waiting | wc -l | tr -d ' '
ignored\t2 (escaped)
waiting\t10 (escaped)
waiting_older\t1 (escaped)
10
```

`--since T` moves the start of the window to T, as it does for `list --waiting`, so `waiting` is the number of
rows `list --waiting` prints with the same filters and `--limit 0`. A question asked before T is left out of every
line, so `waiting_older` is then 0. Each line below: `waiting`, `waiting_older`, the rows of the list.

```scrut
$ for filters in '--since 2026-10-01' '--since 2026-11-25' '--since 90d --cwd /Users/dev/beta' '--since 2026-10-01 --until 2026-11-20'; do
>   ask-ledger report $filters | grep '^waiting' | cut -f 2 | tr '\n' ' '; ask-ledger list --waiting $filters --limit 0 | wc -l | tr -d ' '
> done
11 0 11
4 0 4
6 0 6
5 0 5
```

Reviewed questions by the cause of their latest review. An ignored question is left out of these lines as well:
the review of `toolu_scratch_root` (`not_divergence`) is not counted.

```scrut
$ ask-ledger report | grep '^reviewed'
reviewed\twrong_pick\t1 (escaped)
reviewed\tmissing_option\t1 (escaped)
```

## The whole report

```scrut
$ ask-ledger report | cut -f 1 | uniq -c | awk '{ print $2, $1 }' | tr '\n' ' '; echo
acceptance 1 month 4 project 1 projects_other 1 gates 1 non_gates 1 outcome 12 ignored 1 waiting 1 waiting_older 1 reviewed 2 
```

## Filters

`--cwd`, `--since` and `--until` choose the questions every line counts, as they do for `list`. Whether a question
is a gate is still settled over the whole store: in November only two of the five gate questions were asked.

```scrut
$ ask-ledger report --since 2026-11-01 --until 2026-11-30 | grep -v -e '^outcome' -e '^project'
acceptance\t5/12\t42% (escaped)
month\t2026-11\t5/12\t42% (escaped)
gates\t1/2\t50% (escaped)
non_gates\t4/10\t40% (escaped)
ignored\t2 (escaped)
waiting\t9 (escaped)
waiting_older\t0 (escaped)
reviewed\twrong_pick\t1 (escaped)
reviewed\tmissing_option\t1 (escaped)
```

`--cwd` gives the figures of one directory tree, also of one too small for a project line of its own.

```scrut
$ ask-ledger report --cwd /Users/dev/beta | grep -e '^acceptance' -e '^project' -e '^waiting'
acceptance\t2/6\t33% (escaped)
projects_other\t2/6\t33%\t1 (escaped)
waiting\t5 (escaped)
waiting_older\t1 (escaped)
```

A relative path, `.` and `..` are resolved as they are for `list`.

```scrut
$ (cd / && ask-ledger report --cwd ./Users/dev/alpha/../beta | grep -e '^acceptance' -e '^project')
acceptance\t2/6\t33% (escaped)
projects_other\t2/6\t33%\t1 (escaped)
```

When no question is left, the single-line keys still print, with `0/0` and `-` for the percentage.

```scrut
$ ask-ledger report --cwd /nowhere
acceptance\t0/0\t- (escaped)
projects_other\t0/0\t-\t0 (escaped)
gates\t0/0\t- (escaped)
non_gates\t0/0\t- (escaped)
ignored\t0 (escaped)
waiting\t0 (escaped)
waiting_older\t0 (escaped)
```

## A result this version does not know

A record whose `result` is none of the known values keeps that value as its outcome, and `report` counts it after
the known outcomes.

```scrut
$ mkdir "$AL_TEST_TMP/future" && sed -n '8p;9p' "$FIXTURES/store/questions.jsonl" | jq -c 'if .tool_use_id == "toolu_other" then .result = "deferred" | .chosen = [] | .answer = null else . end' > "$AL_TEST_TMP/future/questions.jsonl"
> ASK_LEDGER_DIR="$AL_TEST_TMP/future" ask-ledger list | cut -f 1,6; ASK_LEDGER_DIR="$AL_TEST_TMP/future" ask-ledger report | grep '^outcome'
toolu_accepted#0\taccepted (escaped)
toolu_other#0\tdeferred (escaped)
outcome\taccepted\t1 (escaped)
outcome\tdeferred\t1 (escaped)
```
