---
prepend: [setup.md]
---

# The help

`--help` on the tool and on each command is the whole documentation. Each help stands below in full, so that none
of its statements changes unnoticed. `cli.md` checks the help against what the commands print.

## The index

```scrut
$ ask-ledger --help
Usage: ask-ledger <command> [<args>] [options]

The ask ledger holds one record for every question Claude asked through AskUserQuestion, with
what was recommended and what the user chose. A review adds the user's reason where an answer
calls for one: a pick that left the recommendation, an answer the user typed (also when nothing
was recommended), "Chat about this", or a dismissal that the user followed with something new.

Commands:
  report [filters]             the scoreboard: how often the recommendation was accepted, the
                               outcomes, what waits for review, what the reviews found
  list [--waiting] [filters]   one line per question, newest first; --waiting is the review queue
  show <id>...                 questions in full, as JSON
  annotate <id>... --cause C --reason TEXT
                               record the review of questions
A question's id is <tool_use_id>#<index of the question in its call, from 0>, as list prints it.

The store is the directory $ASK_LEDGER_DIR (set but empty is a usage error), and without that
variable ${XDG_DATA_HOME:-~/.local/share}/ask-ledger:
  questions.jsonl     one record per question
  annotations.jsonl   one line per review of a question; a question's latest line counts
  ignore              one regular expression per line, matched anywhere in a question's cwd.
                      Whitespace at the end of a line, a carriage return included, is dropped. A
                      blank line is skipped, and so is a comment: a line whose first character
                      after any whitespace is #
A line that cannot be used is skipped and named on stderr: one that is not a JSON object, a
question that is not a version-1 record (v is 1, tool_use_id is a string, question_index is a
number), an annotation whose id is not a string or whose cause annotate does not accept, an
ignore line that is not a regular expression. A blank line is skipped without a word, and so is
a comment in the ignore file.

report and list count only questions a person answered: origin cli, in a session that did not
start under /tmp, /private/tmp, /var/folders or /private/var/folders. The review's own dialogs
(header exactly "Ledger") are left out as well. A question whose cwd matches the ignore file is
left out of report and of the review queue; list without --waiting still shows it.

Output is one record per line, tab-separated, "-" for an empty field. Inside a field a tab, a
newline, a carriage return and a backslash are written \t, \n, \r and \\, and any other control
character or DEL as \u00XX. show prints JSON.
Every time is UTC. A time T is a timestamp (2026-10-30T10:00:00Z, 2026-10-30T10:00Z, 2026-10-30)
or an age (90s, 30m, 2h, 7d, 1w). $ASK_LEDGER_NOW, a timestamp to the second, stands in for the
current time.

`ask-ledger <command> --help` describes each command's fields and options. Exit status: 0
answered (an empty answer says so on stderr), 1 the store or a tool (jq, lockf) is unusable,
2 usage error.
```

## report

```scrut
$ ask-ledger report --help
Usage: ask-ledger report [--cwd PATH] [--since T] [--until T]

The scoreboard, one fact per line: a key, then its values. Lines, in output order:
  acceptance k/n pct         of the questions that recommended an option and got an answer (n),
                             those answered with exactly the recommendation (k); pct is "-" when
                             n is 0
  month YYYY-MM k/n pct      the same by the UTC month the question was asked in, newest first
  project CWD k/n pct        the same by the cwd of the call, largest n first, for each cwd with
                             10 or more such questions
  projects_other k/n pct count
                             the same for the cwds with fewer such questions, but at least one,
                             taken together; count is how many cwds those are. --cwd PATH gives the
                             figures for one directory tree
  gates k/n pct              the same for gates: questions whose option labels, as a set whatever
                             their case and order, are on five or more of the questions a person
                             answered outside the review's own dialogs (a repeating menu such as
                             Continue / Skip / Pause). A question without option labels is never
                             a gate
  non_gates k/n pct          the same for all other questions
  outcome NAME count         questions by outcome (list --help names the outcomes)
  ignored count              questions left out of every other line because their cwd matches the
                             ignore file
  waiting count              questions waiting for review that were asked in the last 30 days, or
                             from T on with --since T. list --waiting --limit 0 prints the whole
                             queue: with the same filters, one line for each of these questions
  waiting_older count        questions that would wait but were asked before those 30 days; 0 with
                             --since, which leaves earlier questions out of every line
  reviewed CAUSE count       reviewed questions by the cause of their latest review (annotate
                             --help names the causes)
A month, a project, an outcome or a cause without questions has no line; the other lines always
print.
Filters choose the questions every line counts:
  --cwd PATH   questions asked in PATH or beneath it. A relative PATH starts at the current
               directory; . and .. are resolved in the text alone, so PATH need not exist and
               symbolic links are not followed
  --since T, --until T   questions asked from T on, or up to T. T is a UTC timestamp
               (2026-10-30T10:00:00Z, 2026-10-30T10:00Z, 2026-10-30; a day or a minute covers all
               of itself) or an age (90s, 30m, 2h, 7d, 1w)
```

## list

```scrut
$ ask-ledger list --help
Usage: ask-ledger list [--waiting] [--cwd PATH] [--grep RE] [--since T] [--until T] [--limit N]

One line per question, newest first. Its fields, in order:
  id           <tool_use_id>#<index of the question in its call, from 0>
  asked        when the question was asked, UTC
  cwd          the working directory of the call
  header       the question's short label, as the dialog showed it
  question     the question's text, its whitespace runs as one space, cut to 100 characters
               (ending with …)
  outcome      accepted      the picks are exactly the recommended options
               other_option  no pick is a recommended option
               partial       some picks are recommended options, but not exactly those
               typed         the user typed an answer and picked no listed option
               mixed         the user picked listed options and typed text as well
               picked        listed picks on a question that recommended nothing
               no_answer     the dialog was answered, this question was not
               dismissed, clarify, timeout, not_shown   the dialog ended without an answer:
                             Esc or Cancel, "Chat about this", no answer in time, never shown
               unanswered    no result was recorded
               a result this version does not know is printed as it is
  recommended  the labels of the options marked as recommended, joined with " | "
  answer       the labels picked, joined with " | ", then any typed text in double quotes,
               its whitespace runs as one space, cut to 60 characters (ending with …)
  cause        the cause its latest review recorded (annotate --help names the causes)
--waiting lists the review queue: questions asked in the last 30 days (--since T sets another
start) that have no review, whose cwd the ignore file does not match, and whose outcome is
  other_option, partial or clarify, or
  typed or mixed, also when the question recommended nothing, or
  dismissed, when the user's next message followed at once (at most one assistant message
  between), is not blank and is not the request that led to the question, repeated. The two
  are compared trimmed, with every run of whitespace as one space.
Filters:
  --cwd PATH   questions asked in PATH or beneath it. A relative PATH starts at the current
               directory; . and .. are resolved in the text alone, so PATH need not exist and
               symbolic links are not followed
  --grep RE    questions whose header, question or an option label (without its recommendation
               marker) matches the regular expression; a pattern without an uppercase letter
               matches any case
  --since T, --until T   questions asked from T on, or up to T. T is a UTC timestamp
               (2026-10-30T10:00:00Z, 2026-10-30T10:00Z, 2026-10-30; a day or a minute covers all
               of itself) or an age (90s, 30m, 2h, 7d, 1w)
  --limit N    at most N questions (default 20; 0 removes the limit); a stderr line counts the
               rest
```

## show

```scrut
$ ask-ledger show --help
Usage: ask-ledger show <id>...

Each question in full, one JSON object per line, in the order of the ids. Any stored question can
be shown, also one that list leaves out. An id that is not in the store is a usage error, and
then nothing is printed. -- ends the options, so an id that begins with a dash goes after it.

Keys that show works out:
  id             <tool_use_id>#<question_index>
  outcome        as list prints it
  human          false when the origin is not cli or the session started under a temporary directory
  review_dialog  true for the review's own dialogs (header exactly "Ledger")
  ignored        true when the cwd matches the ignore file
  marked         true when an option is recommended
  gate           true when its option labels, as a set whatever their case and order, are on five or
                 more of the questions a person answered outside the review's own dialogs: a
                 repeating menu such as Continue / Skip / Pause. Never true without option labels
  annotation     its latest review as {id, reviewed_at, cause, reason}, reviewed_at in UTC, or null
  siblings       the other questions of its call, in call order, each as
                 {id, header, question, recommended, chosen, typed, outcome}

Keys of the stored record (null where one does not apply):
  v                                    1, the record version
  tool_use_id, question_index, question_count
                                       the call, the question's index in it (from 0), how many it asked
  file, line, result_line, uuid        the transcript, the lines of the call and of its result in it
                                       (from 1), the uuid of the call's entry
  asked_at, answered_at                UTC times of the call and of its result
  cwd, session_cwd                     the working directory of the call; the session's first one
  git_branch, cc_version, model, origin, skill
                                       from the call's entry; origin is cli, sdk or the entrypoint
  header, question, multi_select       as shown to the user
  options[]                            label (without its recommendation marker), label_raw (as
                                       shown), description, recommended
  result                               answered, dismissed (Esc or Cancel), clarify ("Chat about this"),
                                       timeout, not_shown, or none (no result recorded)
  result_text                          the result's text when result is not answered
  answer                               the raw answer string recorded for this question
  chosen[]                             the listed labels picked, without markers
  typed                                text the user typed that is not a listed label
  notes                                a note attached to the answer
  request                              the typed user message that opened the turn
  prose, prose_message_chars           the assistant's text of the turn before the question; how many
                                       of its characters sit in the question's own message
  followup, followup_at, followup_gap  the first typed user message after the result, its UTC time,
                                       and how many assistant messages lie between
```

## annotate

```scrut
$ ask-ledger annotate --help
Usage: ask-ledger annotate <id>... --cause C --reason TEXT

Records the review of questions: appends one line per id to annotations.jsonl,
{id, reviewed_at, cause, reason} with reviewed_at the current UTC time, and prints each id with
its cause. show <id> reads a recorded review back, as the question's annotation. A later annotate
for the same id replaces it. A reviewed question leaves the review queue and does not return to
it, whatever the cause. One call gives all its ids the same cause and reason: name every question
of a dialog that was dismissed or answered with "Chat about this" to review them together.
An id that is not in the store is a usage error, and then nothing is recorded for any id. -- ends
the options, so an id that begins with a dash goes after it.
  --cause C      what the review found, one of:
                   wrong_pick       the recommended option was the wrong one
                   missing_option   what the user wanted was not among the options; also for an
                                    answer typed because no option fitted, recommended or not
                   missing_context  the question was asked without something Claude should have
                                    known; also when the user typed that, or chose "Chat about
                                    this" to say it
                   bad_question     the question should not have been asked, or not this way; also
                                    when the user dismissed it, or chose "Chat about this", because
                                    of how it was put
                   other            a reason none of these covers
                   not_divergence   nothing to learn: the answer agrees with the recommendation in
                                    effect, or the dialog was closed for a reason that has nothing
                                    to do with the question
                   unknown          the user cannot recall
                 When two fit, the first of bad_question, missing_context, missing_option,
                 wrong_pick wins.
                 On a repeating menu (show calls it a gate), a pick that only paces the work, such
                 as Pause where Continue was recommended, is not_divergence: it says nothing about
                 the recommendation. A pick that turns the recommended work down, such as Skip
                 where Implement was recommended, is wrong_pick, with a reason that says the user
                 wanted less.
  --reason TEXT  the user's reason in a sentence or two; for wrong_pick, whether the user wanted
                 less, more, or something different
The append holds a lock on the store's lock file (lockf) and waits for another holder.
```
