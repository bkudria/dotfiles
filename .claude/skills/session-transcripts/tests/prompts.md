---
prepend: [setup.md]
---

# transcripts prompts

Values come from `fixtures/FACTS.md`.

## Every human input of ALPHA, with the interrupt and command outputs

Injected skill bodies, caveats, the compaction summary, the teammate message and the task notifications are not
listed; the plain `/compact` at L35 and its `<command-name>` entry at L39 are one input.

```scrut
$ transcripts prompts a7c3e9f --full
L4\t2026-10-30T10:00:04Z\tprompt\tCheck the CONTENT_TERM_ALPHA parser, then please run "make test" now. (escaped)
L21\t2026-10-30T10:00:35Z\tslash\t/effort high (escaped)
L22\t2026-10-30T10:00:38Z\toutput\tSet effort level to high (this session only) (escaped)
L23\t2026-10-30T10:00:41Z\tslash\t/demo:review parser changes (escaped)
L27\t2026-10-30T10:00:51Z\tanswer\tWhich parser mode should the review target? → Strict (Recommended) (escaped)
L29\t2026-10-30T10:00:56Z\tdenied\tEdit: Keep lenient mode until the release. (escaped)
L39\t2026-10-30T10:01:21Z\tslash\t/compact (escaped)
L40\t2026-10-30T10:01:24Z\toutput\tCompacted (ctrl+o to see full summary) (escaped)
L44\t2026-10-30T10:01:30Z\tprompt\tThe output looks wrong here: [Image #1]\\n[image] (escaped)
L52\t2026-10-30T10:01:51Z\tplan\tapproved: # Plan\\n\\n1. Switch the parser to strict mode behind a flag. (escaped)
L55\t2026-10-30T10:01:56Z\tinterrupt\t[Request interrupted by user] (escaped)
L57\t2026-10-30T10:02:00Z\tbash\tgit status (escaped)
L58\t2026-10-30T10:02:03Z\toutput\tOn branch main\nnothing to commit, working tree clean (escaped)
L59\t2026-10-30T10:19:53Z\tprompt\tSpin up helpers for the tokenizer tests and the rollout. (escaped)
L69\t2026-10-30T10:25:10Z\tqueued\tAlso check the lexer. (escaped)
L71\t2026-10-30T10:26:41Z\tslash\t/btw does the lexer share the parser's token table? (escaped)
L73\t2026-10-30T10:28:33Z\tslash\t/doctor (escaped)
L80\t2026-10-30T10:32:03Z\tprompt\tThanks, wrap up. (escaped)
```

## Edge cases from FOXTROT

A denial whose call sits in an earlier session, a failed ExitPlanMode that is no decision, queue operations that
are withdrawn or delivered later, and typed text that only mentions `<command-name>`.

```scrut
$ transcripts prompts f0d2 | cut -f 1,3 | tr '\t' ' ' | tr '\n' ';'; echo
L2 denied;L3 prompt;L6 slash;L7 output;L8 slash;L9 output;L13 plan;L20 slash;L21 output;L24 prompt;L27 queued;L28 prompt;L29 prompt;
```

```scrut
$ transcripts prompts f0d2 --full | grep -e '^L2\b' -e '^L13\b' -e '^L27\b'
L2\t2025-11-20T10:00:02Z\tdenied\tStart from the fixture notes instead. (escaped)
L13\t2025-11-20T10:00:41Z\tplan\tapproved: # Plan\n\n1. Sort the fixtures by era. (escaped)
L27\t2025-11-20T10:01:16Z\tqueued\tThen tidy the notes. (escaped)
```

## Text is cut unless --full

```scrut
$ transcripts prompts b2d4 | cut -f 3,4 | head -n 2
prompt\tSummarise the beta build failures. (escaped)
queued\tAlso list the warnings. (escaped)
```

```scrut
$ transcripts prompts c7d9 --max-chars 0 | awk -F '\t' '{ print length($4) }' | sort -n | tail -n 1
63
```
