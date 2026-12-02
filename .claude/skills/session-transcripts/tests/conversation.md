---
prepend: [setup.md]
---

# transcripts conversation

Values come from `fixtures/FACTS.md`.

## Turn by turn

Each human input, assistant text, tool call (one line, as `tools` describes it) and injected marker in file order.
Messages that carry only tool calls add no assistant line; the synthetic message (L56) and thinking are left out.

```scrut
$ transcripts conversation a7c3e9f | cut -f 1,3 | tr '\t' ' ' | tr '\n' ';'; echo
L4 prompt;L11 assistant;L12 tool;L14 assistant;L15 tool;L17 tool;L19 assistant;L20 injected;L21 slash;L22 output;L23 slash;L24 injected;L25 assistant;L26 tool;L27 answer;L28 tool;L29 denied;L30 tool;L32 tool;L34 assistant;L37 summary;L38 injected;L39 slash;L40 output;L44 prompt;L45 tool;L47 injected;L48 tool;L50 injected;L51 tool;L52 plan;L54 assistant;L55 interrupt;L57 bash;L58 output;L59 prompt;L60 tool;L62 tool;L64 tool;L66 peer;L67 notification;L68 notification;L69 queued;L70 assistant;L71 slash;L73 slash;L74 injected;L75 assistant;L80 prompt;L81 assistant;
```

```scrut
$ transcripts conversation a7c3e9f --full | grep -e '^L11\b' -e '^L12\b' -e '^L15\b' -e '^L24\b' -e '^L50\b' -e '^L74\b' -e '^L67\b' | cut -f 1,4 | tr '\t' ' '
L11 Searching the source first.
L12 Bash rg -n CONTENT_TERM_ALPHA src → ok 96
L15 Bash make test → persisted 3402B
L24 [skill body: demo:review]
L50 [skill re-invoked: alpha-helper]
L67 [task notification: * (glob)
L74 [skill body: doctor (bundled)]
```

```scrut
$ transcripts conversation a7c3e9f | grep -e '^L20\b' -e '^L37\b' | cut -f 4
[injected * chars: <local-command-caveat>*] (glob)
[compaction summary * chars] (glob)
```

## Thinking

```scrut
$ transcripts conversation a7c3e9f --thinking | grep -e '^L10\b' | cut -f 3,4
thinking\tThe CONTENT_TERM_ALPHA parser lives under src; search for it first. (escaped)
```

## An agent transcript

A sub-agent's first user entry is its delegation prompt, from the parent.

```scrut
$ transcripts conversation 7c3e9b | cut -f 1,3 | tr '\t' ' ' | tr '\n' ';'; echo
L1 from-parent;L2 tool;L4 assistant;
```

## Windows and the budget

```scrut
$ transcripts conversation a7c3e9f --since L59 --until L70 | cut -f 1 | tr '\n' ' '; echo
L59 L60 L62 L64 L66 L67 L68 L69 L70 
```

```scrut
$ transcripts conversation a7c3e9f --limit 2 2>&1 >/dev/null
transcripts: 48 more records; continue with --since L12
```
