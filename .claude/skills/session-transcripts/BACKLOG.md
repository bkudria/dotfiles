# Backlog

Changes considered and not yet made. Figures were measured on 2026-12-04 over the skill's first five runs as a fork.

## Cross-session records

`search` without a session returns one row per session with a hit count, and `tools`, `prompts` and `conversation` read one session. A question that measures something across many sessions (how a script was invoked over six months) therefore loops the per-session commands over a list of ids and aggregates by hand. The one such run took 57 minutes, 55 API messages and about 7.7M tokens; the other four runs took 2 to 5 minutes.

- Change: `tools` and `search` accept many sessions, chosen by `--cwd` and `--since`/`--until` or given as a list of ids, and prefix each record with its session id.
- Constraint: a jq pass over every transcript is slow (`sessions --skill` over 30 days takes about 18 seconds), so the corpus form needs the ripgrep prefilter that `search` already uses.
- Evidence so far: one run, though the costliest by ten times.

## A `context` command

Reports what the model was given in a session: instruction files loaded, tools available at each request, skills listed, system prompt size, permission mode, each with a handle. Questions of the form "why did the session not do X" turn on these.

- Held until a second question needs it: one question in five so far.
- Risk: it reads `api-request-shape`, `api-request-blob` and the listing attachments, the record types that change most between Claude Code releases.

## The fork's model

The fork inherits the caller's model; the evals run on Sonnet. Pinning `model: sonnet` in the frontmatter would make runs cheaper and would match what the evals validate.

- Decide once an eval scenario covers a question about records outside the conversation, the hardest class seen so far: pin if Sonnet passes it.

## A leaner agent for the fork

Each fork starts with 39k to 47k tokens of context before its first command, and cache reads are 82% to 91% of a run's tokens, so that baseline is paid on every API message. An agent type with only Bash, named in the frontmatter's `agent` field, may start smaller.

- Unmeasured: how much of the baseline is tool definitions as opposed to the system prompt, instructions and skill listing.

## Follow-up lookups from the main conversation

After a fork answers, checking one more detail means a new fork: minutes and several hundred thousand tokens. One caller instead read the JSONL with `sed`, `grep` and `jq`, which the skill's description forbids.

- Option: let the caller run `transcripts` directly for a lookup on handles the answer cited. It needs the script on `PATH`, and it puts transcript text in the main context, which the fork exists to prevent.
- Option: keep the rule and rely on forks getting cheaper.
- Revisit when a typical fork is cheaper: if a follow-up costs seconds, the pressure may be gone.

## Faster id resolution

Resolving a session by id prefix runs `find` over every file under `projects/` (43k files: about 0.2s to 0.35s of each 0.42s call). The same command given the transcript's path takes 0.08s, and a `find` limited to main transcripts takes 0.02s.

- Constraint: a prefix can match a main transcript and an agent transcript, and that ambiguity has to stay reported.
- Matters little unless a caller runs the tool hundreds of times.

## Modified times as session dates

`sessions` and corpus `search` order by file modified time and apply `--since`/`--until` to it. Files touched in bulk share one modified time (dozens here carry 2026-11-25T00:31:38Z), so they sort arbitrarily and fall inside or outside a window together.

- Option: use the transcript's last entry timestamp. It needs each file's tail read.

## One case rule for `--grep`

`search` and `entries --grep` are smart-case; `tools --grep` and `--tool` are case-sensitive. A caller that learns one rule will misread the other's empty result.

- Change: make the `tools` filters smart-case too.

## Handles lost from the final reply

The `skill-loads` eval checks that each load in the final reply carries a line reference. It passes in about 2 runs of 9, so the scenario sits at its 0.8 threshold and the suite fails on some runs. The replies give timestamps in place of handles.

- Unknown: whether the fork leaves the handles out or the caller drops them when it rewrites the answer. The eval transcript does not record the fork's answer; the run's session log does.
- If the caller drops them, the description is the only text it reads, so the rule to keep citations would go there.
