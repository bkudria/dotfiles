import "sessions" as s;

#: Every title text of a transcript: custom titles, ai-titles, agent names and legacy summaries.
def titles:
  .rows[] | .e | select(.type | IN("custom-title", "ai-title", "agent-name", "summary"))
  | (.customTitle // .aiTitle // .agentName // .summary) | strings;

# A session's listing fields from the lines rg selected: {stub, origin, cwd, label, match}; match says
# whether the --grep text is in the id, a title or the first input.
def row($path; $id; $grep; $regex):
  s::group_lines(inputs)[$path] // {}
  | s::from_lines($path; null) | s::memo
  | ($grep | if . == "" then null else {re: (if $regex then . else s::literal_regex end), ci: s::smart_insensitive($regex)} end) as $pat
  | {stub: s::is_stub, origin: s::origin, cwd: s::first_cwd, label: (s::label_of.text // null),
     match: ($pat == null or ([$id, titles, (s::first_input | .text? // empty)] | any(.[]; s::first_match($pat.re; $pat.ci) != null)))};
