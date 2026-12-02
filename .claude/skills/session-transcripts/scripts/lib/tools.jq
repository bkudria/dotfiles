import "sessions" as s;
import "render" as r;

# The answers to AskUserQuestion calls are looked up only when the transcript has such calls: the
# lookup is another pass over a large transcript.
# The answers to AskUserQuestion calls and the events of Skill calls are looked up only when the
# transcript has such calls: each lookup is another pass over a large transcript. A Skill call whose
# body only says the skill was loaded earlier is a re-invocation, and its result says so.
def _calls:
  [s::tool_calls] as $calls
  | (if any($calls[]; .name == "AskUserQuestion") then
       [s::human_inputs | select(.kind == "answer" and .tool_use_id != null)] | INDEX(.tool_use_id)
     else {} end) as $answers
  | (if any($calls[]; .name == "Skill") then
       [s::skill_events | select(.tool_use_id != null)] | INDEX(.tool_use_id)
     else {} end) as $skills
  | $calls[]
  | . + {started: null, answer: $answers[.id].text}
  | if $skills[.id].event == "re-invoked" and .text != null then .text += " [re-invoked: the skill was already loaded]" else . end;

def _matches($o):
  ($o.name == "" or (.name | test($o.name)))
  and ($o.input == ""
       or (r::input(0) | test($o.input)) or (.input | tojson | test($o.input))
       or (.wire_input != null and (.wire_input | tojson | test($o.input)))
       or ((.text // "") | test($o.input)) or ((r::result(0) // "") | test($o.input)))
  and (($o.errors | not) or .status == "error");

def main($o):
  s::transcripts
  | s::memo
  | [_calls | select(s::within($o.since; $o.until) and _matches($o))]
  | if length == 0 then ("transcripts: no tool calls in \($o.what)\(if $o.filters != "" then " with\($o.filters)" else "" end)\n" | stderr | empty)
    else .[] | [s::handle, (.ts | s::ts), .name, r::status, r::size, r::input($o.width), r::result($o.width)] | s::tsv
    end;
