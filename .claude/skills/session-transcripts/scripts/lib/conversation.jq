import "sessions" as s;
import "render" as r;

def _first_line: tostring | split("\n") | map(select(test("\\S"))) | first // "";

def _record($l; $o; $ts; $role; $text): {l: $l, o: $o, ts: $ts, role: $role, text: $text};

def _notification_marker:
  ([.text | capture("^<(?<k>[a-z]+)-notification>").k][0] // "task") as $kind
  | "[\($kind) notification: \(.summary // .status // (.text | _first_line) | s::trunc(120))]";

def _marker($bodies; $triggers):
  .text as $x
  | if .class == "injected" then
      $bodies["\(.l)"] as $b | $triggers["\(.l)"] as $g
      | if $b and $b.event == "re-invoked" then "[skill re-invoked: \($b.name)]"
        elif $b and $b.how == "bundled" then "[skill body: \($b.name) (bundled)]"
        elif $b then "[skill body: \($b.name)]"
        elif $g then "[harness command: \($g.name)]"
        else "[injected \($x | length) chars: \($x | _first_line | s::trunc(60))]" end
    elif .class == "summary" then "[compaction summary \($x | length) chars]"
    else $x end;

# One assistant line per API message that has text, at its first text block; thinking lines when asked.
def _messages($o; $time):
  select(.synthetic | not)
  | [.blocks[] | select(.block.type == "text" and ((.block.text // "") | length) > 0)] as $texts
  | (if $o.thinking then
       .blocks[] | select(.block.type == "thinking" and ((.block.thinking // "") | length) > 0)
       | _record(.l; 0; $time["\(.l)"]; "thinking"; .block.thinking)
     else empty end),
    (if ($texts | length) > 0 then
       ($texts[0].l) as $l
       | _record($l; 1; $time["\($l)"]; "assistant"; ($texts | map(.block.text) | join("\n")))
     else empty end);

def _records($o):
  s::memo
  | (reduce s::entries[] as $r ({}; .["\($r.l)"] = $r.t)) as $time
  | [s::skill_events] as $skills
  | ($skills | map(select(.body_l != null)) | INDEX(.body_l)) as $bodies
  | ($skills | map(select(.event == "load" and .body_l != null and .body_l != .l)) | INDEX(.l)) as $triggers
  | [ (s::human_inputs | _record(.l; 0; .ts; .kind; .text)),
      (s::interrupts | _record(.l; 0; .ts; "interrupt"; .text)),
      (s::outputs | _record(.l; 0; .ts; "output"; .text)),
      (s::user_entries | select(.class | IN("injected", "summary", "peer", "from-parent"))
        | _record(.l; 0; .t; .class; _marker($bodies; $triggers))),
      (s::notifications | _record(.l; 0; .ts; "notification"; _notification_marker)),
      (s::messages | _messages($o; $time)),
      (s::tool_calls | _record(.l; 2; .ts; "tool"; r::call($o.width))) ]
  | map(select(s::within($o.since; $o.until)))
  | sort_by([.l, .o]);

def _row($o):
  (if .role == "assistant" then $o.assistant_width else $o.width end) as $w
  | [s::handle, (.ts | s::ts), .role, (.text | s::trunc($w))] | s::tsv;

def main($o):
  s::transcripts
  | _records($o)
  | if length == 0 then ("transcripts: no conversation records in \($o.what)\(if $o.filters != "" then " with\($o.filters)" else "" end)\n" | stderr | empty)
    else .[] | _row($o) end;
