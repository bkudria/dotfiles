import "sessions" as s;

#: The skill loads of the transcript that match $q (a bare or namespaced skill name).
def matching($q): s::transcripts | s::memo | s::skill_loads | select(.name | s::skill_match($q));
