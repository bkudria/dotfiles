# shellcheck shell=bash
# shellcheck disable=SC2016 # jq program text is quoted in single quotes on purpose
# Sourced by transcripts for the commands that read the whole corpus: sessions and search.

need rg

# mtime_bounds: sets FROM and TO (epoch seconds, empty for none) from SINCE/UNTIL; a handle is a usage error here.
mtime_bounds() {
  FROM='' TO=''
  case "$SINCE$UNTIL" in *'"line"'*) usage_error "--since/--until compare modified times here and take a timestamp or an age, not a handle" ;; esac
  [ "$SINCE" = null ] || FROM=$(printf '%s' "$SINCE" | jq -r '.from')
  [ "$UNTIL" = null ] || TO=$(printf '%s' "$UNTIL" | jq -r '.to')
}

# mains: every main transcript under the root inside the mtime bounds, newest first, as "<mtime>TAB<bytes>TAB<path>".
mains() {
  find -H "$ROOT" -mindepth 2 -maxdepth 2 -type f -name '*.jsonl' ! -name 'agent-*' \
    -exec stat -f '%m%t%z%t%N' {} + 2> /dev/null < /dev/null |
    LC_ALL=C sort -t "$(printf '\t')" -k1,1nr -k3,3 |
    awk -F '\t' -v lo="${FROM:-x}" -v hi="${TO:-x}" '(lo == "x" || $1 >= lo + 0) && (hi == "x" || $1 <= hi + 0)'
}

# keep_matching <rg args...>: reads candidate lines on stdin and keeps those whose file rg matches.
keep_matching() {
  local line path matches tmp
  tmp=$(mktemp "${TMPDIR:-/tmp}/transcripts.XXXXXX")
  cat > "$tmp"
  matches=$(cut -f 3- "$tmp" | tr '\n' '\0' | xargs -0 rg --no-config --text --no-messages -l "$@" -- 2> /dev/null | LC_ALL=C sort -u || true)
  while IFS= read -r line; do
    path=${line#*$'\t'}
    path=${path#*$'\t'}
    case $'\n'$matches$'\n' in *$'\n'$path$'\n'*) printf '%s\n' "$line" ;; esac
  done < "$tmp"
  rm -f "$tmp"
}

rg_literal() { printf '%s' "$1" | sed -E 's/[][*.+?^${}()|\\/#-]/\\&/g'; }

# cwd_regex <path>: the rg regex of a cwd equal to the path or under it.
cwd_regex() {
  local p=${1%/}
  [ -n "$p" ] || p=/
  if [ "$p" = / ]; then printf '"cwd":"/'; else printf '"cwd":"%s(?:/|")' "$(rg_literal "$p")"; fi
}

abs_path() {
  local p=$1
  case $p in \~/*) p=$HOME/${p#\~/} ;; esac
  case $p in /*) ;; *) p=$PWD/$p ;; esac
  printf '%s\n' "$p"
}

# skill_patterns <name>: rg patterns matching the lines a load of the skill can leave, one per line.
skill_patterns() {
  local n
  n=$(rg_literal "${1##*:}")
  printf '%s\n' "Launching skill: (?:[^\"\\\\\\s]*:)?${n}[^A-Za-z0-9_.:-]" \
    "\"(?:skill|command)\":\"/?(?:[^\"\\\\]*:)?$n\"" \
    "Skill /(?:\\S*:)?$n was loaded earlier" \
    "Base directory for this skill: [^\"]*/$n/?(?:\\\\|\")" \
    "<command-name>/?(?:[^<\"\\\\]*:)?$n</command-name>"
}

human_size() {
  awk -v b="$1" 'BEGIN { if (b >= 1048576) printf "%.1fM\n", b / 1048576; else if (b >= 1024) printf "%.0fK\n", b / 1024; else printf "%dB\n", b }'
}

iso_time() { date -u -r "$1" '+%Y-%m-%dT%H:%M:%SZ'; }

# selected_lines <path>: the lines of a main transcript that its listing row needs, as "<path>TAB<line>TAB<json>".
selected_lines() {
  {
    rg --no-config --text --no-messages -n -e '"type":"(?:custom-title|ai-title|agent-name|summary)"' -e '"entrypoint":"' -e '"promptSource":"sdk"' -- "$1"
    rg --no-config --text --no-messages -n -m 40 -e '"type":"(?:user|assistant)"' -- "$1"
    rg --no-config --text --no-messages -n -m 1 -e '"cwd":"' -- "$1"
  } 2> /dev/null < /dev/null | LC_ALL=C sort -t : -k1,1n -u | sed "s|^\([0-9]*\):|$1	\1	|"
}

# session_row <mtime> <bytes> <path> <grep>: prints "<stub>TAB<match>TAB<origin>TAB<row>" for a main transcript.
session_row() {
  local mtime=$1 bytes=$2 path=$3 grep=$4 id
  id=${path##*/}
  id=${id%.jsonl}
  selected_lines "$path" | jq -n -R -r -L "$LIB" --arg path "$path" --arg id "$id" --arg grep "$grep" \
    --arg mtime "$(iso_time "$mtime")" --arg size "$(human_size "$bytes")" --argjson width "$([ "$WIDTH" = 0 ] && echo 0 || echo 100)" \
    -f <(cat "$LIB/list.jq"; printf '\n%s\n' 'row($path; $id; $grep; false) | [.stub, .match, .origin, ([$id, $mtime, $size, .origin, .cwd, (.label | s::display($width))] | s::tsv)] | map(tostring) | join("\t")') 2> /dev/null
}

# page_stop <shown> <used> <size>: true when one more row of that size does not fit the limit or the budget.
page_stop() {
  { [ "$LIMIT" -gt 0 ] && [ "$1" -ge "$LIMIT" ]; } || { [ "$MAX_CHARS" -gt 0 ] && [ $(($2 + $3)) -gt "$MAX_CHARS" ] && [ "$1" -gt 0 ]; }
}

stopped_notice() {
  notice "output stopped after $1 session$([ "$1" -eq 1 ] || echo s); older ones were not all examined; continue with --until $(iso_time "$2")"
}

cmd_sessions() {
  [ "${1-}" = -h ] || [ "${1-}" = --help ] && {
    cat << 'HELP'
Usage: transcripts sessions [--cwd PATH] [--grep TEXT] [--skill NAME] [--all] [--since T] [--until T] [--limit N] [--max-chars N] [--full]

Which sessions exist, newest first by modified time: id, modified, size, origin (cli, sdk, or the
entrypoint), first working directory, label (the custom title, else a sentence ai-title, else the
agent name, else a legacy summary, else the first prompt; cut to 100 characters unless --full).
Sessions of origin cli only unless --all; stub sessions (no user or assistant entry) are never listed.
Filters: --cwd PATH keeps sessions that worked in PATH or under it; --grep TEXT (literal, smart case)
matches the id, titles and first prompt; --skill NAME keeps sessions that loaded the skill (a bare
name matches namespaced ones); --since/--until compare modified times (timestamp or age, no handle).
--limit defaults to 20. When output stops short, the notice names the --until that continues it.
Read one session with the other commands and its id as <session>.
HELP
    exit 0
  }
  local cwd='' grep='' skill='' all=false filters='' mtime bytes path row shown=0 used=0 size stop='' nxt='' tmp
  while [ $# -gt 0 ]; do
    take_common "$@"
    if [ "$TAKEN" -gt 0 ]; then shift "$TAKEN"; continue; fi
    case $1 in
      --cwd | --grep | --skill)
        [ $# -ge 2 ] || usage_error "$1 needs a value"
        case $1 in --cwd) cwd=$(abs_path "$2") ;; --grep) grep=$2 ;; --skill) skill=$2 ;; esac
        filters+=" $1 $2"
        shift
        ;;
      --all) all=true; filters+=" --all" ;;
      --) shift; [ $# -eq 0 ] || usage_error "sessions takes no operand" ;;
      -*) usage_error "unknown option $1" ;;
      *) usage_error "sessions takes no operand; pass filters only" ;;
    esac
    shift
  done
  require_root
  mtime_bounds
  [ -n "$LIMIT" ] || LIMIT=20
  tmp=$(mktemp "${TMPDIR:-/tmp}/transcripts.XXXXXX")
  trap 'rm -f "$tmp" "$tmp.2"' EXIT
  mains > "$tmp"
  if [ -n "$cwd" ]; then keep_matching -e "$(cwd_regex "$cwd")" < "$tmp" > "$tmp.2" && mv "$tmp.2" "$tmp"; fi
  if [ -n "$skill" ]; then
    local pats=() p
    while IFS= read -r p; do pats+=(-e "$p"); done < <(skill_patterns "$skill")
    keep_matching "${pats[@]}" < "$tmp" > "$tmp.2" && mv "$tmp.2" "$tmp"
  fi
  while IFS=$'\t' read -r mtime bytes path; do
    [ -n "$path" ] || continue
    if [ -n "$stop" ]; then nxt=$mtime; break; fi
    if [ -n "$skill" ]; then
      # shellcheck disable=SC2034 # run_jq reads JQ_ARGS
      JQ_ARGS=(--arg q "$skill")
      run_jq loads 'first(matching($q)) // empty | "loaded"' "$path" 2> /dev/null | grep -q loaded || continue
    fi
    row=$(session_row "$mtime" "$bytes" "$path" "$grep") || continue
    [ -n "$row" ] || continue
    case $row in true*) continue ;; esac
    row=${row#*$'\t'}
    case $row in false*) continue ;; esac
    row=${row#*$'\t'}
    [ "$all" = true ] || [ "${row%%$'\t'*}" = cli ] || continue
    row=${row#*$'\t'}
    size=$((${#row} + 1))
    if page_stop $shown $used $size; then
      stop=1 nxt=$mtime
      break
    fi
    printf '%s\n' "$row"
    shown=$((shown + 1)) used=$((used + size))
  done < "$tmp"
  if [ -n "$stop" ]; then
    stopped_notice $shown "$nxt"
  elif [ $shown -eq 0 ]; then
    notice "no sessions under $ROOT${filters:+ with$filters}${BOUNDS:+$BOUNDS}"
  fi
  exit 0
}

cmd_search() {
  [ "${1-}" = -h ] || [ "${1-}" = --help ] && {
    cat << 'HELP'
Usage: transcripts search <text> [<session>] [--regex] [--kinds K,K] [--cwd PATH] [--since T] [--until T] [--limit N] [--max-chars N] [--full]

Where text appears. <text> is literal and smart-case (no uppercase letter: any case); --regex makes
it a regex. Only content is searched: prompts, assistant text, tool inputs and results, agents'
delegation prompts and results, plans, referenced files, hook output and recaps; never request
copies, skill listings, titles or other bookkeeping. --kinds replaces that set with a list of:
prompt assistant tool-input tool-result from-parent agent-result plan file hook recap thinking
injected summary notification peer, or all.
When entries the search did not read hold the text (a kind left out, or state, a listing,
instructions or a request copy, which no kind covers), a stderr line names them by kind or entry
type; `entries <session> --grep` lists them and `entry` shows them.
Within one session: one record per hit: handle, kind, time, the matching line (cut to 200
characters around the match unless --full).
Across sessions (no <session>): one row per main transcript with hits, newest first: id, modified,
hits, label; --cwd and --since/--until (modified times) narrow the sessions; --limit defaults to 20.
Read a session's agents by their ids to search them.
HELP
    exit 0
  }
  local regex=false kinds='' cwd='' filters='' operands=()
  while [ $# -gt 0 ]; do
    take_common "$@"
    if [ "$TAKEN" -gt 0 ]; then shift "$TAKEN"; continue; fi
    case $1 in
      --regex) regex=true; filters+=" --regex" ;;
      --kinds | --cwd)
        [ $# -ge 2 ] || usage_error "$1 needs a value"
        if [ "$1" = --kinds ]; then kinds=$2; else cwd=$(abs_path "$2"); fi
        filters+=" $1 $2"
        shift
        ;;
      --) shift; operands+=("$@"); break ;;
      -*) usage_error "unknown option $1" ;;
      *) operands+=("$1") ;;
    esac
    shift
  done
  [ ${#operands[@]} -ge 1 ] && [ ${#operands[@]} -le 2 ] || usage_error "pass <text> and at most one <session>"
  local text=${operands[0]} kinds_json w=200 o
  [ -n "$text" ] || usage_error "<text> is empty"
  if [ -z "$kinds" ]; then kinds_json='null'
  elif [ "$kinds" = all ]; then kinds_json='"all"'
  else kinds_json=$(printf '%s' "$kinds" | jq -R -c 'split(",") | map(select(length > 0))'); fi
  [ "$WIDTH" = 0 ] && w=0
  o=$(jq -n -c -L "$LIB" --arg text "$text" --argjson regex "$regex" --argjson kinds "$kinds_json" --argjson since "$SINCE" --argjson until "$UNTIL" --argjson width "$w" \
    'import "sessions" as s;
     {text: $text, re: (if $regex then $text else ($text | s::literal_regex) end),
      flags: (if ($text | s::smart_insensitive($regex)) then "i" else "" end),
      kinds: (if $kinds == null then s::default_kinds elif $kinds == "all" then s::content_kinds else $kinds end),
      since: $since, until: $until, width: $width}') || usage_error "invalid --kinds"
  if [ ${#operands[@]} -eq 2 ]; then
    resolve "${operands[1]}"
    JQ_ARGS=(--argjson o "$(printf '%s' "$o" | jq -c --arg what "$FILE" --arg filters "$filters$BOUNDS" '. + {what: $what, filters: $filters}')")
    run_jq search 'records($o)' "$FILE" | budget handles record
    jq_status "${PIPESTATUS[0]}"
    return
  fi
  require_root
  mtime_bounds
  [ -n "$LIMIT" ] || LIMIT=20
  # Across sessions the bounds select sessions by modified time, not records by their timestamps.
  o=$(printf '%s' "$o" | jq -c '.since = null | .until = null')
  local tmp total mtime bytes path hits row shown=0 used=0 size stop='' nxt='' rgcase=-i unread=() id held=''
  tmp=$(mktemp "${TMPDIR:-/tmp}/transcripts.XXXXXX")
  trap 'rm -f "$tmp" "$tmp.2"' EXIT
  mains > "$tmp"
  total=$(wc -l < "$tmp" | tr -d ' ')
  case $text in *[A-Z]*) rgcase=-s ;; esac
  if [ "$regex" = true ]; then keep_matching $rgcase -e "$text" < "$tmp" > "$tmp.2"; else keep_matching $rgcase -F -e "$text" < "$tmp" > "$tmp.2"; fi
  mv "$tmp.2" "$tmp"
  if [ -n "$cwd" ]; then keep_matching -e "$(cwd_regex "$cwd")" < "$tmp" > "$tmp.2" && mv "$tmp.2" "$tmp"; fi
  while IFS=$'\t' read -r mtime bytes path; do
    [ -n "$path" ] || continue
    if [ -n "$stop" ]; then nxt=$mtime; break; fi
    # shellcheck disable=SC2034 # run_jq reads JQ_ARGS
    JQ_ARGS=(--argjson o "$o")
    hits=$(run_jq search 'count($o)' "$path" 2> /dev/null) || continue
    if [ "${hits:-0}" -eq 0 ]; then
      id=${path##*/}
      unread+=("${id:0:8}")
      continue
    fi
    row=$(session_row "$mtime" "$bytes" "$path" "") || continue
    row=${row#*$'\t'}
    row=${row#*$'\t'}
    row=${row#*$'\t'}
    row=$(printf '%s' "$row" | awk -F '\t' -v hits="$hits" 'BEGIN { OFS = "\t" } { print $1, $2, hits, $6 }')
    size=$((${#row} + 1))
    if page_stop $shown $used $size; then
      stop=1 nxt=$mtime
      break
    fi
    printf '%s\n' "$row"
    shown=$((shown + 1)) used=$((used + size))
  done < "$tmp"
  if [ -n "$stop" ]; then
    stopped_notice $shown "$nxt"
  elif [ $shown -eq 0 ]; then
    if [ ${#unread[@]} -gt 0 ]; then
      held=$(printf '%s, ' "${unread[@]:0:5}")
      held="; only records search does not read hold it, in ${held%, }"
      [ ${#unread[@]} -gt 5 ] && held+=" and $((${#unread[@]} - 5)) more"
      held+=" (search <text> <session> names them)"
    fi
    notice "no matches for $text in $total sessions${filters:+ with$filters}${BOUNDS:+$BOUNDS}$held"
  fi
  exit 0
}
