#!/bin/bash
# help.sh - Print the calling script's header comment for --help or -h
#
# Usage: source "$SCRIPT_DIR/help.sh"
#
# Looks at the first argument only, so a script can still offer an option
# whose text is "--help" after its other arguments.

if [[ "${1:-}" == "--help" || "${1:-}" == "-h" ]]; then
    awk 'NR == 1 { next } !/^#/ { exit } { sub(/^# ?/, ""); print }' "$0"
    exit 0
fi
