# Shared teardown

Appended to every test document: kills the document's private server, then removes the pointer files that appeared during the document whose runner process is gone, so a failed case cannot mislead the next run. A pointer whose runner still lives belongs to someone else's interaction and is left alone.

```scrut
$ tmx kill-server 2>/dev/null
> for p in $(list_pointers | comm -13 "$IT_TMP/setup.pointers" -); do
>   dir=$(cat "$p" 2>/dev/null); [ -n "$dir" ] || continue
>   pgrep -qf "$dir/runner.sh" || rm -rf "$dir" "$p"
> done; true
```
