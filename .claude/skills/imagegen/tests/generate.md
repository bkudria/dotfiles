---
prepend: [setup.md]
---

# Generating and editing images

## Runs Codex's image tool headless, sandboxed and on the plan

Codex runs without its shared background server, in a read-only sandbox, from a throwaway folder rather than the caller's directory, so it can neither change the project nor pick up its instructions.

```scrut
$ mkdir -p "$IG_TMP/project" && cd "$IG_TMP/project" && "$IG" "a red fox in snow" > /dev/null && codex_args | head -n 2
--no-daemon
exec
```

```scrut
$ codex_opt --sandbox
read-only
```

```scrut
$ codex_args | grep -c -- '^--skip-git-repo-check$'
1
```

```scrut
$ [ "$(cat "$IG_TMP/codex.pwd")" != "$(pwd -P)" ] && [ ! -e "$(codex_opt --cd)" ] && echo "ran elsewhere, folder removed"
ran elsewhere, folder removed
```

The throwaway folder is made under `TMPDIR`, which sandboxes leave writable; macOS `mktemp -d` would otherwise ignore it and use the system temp folder.

```scrut
$ case "$(cat "$IG_TMP/codex.pwd")" in "$(cd "$TMPDIR" && pwd -P)"/*) echo "under TMPDIR" ;; *) echo "elsewhere: $(cat "$IG_TMP/codex.pwd")" ;; esac
under TMPDIR
```

The agent turn around the image call only has to call the tool, so it runs at low reasoning effort whatever the user's config sets, sparing the plan's allowance.

```scrut
$ codex_opt -c
model_reasoning_effort=low
```

The key would switch billing from the ChatGPT plan to the API.

```scrut
$ cat "$IG_TMP/codex.key"
unset
```

The prompt reaches Codex on stdin, opening with the trigger for its built-in image tool.

```scrut
$ codex_args | tail -n 1 && codex_prompt | head -n 1
-
$imagegen a red fox in snow
```

## Saves the new image and prints its path

Without `--out`, the image lands in the current directory under a timestamped name.

```scrut
$ "$IG" "a lighthouse" | sed "s|^$PWD/||"
imagegen-\d{8}-\d{6}\.png (regex)
```

```scrut
$ cat "$("$IG" "a lighthouse")"
PNG 1
```

`--out` names the file, creating its folder.

```scrut
$ "$IG" --out art/hero.png "a hero banner" | sed "s|^$PWD/||" && cat art/hero.png
art/hero.png
PNG 1
```

## Takes only images this run created

Images from earlier runs stay in Codex's folder; each run copies only its own.

```scrut
$ "$IG" -o only-new.png "a cat" && ls only-new*
*/only-new.png (glob)
only-new.png
```

When Codex makes several, they get numbered names after the first.

```scrut
$ STUB_IMAGES=3 "$IG" -o set.png "three icons" | sed "s|^$PWD/||"
set.png
set-2.png
set-3.png
```

## Edits from reference images

Reference images reach Codex as absolute paths, and the prompt says to work from them.

```scrut
$ printf 'IMG' > photo.png && "$IG" -i photo.png "make it watercolor" > /dev/null && codex_opt -i
/*/photo.png (glob)
```

```scrut
$ codex_prompt | grep -c 'attached'
1
```

Several references can be given.

```scrut
$ printf 'IMG' > style.png && "$IG" -i photo.png -i style.png "photo in this style" > /dev/null && codex_args | grep -c '^-i$'
2
```

## Asks for a size

```scrut
$ "$IG" --size 1536x1024 "a wide landscape" > /dev/null && codex_prompt | grep -o '1536x1024'
1536x1024
```

```scrut
$ "$IG" --size portrait "a tall poster" > /dev/null && codex_prompt | grep -o 'portrait'
portrait
```

## Works before Codex has stored any image

On a fresh install Codex's image folder does not exist until the first image.

```scrut
$ rm -rf "$CODEX_HOME/generated_images" && "$IG" -o first.png "a first image" | sed "s|^$PWD/||"
first.png
```
