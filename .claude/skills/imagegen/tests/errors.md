---
prepend: [setup.md]
---

# Errors and help

## Help

```scrut
$ "$IG" --help | head -n 1
Usage: imagegen [options] PROMPT
```

## Bad arguments exit 2 before Codex runs

```scrut {output_stream: stderr}
$ rm -f "$IG_TMP/codex.args"; "$IG"
imagegen: missing PROMPT (see --help)
[2]
```

```scrut {output_stream: stderr}
$ "$IG" --bogus "x"
imagegen: unknown option: --bogus (see --help)
[2]
```

```scrut {output_stream: stderr}
$ "$IG" -i nowhere.png "x"
imagegen: no such image: nowhere.png
[2]
```

```scrut
$ [ -e "$IG_TMP/codex.args" ] && echo "codex ran" || echo "codex did not run"
codex did not run
```

## Codex makes no image

The run fails and passes on what Codex said, which usually explains why (a refusal, an exhausted plan limit).

```scrut {output_stream: stderr}
$ STUB_IMAGES=0 STUB_MESSAGE="Image limit reached." "$IG" "a dragon"
imagegen: Codex made no image. Its last message:
Image limit reached.
[1]
```

## Codex fails

```scrut {output_stream: stderr}
$ STUB_IMAGES=0 STUB_EXIT=1 STUB_MESSAGE="Not logged in." "$IG" "a dragon"
imagegen: codex exited 1. Its last message:
Not logged in.
[1]
```
