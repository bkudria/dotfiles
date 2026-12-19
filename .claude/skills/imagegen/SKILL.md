---
name: imagegen
description: 'Generate or edit raster images (PNG) with OpenAI''s gpt-image-2 through the Codex CLI, billed to the user''s ChatGPT plan, with no API key. Use whenever a task needs a picture that does not exist yet: an illustration, hero or banner image, icon or logo draft, placeholder or mockup art, a photo-style scene, a texture or background, or an edit, restyle or variation of an existing image file, SVGs and logos included. Use it whenever the wanted look is rendered rather than geometric (photographic, painterly, watercolor, 3D, clay, glossy, studio lighting), which code and ImageMagick filters only imitate. Use it even when the user doesn''t say "generate", e.g. "this page needs a header image", "make a 3D clay version of logo.svg", "ask ChatGPT to draw it". Not for diagrams (drawio), data charts (dataviz), or flat geometric graphics better drawn as SVG or code.'
---

# imagegen

Raster images from gpt-image-2, made by the image tool built into OpenAI's Codex CLI and billed to the ChatGPT plan Codex is signed in with.

## When to Use

- A task needs a new image file: illustration, banner, icon draft, mockup art, photo-style scene, texture.
- An existing image, vector or raster, needs editing, restyling into a rendered look, recoloring, or a variation.
- The user asks for ChatGPT, DALL-E or gpt-image output.

Diagrams belong to drawio, charts to dataviz. Icons and logos that must stay crisp at every size are better drawn as SVG; generate a raster draft only when one is wanted.

## The tool

Every image comes from `${CLAUDE_SKILL_DIR}/scripts/imagegen`. Its `--help` follows.

```!
${CLAUDE_SKILL_DIR}/scripts/imagegen --help
```

## Method

1. **Write the prompt in full.** gpt-image-2 follows detailed prompts well. State the subject, style or medium, composition and framing, palette, lighting, any text to render (quoted exactly), and the background (e.g. transparent or plain). Pass `--size` when the image fills a known slot, such as a 1536x1024 hero.
2. **Choose where it lands.** Pass `--out` with a path inside the project where the image will be used, such as its images or assets folder, rather than relying on the timestamped default.
3. **Run it with room to finish.** A run takes roughly 20-60 seconds, occasionally a few minutes, so give the Bash call a 600000 ms timeout or run it in the background. Each image uses 3-5x the plan allowance of a text turn, so make one per request unless asked for options.
4. **Look at the result.** Read the saved file to view it, and check it against the request (subject, text spelled right, size, background). For a fix, run again with the image as `-i` and a prompt naming only the change.
5. **Report** the path, and show or describe the image.

## When it fails

The script exits 1 and passes on Codex's last message.

- **Not logged in:** ask the user to run `! codex login` and pick "Sign in with ChatGPT". The login lives in the macOS Keychain; never read Codex's credential store or `~/.codex/auth.json`.
- **Plan limit reached or image refused:** tell the user what Codex said. Do not switch to an API key, another image service, or a paid fallback without asking: the user chose plan billing deliberately.
- **No image, no clear reason:** check `codex login status` and that `codex features list` shows `image_generation` as true, then report.
