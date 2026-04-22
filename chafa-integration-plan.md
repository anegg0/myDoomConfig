# Chafa Integration Plan for Doom Emacs

## Goal

Display images inline in terminal (TTY) Emacs sessions over mosh, rendered as ANSI
color blocks via `chafa`. Purpose is *identification only* (recognize which image
is which), not graphical fidelity.

Must not affect GUI Emacs — normal `image-mode` should still run there.

## Context

- Host: Pop!_OS, Emacs 30.1, Doom Emacs (config at `~/.config/doom/`)
- Access pattern: Mac → Tailscale → mosh → terminal Emacs
- Blocker: mosh strips the Kitty/Sixel/iTerm2 inline-image escape sequences, so
  only text-based renderers work in this session type
- Config is a git repo; changes should land in `config.el` (and `packages.el`
  only if a third-party package is adopted — first pass is pure elisp, no
  package needed)

## Prerequisite (system)

```bash
sudo apt install chafa
```

Verify: `chafa --version` should report 1.12+ for best symbol sets.

## Implementation (in `~/.config/doom/config.el`)

Append a new section `;;; Chafa image preview (TTY only)` with the following
behavior:

1. Define a user-facing custom group `gy/chafa` for tunable options:
   - `gy/chafa-executable` (default: `"chafa"`)
   - `gy/chafa-extra-args` (default: `'("--format=symbols" "--colors=256"
     "--symbols=block")`) — 256 colors keeps it mosh-safe; block symbols are
     low-res but reliable
   - `gy/chafa-enable` (default: `t`) — master toggle
2. Define `gy/chafa--render (file)` that shells out to chafa with a size
   argument derived from the selected window (`window-width` / `window-height`
   minus a small margin) and inserts output into the current buffer.
3. Define `gy/chafa-image-mode-hook` that:
   - Runs only when `(not (display-graphic-p))` **and** `gy/chafa-enable` is
     non-nil **and** `gy/chafa-executable` is on PATH
   - Captures the file via `buffer-file-name`, erases the buffer, renders via
     `gy/chafa--render`, sets `buffer-read-only` to `t`, and moves point to
     `point-min`
   - Sets a buffer-local `revert-buffer-function` that re-runs the render (so
     `g` / `:e` re-fits after a window resize)
4. `(add-hook 'image-mode-hook #'gy/chafa-image-mode-hook)` — do *not* replace
   image-mode, just augment it. The hook is a no-op in GUI frames, so the same
   config works for both.
5. Add an interactive command `gy/chafa-preview-file` bound under Doom's
   leader (suggest `SPC o i` — "open image") that prompts for a file and shows
   it in a dedicated `*chafa*` buffer without visiting the file. Useful for
   one-off peeks from dired.

## Edge cases to handle

- **chafa missing**: hook no-ops, `message` a one-line hint telling the user to
  `apt install chafa`. Do not error.
- **Very large images**: pass `--size=WxH` matching the current window so chafa
  downscales. No need to cap file size — chafa handles it.
- **Animated GIFs**: chafa supports them but terminal animation is janky over
  mosh; render only the first frame. Use `[0]` magick-style suffix? No —
  simpler: pass nothing, accept default (first frame) behavior. Document.
- **Non-image files opened in image-mode**: shouldn't happen (image-mode guards
  on type), so no extra check needed.
- **SVG**: chafa 1.12+ handles SVG via rsvg; on older chafa it fails. Catch
  non-zero exit from `call-process`, fall back to showing "chafa failed to
  render FILE (exit N)" in the buffer.

## Testing checklist

Run these after `doom sync` (no sync needed if only `config.el` changed, but a
sync is harmless):

1. `doom run` in a mosh terminal session
2. `M-x find-file` on a `.png` → verify ANSI render fills the window
3. Resize the window (`C-x 3`, `C-x }`), press `g` → verify re-render fits
4. Start GUI Emacs (`emacs` on pop-os console or via RDP) → verify same `.png`
   opens with normal `image-mode` (no chafa interference)
5. `find-file` a non-existent executable scenario: `PATH= emacs -nw` then open
   an image → verify graceful no-op + message, not a stacktrace
6. `M-x gy/chafa-preview-file` → verify it works from dired without changing
   the dired buffer

## Commit plan

Single commit on the config repo:

```
Add chafa-based image preview for TTY Emacs (mosh)
```

Body: one short paragraph explaining the mosh constraint and that it's
TTY-only. No CI involved in this repo.

## Out of scope (explicit)

- No dired thumbnail grid (chafa can do it, but adds scope)
- No Kitty/Sixel protocol support — mosh blocks it; document and move on
- No package from MELPA — ~40 lines of elisp, not worth a dependency
- No changes to `packages.el` or `init.el`
