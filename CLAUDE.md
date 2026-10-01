# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Overview

Personal Doom Emacs config (`$DOOMDIR`) for technical writing, on Pop!_OS with Emacs 30.1. It is used
both in GUI and in a terminal from a Mac over Tailscale + mosh, so changes must work in TTY frames.
The Doom framework itself (`$EMACSDIR`) is an unmodified upstream checkout at `~/.config/emacs` —
never edit it; all customization belongs here.

Branch `linux` is this machine's config. `main` is an unrelated history (no common ancestor) — do
not merge or rebase between them.

## Commands

`emacs` in the shell is aliased to `emacsclient -c -a ""`; use `command emacs` for batch runs.

```sh
doom sync       # required after editing init.el or packages.el
doom doctor     # diagnose module/package problems
doom upgrade    # update Doom framework + packages

# Syntax check (no test suite exists) — run after every edit
for f in init.el config.el packages.el; do
  command emacs -Q --batch --eval "(with-temp-buffer (insert-file-contents \"$f\") \
    (emacs-lisp-mode) (check-parens) (message \"$f ok\"))"
done
```

Changes to `config.el` alone need no sync; reload with `M-x doom/reload` or restart Emacs.

## Architecture

- `init.el` — Doom module list. Notable flags: `org +roam +hugo +dragndrop`, `corfu +orderless`,
  `vertico +icons`, `evil +everywhere`, `tree-sitter`. The `tty` module is commented out.
- `packages.el` — extra packages. Non-MELPA recipes from GitHub: copilot, aider, claudemacs,
  accent, lsp-tailwindcss.
- `config.el` — everything else, one file, no `load!`/local modules. Sections are delimited by
  `;;; ====` banners: KEYBINDS, APPEARANCE, ORGMODE, (ORGROAM — banner commented out but code
  live), EDITOR, WORKSPACES & PROJECTILE, PROJECTILE (Linear code lives at its end with no banner
  of its own), CLAUDEMACS, SSH, CHAFA IMAGE PREVIEW. Add new code to the matching section or a new
  banner at the end.
- `chafa-integration-plan.md` — design doc and manual testing checklist for the chafa feature.

### Cross-cutting behavior

- **TTY vs GUI:** the only branch point is `gy/chafa-image-file-dispatch`, which routes image files
  to chafa ANSI rendering when `(display-graphic-p)` is nil and to `image-mode` otherwise.
- **Copilot** is disabled when Emacs runs as a daemon.
- **Linear** loads optionally via `(require 'linear-emacs nil t)` from `~/dev/linear-emacs/`; the
  API key comes from auth-source (host `api.linear.app`, user `apikey`). Issues sync to
  `~/Nextcloud/orgmode/gtd/linear.org`.
- **TODO states** (`org-todo-keywords`): active TODO, IN-PROGRESS, IN-REVIEW, BACKLOG, BLOCKED;
  done DONE, CANCELED, DUPLICATE, NEXT, HOLD, WAITING-ON. The Linear sync hook regex-matches these names — keep them in sync.

### External dependencies (hardcoded paths)

- `~/Nextcloud/orgmode` — `org-directory`, `org-roam-directory`, emacs-everywhere messages
- `~/dev/linear-emacs`, `~/dev/gr0wing-hugo`, `~/dev/OCL/arbitrum-docs`
- Binaries: `chafa`, `claude` CLI, `aider`, `curl` (copilot-chat), Fira Code font
- Workspaces persist to `~/.config/emacs/.local/etc/workspaces/`

## Conventions

- `after!` for package config, `use-package!` for new packages, `map! :leader` for keybindings.
- Custom functions use the `my/` prefix (`jethro/` for org-roam capture helpers, `gy/` for the
  chafa feature). Keep the prefix consistent within a feature.
- Keybindings: grep `map! :leader` in `config.el` rather than relying on a list here.
