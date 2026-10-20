# CLAUDE.md

This file provides guidance to Claude Code when working with this Doom Emacs configuration.

## Agent Usage

Always use the `elisp-doom-engineer` agent when working in this repository. This agent has specialized knowledge of Emacs Lisp, Doom Emacs configuration, package development, and troubleshooting.

## Doom Commands

- `doom sync` - Rebuild config and install packages (required after editing packages.el)
- `doom update` - Update packages to latest versions
- `doom doctor` - Diagnose configuration issues
  - `doom/reload` or `M-x doom/reload` - Reload configuration in a running Emacs

## Code Style

-   Two-space indentation (Emacs Lisp convention)
- Prefer `setq` over `custom-set-variables`
- Use `after!` macro for configuring packages after they load
- Use `use-package!` for third-party packages added in packages.el
- Use `map!` macro for keybindings
- Follow `my/function-name` naming convention for personal functions
- Organize config under section comments matching config.el's structure
- Put Emacs custom-set variables in `custom.el`, not config.el

## Project Structure

### Load Order
`init.el` (Doom modules) -> `packages.el` (extra packages) -> `config.el` (theme + dispatcher) -> `modules/*.el` (per-feature config) -> `custom.el` (custom-set storage)

`config.el` is a thin dispatcher (~14 lines): it sets the theme and loads each file under `modules/` in order.

### modules/ Layout
1. `keybinds.el` — Leader keys, avy, magit, org
2. `appearance.el` — Theme, fonts, frame
3. `orgmode.el` — LaTeX/PDF export, org tweaks (largest module)
4. `orgroam.el` — Wiki, completions, DB config
5. `editor.el` — Evil, indent, linting, formatting
6. `evil-surround.el` — Vim surround bindings, emacs-everywhere config
7. `projectile.el` — Project switching
8. `workspaces.el` — Workspace/persp management
9. `linear.el` — Linear.app integration
10. `ssh.el` — TRAMP, ssh-config

### Integrated Projects
- **linear-emacs**: `~/dev/linear-emacs/linear.el` (added to `load-path` from `modules/linear.el`; not installed via straight)
- **PR_review_helper**: GitHub PR review automation tool

### Key Directories
- `~/.config/doom/` — Doom Emacs configuration (this repo)
- `~/.config/emacs/` — Doom framework + straight package store
- `~/dev/linear-emacs/` — Linear integration source (cloned manually, hardcoded path)
- `~/orgmode/` — Org files, org-roam DB, emacs-everywhere messages (Nextcloud-synced, no `.git`)

When editing linear-emacs related code, inspect files across all three directories for context.

## Resources

- Doom Emacs: https://github.com/doomemacs/doomemacs/blob/master/README.md
- Org-roam: https://www.orgroam.com
- Orgmode: https://orgmode.org
- Always consult package source files before making configuration changes
