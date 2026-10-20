---
name: doom-add-package
description: "Add a new package to Doom Emacs. Usage: /doom-add-package <package-name>"
---

Add a package to this Doom Emacs configuration:

1. **Check if Doom already provides it** — search init.el modules and Doom's built-in module list before adding manually
2. **Look up the package** — check MELPA, GitHub, or source to understand its purpose, dependencies, and configuration options
3. **Add to packages.el** — use `(package! <name>)`, or `(package! <name> :recipe (:host github :repo "user/repo"))` for non-MELPA sources
4. **Add configuration to config.el** — use `use-package!` or `after!` in the appropriate section (see section map in the elisp-doom-engineer agent)
5. **Add keybindings if relevant** — use `map!` macro, placed in the KEYBINDS section
6. **Remind**: user must run `doom sync` before the package is available

Always verify the package name is correct and the recipe works. If the package conflicts with an existing Doom module, explain the conflict and recommend the best approach.
