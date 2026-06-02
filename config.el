;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

(setq doom-theme 'leuven-dark)
(setq display-line-numbers-type t)

(load! "modules/keybinds")
(load! "modules/appearance")
(load! "modules/orgmode")
(load! "modules/orgroam")
(load! "modules/editor")
(load! "modules/evil-surround")
(load! "modules/projectile")
(load! "modules/workspaces")
(load! "modules/linear")
(load! "modules/ssh")
