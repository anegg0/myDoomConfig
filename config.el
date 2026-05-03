;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

(setq doom-theme 'leuven-dark)
(setq display-line-numbers-type t)

(after! persp-mode
  (setq persp-auto-resume-time 3))


(load! "modules/keybinds")
(load! "modules/appearance")
(load! "modules/orgmode")
(load! "modules/orgroam")
(load! "modules/editor")
(load! "modules/evil-surround")
(load! "modules/projectile")
(load! "modules/linear")
(load! "modules/ssh")
