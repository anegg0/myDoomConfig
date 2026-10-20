;;; modules/appearance.el --- Theme, fonts, frame -*- lexical-binding: t; -*-
;;; =========================================================================
;;; APPEARANCE
;;; =========================================================================

;; Font settings
(setq doom-font (font-spec :family "Fira Code" :size 16))

;; Terminal glyph widths: match the Fira Code cell so vterm rows do not overflow.
;; Powerline glyphs from Symbols Nerd Font Mono are wider than the cell; use Hack's.
;; Runs from the hook so it overrides Doom's Nerd Font mapping in `doom-init-fonts-h'.
(add-hook! 'after-setting-font-hook
  (set-fontset-font t '(#xe0b0 . #xe0d4) "Hack Nerd Font Mono"))
;; Braille spinner glyphs fall back to Apple Braille, 1px wider than the cell.
(add-to-list 'face-font-rescale-alist '("Apple Braille" . 0.9))

;; Frame transparency
(add-to-list 'default-frame-alist '(alpha 95 95))

;; Set initial frame size and position
(setq initial-frame-alist
      (append initial-frame-alist
              '((top . 1) (left . 1) (width . 170) (height . 140))))

;; Solaire mode for better contrast
(after! solaire-mode
  (solaire-global-mode +1))

;; Cursor settings
(blink-cursor-mode 1)



