;;; modules/evil-surround.el --- Bracket pair customization -*- lexical-binding: t; -*-
;;; ---------------------------------------------------------------------------
;;; Evil-surround customization
;;; ---------------------------------------------------------------------------
;; Remove automatic spacing when surrounding text with opening brackets.
;; Default behavior: { adds "{ text }", } adds "{text}"
;; Modified behavior: BOTH { and } add "{text}" (no spaces)
(after! evil-surround
  ;; Override opening bracket pairs to not add spaces
  (setf (alist-get ?\( evil-surround-pairs-alist) '("(" . ")"))
  (setf (alist-get ?\[ evil-surround-pairs-alist) '("[" . "]"))
  (setf (alist-get ?\{ evil-surround-pairs-alist) '("{" . "}")))

;; Utility functions for copy/paste with registers
(defun xah-copy-to-register-1 ()
  "Copy current line or selection to register 1.

See also:
`xah-copy-to-register-1'
`xah-append-to-register-1'
`xah-paste-from-register-1'
`xah-clear-register-1'

URL `http://xahlee.info/emacs/emacs/elisp_copy-paste_register_1.html'
Version: 2012-07-17 2022-10-03 2023-04-07"
  (interactive)
  (let (xp1 xp2)
    (if (region-active-p)
        (setq xp1 (region-beginning) xp2 (region-end))
      (setq xp1 (line-beginning-position) xp2 (line-end-position)))
    (copy-to-register ?1 xp1 xp2)
    (message "Copied to register 1: [%s]." (buffer-substring-no-properties xp1 xp2))))

(defun xah-paste-from-register-1 ()
  "Paste text from register 1.

See also:
`xah-copy-to-register-1'
`xah-append-to-register-1'
`xah-paste-from-register-1'
`xah-clear-register-1'

URL `http://xahlee.info/emacs/emacs/elisp_copy-paste_register_1.html'
Version: 2015-12-08 2023-04-07"
  (interactive)
  (when (region-active-p)
    (delete-region (region-beginning) (region-end)))
  (insert-register ?1 t))

;; Prevent file-templates from inserting "# Document Title" in emacs-everywhere buffers.
;; The advice runs BEFORE +file-templates-check-h (on doom-switch-buffer-hook),
;; which fires when the file is opened — before emacs-everywhere-init-hooks.
(defadvice! my/inhibit-file-templates-in-emacs-everywhere-a ()
  :before #'+file-templates-check-h
  (when (and buffer-file-name
             (string-match-p "emacs-everywhere" buffer-file-name))
    (setq-local +file-templates-inhibit t)))

;; Emacs Everywhere Configuration
(after! emacs-everywhere
  (setq emacs-everywhere-major-mode-function 'markdown-mode)

  ;; Open the popup frame in macOS "Fill" mode — maximized within the visible
  ;; screen area, but not true fullscreen (menu bar and dock stay visible).
  (setf (alist-get 'fullscreen emacs-everywhere-frame-parameters) 'maximized)

  ;; Drop the cursor-anchored positioning step from the init hook; it calls
  ;; `set-frame-position' relative to the mouse and prevents `maximized' from
  ;; settling correctly on macOS.
  (remove-hook 'emacs-everywhere-init-hooks #'emacs-everywhere-set-frame-position)

  (setq emacs-everywhere-file-dir
        (expand-file-name "~/Documents/emacs-everywhere/"))

  ;; Recompute file-patterns using the new directory; the defcustom bakes
  ;; patterns at load time with the old temporary-file-directory default.
  (setq emacs-everywhere-file-patterns
        (let ((default-directory emacs-everywhere-file-dir))
          (list (concat "^" (regexp-quote (file-truename "emacs-everywhere-"))))))

  (defun my/emacs-everywhere-markdown-filename (app-info)
    "Generate a markdown filename for emacs-everywhere."
    (concat "emacs-everywhere-"
            (format-time-string "%Y%m%d-%H%M%S-" (current-time))
            (emacs-everywhere-app-class app-info)
            ".md"))

  (setq emacs-everywhere-filename-function #'my/emacs-everywhere-markdown-filename)

  (add-hook 'emacs-everywhere-init-hooks
            (lambda ()
              ;; Re-assert macOS "Fill" mode here: emacs-everywhere calls
              ;; `set-frame-position' after `make-frame', which on the NS port
              ;; un-maximizes the frame set via `emacs-everywhere-frame-parameters'.
              (set-frame-parameter nil 'fullscreen 'maximized)
              (visual-line-mode)
              (display-line-numbers-mode -1)
              (centered-cursor-mode))))



;; Markdown/MDX file configuration
(after! markdown-mode
  ;; Ensure that `mdx` files are open in `gfm-mode` in doom emacs
  (add-to-list 'auto-mode-alist '("\\.mdx\\'" . gfm-mode))

  ;; Add a hook to force gfm-mode for mdx files if needed
  (add-hook 'find-file-hook
            (lambda ()
              (when (and buffer-file-name
                         (string-match-p "\\.mdx\\'" buffer-file-name)
                         (not (eq major-mode 'gfm-mode)))
                (gfm-mode))))

  ;; Disable company-mode for markdown files
  (add-hook 'markdown-mode-hook (lambda () (company-mode -1)))
  (add-hook 'gfm-mode-hook (lambda () (company-mode -1))))



