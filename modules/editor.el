;;; modules/editor.el --- Evil, format-on-save, copilot, accent menu, warning suppression -*- lexical-binding: t; -*-
;;; =========================================================================
;;; EDITOR
;;; =========================================================================

(auto-save-visited-mode +1)

;; Disable in-buffer text completion globally
(after! corfu
  (global-corfu-mode -1)
  ;; Ensure corfu is disabled by default in all buffers
  (setq global-corfu-modes nil))

(after! company
  (global-company-mode -1))

;; French accent menu for repeated key presses
;; Thanks to Alvaro Ramirez's solution for accentuated characters on Emacs/MacOS: https://xenodium.com/an-accentuated-emacs-experiment/
(use-package accent
  :ensure t
  :init
  :config
  ;; French accent configuration
  (setq accent-diacritics '((a (à â))
                            (e (é è ê ë))
                            (i (î ï))
                            (o (ô))
                            (u (ù û ü))
                            (c (ç))
                            (A (À Â))
                            (E (É È Ê Ë))
                            (I (Î Ï))
                            (O (Ô))
                            (U (Ù Û Ü))
                            (C (Ç))))
  (defvar accent-menu-monitor--last-edit-time nil)
  
  (defun accent-menu-reset-timer ()
    "Reset the accent menu timer when exiting insert/replace state."
    (setq accent-menu-monitor--last-edit-time nil))

  (define-minor-mode accent-menu-mode
    "Toggle `accent-menu' if repeated keys are detected."
    :lighter " accent-menu mode"
    (if accent-menu-mode
        (progn
          (remove-hook 'after-change-functions #'accent-menu-monitor--text-change t)
          (add-hook 'after-change-functions #'accent-menu-monitor--text-change 0 t)
          ;; Add evil-mode specific hooks if evil is available
          (when (bound-and-true-p evil-mode)
            (add-hook 'evil-insert-state-exit-hook #'accent-menu-reset-timer nil t)
            (add-hook 'evil-replace-state-exit-hook #'accent-menu-reset-timer nil t)))
      (remove-hook 'after-change-functions #'accent-menu-monitor--text-change t)
      (when (bound-and-true-p evil-mode)
        (remove-hook 'evil-insert-state-exit-hook #'accent-menu-reset-timer t)
        (remove-hook 'evil-replace-state-exit-hook #'accent-menu-reset-timer t))))

  (defun accent-menu-monitor--text-change (beginning end length)
    "Monitors text change BEGINNING, END, and LENGTH."
    (let ((last-edit-time accent-menu-monitor--last-edit-time)
          (edit-time (float-time)))
      (when (and (> end beginning)
                 (eq length 0)
                 last-edit-time
                 (not undo-in-progress)
                 ;; Only trigger in insert or replace states when evil-mode is active
                 (or (not (bound-and-true-p evil-mode))
                     (memq evil-state '(insert replace)))
                 ;; 0.27 seems to work for my macOS keyboard settings.
                 ;; Key Repeat: Fast | Delay Until Repeat: Short.
                 (< (- edit-time last-edit-time) 0.17)
                 (float-time (time-subtract (current-time) edit-time))
                 (accent-menu-monitor--buffer-char-string (1- beginning))
                 (seq-contains-p (mapcar (lambda (item)
                                           (symbol-name (car item)))
                                         accent-diacritics)
                                 (accent-menu-monitor--buffer-char-string beginning))
                 (string-equal (accent-menu-monitor--buffer-char-string (1- beginning))
                               (accent-menu-monitor--buffer-char-string beginning)))
        ;; Temporarily disable org-element cache during accent menu operations
        (let ((org-element-use-cache-backup (when (boundp 'org-element-use-cache)
                                              org-element-use-cache)))
          (when (derived-mode-p 'org-mode)
            (setq-local org-element-use-cache nil))
          ;; Delete the repeated character
          (delete-char -1)
          ;; Show accent menu
          (ignore-error quit
            (accent-menu))
          ;; Restore org-element cache setting
          (when (derived-mode-p 'org-mode)
            (setq-local org-element-use-cache org-element-use-cache-backup))))
      (setq accent-menu-monitor--last-edit-time edit-time)))

  (defun accent-menu-monitor--buffer-char-string (at)
    (when (and (>= at (point-min))
               (< at (point-max)))
      (buffer-substring-no-properties at (+ at 1))))
  
  ;; Manual command to toggle accent menu in current buffer
  (defun my/toggle-accent-menu-buffer ()
    "Toggle accent-menu-mode in current buffer."
    (interactive)
    (accent-menu-mode (if accent-menu-mode -1 1))
    (message "Accent menu %s in %s" 
             (if accent-menu-mode "enabled" "disabled")
             (buffer-name)))) ; End of use-package accent

;; Keybindings for accent-menu-mode
(map! :leader
      :desc "Toggle accent menu (global)"
      "t a" #'my/toggle-accent-menu-global)
(map! :leader
      :desc "Toggle accent menu (buffer)"
      "t A" #'my/toggle-accent-menu-buffer)

;; Project-wide occur function that returns a list of matching buffers:
(defun my/smart-project-occur (regexp)
  "Search project files with occur, only opening files that match."
  (interactive "sRegexp: ")
  (let* ((project-root (projectile-project-root))
         (matching-files (projectile-files-with-string regexp project-root))
         (buffers '()))
    (dolist (file matching-files)
      (push (find-file-noselect file) buffers))
    (if buffers
        (multi-occur buffers regexp)
      (message "No files found containing: %s" regexp))))

(setq +lsp-backend 'eglot)

;; Show Eglot status in modeline
(setq eglot-report-progress t)

;; Custom modeline segment for Eglot
(defun +modeline-eglot-status ()
  "Display Eglot connection status."
  (when (and (bound-and-true-p eglot--managed-mode)
             (eglot-current-server))
    (let* ((server (eglot-current-server))
           (nick (eglot--project-nickname server))
           (status (if (eglot--shutdown-requested server)
                       "disconnected"
                     "connected")))
      (propertize (format " LSP[%s:%s]" nick status)
                  'face (if (string= status "connected")
                            'success
                          'error)))))

;; Add to modeline
(add-to-list 'global-mode-string '(:eval (+modeline-eglot-status)))

;; Enable word-wrap-mode globally
(global-visual-line-mode 1)

;; Enable drag-and-drop functionality without emacsclient
(defun my/drag-n-drop-handler (event)
  "Handle files dropped onto Emacs frame."
  (interactive "e")
  (let* ((window (posn-window (event-start event)))
         (files (mapcar (lambda (x)
                          (if (eq system-type 'windows-nt)
                              (substitute-in-file-name x) x))
                        (car (last event)))))
    (with-selected-window window
      (mapc (lambda (file)
              (find-file file))
            files))))

(use-package evil
  :init
  (setq evil-undo-system 'undo-fu))

(setq undo-limit 67108864) ; 64mb.
(setq undo-strong-limit 100663296) ; 96mb.
(setq undo-outer-limit 1006632960) ; 960mb.

;; Enable evil-visual-mark-mode
(use-package evil-visual-mark-mode
  :demand
  :config
  (evil-visual-mark-mode))

;; claude-code-emacs — run Claude Code CLI sessions inside Emacs
;; Autoloads register claude-code-run from claude-code-core, so we hook
;; into that feature to pull in the rest (ui, mcp, prompt, commands).
(after! claude-code-core
  (require 'claude-code)
  (defadvice! my/claude-code-run-guard (&rest _)
    :before #'claude-code-run
    (unless (projectile-project-root)
      (user-error "Not in a project — open a file inside a git repo first")))
  ;; Derived mode doesn't inherit vterm-mode's evil state — without this the
  ;; buffer starts in normal state and evil's echo-area indicator overwrites
  ;; Claude's bottom toolbar.
  (set-evil-initial-state! 'claude-code-vterm-mode 'emacs))

(map! :leader
      :prefix ("A" . "claude-code")
      "c" #'claude-code-run
      "t" #'claude-code-transient)

;; Keep epdfinfo in a stable location that survives Emacs upgrades
(after! pdf-info
  (setq pdf-info-epdfinfo-program
        (expand-file-name "~/.local/bin/epdfinfo"))
  (unless (file-executable-p pdf-info-epdfinfo-program)
    (pdf-tools-install t t t)))

;; Ensure vterm-module.so is compiled (rebuilt after `doom sync --rebuild')
(after! vterm
  (setq vterm-always-compile-module t)
  (let ((module-file (expand-file-name
                      (concat "vterm-module" module-file-suffix)
                      (file-name-directory (locate-library "vterm")))))
    (unless (file-exists-p module-file)
      (vterm-module-compile))))

;; accept completion from copilot and fallback to company
(use-package! copilot
  :hook (git-commit-mode . copilot-mode)
  :defer t
  :init
  (setq copilot-max-char 200000
        warning-suppress-log-types '((copilot))
        warning-suppress-types '((copilot)))
  :bind (:map copilot-completion-map
              ("C-<tab>" . 'copilot-accept-completion)
              ("C-TAB" . 'copilot-accept-completion-by-word)
              ("<tab>" . 'copilot-accept-completion-by-word)))

;; Silence the benign org-element cache warning:
;;   "Unregistered buffer modifications detected (N != M). Resetting."
;; The cache resets itself successfully and parsing keeps working. The trigger
;; is a buffer modification that bypasses `after-change-functions' (e.g.
;; `auto-save-visited-mode' interacting with `require-final-newline' or
;; `ws-butler', `accent-menu' delete-char during after-change). `add-to-list'
;; (vs `setq') preserves the copilot suppression set above.
(require 'warnings)
(add-to-list 'warning-suppress-types '(org-element org-element-cache))
(add-to-list 'warning-suppress-log-types '(org-element org-element-cache))

;; Disable dired-omit-mode globally
(remove-hook 'dired-mode-hook 'dired-omit-mode)

;; Enable auto-revert for dired buffers globally
(setq dired-auto-revert-buffer t)

;; Enable global auto-revert mode to automatically refresh buffers when files change
(global-auto-revert-mode 1)

;; Suppress diff-hl under ~/orgmode/. The Nextcloud-synced tree has no .git, so
;; diff-hl's `git diff-index' invocations exit 128 and spam *Messages*.
(after! diff-hl
  (defun my/disable-diff-hl-under-orgmode ()
    "Turn off `diff-hl-mode' for buffers visiting files under ~/orgmode/."
    (when (and buffer-file-name
               (string-prefix-p (expand-file-name "~/orgmode/")
                                (expand-file-name buffer-file-name)))
      (diff-hl-mode -1)))
  (add-hook 'find-file-hook #'my/disable-diff-hl-under-orgmode))

