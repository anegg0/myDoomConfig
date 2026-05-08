;;; modules/linear.el --- Linear.app integration -*- lexical-binding: t; -*-
;;; =========================================================================
;;; LINEAR
;;; =========================================================================

;; Load linear-emacs from local development directory
(add-load-path! "~/dev/linear-emacs/")
(require 'linear-emacs nil t)

(defun my/linear-load-api-key-from-auth-source ()
  "Load Linear API key from auth-source."
  (interactive)
  (require 'auth-source)
  (let* ((auth-info (auth-source-search :host "api.linear.app" :user "apikey" :max 1))
         (secret (when auth-info
                   (funcall (plist-get (car auth-info) :secret)))))
    (if secret
        (progn
          (setq linear-emacs-api-key secret)
          (message "Successfully loaded Linear API key from auth-source"))
      (message "Failed to retrieve Linear API key from auth-source"))))

(after! linear-emacs
  (my/linear-load-api-key-from-auth-source)
  (setq linear-emacs-org-file-path (expand-file-name "gtd/linear.org" org-directory))

  ;; Configure async behavior (linear-emacs now uses async-first architecture)
  (setq linear-emacs-async-default t       ; Use async API calls by default (non-blocking)
        linear-emacs-progress-messages t   ; Show progress during long operations
        linear-emacs-issues-state-mapping
        '(("Todo" . "TODO")
          ("In Progress" . "IN-PROGRESS")
          ("In Review" . "IN-REVIEW")
          ("Backlog" . "BACKLOG")
          ("Blocked" . "BLOCKED")
          ("Done" . "DONE")
          ("Canceled" . "CANCELED")))

  ;; Improved synchronization function that only updates the changed issue
  (defun my/linear-sync-single-issue-at-point ()
    "Sync only the current issue at point to Linear API."
    (interactive)
    (save-excursion
      ;; Move to the beginning of the current heading
      (org-back-to-heading t)
      ;; Check if this is a Linear issue heading
      (when (looking-at (concat "^\\*\\*\\* \\(" (linear-emacs--get-todo-states-pattern) "\\|NEXT\\|CANCELED\\)"))
        (let ((todo-state (match-string 1))
              (issue-id nil)
              (issue-identifier nil)
              (team-id nil))
          ;; Get issue ID, identifier, and team ID from properties
          (save-excursion
            ;; Move to the property drawer
            (forward-line)
            (when (looking-at ":PROPERTIES:")
              (forward-line)
              (while (and (not (looking-at ":END:"))
                          (not (eobp)))
                (cond
                 ((looking-at ":ID:\\s-+\\(.+\\)")
                  (setq issue-id (match-string 1)))
                 ((looking-at ":ID-LINEAR:\\s-+\\(.+\\)")
                  (setq issue-identifier (match-string 1)))
                 ;; Extract team ID from the TEAM property
                 ((looking-at ":TEAM:\\s-+\\(.+\\)")
                  ;; Fetch the actual team ID based on team name
                  (let ((team-name (match-string 1)))
                    (setq team-id (linear-emacs--get-team-id-by-name team-name)))))
                (forward-line))))

          ;; If we found an issue ID, state, and team ID, update the Linear API
          (when (and issue-id issue-identifier team-id)
            ;; Map org TODO state to Linear state via linear-emacs-issues-state-mapping
            (let ((linear-emacs-state (linear-emacs--map-org-state-to-linear todo-state)))
              (when linear-emacs-state
                (linear-emacs--update-issue-state-async issue-id linear-emacs-state team-id))))))))

  ;; Override linear-emacs-sync-org-to-linear to only sync the current issue
  (defun linear-emacs-sync-org-to-linear ()
    "Sync only the current issue to Linear API."
    (interactive)
    (if (eq this-command 'org-todo)
        (my/linear-sync-single-issue-at-point)
      ;; For manual sync, use the original function from linear-emacs
      (linear-emacs-sync-current-heading-to-linear)))

  ;; Run linear-emacs-list-issues before org-todo-list to include Linear issues.
  ;; A single `M-x my/org-sorted-todo-list' triggers ~6-13 calls to this advice
  ;; (one per `(todo ...)' block in the custom agenda), so we debounce: only the
  ;; first call within `my/linear-fetch-debounce-seconds' actually fetches.
  (defvar my/linear-fetch-debounce-seconds 30
    "Minimum seconds between Linear fetches triggered by org-todo-list advice.")

  (defvar my/linear-last-fetch-time 0
    "`float-time' of the most recent Linear fetch we scheduled.")

  (defun my/run-linear-emacs-list-issues-before-todo (&rest _)
    "Trigger async Linear issues fetch without blocking org-todo-list.
The Linear issues will update in the background while the todo list displays.
If linear.org has unsaved changes, offer to save first; otherwise the
async refresh hits the \"deferred\" branch and silently no-ops.
Calls within `my/linear-fetch-debounce-seconds' of the previous fetch are
collapsed to avoid the multi-block-agenda fan-out."
    (when (and (featurep 'linear-emacs)
               (fboundp 'linear-emacs-list-issues)
               (> (- (float-time) my/linear-last-fetch-time)
                  my/linear-fetch-debounce-seconds))
      (setq my/linear-last-fetch-time (float-time))
      ;; Offer to save a dirty linear.org so the upcoming refresh isn't deferred.
      ;; Saving also triggers `linear-emacs-enable-org-sync', which pushes any
      ;; pending edits back to the Linear API — hence the explicit confirm.
      ;; Nextcloud silently touches the file's mtime in the background; suppress
      ;; the resulting supersession prompt since the user already consented and
      ;; the imminent refresh will overwrite the file anyway.
      (when-let* ((path (and (boundp 'linear-emacs-org-file-path)
                             linear-emacs-org-file-path))
                  (buf  (find-buffer-visiting path)))
        (with-current-buffer buf
          (when (and (buffer-modified-p)
                     (yes-or-no-p
                      (format "%s has unsaved changes; save and push to Linear before refreshing? "
                              (file-name-nondirectory path))))
            (cl-letf (((symbol-function 'ask-user-about-supersession-threat)
                       (lambda (&rest _) nil)))
              (save-buffer)))))
      (message "Updating Linear issues in background...")
      ;; Run async without blocking - just fire and forget
      (condition-case err
          (run-with-idle-timer 0.1 nil
                               (lambda ()
                                 (when (boundp 'linear-emacs--active-requests)
                                   (linear-emacs-list-issues))))
        (error (message "Error scheduling Linear update: %s" (error-message-string err))))))

  ;; Add advice to org-todo-list, but make it optional
  (defvar my/auto-sync-linear-before-todo t
    "Whether to automatically sync Linear issues before showing todo list.")

  (defun my/toggle-linear-auto-sync ()
    "Toggle automatic syncing of Linear issues before todo list."
    (interactive)
    (setq my/auto-sync-linear-before-todo (not my/auto-sync-linear-before-todo))
    (if my/auto-sync-linear-before-todo
        (progn
          (advice-add 'org-todo-list :before #'my/run-linear-emacs-list-issues-before-todo)
          (message "Linear auto-sync before todo list enabled"))
      (advice-remove 'org-todo-list #'my/run-linear-emacs-list-issues-before-todo)
      (message "Linear auto-sync before todo list disabled")))
  
  ;; Enable Linear auto-sync by default
  (when my/auto-sync-linear-before-todo
    (advice-add 'org-todo-list :before #'my/run-linear-emacs-list-issues-before-todo))

  ;; Automatically enable two-way sync when linear.org is opened
  (defun my/enable-linear-org-sync ()
    "Enable Linear-org synchronization when linear.org is opened."
    (when (and buffer-file-name
               (string-match-p "linear\\.org$" buffer-file-name))
      (when (fboundp 'linear-emacs-enable-org-sync)
        (linear-emacs-enable-org-sync)
        (message "Linear-org synchronization enabled for this buffer"))))

  ;; Add hook to auto-enable sync when linear.org is opened
  (add-hook 'find-file-hook #'my/enable-linear-org-sync)

  ;; Enable sync for org-after-todo-state-change-hook globally
  (add-hook 'org-after-todo-state-change-hook
            (lambda ()
              (when (and buffer-file-name
                         (string-match-p "linear\\.org$" buffer-file-name)
                         (fboundp 'linear-emacs-sync-org-to-linear))
                (linear-emacs-sync-org-to-linear))))

  ;; Add convenient keybinding for manually syncing all issues
  (map! :leader
        :prefix "l"
        :desc "Sync all Linear issues" "s" #'linear-emacs-list-issues
        :desc "Toggle Linear auto-sync" "t" #'my/toggle-linear-auto-sync
        :desc "Create new Linear issue" "n" #'linear-emacs-new-issue
        :desc "Test Linear connection" "c" #'linear-emacs-test-connection
        :desc "Check Linear setup" "C" #'linear-emacs-check-setup
        :desc "Toggle Linear debug mode" "d" #'linear-emacs-toggle-debug))


