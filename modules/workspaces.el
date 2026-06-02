;;; modules/workspaces.el --- Pin buffers to project-named workspaces -*- lexical-binding: t; -*-
;;; =========================================================================
;;; WORKSPACES — per-project buffer pinning
;;; =========================================================================
;; Doom's `:ui workspaces' adds every visited buffer to the current
;; workspace via `+workspaces-add-current-buffer-h' on `doom-switch-buffer-hook'.
;; That causes buffer leak: opening an org file while in the `arbitrum-docs'
;; workspace staples the org buffer to `arbitrum-docs'.
;;
;; Doom already consults `persp-add-buffer-on-after-change-major-mode-filter-functions';
;; any predicate that returns non-nil for a buffer prevents the buffer from
;; being added. We add a predicate that filters out buffers whose
;; projectile-project-name doesn't match the current workspace name.
;;
;; Convention: workspace name == projectile project name. A named workspace
;; holds only its own project's buffers; foreign-project and project-less
;; buffers are rejected and remain available in the `main'/nil catch-all.
;; Remote (TRAMP) buffers are skipped to avoid blocking buffer switches.

(after! persp-mode
  (defun my/persp-filter-foreign-project-buffer-p (buf)
    "Return non-nil when BUF should NOT be added to the current workspace.
In a named workspace (not `main' or nil), keep only buffers whose
`projectile-project-name' matches the workspace name; reject foreign-project
and project-less buffers (they remain available in `main').  Remote (TRAMP)
buffers are left untouched to avoid blocking buffer switches on slow links."
    (when-let* ((persp (get-current-persp))
                (persp-name (safe-persp-name persp))
                ((not (equal persp-name +workspaces-main)))
                ((not (equal persp-name persp-nil-name)))
                ((not (file-remote-p (buffer-local-value 'default-directory buf)))))
      (not (equal persp-name
                  (with-current-buffer buf
                    (and (fboundp 'projectile-project-p)
                         (projectile-project-p)
                         (projectile-project-name)))))))

  (add-hook 'persp-add-buffer-on-after-change-major-mode-filter-functions
            #'my/persp-filter-foreign-project-buffer-p)

  ;; The membership filter only governs `persp-buffers'; persp-mode's window
  ;; configuration still captures whatever is displayed.  So a foreign buffer
  ;; popped into a window (org capture/agenda/roam) bleeds into the workspace's
  ;; layout and reappears on every switch.  After activating a workspace, evict
  ;; any window showing a real buffer that does not belong here, replacing it
  ;; with a buffer that does (or the fallback buffer).
  (defun my/persp-evict-foreign-windows-h (&optional _type)
    "Replace windows showing foreign buffers after a workspace is activated.
Uses the same policy as `my/persp-filter-foreign-project-buffer-p'; only
`doom-real-buffer-p' buffers are touched, so `*scratch*', magit and help
windows are left alone."
    (when-let* ((persp (get-current-persp))
                (members (persp-buffers persp)))
      (dolist (win (window-list nil 'nomini))
        (let ((buf (window-buffer win)))
          (when (and (buffer-live-p buf)
                     (doom-real-buffer-p buf)
                     (my/persp-filter-foreign-project-buffer-p buf))
            (with-selected-window win
              (switch-to-buffer
               (or (seq-find (lambda (b)
                               (and (buffer-live-p b)
                                    (not (my/persp-filter-foreign-project-buffer-p b))))
                             members)
                   (doom-fallback-buffer))
               nil t)))))))

  (add-hook 'persp-activated-functions #'my/persp-evict-foreign-windows-h))
