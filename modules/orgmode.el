;;; modules/orgmode.el --- LaTeX/PDF export, capture, agenda, org tweaks -*- lexical-binding: t; -*-
;;; =========================================================================
;;; ORGMODE
;;; =========================================================================

;; LaTeX/PDF export configuration
(after! ox-latex
  ;; Set the default LaTeX compiler (pdflatex, xelatex, or lualatex)
  (setq org-latex-compiler "pdflatex")
  
  ;; Configure the PDF compilation process
  (setq org-latex-pdf-process
        '("pdflatex -interaction nonstopmode -output-directory %o %f"
          "bibtex %b"
          "pdflatex -interaction nonstopmode -output-directory %o %f"
          "pdflatex -interaction nonstopmode -output-directory %o %f"))
  
  ;; Clean up auxiliary files after export
  (setq org-latex-logfiles-extensions
        '("lof" "lot" "tex~" "aux" "idx" "log" "out" "toc" "nav" 
          "snm" "vrb" "dvi" "fdb_latexmk" "blg" "brf" "fls" "entoc" 
          "ps" "spl" "bbl" "tex" "bcf"))
  
  ;; Configure code listings with minted (syntax highlighting)
  (setq org-latex-listings 'minted)
  (setq org-latex-minted-options
        '(("frame" "lines")
          ("fontsize" "\\scriptsize")
          ("linenos" "")))
  
  ;; Add minted package to default packages
  (add-to-list 'org-latex-packages-alist '("" "minted"))
  
  ;; Custom LaTeX class with modified title handling
  (add-to-list 'org-latex-classes
               '("letter-style"
                 "\\documentclass[11pt,letterpaper]{article}
\\usepackage[utf8]{inputenc}
\\usepackage[T1]{fontenc}
\\usepackage{graphicx}
\\usepackage{longtable}
\\usepackage{hyperref}
\\usepackage{geometry}
\\geometry{letterpaper,left=1in,right=1in,top=1in,bottom=1in}
\\usepackage{fancyhdr}
\\pagestyle{fancy}
\\fancyhf{}
\\rhead{\\thepage}
\\usepackage{titlesec}
\\titleformat{\\section}{\\Large\\bfseries}{\\thesection}{1em}{}
\\titleformat{\\subsection}{\\large\\bfseries}{\\thesubsection}{1em}{}
\\titleformat{\\subsubsection}{\\normalsize\\bfseries}{\\thesubsubsection}{1em}{}
% Redefine maketitle to show author and date
\\makeatletter
\\renewcommand{\\maketitle}{%
  \\begingroup
  \\renewcommand\\thefootnote{\\@fnsymbol\\c@footnote}%
  \\def\\@makefnmark{\\rlap{\\@textsuperscript{\\normalfont\\@thefnmark}}}%
  \\long\\def\\@makefntext##1{\\parindent 1em\\noindent
            \\hb@xt@1.8em{%
                \\hss\\@textsuperscript{\\normalfont\\@thefnmark}}##1}%
  \\global\\@topnum\\z@
  \\noindent
  \\@author\\\\
  \\@date\\\\[2ex]
  \\endgroup
  \\setcounter{footnote}{0}%
  \\global\\let\\thanks\\relax
  \\global\\let\\maketitle\\relax
  \\global\\let\\@maketitle\\relax
  \\global\\let\\@thanks\\@empty
  \\global\\let\\@author\\@empty
  \\global\\let\\@date\\@empty
  \\global\\let\\@title\\@empty
  \\global\\let\\title\\relax
  \\global\\let\\author\\relax
  \\global\\let\\date\\relax
  \\global\\let\\and\\relax
}
\\makeatother"
                 ("\\section{%s}" . "\\section*{%s}")
                 ("\\subsection{%s}" . "\\subsection*{%s}")
                 ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
                 ("\\paragraph{%s}" . "\\paragraph*{%s}")
                 ("\\subparagraph{%s}" . "\\subparagraph*{%s}")))
  
  ;; Set default class
  (setq org-latex-default-class "article")
  
  ;; Configure hyperref settings (without metadata)
  (setq org-latex-hyperref-template
        "\\hypersetup{
  pdfkeywords={%k},
  pdfcreator={%c},
  pdflang={%L},
  colorlinks=true,
  linkcolor=blue,
  citecolor=blue,
  urlcolor=blue
}")
  
  ;; Disable table of contents by default
  (setq org-latex-toc-command "")
  
  ;; Ensure \maketitle is called to display our custom title
  (setq org-latex-title-command "\\maketitle")
  
  ;; Table export settings
  (setq org-latex-tables-centered t)
  (setq org-latex-tables-booktabs t)
  
  ;; Image handling
  (setq org-latex-image-default-width "0.9\\linewidth")
  
  ;; Add custom packages if needed
  (add-to-list 'org-latex-packages-alist '("" "booktabs"))
  (add-to-list 'org-latex-packages-alist '("" "tabularx")))

;; Custom export function for PDF with preview
(defun my/org-export-pdf-and-open ()
  "Export current org file to PDF and open it."
  (interactive)
  (if (not (eq major-mode 'org-mode))
      (message "This is not an org-mode buffer!")
    (org-latex-export-to-pdf)
    (org-open-file (concat (file-name-sans-extension (buffer-file-name)) ".pdf"))))

;; Add keybinding for PDF export
(map! :leader
      :desc "Export to PDF and open"
      "e p" #'my/org-export-pdf-and-open)


;; Custom Markdown export function that always uses visible-only option,
;; removes anchor tags, and disables table of contents
(defun my/org-md-export-to-markdown-visible-only (&optional async subtreep)
  "Export current buffer to a Markdown file with visible-only option.
This only exports the visible content, ignoring hidden elements.
ASYNC and SUBTREEP have the same meaning as in `org-md-export-to-markdown`.
Also removes anchor tags (<a id=\"org...\"></a>) from the output
and disables the table of contents."
  (interactive)
  ;; Make sure ox-md is loaded
  (require 'ox-md)

  ;; Set export options
  (let* ((org-md-headline-style 'atx) ; Use # style headers instead of underlines
         (org-html-self-link-headlines nil) ; Disable self-link headlines
         (org-export-with-toc nil)) ; Disable table of contents

    ;; Call the original function with visible-only set to t
    (let ((outfile (org-md-export-to-markdown async subtreep t)))
      ;; Post-process to remove anchor tags
      (with-temp-buffer
        (insert-file-contents outfile)
        (goto-char (point-min))
        ;; Remove anchor tags
        (while (re-search-forward "<a id=\"org[^\"]+\"></a>\n?" nil t)
          (replace-match ""))
        ;; Remove any TOC markers
        (goto-char (point-min))
        (when (re-search-forward "^\s*\\[TOC\\]\s*$" nil t)
          (replace-match ""))
        ;; Save the changes
        (write-file outfile))
      ;; Return the filename
      outfile)))

(setq org-directory "~/orgmode" )

(require 'org)
(after! org
  (add-to-list 'org-export-backends 'latex)
  ;; Base settings
  (setq
   load-prefer-newer t
   search-highlight t
   search-whitespace-regexp ".*?"
   org-ellipsis " ▼ "
   org-adapt-indentation nil
   org-habit-show-habits-only-for-today t)
  
  ;; Disable company-mode in org-mode
  (add-hook 'org-mode-hook (lambda () (company-mode -1)))

  ;; Hot-reload function for org-mode files
  (defun my/org-hot-reload-html-export ()
    "Enable hot-reload for the current org-mode buffer.
    This will automatically export to HTML whenever the file is saved."
    (interactive)
    (if (not (eq major-mode 'org-mode))
        (message "This is not an org-mode buffer!")
      (let ((hook-func (lambda () 
                         (save-excursion
                           (let ((org-export-show-temporary-export-buffer nil))
                             (org-html-export-to-html nil 'visible-only nil nil)
                             (browse-url-of-file (concat (file-name-sans-extension (buffer-file-name)) ".html")))))))
        (add-hook 'after-save-hook hook-func nil t)
        (message "Hot-reload enabled: this buffer will export to HTML on save"))))

  (defvar-local my/org-hot-reload-hook-function nil
    "Store the hook function for hot-reload to enable toggling.")

  (defun my/org-hot-reload-toggle ()
    "Toggle hot-reload HTML export for the current org-mode buffer."
    (interactive)
    (if (not (eq major-mode 'org-mode))
        (message "This is not an org-mode buffer!")
      (if my/org-hot-reload-hook-function
          (progn
            (remove-hook 'after-save-hook my/org-hot-reload-hook-function t)
            (setq my/org-hot-reload-hook-function nil)
            (message "Hot-reload disabled for this buffer"))
        (setq my/org-hot-reload-hook-function
              (lambda () 
                (save-excursion
                  (let ((org-export-show-temporary-export-buffer nil))
                    (org-html-export-to-html nil 'visible-only nil nil)))))
        (add-hook 'after-save-hook my/org-hot-reload-hook-function nil t)
        (message "Hot-reload enabled: this buffer will export to HTML on save"))))

  (defun my/org-export-html-and-open ()
    "Export current org file to HTML and open it in the browser."
    (interactive)
    (if (not (eq major-mode 'org-mode))
        (message "This is not an org-mode buffer!")
      (save-excursion
        (let ((org-export-show-temporary-export-buffer nil))
          (org-html-export-to-html nil )
          (browse-url-of-file (concat (file-name-sans-extension (buffer-file-name)) ".html"))))))

  ;; Configure org-mode for inline images
  (setq org-startup-with-inline-images t)  ; Show inline images when opening org files
  (setq org-image-actual-width nil)        ; Use image size specifications in org files
  (add-hook 'org-mode-hook #'org-display-inline-images)

  ;; Custom TODO keywords
  (setq org-todo-keywords
        '((sequence "TODO(t)" "NEXT(n)" "IN-PROGRESS(i)" "IN-REVIEW(r)" "BACKLOG(b)" "BLOCKED(l)" "|" "DONE(d)" "CANCELED(c)")))

  ;; Optional: Add custom faces for your TODO states
  (setq org-todo-keyword-faces
        '(("TODO" . (:foreground "red" :weight bold))
          ("IN-PROGRESS" . (:foreground "blue" :weight bold))
          ("IN-REVIEW" . (:foreground "orange" :weight bold))
          ("BACKLOG" . (:foreground "purple" :weight bold))
          ("BLOCKED" . (:foreground "green" :weight bold))
          ("DONE" . (:foreground "green" :weight bold))
          ("CANCELED" . (:foreground "gray" :weight bold))
          ("NEXT" . (:foreground "gray" :weight bold))
          ("DUPLICATE" . (:foreground "black" :weight bold))))

  ;; Define org-agenda-files to include the right directories
  ;; Include all org files from main directories for agenda
  (setq org-agenda-files (list
                          (expand-file-name "main" org-directory)
                          (expand-file-name "daily" org-directory)
                          (expand-file-name "gtd" org-directory)
                          (expand-file-name "reference" org-directory)
                          (expand-file-name "articles" org-directory)))

  ;; Set which TODO states should be included in the agenda by default
  ;; This can include both active and inactive states
  (setq org-agenda-todo-list-sublevels t)

  ;; Include all TODO states in agenda views
  (setq org-agenda-todo-ignore-scheduled nil
        org-agenda-todo-ignore-deadlines nil
        org-agenda-todo-ignore-timestamp nil
        org-agenda-todo-ignore-with-date nil)

  ;; Enable refile targets to include agenda files
  (setq org-refile-targets '((org-agenda-files :maxlevel . 3)))

  (setq org-capture-templates
        `(("i" "Inbox" entry  (file "gtd/inbox.org")
           ,(concat "* TODO %?\n"
                    "/Entered on/ %U"))
          ("s" "Slipbox" entry  (file "braindump/org/braindump.org")
           "* %?\n")))

  (defun jethro/org-capture-inbox ()
    (interactive)
    (org-capture nil "i"))

  (defun jethro/org-capture-slipbox ()
    (interactive)
    (org-capture nil "s"))

  (bind-key "C-c <tab>" #'jethro/org-capture-inbox)
  (bind-key "C-c SPC" #'jethro/org-capture-slipbox)

  (defun my/org-todo-list-all-by-tag (tag)
    "Display all TODO states in org-todo-list filtered by TAG."
    (interactive "sTag: ")
    (let ((org-agenda-todo-keywords-for-agenda org-todo-keywords)
          (org-agenda-tag-filter-preset `(,(concat "+" tag))))
      (org-todo-list nil)))

  (defvar my/org-sorted-todo-mode-map
    (let ((map (make-sparse-keymap)))
      (define-key map (kbd "<tab>")     #'outline-toggle-children)
      (define-key map (kbd "TAB")       #'outline-toggle-children)
      (define-key map (kbd "<backtab>") #'outline-cycle-buffer)
      map)
    "Keymap for `my/org-sorted-todo-mode'.")

  (when (featurep 'evil)
    ;; Required so the keymap wins over evil-collection's motion/normal
    ;; bindings on `org-agenda-mode-map' (notably <tab> → org-agenda-goto).
    (evil-make-overriding-map my/org-sorted-todo-mode-map 'motion)
    (evil-make-overriding-map my/org-sorted-todo-mode-map 'normal))

  (define-minor-mode my/org-sorted-todo-mode
    "Buffer-local mode enabling collapsible sections in `my/org-sorted-todo-list'."
    :keymap my/org-sorted-todo-mode-map)

  (defun my/org-agenda-enable-block-folding ()
    "Make sorted-TODO agenda block headers collapsible.
Activates `outline-minor-mode' with the section names produced by
`my/org-sorted-todo-list' as headings. <TAB> on a header toggles
that section; <backtab> (S-TAB) cycles visibility of all sections."
    (setq-local outline-regexp
                "^\\(?:TODO\\|NEXT\\|IN-PROGRESS\\|IN-REVIEW\\|BACKLOG\\|BLOCKED\\)$")
    (setq-local outline-level (lambda () 1))
    (outline-minor-mode 1)
    (my/org-sorted-todo-mode 1))

  (defun my/org-sorted-todo-list ()
    "Display TODO list sorted: TODO first, NEXT second, IN-PROGRESS third,
remaining states (IN-REVIEW, BACKLOG, BLOCKED) split equally.
Section headers are collapsible; press <backtab> to cycle visibility."
    (interactive)
    (let* ((remaining-states '("IN-REVIEW" "BACKLOG" "BLOCKED"))
           (state-counts
            (let ((counts (make-hash-table :test #'equal))
                  (file-name-handler-alist nil))
              (org-map-entries
               (lambda ()
                 (let ((state (org-get-todo-state)))
                   (when (member state remaining-states)
                     (puthash state (1+ (gethash state counts 0)) counts))))
               nil 'agenda)
              (mapcar (lambda (state) (gethash state counts 0)) remaining-states)))
           (total-remaining (apply #'+ state-counts))
           (per-state (max 1 (ceiling total-remaining (length remaining-states))))
           (org-agenda-custom-commands
            `(("Z" "Sorted TODO"
               ((todo "TODO"
                      ((org-agenda-overriding-header "TODO\n")))
                (todo "NEXT"
                      ((org-agenda-overriding-header "NEXT\n")))
                (todo "IN-PROGRESS"
                      ((org-agenda-overriding-header "IN-PROGRESS\n")))
                ,@(mapcar
                   (lambda (state)
                     `(todo ,state
                       ((org-agenda-overriding-header ,(concat state "\n"))
                        (org-agenda-max-entries ,per-state))))
                   remaining-states)))))
           (org-agenda-finalize-hook
            (cons #'my/org-agenda-enable-block-folding
                  org-agenda-finalize-hook)))
      (when (fboundp 'my/run-linear-emacs-list-issues-before-todo)
        (my/run-linear-emacs-list-issues-before-todo))
      (org-agenda nil "Z")))

  ;; Interactive org-agenda filter by tags and TODO state
  (defun my/extract-todo-keywords ()
    "Extract flat list of TODO keywords from org-todo-keywords.
Strips keyboard shortcuts like '(t)' and returns clean strings."
    (let ((keywords '()))
      (dolist (sequence org-todo-keywords)
        (when (listp sequence)
          (dolist (item (cdr sequence))  ; Skip 'sequence symbol
            (when (stringp item)
              (let ((keyword (replace-regexp-in-string "(.*)" "" item)))
                (unless (string-match-p "|" keyword)
                  (push (string-trim keyword) keywords)))))))
      (nreverse keywords)))

  (defun my/completing-read-tag (prompt)
    "Read a tag with completion from all agenda files.
PROMPT is the string displayed to user. Returns empty string if no input."
    (let* ((all-tags (delete-dups
                      (apply #'append
                             (org-map-entries
                              (lambda () (org-get-tags))
                              nil
                              'agenda))))
           (tag (completing-read prompt all-tags nil nil)))
      (if (string-empty-p tag) "" tag)))

  (defun my/completing-read-todo (prompt)
    "Read a TODO state with completion from org-todo-keywords.
PROMPT is the string displayed to user. Requires valid selection."
    (let* ((todo-keywords (my/extract-todo-keywords))
           (state (completing-read prompt todo-keywords nil t)))
      state))

  (defun my/build-skip-function (tag1 tag2 todo-state)
    "Build skip function that combines tag and TODO filtering.
TAG1 and TAG2 are optional tag filters (empty string means skip).
TODO-STATE is required TODO keyword to match.
Returns a lambda suitable for org-agenda-skip-function."
    (lambda ()
      (let ((should-skip nil))
        ;; First check TODO state (skip if doesn't match)
        (when (and todo-state (not (string-empty-p todo-state)))
          (setq should-skip
                (org-agenda-skip-entry-if 'nottodo (list todo-state))))

        ;; Then check tags (skip if doesn't have required tags)
        (unless should-skip
          (let ((entry-tags (org-get-tags nil t)))
            ;; Check first tag
            (when (and tag1 (not (string-empty-p tag1)))
              (unless (member tag1 entry-tags)
                (setq should-skip (save-excursion
                                    (or (outline-next-heading)
                                        (point-max))))))
            ;; Check second tag (only if first tag passed)
            (when (and tag2 (not (string-empty-p tag2)) (not should-skip))
              (unless (member tag2 entry-tags)
                (setq should-skip (save-excursion
                                    (or (outline-next-heading)
                                        (point-max))))))))
        should-skip)))

  (defun my/org-agenda-filter-interactive ()
    "Interactively filter org-agenda by tags and TODO status.
Prompts for:
  1. First tag (optional)
  2. Second tag (optional)
  3. TODO state (required)
Displays agenda entries matching ALL criteria (AND logic)."
    (interactive)
    (let* ((tag1 (my/completing-read-tag "First tag (optional): "))
           (tag2 (my/completing-read-tag "Second tag (optional): "))
           (todo-state (my/completing-read-todo "TODO state: "))
           (org-agenda-skip-function
            (my/build-skip-function tag1 tag2 todo-state)))
      (org-todo-list nil)))

  (defun jethro/org-archive-done-tasks ()
    "Archive all done tasks."
    (interactive)
    (org-map-entries 'org-archive-subtree "/DONE" 'file))
  )

(after! org-agenda
  ;; `org-agenda' opens every file in `org-agenda-files' (~300 under main/) via
  ;; `find-file-noselect' to scan for entries, and leaves them open.  They never
  ;; belong to a workspace, so they pile up as free/global buffers that bleed
  ;; across Doom workspaces.  While the agenda is displayed its markers point
  ;; into these buffers, so we only sweep them when the agenda is dismissed
  ;; (`org-agenda-exit' already kills them; `org-agenda-quit' does not).  Only
  ;; free, unmodified, undisplayed Org buffers under `org-directory' are killed,
  ;; sparing anything you actually have open in a workspace.
  (defun my/org-sweep-stray-agenda-buffers (&rest _)
    "Kill free, unmodified, undisplayed Org file buffers under `org-directory'."
    (interactive)
    (let ((dir (file-name-as-directory (file-truename (expand-file-name org-directory))))
          (killed 0))
      (dolist (buf (buffer-list))
        (let ((file (buffer-file-name buf)))
          (when (and file
                     (eq 'org-mode (buffer-local-value 'major-mode buf))
                     (string-prefix-p dir (file-truename file))
                     (not (buffer-modified-p buf))
                     (not (get-buffer-window buf t))
                     (or (not (fboundp 'persp-buffer-free-p))
                         (persp-buffer-free-p buf)))
            (kill-buffer buf)
            (setq killed (1+ killed)))))
      (when (called-interactively-p 'interactive)
        (message "Swept %d stray org buffer(s)" killed))))

  (advice-add 'org-agenda-quit :after #'my/org-sweep-stray-agenda-buffers))

