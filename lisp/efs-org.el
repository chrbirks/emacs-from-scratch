;;; efs-org.el --- Org, Org Roam, Org Modern, Org Projectile -*- lexical-binding: t; -*-

(defun efs--org-mode-setup ()
  (org-indent-mode 0)
  (variable-pitch-mode 1)
  (visual-line-mode 1))

(defun deadgrep-org ()
  "Search files in `org-directory'."
  (interactive)
  (let ((default-directory "~/org/"))
    (call-interactively #'deadgrep)))

;; Org is loaded on first use (opening an .org file, `org-agenda',
;; `org-capture', ...). These commands are autoloaded.
(efs-leader
  "a o" '(:ignore t :wk "org")
  "a o a" '(org-agenda :wk "agenda")
  "a o c" '(org-capture :wk "capture")
  "a o r" '(:ignore t :wk "roam")
  "a o r f" '(org-roam-node-find :wk "node-find")
  "a o r c" '(org-roam-capture :wk "capture")
  "a o r d" '(:ignore t :wk "dailies")
  "a o r d t" '(org-roam-dailies-goto-today :wk "goto today")
  "a o r d d" '(org-roam-dailies-goto-date :wk "goto date"))

(use-package org
  :ensure t
  :defer t
  :hook (org-mode . efs--org-mode-setup)
  :config
  (setq org-log-into-drawer t ;; log notes/state changes into the standard "LOGBOOK" drawer
        org-directory "~/org/"
        org-default-notes-file "~/org/notes.org" ;; Default file for templates that does not specify a file
        ;; Org Roam
        org-roam-directory "~/org/roam/"
        org-roam-dailies-directory "daily/" ;; Relative to org-roam-directory
        ;; Keep the existing database (no-littering would move it to var/).
        org-roam-db-location (expand-file-name "org-roam.db" user-emacs-directory)
        ;; Org Agenda
        org-agenda-files '("~/org/tasks.org"
                           "~/org/notes.org"
                           "~/org/projects/TODOs.org"
                           "~/org/projects/weibel/TODOs.org"
                           "~/org/projects/misc-TODOs.org"
                           )
        )
  ;; Define org agenda groups based on priority
  (setq org-agenda-custom-commands
        '(("x" "A better agenda view"
           ((todo "DOING"
                  ((org-agenda-skip-function '(org-agenda-skip-entry-if 'todo 'done))
                   (org-agenda-overriding-header "Doing:")))
           (tags "PRIORITY=\"A\""
                  ((org-agenda-skip-function '(org-agenda-skip-entry-if 'todo 'done))
                   (org-agenda-overriding-header "High-priority:")))
            (alltodo "")
            (agenda "")
            ))))
  ;; Set face for done checkbox items to grey strike-through
  (defface org-checkbox-done-text
    '((t (:foreground "#71696A" :strike-through t)))
    "Face for the text part of a checked org-mode checkbox.")
  (font-lock-add-keywords
   'org-mode
   `(("^[ \t]*\\(?:[-+*]\\|[0-9]+[).]\\)[ \t]+\\(\\(?:\\[@\\(?:start:\\)?[0-9]+\\][ \t]*\\)?\\[\\(?:X\\|\\([0-9]+\\)/\\2\\)\\][^\n]*\n\\)"
      1 'org-checkbox-done-text prepend))
   'append)
  ;; Set the TODo item states and customize their face
  (setq org-todo-keywords
        '(;; Sequence for TASKS
          (sequence "TODO(t@/!)" "DOING(o@/!)" "WAITING(w@/!)" "|" "CANCELED(x@/!)" "DONE(d@/!)")
          ;; ;; Sequence for EVENTS
          ;; (sequence "VISIT(v@/!)" "|" "DIDNOTGO(z@/!)" "MEETING(m@/!)" "VISITED(y@/!)")
          ;; ;; Sequence for tasks for time-tracking. Add note with time when entering the state (@) and record only time when leaving the state (!)
          ;; (sequence "BACKLOG(b@/!)" "POSTPONED(p@/!)" "WAITING(w@/!)" "DOING(d@/!)" "|" "REVIEW(r@/!)" "DONE(c@/!)")
          ))
  ;; Define Org (not roam) capture templates
  (setq org-capture-templates
        `(("t" "TODO" entry
           (file "~/org/projects/TODOs.org")
           (file ,(expand-file-name "org-templates/todo.org" user-emacs-directory))
           :empty-lines-before 1
           :unnarrowed nil)
          ("w" "Weibel TODO" entry
           (file "~/org/projects/weibel/TODOs.org")
           (file ,(expand-file-name "org-templates/weibel-todo.org" user-emacs-directory))
           :empty-lines-before 1
           :unnarrowed nil)))
  ;; Org keybindings for commands that only exist once org is loaded
  (efs-leader
   "o S A" '(org-archive-subtree-default :wk "archive subtree")
   "o S S" '(org-sort :wk "org sort")
   "o T T" '(org-todo :wk "org todo")
   "o T t" '(org-show-todo-tree :wk "org todo tree")))

(use-package org-roam-ui
  :ensure t
  :commands (org-roam-ui-open)
  :init
  (efs-leader
   "a o r u" '(org-roam-ui-open :wk "org-roam-ui-open")))

;; Per-project TODO files via org-project-capture (org-projectile provides
;; the projectile backend): ~/org/projects/<project-name>/TODOs.org
(use-package org-projectile
  :after org
  :ensure t
  :config
  (defun efs--org-project-todo-filepath (project-root)
    "TODO file for PROJECT-ROOT, relative to `org-project-capture-projects-directory'."
    (concat (file-name-nondirectory (directory-file-name project-root)) "/TODOs.org"))
  (setq org-project-capture-projects-file "~/org/projects/misc-TODOs.org"
        org-project-capture-projects-directory "~/org/projects/"
        org-project-capture-per-project-filepath #'efs--org-project-todo-filepath
        ;; Use projectile's known projects (default backend is project.el).
        org-project-capture-default-backend
        (make-instance 'org-project-capture-projectile-backend))
  (org-project-capture-per-project)
  ;; Add the TODO files of known projects that exist to the agenda.
  (dolist (file (org-project-capture-todo-files))
    (unless (member (expand-file-name file)
                    (mapcar #'expand-file-name org-agenda-files))
      (setq org-agenda-files (append org-agenda-files (list file))))))

;; For replacing keywords such as TODOs etc. with svg images (M-x svg-tag-mode)
(use-package svg-tag-mode
  :defer t)

(use-package org-modern
  :ensure t
  :after org
  :config
  (setq org-auto-align-tags nil
        org-tags-column 0
        org-fold-catch-invisible-edits 'show-and-error
        org-special-ctrl-a/e t
        org-insert-heading-respect-content t
        org-export-backends '(ascii html icalendar latex md odt confluence)
        ;; Org styling, hide markup, etc.
        org-hide-emphasis-markers t
        org-pretty-entities t
        org-ellipsis "…" ; " ⛛"
        org-use-sub-superscripts nil ; Disable underscore-to-subscript beautifying
        ;; Agenda styling
        org-agenda-block-separator ?─
        org-agenda-start-with-log-mode t
        org-agenda-time-grid
        '((daily today require-timed)
          (800 1000 1200 1400 1600 1800 2000)
          " ┄┄┄┄┄ " "┄┄┄┄┄┄┄┄┄┄┄┄┄┄┄")
        org-agenda-current-time-string
        "⭠ now ─────────────────────────────────────────────────")
  ;; Add frame borders and window dividers
  (dolist (face '(window-divider
                  window-divider-first-pixel
                  window-divider-last-pixel))
    (face-spec-reset-face face)
    (set-face-foreground face (face-attribute 'default :background)))
  (set-face-background 'fringe (face-attribute 'default :background))

  ;; Set faces for TOD0 keywords
  (setq org-modern-todo-faces
          '(
            ("TODO"     :foreground "#b7742f" :background "#292b2e" :weight bold)
            ("DOING"    :foreground "yellow"  :background "#292b2e" :weight bold)
            ("WAITING"  :foreground "#00c1ff" :background "#292b2e" :weight normal)
            ("CANCELED" :foreground "#686868" :background "#292b2e" :weight bold)
            ("DONE"     :foreground "#686868" :background "#292b2e" :weight bold)
            ))
  ;; Enable org-modern in all org buffers (also hooks `org-modern-agenda'
  ;; into `org-agenda-finalize-hook').
  (global-org-modern-mode))

(use-package org-roam
  :commands (org-roam-node-find org-roam-capture org-roam-dailies-goto-today org-roam-dailies-goto-date)
  :config
  (org-roam-db-autosync-mode t) ;; Keep org-roam session automatically synchronized
  ;; Define Org-roam capture templates
  (setq org-roam-capture-templates
        `(
          ;; Default template
          ("d" "Default" plain
           (file ,(expand-file-name "org-roam-templates/default.org" user-emacs-directory))
           :target (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
                              "# -*- mode: org; eval: (setq-local org-download-image-dir \"images\" org-download-heading-lvl nil) -*-
#+title: ${title}
")
           :unnarrowed t)
          ;; Ølbrygning template
          ("o" "Ølbrygning" plain
           (file ,(expand-file-name "org-roam-templates/ølbrygning.org" user-emacs-directory))
           :target (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
                              "# -*- mode: org; eval: (setq-local org-download-image-dir \"images\" org-download-heading-lvl nil) -*-
#+title: ${title}
#+filetags: :ølbrygning:
#+date: %^t

")
           :unnarrowed t)
          ;; Weibel template
          ("w" "Weibel" plain
           (file ,(expand-file-name "org-roam-templates/weibel.org" user-emacs-directory))
           :target (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
                              "# -*- mode: org; eval: (setq-local org-download-image-dir \"images\" org-download-heading-lvl nil) -*-
#+title: ${title}
#+filetags: :weibel:
#+date: %^t

")
           :unnarrowed t)
          )
        )
  )

;; Use org-download to insert images in org files
(use-package org-download
  :after org
  )

(provide 'efs-org)
;;; efs-org.el ends here
