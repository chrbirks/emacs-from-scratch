;;; efs-misc.el --- Yasnippet, tramp, persp-mode, ws-butler, hl-todo, etc. -*- lexical-binding: t; -*-

;; Helper functions for snippets templates
;; Format:          \sum_{}^{}
;; Snippet example: \sum_{$1}^{$2} ${3:$$(yas-delete-if-empty)}
(defun yas-delete-if-empty ()
  (save-excursion
    (when (re-search-backward "\\\\sum\\(_{}\\)^{.+}" (line-beginning-position) t)
      (replace-match "" t t nil 1))))

;; Snippets settings
(use-package yasnippet
  :diminish yas-minor-mode
  :hook (prog-mode . yas-minor-mode)
  :init
  ;; Custom snippet dirs. Set after no-littering has loaded (efs-bootstrap.el),
  ;; which would otherwise replace this list.
  (setq yas-snippet-dirs
        (list (expand-file-name "snippets" user-emacs-directory)
              "~/etc/spacemacs.d/private/snippets/"
              "~/etc/spacemacs.d/layers/+completion/auto-completion/local/snippets"
              'yasnippet-snippets-dir))
  :config
  (yas-reload-all))

;; Its autoloads add `yasnippet-snippets-dir' once yasnippet loads.
(use-package yasnippet-snippets
  :defer t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Remote access via TRAMP (loaded on first remote file access)
(setq tramp-default-method "sshx"
      ;; use the settings in ~/.ssh/config instead of Tramp's
      tramp-use-connection-share nil
      ;; don't generate backups for remote files opened as root (security hazzard)
      backup-enable-predicate
      (lambda (name)
        (and (normal-backup-enable-predicate name)
             (not (let ((method (file-remote-p name 'method)))
                    (when (stringp method)
                      (member method '("su" "sudo"))))))))

(use-package command-log-mode
  :commands command-log-mode)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package indent-guide
  :diminish indent-guide-mode
  :commands (indent-guide-mode)
  :init
  (efs-leader
   "t i" '(indent-guide-mode :wk "indent-guide-mode"))
  :config
  (setq indent-guide-char "▒"))

(use-package rainbow-delimiters
  :defer t
  :hook (prog-mode . rainbow-delimiters-mode))

;; Interactive alignment: M-x ialign
(use-package ialign
  :commands (ialign))

;; Highlight words like todo, fixme, note, etc.
(use-package hl-todo
  :ensure t
  :config
  (setq hl-todo-exclude-modes nil
        hl-todo-keyword-faces
        '(("TODO"       . "#dc752f")
          ("DONE"       . "#86dc2f")
          ("NOTE"       . "#b1951d")
          ("HACK"       . "#b1951d")
          ("TEMP"       . "#b1951d")
          ("FIXME"      . "#dc752f")
          ("fogbugz"    . "#18be4e")
          ("XXX+"       . "#dc752f")
          ("\\?\\?\\?+" . "#dc752f")))
  (global-hl-todo-mode))

;; Highlight tabs in certain modes
(setq whitespace-style '(face tabs))
(add-hook 'vhdl-mode-hook #'whitespace-mode)
(add-hook 'verilog-mode-hook #'whitespace-mode)
(add-hook 'elpaca-after-init-hook (lambda ()
                                    (with-eval-after-load 'whitespace
                                      (set-face-attribute 'whitespace-tab nil :background "orange red")
                                      (require 'diminish)
                                      (diminish 'whitespace-mode))))

;; Clean up trailing whitespaces in modified lines on save
;; Run: "whitespace-toggle-options" "?" "r" to visualize trailing whitespaces
(use-package ws-butler
  :diminish ws-butler-mode
  ;; ws-butler only trims whitespace on lines that were modified.
  :hook ((vhdl-mode verilog-mode) . ws-butler-mode))

;; NOTE: Buffers are shared between all perspectives when using persp-mode

(defun efs--magit-status-active-p ()
  "Non-nil if a magit-status buffer is visible in any window.
Works whether or not magit is loaded."
  (seq-some (lambda (window)
              (with-current-buffer (window-buffer window)
                (derived-mode-p 'magit-status-mode)))
            (window-list)))

(defvar efs--persp-saved-this-session nil
  "Non-nil once `efs--save-persp-state' has saved in this session.")

(defun efs--save-persp-state ()
  "Save all perspectives to `persp-auto-save-fname'.
Only the first save of a session rotates the backup files, so the
backups hold the layouts of previous sessions rather than of the
last few 10-minute intervals."
  (interactive)
  (unless (efs--magit-status-active-p)
    (let ((inhibit-message t) ;; Suppress printing save-message to minibuffer
          (persp-auto-save-num-of-backups
           (if efs--persp-saved-this-session 0 persp-auto-save-num-of-backups)))
      (persp-save-state-to-file persp-auto-save-fname)
      (setq efs--persp-saved-this-session t))))

(use-package persp-mode
  :ensure t
  :custom-face
  ;; Set face for persp-mode modeline for when open buffer is not in current perspective
  (persp-face-lighter-buffer-not-in-persp ((t (:background "gold" :foreground "#00F" :weight bold))))
  :init
  (setq persp-auto-resume-time -1 ;; No autoload buffers
        persp-set-last-persp-for-new-frames nil
        persp-reset-windows-on-nil-window-conf t
        persp-autokill-buffer-on-remove t
        persp-add-buffer-on-after-change-major-mode t
        persp-sort 'created
        persp-show-modestring t
        persp-auto-save-opt 2
        persp-auto-save-num-of-backups 5
        persp-auto-save-persps-to-their-file-before-kill 'persp-file
        persp-kill-foreign-buffer-behaviour 'kill)
  :config
  ;; persp-mode >= 8d8aae0 defers lighter updates by 1s; the *persp-temp-frame*
  ;; used by persp-save-state-to-file is deleted before the timer fires, which
  ;; makes it call set-frame-parameter on a dead frame.
  (define-advice persp-update-frame-lighter
      (:around (fn &optional f) efs--skip-temp-frame)
    (unless (equal "*persp-temp-frame*"
                   (frame-parameter (or f (selected-frame)) 'name))
      (funcall fn f)))
  ;; Only show open buffers and not recent files
  (with-eval-after-load 'marginalia
    (add-to-list 'marginalia-command-categories '(persp-switch-to-buffer* . buffer)))

  (defun efs--current-layout-name ()
    "Get name of the current perspective."
    (safe-persp-name (get-frame-persp)))
  (defun efs--layouts-ts-kill ()
    "Kill current perspective"
    (interactive)
    (persp-kill (efs--current-layout-name)))
  (persp-mode 1)
  ;; Save perspectives every 10 minutes. The first save is after 10 minutes,
  ;; not at startup, so the empty new session never overwrites the last one.
  (run-with-timer (* 10 60) (* 10 60) #'efs--save-persp-state)
  (with-eval-after-load "vterm"
    (persp-def-auto-persp "vterm"
                          :parameters '((dont-save-to-file . t))
                          :mode 'term-mode
                          :dyn-env '(after-switch-to-buffer-functions ;; prevent recursion
                                     (persp-add-buffer-on-find-file nil)
                                     persp-add-buffer-on-after-change-major-mode)
                          :hooks '(after-switch-to-buffer-functions)
                          :switch 'window))
  (efs-leader
   "l l" '(persp-switch :wk "switch persp")
   "l s" '(persp-save-state-to-file :wk "save all to file")
   "l S" '(persp-save-to-file-by-names :wk "save persp to file")
   "l L" '(persp-load-state-from-file :wk "load from file")
   "l x" '(efs--layouts-ts-kill :wk "kill layout")
   )
  )

(use-package todo-explorer
  :ensure (:host nil :repo "https://github.com/chrbirks/emacs-todo-explorer" :branch "main")
  :bind ("C-c t" . todo-explorer))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package claude-code-ide
  :ensure (:host github :repo "manzaltu/claude-code-ide.el")
  :commands (claude-code-ide-menu)
  :init
  (efs-leader
   "a c" '(claude-code-ide-menu :wk "claude code")))

(provide 'efs-misc)
;;; efs-misc.el ends here
