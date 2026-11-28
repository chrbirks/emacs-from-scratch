;;; efs-lsp.el --- LSP, lsp-ui, lsp-treemacs, lsp-pyright, flycheck -*- lexical-binding: t; -*-

(use-package lsp-mode
  :defer t
  :commands (lsp lsp-deferred lsp-mode)
  ;; verilog-ts-mode is a derived child of verilog-mode, so this single
  ;; verilog-mode hook fires in both - and in the no-grammar fallback where
  ;; files stay in plain verilog-mode. Listing verilog-ts-mode too would start
  ;; LSP twice.
  :hook ((verilog-mode . lsp-deferred)
         (lsp-mode . lsp-enable-which-key-integration))
  :init
  (setq lsp-keymap-prefix "C-c l")  ;; Or 'C-l', 's-l'
  :config
  ;; Optimize parameters for lsp-mode
  (setq lsp-enable-file-watchers t
        lsp-file-watch-threshold 100000000
        read-process-output-max (* 1024 1024) ;; 1mb
        lsp-idle-delay 0.500)
  ;; Do not watch FPGA tool build/output directories (Vivado, Quartus,
  ;; ModelSim/Questa, cocotb). Same regexp format as the built-in entries.
  (dolist (dir '(".Xil" "xsim.dir" "db" "qdb" "incremental_db" "output_files"
                 "sim_build" "work"))
    (add-to-list 'lsp-file-watch-ignored-directories
                 (concat "[/\\\\]" (regexp-quote dir) "\\'")))
  ;; Other lsp settings
  (setq ; Show info box
        lsp-ui-doc-enable t
        lsp-ui-doc-show-with-cursor nil
        lsp-ui-doc-show-with-mouse t
        lsp-ui-doc-header t
        lsp-ui-doc-include-signature t
        lsp-ui-doc-position 'at-point; 'top, 'bottom or 'at-point
        lsp-ui-doc-alignment 'window ; 'frame or 'window
        lsp-ui-doc-border "white"
        lsp-ui-doc-max-height 8
        lsp-ui-doc-use-childframe t
        lsp-ui-doc-use-webkit nil ;; Use lsp-ui-doc-webkit only in GUI. Requires compiling --with-xwidgets
        ; Show info from selected line on the same line
        lsp-ui-sideline-enable nil
        lsp-ui-sideline-show-symbol t
        lsp-ui-sideline-ignore-duplicate t
        lsp-ui-sideline-show-code-actions nil ; Show all possible LSP actions such as renaming, type casting, etc.
        ; Enable lenses
        lsp-lens-enable t
        lsp-lens-place-position 'above-line
        ; Eldoc
        lsp-eldoc-enable-hover nil ; Show LSP info in minibuffer?
        lsp-eldoc-render-all t
        ; Modeline
        lsp-modeline-workspace-status-enable t
        lsp-modeline-code-actions-enable t
        lsp-modeline-diagnostics-enable t
        lsp-modeline-diagnostics-scope :workspace ; :file, :workspace (project) or :global
        ; Auto completion
        lsp-completion-enable t
        lsp-completion-provider :none ;; corfu is the UI; do not set up company
        lsp-completion-show-kind t
        lsp-completion-show-detail t
        lsp-completion-enable-additional-text-edit nil
        lsp-enable-snippet t
        ; Headerline
        lsp-headerline-breadcrumb-enable t
        ; SignatureHelp
        lsp-signature-auto-activate t
        lsp-signature-render-documentation t
        lsp-signature-function 'lsp-signature-posframe ; Use posframe with SignatureHelp. default: lsp-lv-message
        ; Other options
        lsp-enable-symbol-highlighting nil
        lsp-ui-imenu-enable t
        lsp-enable-imenu t
        lsp-ui-imenu-auto-refresh t
        lsp-ui-peek-enable t
        lsp-ui-peek-always-show nil
        lsp-ui-flycheck-list-position 'bottom
        lsp-auto-configure t ; auto-configure lsp-ui etc.
        lsp-auto-guess-root nil
        lsp-enable-indentation t
        lsp-enable-on-type-formatting nil
        lsp-enable-xref t
        lsp-log-io nil ; log all messages to *lsp-log* for debugging
        lsp-server-trace nil ; request tracing on the server side
        )
  (add-hook 'lsp-managed-mode-hook #'lsp-modeline-diagnostics-mode))

;; Use orderless (instead of lsp-mode's passthrough style) for LSP
;; completion candidates. `lsp-completion-mode' installs its buffer-local
;; `lsp-capf' entry before running this hook, so this overrides it.
(defun efs--lsp-completion-use-orderless ()
  (when lsp-completion-mode
    (setf (alist-get 'lsp-capf completion-category-defaults)
          '((styles orderless)))))
(add-hook 'lsp-completion-mode-hook #'efs--lsp-completion-use-orderless)

;; Diminish lsp-lens-mode
(with-eval-after-load 'lsp-lens
  (diminish 'lsp-lens-mode))

(use-package lsp-ui
  :commands lsp-ui-mode
  :hook (lsp-mode . lsp-ui-mode))

(use-package lsp-treemacs
  :commands (lsp-treemacs-errors-list lsp-treemacs-symbols lsp-treemacs-references
             lsp-treemacs-implementations lsp-treemacs-call-hierarchy
             lsp-treemacs-type-hierarchy)
  :custom
  ;; Only show active project in error list
  (lsp-treemacs-error-list-current-project-only t))

(use-package lsp-pyright
  :ensure t
  ;; python-ts-mode (via `major-mode-remap-alist') only runs
  ;; `python-base-mode-hook', not `python-mode-hook'.
  :hook (python-base-mode . (lambda ()
                         (require 'lsp-pyright)
                         (lsp-deferred))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun efs--toggle-flycheck-error-list ()
  "Toggle flycheck's error list window.
If the error list is visible, hide it.  Otherwise, show it."
  (interactive)
  (require 'flycheck)
  (if-let* ((window (flycheck-get-error-list-window)))
      (save-selected-window (quit-window nil window))
    (let ((display-buffer-alist
           '(("^\\*Flycheck errors\\*$"
              (display-buffer-in-side-window)
              (side . bottom)
              (window-height . 0.15)))))
      (flycheck-list-errors))))

(use-package flycheck
  :ensure t
  :defer t
  :diminish flycheck-mode
  :commands (flycheck-next-error flycheck-previous-error flycheck-list-errors)
  :init
  ;; Only run flycheck on buffer save and enabling of flycheck mode - not while writing text. Increases LSP performance.
  ;; (setq flycheck-check-syntax-automatically '(save mode-enabled))
  (efs-leader
    "e n" '(flycheck-next-error :wk "next error")
    "e p" '(flycheck-previous-error :wk "previous error")
    "e l" '(efs--toggle-flycheck-error-list :wk "list errors")
    "e L" '(lsp-treemacs-errors-list :wk "lsp list errors")))

(provide 'efs-lsp)
;;; efs-lsp.el ends here
