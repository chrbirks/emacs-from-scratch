;;; efs-treesit.el --- tree-sitter setup, treesit-fold -*- lexical-binding: t; -*-

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; tree-sitter setup
(when (>= emacs-major-version 29)
  (setq treesit-language-source-alist
        '((bash       "https://github.com/tree-sitter/tree-sitter-bash")
          (elisp      "https://github.com/Wilfred/tree-sitter-elisp")
          (go         "https://github.com/tree-sitter/tree-sitter-go")
          (javascript "https://github.com/tree-sitter/tree-sitter-javascript" "master" "src")
          (json       "https://github.com/tree-sitter/tree-sitter-json")
          (make       "https://github.com/alemuller/tree-sitter-make")
          (markdown   "https://github.com/ikatyang/tree-sitter-markdown")
          (python     "https://github.com/tree-sitter/tree-sitter-python")
          (rust       "https://github.com/tree-sitter/tree-sitter-rust")
          (toml       "https://github.com/tree-sitter/tree-sitter-toml")
          (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
          ;; verilog-ts-mode (gmlarumbe) uses the SystemVerilog grammar.
          (systemverilog "https://github.com/gmlarumbe/tree-sitter-systemverilog")
          ;; vhdl-ts-mode >= 0.4 needs the jpt13653903 grammar (not alemuller).
          (vhdl       "https://github.com/jpt13653903/tree-sitter-vhdl" :revision "v2.0.3")
          (yaml       "https://github.com/ikatyang/tree-sitter-yaml")))
  ;; Prefer the grammars built from the sources above (in
  ;; <user-emacs-directory>/tree-sitter/) over the Guix system profile, so the
  ;; grammar versions are controlled here and match the installed major-mode
  ;; packages (e.g. vhdl-ts-mode >= 0.4 needs the jpt13653903 VHDL grammar
  ;; pinned above). guix-emacs.el adds $TREE_SITTER_GRAMMAR_PATH to
  ;; `treesit-extra-load-path' after treesit loads, and that list is searched
  ;; before the config directory. This hook is registered after Guix's, so it
  ;; runs later and wins.
  (with-eval-after-load 'treesit
    (let ((dir (expand-file-name "tree-sitter/" user-emacs-directory)))
      (setq treesit-extra-load-path
            (cons dir (delete dir treesit-extra-load-path)))))
  ;; Route major modes to their tree-sitter variants. YAML and TypeScript
  ;; need no entry: Emacs 31 maps their files to `*-ts-mode-maybe'.
  (dolist (remap '((sh-mode . bash-ts-mode)
                   (js-json-mode . json-ts-mode)
                   (python-mode . python-ts-mode)
                   (vhdl-mode . vhdl-ts-mode)))
    (add-to-list 'major-mode-remap-alist remap))

  ;; Helper function to install tree-sitter grammars
  (defun efs-install-tree-sitter-grammars ()
    "Install all configured tree-sitter grammars."
    (interactive)
    (mapc #'treesit-install-language-grammar
          '(bash elisp go javascript json make markdown python rust toml typescript systemverilog vhdl yaml))
    (message "Tree-sitter grammars installation initiated. Check *Messages* for details."))

  ;; Check which grammars are available
  (defun efs-list-tree-sitter-grammars ()
    "List available and missing tree-sitter grammars."
    (interactive)
    (let ((languages '(bash elisp go javascript json make markdown python rust toml typescript systemverilog vhdl yaml))
          (available '())
          (missing '()))
      (dolist (lang languages)
        (if (treesit-language-available-p lang)
            (push lang available)
          (push lang missing)))
      (message "Available grammars: %s\nMissing grammars: %s"
               (mapconcat #'symbol-name (nreverse available) ", ")
               (mapconcat #'symbol-name (nreverse missing) ", "))))
  )

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Tree-sitter enhanced packages
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; treesit-fold: Code folding using tree-sitter
(use-package treesit-fold
  :ensure (:type git :host github :repo "emacs-tree-sitter/treesit-fold")
  :diminish treesit-fold-mode
  :commands (treesit-fold-mode treesit-fold-indicators-mode)
  :init
  ;; Enable treesit-fold-mode and indicators in tree-sitter enabled modes.
  ;; (`treesit-fold-indicators-mode' also turns on `treesit-fold-mode'; both
  ;; turn themselves off again in buffers without a parser.)
  (dolist (hook '(bash-ts-mode-hook
                  typescript-ts-mode-hook
                  json-ts-mode-hook
                  python-ts-mode-hook
                  yaml-ts-mode-hook
                  vhdl-ts-mode-hook
                  verilog-mode-hook))
    (add-hook hook #'treesit-fold-mode)
    (add-hook hook #'treesit-fold-indicators-mode))

  ;; emacs-lisp-mode has no tree-sitter variant: create an elisp parser
  ;; first, then enable folding. Only in real `emacs-lisp-mode' buffers
  ;; (not derived modes such as *scratch*'s `lisp-interaction-mode', which
  ;; treesit-fold has no rules for).
  (defun efs--elisp-treesit-fold ()
    "Enable tree-sitter folding in `emacs-lisp-mode' if the elisp grammar exists."
    (when (and (eq major-mode 'emacs-lisp-mode)
               (treesit-language-available-p 'elisp))
      (treesit-parser-create 'elisp)
      (treesit-fold-indicators-mode 1)))
  (add-hook 'emacs-lisp-mode-hook #'efs--elisp-treesit-fold)

  ;; NOTE: VHDL is routed to vhdl-ts-mode by `major-mode-remap-alist' above.
  :config
  (require 'treesit-fold-indicators)

  ;; Enable treesit-fold indicators in the fringe
  (setq treesit-fold-indicators-fringe 'left-fringe)

  ;; Set priority for fringe overlay (default is 30)
  (setq treesit-fold-indicators-priority 100)

  ;; Debug function to check treesit-fold status
  (defun efs--debug-treesit-fold ()
    "Debug treesit-fold status in current buffer."
    (interactive)
    (message "Major mode: %s\nTreesit parser: %s\nTreesit-fold ready: %s\nTreesit-fold mode: %s\nTreesit-fold indicators: %s"
             major-mode
             (treesit-parser-list)
             (treesit-fold-ready-p)
             treesit-fold-mode
             treesit-fold-indicators-mode))

  ;; Evil integration keybindings
  (general-define-key
   :states '(normal visual)
   :keymaps 'treesit-fold-mode-map
   "za" 'treesit-fold-toggle
   "zc" 'treesit-fold-close
   "zo" 'treesit-fold-open
   "zC" 'treesit-fold-close-all
   "zO" 'treesit-fold-open-all
   "zr" 'treesit-fold-open-recursively
   "zR" 'treesit-fold-open-all
   "zm" 'treesit-fold-close-all)
  )

(provide 'efs-treesit)
;;; efs-treesit.el ends here
