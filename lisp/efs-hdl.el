;;; efs-hdl.el --- HDL: Verilog, VHDL, vhdl-ts, TCL helpers -*- lexical-binding: t; -*-

;; ModelSim .do scripts, Quartus project files and low-power format files
;; are TCL. (.sdc/.qsf/.xdc get the fpga package's modes, .tcl is built in.)
(add-to-list 'auto-mode-alist '("\\.do\\'"  . tcl-mode))
(add-to-list 'auto-mode-alist '("\\.qpf\\'" . tcl-mode))
(add-to-list 'auto-mode-alist '("\\.upf\\'" . tcl-mode))
;; Verilog filelist formats - plain text, conf-unix-mode is closest fit
(add-to-list 'auto-mode-alist '("\\.f\\'"   . conf-unix-mode))
(add-to-list 'auto-mode-alist '("\\.scr\\'" . conf-unix-mode))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Verilog settings
(use-package verilog-mode
  :ensure nil ;; verilog-mode is a native package
  :defer t
  :custom
  ;; Disable hdl_checker; verible-verilog-ls is registered below.
  (lsp-clients-verilog-executable nil)
  :config
  (setq verilog-auto-delete-trailing-whitespace t
        verilog-highlight-grouping-keywords nil
        verilog-highlight-p1800-keywords t
        verilog-highlight-modules t
        verilog-tab-always-indent t
        verilog-indent-level 2
        verilog-indent-level-behavioral 2
        verilog-indent-level-declaration 2
        verilog-indent-level-module 2
        verilog-indent-level-directive 2
        verilog-cexp-indent 4
        verilog-auto-lineup (quote all)
        verilog-auto-endcomments t
        verilog-auto-newline nil ;; Disable auto-newline on semicolon in Verilog
        ;; verilog-linter "verilator -sv --lint-only -Wall --cdc --default-language 1800-2012"
        ;; verilog-linter "verilator -sv --lint-only -Wall --cdc +1800-2012ext+sv"
        )
  ;; Use 'verilator_bin' instead of 'verilator' which throws errors
  (setq
   ;; Include paths for project-specific headers (customize as needed)
   ;; flycheck-verilator-include-path '("./include" "../common/include")
   flycheck-verilog-verilator-executable "verilator_bin")

  ;; Set up verible-verilog-ls LSP server. Serves both verilog-mode and
  ;; verilog-ts-mode (the latter is registered further down in this file).
  ;; Deferred until lsp-mode loads: verilog-mode is built in and can load while
  ;; Elpaca is still installing lsp-mode, where a plain `require' would fail.
  (with-eval-after-load 'lsp-mode
    (add-to-list 'lsp-language-id-configuration '(verilog-mode    . "verilog"))
    (add-to-list 'lsp-language-id-configuration '(verilog-ts-mode . "verilog"))
    (lsp-register-client
     (make-lsp-client :new-connection (lsp-stdio-connection "verible-verilog-ls")
                      :major-modes '(verilog-mode verilog-ts-mode)
                      :server-id 'verible-ls)))

  ;; lsp-mode's :hook in efs-lsp.el already declares (verilog-mode . lsp-deferred);
  ;; do not also add (add-hook 'verilog-mode-hook 'lsp) here - that would start
  ;; LSP twice for every Verilog buffer.
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; verilog-ts-mode + verilog-ext (gmlarumbe)
;; verilog-ts-mode is a tree-sitter-based Verilog/SystemVerilog major mode.
;; verilog-ext layers hierarchy navigation, capf, formatter wrappers, better
;; imenu, and HDL-aware compilation regexes on top of either verilog-mode or
;; verilog-ts-mode.
;;
;; Both packages REQUIRE the `systemverilog' tree-sitter grammar
;; (gmlarumbe/tree-sitter-systemverilog). Without it, `verilog-ts-mode'
;; activates without a parser, and `verilog-ext-mode' errors in its hooks
;; (`verilog-ext-scan-buffer-modules' → `treesit-buffer-root-node').
;;
;; To install:  M-x efs-install-tree-sitter-grammars   (or `SPC a t i')
;; then restart Emacs. Until that's done, the guards below keep `.sv'/`.v'
;; files in plain `verilog-mode' and skip `verilog-ext-mode' activation.

(defun efs--systemverilog-grammar-available-p ()
  "Non-nil if the `systemverilog' tree-sitter grammar is loadable."
  (and (fboundp 'treesit-language-available-p)
       (treesit-language-available-p 'systemverilog)))

(use-package verilog-ts-mode
  :ensure t
  :defer t
  :init
  ;; Same indentation as the verilog-mode settings above (default is 4).
  (setq verilog-ts-indent-level 2)
  ;; .v .sv .dv .pv, headers (.vh .svh ...) and assertions (.sva) go to
  ;; verilog-ts-mode when the systemverilog grammar is installed, otherwise
  ;; to plain verilog-mode.
  (add-to-list 'auto-mode-alist
               (cons "\\.[dsp]?va?h?\\'"
                     (if (efs--systemverilog-grammar-available-p)
                         'verilog-ts-mode
                       'verilog-mode))))

(defun efs--maybe-enable-verilog-ext ()
  "Enable `verilog-ext-mode' only if its tree-sitter dep is present."
  (when (efs--systemverilog-grammar-available-p)
    (verilog-ext-mode 1)))

(use-package verilog-ext
  :ensure t
  ;; verilog-ts-mode derives from verilog-mode, so this one hook covers both
  ;; (and the guard inside no-ops when the grammar is missing).
  :hook ((verilog-mode . efs--maybe-enable-verilog-ext))
  :init
  ;; Pick which verilog-ext features to enable. `lsp' is omitted because
  ;; we already register `verible-verilog-ls' manually above. `time-stamp'
  ;; is omitted because verilog-mode's built-in `verilog-modify-date-on-saving'
  ;; already handles header timestamps and the two conflict. `formatter' is
  ;; omitted because the apheleia entry for verible is defined below.
  (setq verilog-ext-feature-list
        '(font-lock xref capf hierarchy navigation template
          compilation imenu which-func hideshow
          ports flycheck beautify))
  :config
  ;; verilog-ext-mode-setup also touches tree-sitter; only run when ready.
  (when (efs--systemverilog-grammar-available-p)
    (verilog-ext-mode-setup)))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; tree-sitter for Verilog
;; Configure tree-sitter for enhanced syntax highlighting while keeping LSP for intelligence
;; (use-package verilog-mode
;;   :hook
;;   ;; Enable tree-sitter for better syntax highlighting
;;   ((verilog-mode . (lambda ()
;;                      (when (and (fboundp 'treesit-available-p)
;;                                (treesit-available-p)
;;                                (treesit-language-available-p 'verilog))
;;                        ;; Use tree-sitter for font-lock (syntax highlighting)
;;                        (treesit-parser-create 'verilog)
;;                        (setq-local treesit-font-lock-feature-list
;;                                    '((comment definition)
;;                                      (keyword string type)
;;                                      (assignment attribute constant number)
;;                                      (bracket delimiter error operator)))
;;                        (setq-local treesit-font-lock-level 3)
;;                        (treesit-major-mode-setup))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Custom vhdl-mode settings
(use-package vhdl-mode
  :ensure nil ;; vhdl-mode is a native package
  :defer t
  :hook
  ((vhdl-mode . lsp-deferred)
   ;; Consider underscores as part of word in vhdl-mode
   (vhdl-mode . (lambda ()
                  (modify-syntax-entry ?_ "w"))))
  :init
  ;; Set before vhdl-mode loads: several of these (e.g. `vhdl-standard')
  ;; are used to build keyword/template tables when the library is loaded.
  (setq vhdl-array-index-record-field-in-sensitivity-list t
        vhdl-compiler "GHDL"
        vhdl-default-library "work"
        vhdl-hideshow-menu t
        vhdl-index-menu t ; Build file index for imenu when opened
        vhdl-intelligent-tab nil
        vhdl-makefile-default-targets (quote ("all" "clean" "library"))
        vhdl-source-file-menu t ; Add menu of all source files in current directory
        vhdl-speedbar-auto-open nil
        vhdl-speedbar-display-mode (quote files)
        vhdl-stutter-mode t ; Enable ".." -> "=>" and other shortcuts
        vhdl-use-direct-instantiation (quote standard) ; Only use direct instantiation of VHDL standard allows it (from '93)
        vhdl-end-comment-column 1000
        vhdl-standard '(8 nil)
        flycheck-vhdl-ghdl-executable "/usr/bin/ghdl"
        flycheck-ghdl-ieee-library "synopsys" ;;"standard"
        flycheck-ghdl-language-standard "08"
        ;; flycheck-ghdl-workdir "~/projects/vhdl"  ; Set project-specific work directory if needed
        ))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Setup for VHDL language server: Rust VHDL-LS (vhdl_ls must be on PATH,
;; otherwise set `lsp-vhdl-server-path').
(setq lsp-vhdl-server 'vhdl-ls)

;; vhdl_ls (>= 0.87) sends hover/doc fragments as pseudo-VHDL such as
;; "port clk : in std_logic;".  That is not a legal standalone construct, so
;; the tree-sitter parser yields an ERROR node and vhdl-ts-mode only paints
;; its red error underline.  lsp-mode prefers the buffer's own major mode
;; (vhdl-ts-mode) when fontifying such fragments - use the regexp-based
;; vhdl-mode instead, which highlights fragments fine.
(with-eval-after-load 'lsp-mode
  (define-advice lsp--fontlock-with-mode (:filter-args (args) efs--vhdl-doc-use-vhdl-mode)
    "Fontify VHDL doc fragments with `vhdl-mode' instead of `vhdl-ts-mode'."
    (if (eq (cadr args) 'vhdl-ts-mode)
        (list (car args) 'vhdl-mode)
      args)))

;; Same for ```vhdl fenced blocks (completion docs): markdown-mode would
;; otherwise pick vhdl-ts-mode via `major-mode-remap-alist'.
(with-eval-after-load 'markdown-mode
  (add-to-list 'markdown-code-lang-modes '("vhdl" . vhdl-mode)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; VHDL Tree-Sitter Mode
;; Provides enhanced syntax highlighting and parsing for VHDL files
;; Choose one of the three configuration options below:

;; OPTION 1: Theme-based (Recommended) - Uses your color theme's defaults
;; Uncomment this for consistent colors with your theme
;; (use-package vhdl-ts-mode
;;   :config
;;   (setq vhdl-ts-indent-level 2))

;; OPTION 2: Minimal custom faces - Only highlights key structural elements
;; Uncomment this block and comment out Option 1 if you want subtle enhancements
;; (use-package vhdl-ts-mode
;;   :custom-face
;;   (vhdl-ts-font-lock-entity-face           ((t (:inherit font-lock-type-face :weight bold))))
;;   (vhdl-ts-font-lock-instance-face         ((t (:inherit font-lock-variable-name-face :weight bold))))
;;   (vhdl-ts-font-lock-port-connection-face  ((t (:inherit font-lock-constant-face))))
;;   (vhdl-ts-font-lock-translate-off-face    ((t (:inherit shadow :background unspecified))))
;;   :config
;;   (setq vhdl-ts-indent-level 2))

;; OPTION 3: Full custom faces - Maximum visual distinction (original configuration)
;; Uncomment this block and comment out Option 1 if you want all custom colors
(use-package vhdl-ts-mode
  :defer t ;; reached through `major-mode-remap-alist' (efs-treesit.el)
  :custom-face
  (vhdl-ts-font-lock-then-face             ((t (:foreground "#4c8dc8"))))
  (vhdl-ts-font-lock-punctuation-face      ((t (:foreground "burlywood"))))
  (vhdl-ts-font-lock-operator-face         ((t (:inherit vhdl-ts-font-lock-punctuation-face))))
  (vhdl-ts-font-lock-parenthesis-face      ((t (:foreground "dark goldenrod"))))
  (vhdl-ts-font-lock-brackets-content-face ((t (:foreground "yellow green"))))
  (vhdl-ts-font-lock-port-connection-face  ((t (:foreground "bisque2"))))
  (vhdl-ts-font-lock-entity-face           ((t (:foreground "green1"))))
  (vhdl-ts-font-lock-instance-face         ((t (:foreground "medium spring green"))))
  (vhdl-ts-font-lock-instance-lib-face     ((t (:foreground "gray70"))))
  (vhdl-ts-font-lock-translate-off-face    ((t (:background "gray20"))))
  :config
  (setq vhdl-ts-indent-level 2))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; vhdl-ext (gmlarumbe) - VHDL counterpart of verilog-ext.
;; Hierarchy navigation, entity/architecture jump, capf, project commands.

(use-package vhdl-ext
  :ensure t
  :after vhdl-ts-mode
  ;; vhdl-ts-mode derives from vhdl-mode, so this one hook covers both.
  :hook ((vhdl-mode . vhdl-ext-mode))
  :init
  ;; `time-stamp' omitted: conflicts with vhdl-mode's built-in
  ;; `vhdl-modify-date-on-saving' (warning: "vhdl-ext-time-stamp
  ;; incompatible with 'vhdl-modify-date-on-saving'.  Disable one of both.").
  (setq vhdl-ext-feature-list
        '(font-lock xref capf hierarchy navigation template
          compilation imenu which-func hideshow
          ports flycheck beautify))
  :config
  (vhdl-ext-mode-setup))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; psl-ts-mode - Major mode for PSL
;; Only for VHDL variant and in separate .psl files

(use-package psl-ts-mode
  ;; :load-path "/home/cbs/github/psl-ts-mode"
  :ensure (:host github :repo "chrbirks/psl-ts-mode" :branch "develop")
  :init
  ;; Build the grammar (`psl-ts-mode-install-grammar') from the same branch as
  ;; the mode in :ensure above; the default branch's grammar lags behind and
  ;; rejects some of the mode's font-lock queries.  Change both together.
  (setq psl-ts-mode-grammar-source
        '("https://github.com/chrbirks/psl-ts-mode" "develop" "tree-sitter-psl/src"))
  :commands (psl-ts-mode-install-grammar)
  :hook (psl-ts-mode . flycheck-mode)
  :mode "\\.psl\\'")


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; fpga (gmlarumbe) - Vivado/Quartus/Yosys/Cadence project utilities and
;; vendor-specific major modes for .qsf, .xdc, .sdc, .ys, .gn, .vsif files.
;; The package's own autoloads register the file-extension mode mappings,
;; so `:defer t' is enough - opening a matching file or running a real
;; `fpga-*' command (e.g. `M-x fpga-altera-quartus-shell') triggers load.

(use-package fpga
  :ensure t
  :defer t
  :init
  ;; Not on PATH, so the defcustom's `executable-find' default is nil.
  (setq fpga-altera-quartus-bin "/mnt/storage/opt/quartus_26.3.0.114/quartus/linux64/quartus_sh"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; SystemRDL mode for .rdl files (lisp/external/systemrdl-mode.el)
(add-to-list 'load-path (expand-file-name "lisp/external" user-emacs-directory))
(autoload 'systemrdl-mode "systemrdl-mode" "Major mode for SystemRDL files." t)
(add-to-list 'auto-mode-alist '("\\.rdl\\'" . systemrdl-mode))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Explicit async formatting via apheleia (never on save)

(use-package apheleia
  :ensure t
  :defer t
  :diminish apheleia-mode
  :config
  ;; verible-verilog-format for SystemVerilog (read stdin, write stdout)
  (push '(verible-verilog-format . ("verible-verilog-format" "-"))
        apheleia-formatters)
  (push '(verilog-mode    . verible-verilog-format) apheleia-mode-alist)
  (push '(verilog-ts-mode . verible-verilog-format) apheleia-mode-alist)
  ;; rust_hdl provides formatting via `vhdl_lang --format <FILE>' (writes to
  ;; stdout). `input' is a temporary copy of the buffer, so unsaved changes
  ;; are formatted too. NOTE: marked experimental upstream.
  (push '(vhdl-lang-format . ("vhdl_lang" "--format" input))
        apheleia-formatters)
  (push '(vhdl-mode    . vhdl-lang-format) apheleia-mode-alist)
  (push '(vhdl-ts-mode . vhdl-lang-format) apheleia-mode-alist)
  ;; NOTE: apheleia-global-mode is intentionally NOT enabled - formatting must
  ;; only happen on explicit user invocation (`SPC = =`), never on save.
  )

(defun efs-format-buffer ()
  "Format buffer.
Uses apheleia if a formatter is configured for the current major mode,
otherwise falls back to `lsp-format-buffer'."
  (interactive)
  (require 'apheleia)
  (let ((formatter (alist-get major-mode apheleia-mode-alist)))
    (cond
     (formatter
      (apheleia-format-buffer (if (listp formatter) formatter (list formatter))))
     ((bound-and-true-p lsp-mode)
      (lsp-format-buffer))
     (t (message "No formatter available for %s" major-mode)))))

(efs-leader
  "= =" '(efs-format-buffer :wk "format buffer (apheleia/lsp)"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Compilation-mode error regexes for HDL toolchains.
;; Lets `M-x compile' / `next-error' / `previous-error' jump to the right
;; line for output from Verilator, Verible-lint, GHDL, Vivado, and Quartus.

(with-eval-after-load 'compile
  (dolist (entry
           '((efs-verilator-error
              "%Error\\(?:-[A-Z0-9]+\\)?: \\([^:]+\\):\\([0-9]+\\):\\(?:\\([0-9]+\\):\\)?" 1 2 3 2)
             (efs-verilator-warning
              "%Warning\\(?:-[A-Z0-9]+\\)?: \\([^:]+\\):\\([0-9]+\\):\\(?:\\([0-9]+\\):\\)?" 1 2 3 1)
             (efs-verible-lint
              "^\\([^:]+\\):\\([0-9]+\\):\\([0-9]+\\): " 1 2 3)
             (efs-ghdl
              "^\\([^:]+\\):\\([0-9]+\\):\\([0-9]+\\):\\(?:[a-z]+:\\)? " 1 2 3)
             (efs-vivado-error
              "^ERROR: \\[[^]]+\\] \\([^:]+\\):\\([0-9]+\\)" 1 2 nil 2)
             (efs-vivado-warning
              "^WARNING: \\[[^]]+\\] \\([^:]+\\):\\([0-9]+\\)" 1 2 nil 1)
             (efs-quartus-error
              "^Error[^:]*: \\(?:.*: \\)?\\([^(]+\\)(\\([0-9]+\\))" 1 2 nil 2)))
    (add-to-list 'compilation-error-regexp-alist (car entry))
    (add-to-list 'compilation-error-regexp-alist-alist entry)))

(provide 'efs-hdl)
;;; efs-hdl.el ends here
