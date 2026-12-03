;;; efs-treesit.el --- tree-sitter setup, treesit-fold -*- lexical-binding: t; -*-

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; tree-sitter setup
(when (>= emacs-major-version 29)
  ;; Revisions are release tags (ABI 14 or lower where one exists, so they
  ;; also load with older libtree-sitter builds).  Emacs 30 only understands
  ;; the positional form with a tag or branch name: no :revision/:commit
  ;; keywords and no commit hashes.  Set tested 2026-11-28 with Emacs 30.2
  ;; (libtree-sitter 0.25.10) and Emacs 31.1.
  (setq treesit-language-source-alist
        '((bash       "https://github.com/tree-sitter/tree-sitter-bash" "v0.23.3")
          (elisp      "https://github.com/Wilfred/tree-sitter-elisp" "1.5.0")
          (go         "https://github.com/tree-sitter/tree-sitter-go" "v0.23.4")
          (javascript "https://github.com/tree-sitter/tree-sitter-javascript" "v0.23.1" "src")
          (json       "https://github.com/tree-sitter/tree-sitter-json" "v0.24.8")
          ;; No release tags in this repository (last commit 2021-12-16).
          (make       "https://github.com/alemuller/tree-sitter-make")
          (markdown   "https://github.com/ikatyang/tree-sitter-markdown" "v0.7.1")
          (python     "https://github.com/tree-sitter/tree-sitter-python" "v0.23.6")
          (rust       "https://github.com/tree-sitter/tree-sitter-rust" "v0.23.3")
          (toml       "https://github.com/tree-sitter/tree-sitter-toml" "v0.5.1")
          (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "v0.23.2" "typescript/src")
          ;; Emacs 30's typescript-ts-mode.el warns on load when tsx is missing.
          (tsx        "https://github.com/tree-sitter/tree-sitter-typescript" "v0.23.2" "tsx/src")
          ;; verilog-ts-mode (gmlarumbe) uses the SystemVerilog grammar.
          ;; All its tags are ABI 15 (needs libtree-sitter >= 0.25).
          (systemverilog "https://github.com/gmlarumbe/tree-sitter-systemverilog" "v0.5.0")
          ;; vhdl-ts-mode >= 0.4 needs the jpt13653903 grammar (not alemuller).
          (vhdl       "https://github.com/jpt13653903/tree-sitter-vhdl" "v2.0.3")
          (yaml       "https://github.com/ikatyang/tree-sitter-yaml" "v0.5.0")))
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
  ;; have no non-ts major mode to remap: Emacs 31 maps their files to
  ;; `*-ts-mode-maybe' through its autoloads, but Emacs 30's yaml-ts-mode and
  ;; typescript-ts-mode only add themselves to `auto-mode-alist' once loaded,
  ;; so these files open in fundamental-mode there.  Add the entries only
  ;; where Emacs lacks the `-maybe' wiring, and only when the grammar loads
  ;; (same pattern as the Verilog entry in efs-hdl.el).
  (dolist (remap '((sh-mode . bash-ts-mode)
                   (js-json-mode . json-ts-mode)
                   (python-mode . python-ts-mode)
                   (vhdl-mode . vhdl-ts-mode)))
    (add-to-list 'major-mode-remap-alist remap))
  (dolist (entry '((yaml "\\.ya?ml\\'" yaml-ts-mode yaml-ts-mode-maybe)
                   (typescript "\\.ts\\'" typescript-ts-mode typescript-ts-mode-maybe)))
    (pcase-let ((`(,lang ,regexp ,mode ,maybe) entry))
      (unless (fboundp maybe)
        (when (and (fboundp 'treesit-language-available-p)
                   (treesit-language-available-p lang))
          (add-to-list 'auto-mode-alist (cons regexp mode))))))

  ;; Helper function to install tree-sitter grammars
  (defun efs-install-tree-sitter-grammars ()
    "Install all configured tree-sitter grammars."
    (interactive)
    (mapc #'treesit-install-language-grammar
          '(bash elisp go javascript json make markdown python rust toml typescript tsx systemverilog vhdl yaml))
    (message "Tree-sitter grammars installation initiated. Check *Messages* for details."))

  ;; Check which grammars are available
  (defun efs-list-tree-sitter-grammars ()
    "List available and missing tree-sitter grammars."
    (interactive)
    (let ((languages '(bash elisp go javascript json make markdown python rust toml typescript tsx systemverilog vhdl yaml))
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

;; Variables of the faster treesit-fold indicators (see "Faster fringe
;; indicators" in the :config below), at top level so they are special.
(defvar efs-treesit-fold-fast-indicators t
  "Non-nil: refresh treesit-fold indicators with `efs--treesit-fold-refresh'.")

(defvar efs--treesit-fold-query-cache (make-hash-table :test #'equal)
  "Fold queries by (LANGUAGE . PATTERNS): a compiled query, or `failed'.")

(defvar efs--treesit-fold-clip nil
  "(START . END) while `efs--treesit-fold-refresh' creates overlays.")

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

  ;; Fold rules for the VHDL and SystemVerilog grammars installed above.
  ;; treesit-fold's own rule sets are written for other grammars (alemuller
  ;; VHDL, plain tree-sitter-verilog); a single unknown node type breaks the
  ;; whole fold query, so nothing folded in vhdl-ts-mode/verilog-ts-mode.
  (defun efs--treesit-fold-range-block (node offset)
    "Fold NODE between the end of its first line and the end of its
second-to-last line, so the header and the closing `end ...' line stay
visible.  For OFFSET see `treesit-fold-range-seq'."
    (let ((beg (treesit-fold--eol (treesit-node-start node)))
          (end (treesit-fold--last-eol (treesit-node-end node))))
      (when (< beg end)
        (treesit-fold--cons-add (cons beg end) offset))))

  (defun efs--treesit-fold-known-rules (lang rules)
    "Return RULES without the entries whose node type LANG's grammar lacks.
The systemverilog grammar is not pinned, so node types can come and go."
    (if (not (treesit-language-available-p lang))
        rules
      (seq-filter (lambda (rule)
                    (condition-case nil
                        (treesit-query-compile lang `((,(car rule)) @node) t)
                      (treesit-query-error nil)))
                  rules)))

  (setf (alist-get 'vhdl-ts-mode treesit-fold-range-alist)
        (efs--treesit-fold-known-rules
         'vhdl
         '((line_comment            . treesit-fold-range-lua-comment) ; needs `treesit-fold-line-comment-mode'
           (block_comment           . treesit-fold-range-block-comment)
           (entity_declaration      . efs--treesit-fold-range-block)
           (architecture_definition . efs--treesit-fold-range-block)
           (package_declaration     . efs--treesit-fold-range-block)
           (package_definition      . efs--treesit-fold-range-block) ; package body
           (component_declaration   . efs--treesit-fold-range-block)
           (type_declaration        . efs--treesit-fold-range-block) ; records, multi-line enums
           (subprogram_definition   . efs--treesit-fold-range-block) ; function/procedure bodies
           (process_statement       . efs--treesit-fold-range-block)
           (for_generate_statement  . efs--treesit-fold-range-block)
           (if_generate_statement   . efs--treesit-fold-range-block)
           (case_generate_statement . efs--treesit-fold-range-block))))

  (setf (alist-get 'verilog-ts-mode treesit-fold-range-alist)
        (efs--treesit-fold-known-rules
         'systemverilog
         '((one_line_comment              . treesit-fold-range-c-like-comment) ; needs `treesit-fold-line-comment-mode'
           (block_comment                 . treesit-fold-range-c-like-comment)
           (module_declaration            . efs--treesit-fold-range-block)
           (interface_declaration         . efs--treesit-fold-range-block)
           (package_declaration           . efs--treesit-fold-range-block)
           (class_declaration             . efs--treesit-fold-range-block)
           (function_declaration          . efs--treesit-fold-range-block)
           (task_declaration              . efs--treesit-fold-range-block)
           (class_constructor_declaration . efs--treesit-fold-range-block)
           (initial_construct             . efs--treesit-fold-range-block)
           (always_construct              . efs--treesit-fold-range-block)
           (generate_region               . efs--treesit-fold-range-block)
           (generate_block                . efs--treesit-fold-range-block)
           (list_of_port_declarations     . treesit-fold-range-seq)
           (list_of_port_connections      . treesit-fold-range-verilog-list))))

  ;; Faster fringe indicators.  `treesit-fold-indicators-refresh' runs on
  ;; every scroll step, window resize and edit.  As of treesit-fold cc1003b
  ;; it recompiles the fold query each time (about 16 ms for the
  ;; SystemVerilog rules above), captures over the whole buffer, and creates
  ;; one overlay per line of every visible foldable node, with a loop that
  ;; is quadratic in the node's line count (about 350 ms per scroll step in
  ;; a 20000-line module; measured on Emacs 31.1).  The advice below keeps
  ;; the package's logic but reuses the compiled query, captures only
  ;; around the window, and creates indicator overlays only for lines near
  ;; the window, in linear time.  Derived from treesit-fold cc1003b's
  ;; `treesit-fold-indicators-refresh' and
  ;; `treesit-fold-indicators--create-overlays': re-check both after a
  ;; treesit-fold update.  To get the package's own code back (takes
  ;; effect immediately): (setq efs-treesit-fold-fast-indicators nil)
  (defun efs--treesit-fold-query (language patterns)
    "Compiled query for PATTERNS in LANGUAGE, or nil if it does not compile.
Both outcomes are cached, so a rule list that does not fit the grammar
costs one hash lookup per refresh."
    (let* ((key (cons language patterns))
           (query (gethash key efs--treesit-fold-query-cache)))
      (unless query
        (setq query (condition-case nil
                        (treesit-query-compile language patterns t)
                      (error 'failed)))
        (puthash key query efs--treesit-fold-query-cache))
      (unless (eq query 'failed) query)))

  (defun efs--treesit-fold-clip-end (wstart)
    "A position at or below the real end of the selected window.
Go twice as many lines down from WSTART as the window can show in the
buffer's default line height (`window-screen-lines', so a reduced text
scale is covered), not counting lines hidden by closed folds.
`window-end' is not used: inside `window-scroll-functions' it can still
hold the previous window end, which after a jump up the buffer would
make the clip range span everything in between."
    (save-excursion
      (goto-char wstart)
      (let ((n (* 2 (max 1 (ceiling (window-screen-lines))))))
        (while (and (> n 0) (not (eobp)))
          (forward-line 1)
          (while (and (not (eobp)) (invisible-p (point)))
            (goto-char (next-single-char-property-change (point) 'invisible)))
          (setq n (1- n))))
      (point)))

  (defun efs--treesit-fold-refresh ()
    "`treesit-fold-indicators-refresh' limited to the selected window."
    (when (and (ignore-errors (treesit-buffer-root-node)) treesit-fold-indicators-mode)
      ;; Expansion of `treesit-fold--ensure-ts'.
      (if (not (treesit-fold-ready-p))
          (user-error "Ignored, no tree-sitter parser in current buffer")
        (let* ((mode-ranges (alist-get major-mode treesit-fold-range-alist))
               (patterns (seq-mapcat (lambda (fold-range) `((,(car fold-range)) @name))
                                     mode-ranges))
               (node (ignore-errors (treesit-buffer-root-node)))
               (query (and node patterns
                           (efs--treesit-fold-query (treesit-node-language node) patterns)))
               (wstart (window-start))
               (wend (and query (efs--treesit-fold-clip-end wstart)))
               ;; Widened by one position on each side: the capture
               ;; returns nodes overlapping [BEG, END), the window filter
               ;; also keeps nodes ending at WSTART or starting at WEND.
               (nodes-to-fold (and query
                                   (treesit-query-capture node query
                                                          (max (point-min) (1- wstart))
                                                          (min (point-max) (1+ wend)))))
               (nodes-to-fold
                (cl-remove-if-not (lambda (node)
                                    (ignore-errors
                                      (treesit-fold-indicators--within-window (cdr node) wend wstart)))
                                  nodes-to-fold))
               (nodes-to-fold
                (cl-remove-if (lambda (node)
                                (treesit-fold--non-foldable-node-p (cdr node) mode-ranges))
                              nodes-to-fold)))
          (when nodes-to-fold
            (treesit-fold-indicators--remove-ovs)
            (let ((efs--treesit-fold-clip (cons wstart wend)))
              (mapc #'treesit-fold-indicators--create (mapcar #'cdr nodes-to-fold)))
            (run-hooks 'treesit-fold-indicators-refresh-hook))))))

  (defun efs--treesit-fold-refresh-advice (orig &rest args)
    "Around advice for `treesit-fold-indicators-refresh' (ORIG, ARGS)."
    (if efs-treesit-fold-fast-indicators
        (efs--treesit-fold-refresh)
      (apply orig args)))

  (defun efs--treesit-fold-create-overlays-advice (orig beg end folded)
    "Around advice for `treesit-fold-indicators--create-overlays'.
While `efs--treesit-fold-clip' is set, create the overlays ORIG would
create for BEG..END (FOLDED as in ORIG), but only on lines that start
inside the clip range, each with the bitmap ORIG gives that line."
    (if (not efs--treesit-fold-clip)
        (funcall orig beg end folded)
      (let* ((cbeg (car efs--treesit-fold-clip))
             (cend (cdr efs--treesit-fold-clip))
             (head-bol (save-excursion (goto-char beg) (line-beginning-position)))
             ;; Last line ORIG visits: the one holding END, or the one
             ;; before it when END is on the empty line at `point-max'.
             (last-bol (save-excursion
                         (goto-char end)
                         (when (and (eobp) (bolp) (> (point) head-bol)) (forward-line -1))
                         (line-beginning-position)))
             (multi (> last-bol head-bol))
             ov-lst)
        (unless (= beg (point-max))
          (save-excursion
            (goto-char (max beg cbeg))
            (while (and (<= (line-beginning-position) (min end cend)) (not (eobp)))
              (let ((bol (line-beginning-position))
                    (ov (treesit-fold-indicators--create-overlay-at-point)))
                ;; ORIG leaves the overlay of a one-line range without a bitmap.
                (when multi
                  (treesit-fold-indicators--active-ov
                   folded ov
                   (cond ((= bol head-bol) (if folded 'treesit-fold-indicators-fr-plus
                                             'treesit-fold-indicators-fr-minus-tail))
                         ((= bol last-bol) (treesit-fold-indicators--get-end-fringe))
                         (t 'treesit-fold-indicators-fr-center))))
                (push ov ov-lst))
              (forward-line 1))))
        (nreverse ov-lst))))

  (with-eval-after-load 'treesit-fold-indicators
    (advice-add 'treesit-fold-indicators-refresh :around #'efs--treesit-fold-refresh-advice)
    (advice-add 'treesit-fold-indicators--create-overlays :around
                #'efs--treesit-fold-create-overlays-advice))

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
