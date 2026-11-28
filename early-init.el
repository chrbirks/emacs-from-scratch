;; -*- lexical-binding: t; -*-

(setq package-enable-at-startup nil)
;; Use plists for deserialization in lsp-mode
(setenv "LSP_USE_PLISTS" "true")

;; Do not collect garbage during startup. gcmh (lisp/efs-ui.el) takes over
;; once `elpaca-after-init-hook' runs.
(setq gc-cons-threshold most-positive-fixnum)

;; Frame setup before the first frame is drawn: no menu/tool/scroll bars,
;; 140x60 characters. Only applies to graphical frames.
(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)
(push '(width . 140) default-frame-alist)
(push '(height . 60) default-frame-alist)
(setq menu-bar-mode nil
      tool-bar-mode nil
      scroll-bar-mode nil)

;; Native compilation: Guix's Emacs ships with JIT compilation off, so
;; packages installed by Elpaca would only ever run byte-compiled. Compile
;; them in the background on first load and keep the .eln files in var/.
;; NOTE: the cache directory name must contain "eln-cache". Guix's Emacs
;; (emacs-native-comp-pin-packages.patch, `permit_swap_for_eln') only loads
;; an .eln whose path, after the prefix shared with the source file, starts
;; with lib/ or native-lisp/ or contains "eln-cache"; files compiled into
;; any other directory are written but never loaded.
(when (and (featurep 'native-compile)
           (fboundp 'startup-redirect-eln-cache))
  (setq native-comp-jit-compilation t)
  (startup-redirect-eln-cache
   (expand-file-name "var/eln-cache/" user-emacs-directory)))
