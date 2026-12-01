;;; early-init.el --- Settings needed before packages and the first frame  -*- lexical-binding: t -*-

;; Emacs reads this from ~/.emacs.d/early-init.el, which is a symlink to
;; this file (see README.md).

(defvar dotfiles-early-init-loaded t
  "Non-nil once this file has run; core.el warns when it hasn't.")

;; Log native-compiler warnings instead of popping up *Warnings*
(setq native-comp-async-report-warnings-errors 'silent)

;; lsp-mode reads this when it is compiled, so it must be set before packages load.
(setenv "LSP_USE_PLISTS" "true")

;; Workaround: native compilation fails with
;; "clang: error: invalid version number in '-mmacosx-version-min=18.0'".
;; The libgccjit bundled in Emacs.app guesses the macOS version as Darwin
;; major - 9, so Darwin 27 gives 18.0. GCC fixed the guess in commit
;; dc301f9b3da5 (gcc/config/darwin-driver.cc). Still needed with Emacs.app
;; 31.1 on Darwin 27 (checked 2026-12-01); remove once Emacs.app bundles a
;; fixed libgccjit.
;; https://qiita.com/ma0001/items/6b69fc75883d7c274d7e
(when (eq system-type 'darwin)
  (setenv "MACOSX_DEPLOYMENT_TARGET" "27.0"))

;; Set before the first frame is drawn, so it opens without a toolbar and
;; at its final size.  The default face in custom.el still sets the font.
;; `tool-bar-mode' may not be defined yet: use the frame parameter, and
;; preset the variable so the mode is off once tool-bar.el loads.
(push '(tool-bar-lines . 0) default-frame-alist)
(setq tool-bar-mode nil)
(push '(font . "Menlo-18") default-frame-alist)

(with-eval-after-load 'package
  (add-to-list 'package-archives
               '("melpa-stable" . "https://stable.melpa.org/packages/") t)
  (add-to-list 'package-archives
               '("melpa" . "https://melpa.org/packages/") t))
