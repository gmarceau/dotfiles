;;; review.el --- Reviewing agent-generated changes: diff-hl, ECA, hunk-notes  -*- lexical-binding: t -*-

;; The block below is the Install section of the package's README,
;; verbatim; keep the two identical.  Everything else (keys, colors,
;; hunk-notes options) is set by the package when it loads:
;; https://github.com/gmarceau/emacs-bagatelle--eca-diff-hl-hunk-notes

(use-package diff-hl
  :demand t)

(use-package eca
  :defer t)

(use-package hunk-notes
  :vc (:url "https://github.com/ArthurHeymans/emacs-hunk-notes" :rev :newest)
  :demand t)

(use-package bagatelle--eca-diff-hl-hunk-notes
  :vc (:url "https://github.com/gmarceau/emacs-bagatelle--eca-diff-hl-hunk-notes"
       :branch "initial-import" :rev :newest)
  :demand t
  :after (diff-hl hunk-notes))

;;; review.el ends here
