;;; review.el --- Reviewing agent-generated changes: diff-hl, ECA, hunk-notes  -*- lexical-binding: t -*-

;; It holds every setting Customize can set (options, faces); the package
;; itself sets the keys and the behavior when it loads.  The block below
;; is the Install block of the package's README, verbatim; keep the two
;; identical:
;; https://github.com/gmarceau/emacs-bagatelle--eca-diff-hl-hunk-notes

(use-package diff-hl
  :demand t
  :custom-face
  ;; Solid, bright fringe bars, for a dark background.  The foreground
  ;; is the outline of a bar and the background is its fill.
  (diff-hl-insert ((t (:foreground "#50fa7b" :background "#50fa7b"))))
  (diff-hl-delete ((t (:foreground "#ff5555" :background "#ff5555"))))
  (diff-hl-change ((t (:foreground "#bd93f9" :background "#bd93f9")))))

(use-package flycheck
  ;; Only if you use flycheck: nothing here installs it.
  :ensure nil
  :defer t
  :custom
  ;; Flycheck's marks go to the right fringe; the left one is diff-hl's.
  (flycheck-indication-mode 'right-fringe))

(use-package eca
  :defer t)

(use-package hunk-notes
  :vc (:url "https://github.com/ArthurHeymans/emacs-hunk-notes" :rev :newest)
  :demand t
  :custom
  ;; Magit and other diff buffers start annotatable.
  (hunk-notes-auto-enable-in-diff-buffers t)
  ;; C-c , s sends to the ECA chat, and submits the prompt there.
  (hunk-notes-default-agent 'eca)
  (hunk-notes-auto-submit-to-agent t)
  :custom-face
  ;; Light blue comments, in place of hunk-notes' yellow.
  (hunk-notes-comment-face
   ((((class color) (min-colors 88))
     :background "#d9ecff" :foreground "#222222" :extend t)))
  (hunk-notes-comment-id-face
   ((((class color) (min-colors 88))
     :background "#a9d1f5" :foreground "#111111" :weight bold :extend t)))
  (hunk-notes-comment-line-face ((t :background "#a9d1f5" :extend t))))

(use-package bagatelle--eca-diff-hl-hunk-notes
  :vc (:url "https://github.com/gmarceau/emacs-bagatelle--eca-diff-hl-hunk-notes"
       :rev :newest)
  :demand t
  :after (diff-hl hunk-notes))
;; End of the Install block.

;;; review.el ends here
