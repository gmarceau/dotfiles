;;; review.el --- Reviewing agent-generated changes: diff-hl colors, hunk-notes, bagatelle-review  -*- lexical-binding: t -*-

;; The review tuning (diff-hl setup and keys, hunk-notes storage keys,
;; review commands, sending to ECA) lives in its own package,
;; bagatelle-review: https://github.com/gmarceau/emacs-bagatelle--eca-diff-hl-hunk-notes
;; This file keeps only this config's own choices: the bar colors and
;; the C-c , key.

;; Uncommitted-change markers in every visited file (left fringe);
;; bagatelle-review turns them on.
(use-package diff-hl
  :demand t
  ;; diff-hl's defaults (green4, red3, blue3) barely show against the
  ;; dark background; swap in bright, high-contrast colors per hunk
  ;; type.  The outline is the foreground and the fill is the
  ;; background; setting both gives solid bars, not hollow brackets.
  :custom-face
  (diff-hl-insert ((t (:foreground "#50fa7b" :background "#50fa7b"))))
  (diff-hl-delete ((t (:foreground "#ff5555" :background "#ff5555"))))
  (diff-hl-change ((t (:foreground "#bd93f9" :background "#bd93f9")))))

;; Inline comments on diffs (magit included: diff buffers auto-enable
;; review mode per custom.el), collected into a Markdown prompt.
(use-package hunk-notes
  :vc (:url "https://github.com/ArthurHeymans/emacs-hunk-notes" :rev :newest)
  :demand t)

(use-package bagatelle-review
  ;; :branch until initial-import is merged into the repo's main; then
  ;; drop it.
  :vc (:url "https://github.com/gmarceau/emacs-bagatelle--eca-diff-hl-hunk-notes"
       :branch "initial-import" :rev :newest)
  :demand t
  :after (diff-hl hunk-notes)
  :config
  ;; The review entry points on C-c , (the prefix hunk-notes' own
  ;; buffers use), bound into personal-map, which editing.el (loaded
  ;; just before this file by core.el) defines.
  (keymap-set personal-map "," gm/bagatelle-review-entry-map))

;;; review.el ends here
