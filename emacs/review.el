;;; review.el --- Reviewing agent-generated changes: diff-hl fringe bars, hunk-notes reviews, and their keys  -*- lexical-binding: t -*-

;;; diff-hl

;; Uncommitted-change markers in every visited file (left fringe), with
;; hunk navigation, popup, revert and stage on diff-hl's own C-x v
;; prefix, and reference revisions on C-c v.
(use-package diff-hl
  :demand t
  :config
  (global-diff-hl-mode)
  ;; Keep the bars current while an agent edits files behind open buffers.
  (diff-hl-flydiff-mode)
  ;; Redraw them after magit commits or stages something.
  (add-hook 'magit-post-refresh-hook #'diff-hl-magit-post-refresh))

;; What the diff-hl fringe bars are measured against.  After an agent
;; commits, point the bars at the pre-agent revision and they keep
;; showing its changes.  Lowercase acts on this project only; uppercase
;; (bigger scope) on every repository.
(defvar-keymap my/reference-rev-map
  :doc "diff-hl reference revision: s/r this project, S/R global; v view-mode."
  "s" #'diff-hl-set-reference-rev-in-project
  "S" #'diff-hl-set-reference-rev
  "r" #'diff-hl-reset-reference-rev-in-project
  "R" #'diff-hl-reset-reference-rev
  "v" #'view-mode)             ; C-c v v: view-mode, as before the prefix

;; The `C-c ,' prefix hunk-notes' own buffers use; elsewhere it starts a
;; review (inside a review buffer the review menu wins).  The secondary
;; entry points live one level down on `o': the git range, any diff
;; buffer, and magit's commit/range.
(defvar-keymap my/hunk-notes-entry-map
  :doc "Start a hunk-notes review."
  "w" #'my/hunk-notes-review-working-copy
  "r" #'hunk-notes-git-review-revision
  "m" #'hunk-notes-magit-review-current
  "o r" #'hunk-notes-git-review-range
  "o d" #'hunk-notes-current-diff-buffer
  "o m" #'hunk-notes-magit-review-commit
  "o M" #'hunk-notes-magit-review-range)

;;; hunk-notes

;; Reviewing agent-generated changes with hunk-notes: inline comments
;; on diffs (magit included: diff buffers auto-enable review mode per
;; custom.el), collected into a Markdown prompt for handoff.
(use-package hunk-notes
  :vc (:url "https://github.com/ArthurHeymans/emacs-hunk-notes" :rev :newest)
  :demand t)

;; Storage keys are per spelling: git-revision:abc123,
;; git-revision:<full-sha> and git-revision:HEAD are up to three files
;; for one commit, and HEAD/branch keys are moving targets whose
;; comments re-anchor or silently skip when the branch moves.  Resolve
;; every revision to its full SHA before it reaches buffer names and
;; diff-ids.  Comments saved under old string keys stay reachable only
;; via ~/.emacs.d/hunk-notes/reviews/ directly.
(defun my/hunk-notes-canonical-rev (rev)
  "Return the full SHA of the commit REV names, or REV when it does not.
`git rev-parse REV^{commit}' does the resolving — one line out, one
line back, exactly what `magit-git-string' returns — so a single
storage key covers every spelling of a commit: short SHA, branch,
tag, HEAD.  A bogus revision, a missing git or an unloaded magit
just hands REV back unchanged instead of erroring."
  (or (and rev
           (ignore-errors (require 'magit)) ; defines magit-git-string
           (ignore-errors
             (let ((sha (magit-git-string "rev-parse" (concat rev "^{commit}"))))
               (and (stringp sha) (not (string-empty-p sha)) sha))))
      rev))

(defun my/hunk-notes-git-review-revision--canonicalize (fn revision)
  "Review REVISION keyed by its full SHA.
Canonicalize before `hunk-notes-git-review-revision' bakes the
argument into the buffer name and the diff-id."
  (funcall fn (my/hunk-notes-canonical-rev revision)))

(defun my/hunk-notes-git-review-range--canonicalize (fn base target)
  "Review BASE..TARGET keyed by the full SHAs of both ends."
  (funcall fn (my/hunk-notes-canonical-rev base)
           (my/hunk-notes-canonical-rev target)))

(advice-add 'hunk-notes-git-review-revision :around
            #'my/hunk-notes-git-review-revision--canonicalize)
(advice-add 'hunk-notes-git-review-range :around
            #'my/hunk-notes-git-review-range--canonicalize)

(defun my/hunk-notes-ensure-eca-chat (agent _prompt)
  "Open or create the session's ECA chat, before the review goes to AGENT."
  (when (eq agent hunk-notes-default-agent)
    (ignore-errors (eca-chat-open (eca-session)))))
(add-hook 'hunk-notes-before-send-functions #'my/hunk-notes-ensure-eca-chat)

;; Comment on agent changes without leaving magit-status: opens the
;; diff in a hunk-notes review buffer and prompts for the comment
;; there.  Reviews open in hunk-notes' own buffers (not magit's):
;; their comment storage is keyed by revision, while magit's
;; revision/diff buffers share one diff-id ("magit:<buffer-name>"),
;; which goes stale when magit reuses a buffer for another commit.
(defun my/hunk-notes--goto-first-hunk-line ()
  "Move point to the first changed or context line of the first hunk."
  (goto-char (point-min))
  (unless (re-search-forward "^@@" nil t)
    (user-error "No changed lines in this diff"))
  (forward-line 1))

(defun my/hunk-notes-review-working-copy ()
  "Review the working copy against HEAD with `git diff HEAD'.
Staged and unstaged changes appear together, unlike
`hunk-notes-git-review-working-copy' (plain `git diff', which
skips what is staged).  Metadata mirrors the per-file reviews
(base HEAD, target working-copy), so the prompt shows the same
HEAD-to-worktree relation; storage stays on one key,
`git-working-copy'."
  (interactive)
  (require 'magit)                     ; magit-toplevel / magit-git-insert
  (let* ((root (magit-toplevel))
         (default-directory (or root (user-error "Not in a Git repository")))
         (diff (with-temp-buffer
                 (magit-git-insert "diff" "--no-ext-diff" "HEAD" "--")
                 (buffer-string))))
    (hunk-notes-open-diff-buffer
     "*hunk-notes git working copy*"
     diff
     :repo-root root
     :backend 'git
     :base-revision "HEAD"
     :target-revision "working-copy"
     :diff-id "git-working-copy")))

(defun my/hunk-notes-review-file-since-head (file)
  "Open a hunk-notes review of FILE's changes since HEAD.
Staged and unstaged changes to FILE appear together, like the
working-copy review (`git diff HEAD') narrowed to FILE.  The
buffer and its comment storage are stable per file
(`git-file:FILE'), separate from the working-copy review's
(`git-working-copy')."
  (let* ((root (magit-toplevel))
         (default-directory root)
         (diff (with-temp-buffer
                 (magit-git-insert "diff" "--no-ext-diff" "HEAD" "--" file)
                 (buffer-string))))
    (unless (and diff (string-match-p "\\(^\\|\n\\)@@" diff))
      (user-error "No changes to %s since HEAD" file))
    (hunk-notes-open-diff-buffer
     (format "*hunk-notes git HEAD -- %s*" file)
     diff
     :repo-root root
     :backend 'git
     :base-revision "HEAD"
     :target-revision "working-copy"
     :diff-id (format "git-file:%s" file))))

(defun my/hunk-notes-comment-from-magit-status ()
  "Open the diff at point in a review buffer and comment on it.
On a commit line, open that commit's review — the same buffer `C-c ,
m' uses, so the comments live together.  On a file (or hunk inside
it) under Staged or Unstaged changes, open a review of that file's
changes since HEAD, at its first hunk; on the Unstaged section
header, review the working copy.  Then read the comment body, as
`C-c , c' does in a review buffer."
  (interactive)
  (let ((buf (cond
              ((magit-commit-at-point)
               (hunk-notes-magit-review-current))
              ((magit-section-match [* untracked])
               (user-error "Untracked file: stage it first, then comment"))
              ((magit-section-match [* unstaged])
               (let ((file (magit-file-at-point)))
                 (if file
                     (my/hunk-notes-review-file-since-head file)
                   (my/hunk-notes-review-working-copy))))
              ((magit-section-match [* staged])
               (let ((file (magit-file-at-point)))
                 (if file
                     (my/hunk-notes-review-file-since-head file)
                   (user-error "Point is not on a staged file"))))
              (t
               (user-error "Point is not on a commit or a changed file")))))
    (with-current-buffer buf
      (my/hunk-notes--goto-first-hunk-line)
      (call-interactively #'hunk-notes-comment-dwim))))

(with-eval-after-load 'magit
  ;; C-c , c comments on the commit or file at point; the rest of the
  ;; C-c , prefix keeps its global meaning (the entry map as parent).
  (keymap-set magit-status-mode-map "C-c ,"
              (let ((map (make-sparse-keymap)))
                (set-keymap-parent map my/hunk-notes-entry-map)
                (keymap-set map "c" #'my/hunk-notes-comment-from-magit-status)
                map)))

;;; Key bindings

;; Bound into personal-map, which editing.el — loaded just before this
;; file by core.el — defines.
(keymap-set personal-map "v" my/reference-rev-map)
(keymap-set personal-map "," my/hunk-notes-entry-map)
