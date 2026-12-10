;;; review.el --- Reviewing agent-generated changes: diff-hl fringe bars, hunk-notes reviews, and their keys  -*- lexical-binding: t -*-

;;; diff-hl

;; Uncommitted-change markers in every visited file (left fringe), with
;; hunk navigation, popup, revert, stage and reference revisions all on
;; the C-x v prefix.
(use-package diff-hl
  :demand t
  ;; diff-hl's defaults (green4, red3, blue3) barely show against the
  ;; dark background; swap in bright, high-contrast colors per hunk
  ;; type.  The outline is the foreground and the fill is the
  ;; background; setting both gives solid bars, not hollow brackets.
  :custom-face
  (diff-hl-insert ((t (:foreground "#50fa7b" :background "#50fa7b"))))
  (diff-hl-delete ((t (:foreground "#ff5555" :background "#ff5555"))))
  (diff-hl-change ((t (:foreground "#bd93f9" :background "#bd93f9"))))
  :config
  ;; Staging is the most used: C-x v s, over VC's vc-create-tag (unused
  ;; here).  diff-hl's own C-x v S still works too.  In diff-hl's map,
  ;; so only where the hunks are.
  (keymap-set diff-hl-command-map "s" #'diff-hl-stage-dwim)
  (global-diff-hl-mode)
  ;; Keep the bars current while an agent edits files behind open buffers.
  (diff-hl-flydiff-mode)
  ;; Clicking a fringe bar pops up that hunk (README's "or click a
  ;; fringe bar" — C-x v * is the keyboard form).
  (global-diff-hl-show-hunk-mouse-mode)
  ;; Redraw them after magit commits or stages something.
  (add-hook 'magit-post-refresh-hook #'diff-hl-magit-post-refresh)
  ;; Hunk jumps (C-x v ] / [) that leave the window put the hunk at the top.
  (setq diff-hl-next-previous-hunk-auto-recenter t)
  (advice-add 'diff-hl-next-hunk :around #'my/diff-hl-hunk-to-top))

(defvar diff-hl-next-previous-hunk-auto-recenter)

(defun my/diff-hl-hunk-to-top (fn &rest args)
  "Advice: after a jump off-screen, put point on the window's top line.
FN is `diff-hl-next-hunk' (which `diff-hl-previous-hunk' also calls).
With `scroll-conservatively' high, an off-screen jump otherwise leaves
point on the bottom line.  Replaces diff-hl's own centering, enabled by
`diff-hl-next-previous-hunk-auto-recenter' (nil when diff-hl itself calls
this to find the current hunk, so it does not scroll then)."
  (let ((wanted diff-hl-next-previous-hunk-auto-recenter))
    (let ((diff-hl-next-previous-hunk-auto-recenter nil))
      (apply fn args))
    (when (and wanted (not (pos-visible-in-window-p)))
      (recenter 0))))

;; What the diff-hl fringe bars are measured against.  After an agent
;; commits, point the bars at the pre-agent revision and they keep
;; showing its changes.  r for reference, capital for every repository,
;; C-u to reset (diff-hl's own prefix-arg convention; C-u C-u R also
;; drops the per-project ones).  On VC's prefix map, not diff-hl's, so
;; they work from log-view and annotate buffers too, defaulting to the
;; revision at point.  Replace vc-retrieve-tag and vc-rename-file
;; (unused).
(keymap-set vc-prefix-map "r" #'diff-hl-set-reference-rev-in-project)
(keymap-set vc-prefix-map "R" #'diff-hl-set-reference-rev)

;; The `C-c ,' prefix hunk-notes' own buffers use; elsewhere it starts a
;; review (inside a review buffer or a magit diff, where hunk-notes is
;; on, its menu wins on the keys it binds).  The secondary
;; entry points live one level down on `o': a single file since HEAD,
;; the git range and any diff buffer.
(defvar-keymap my/hunk-notes-entry-map
  :doc "Start a hunk-notes review."
  "w" #'my/hunk-notes-review-working-copy
  "u" #'my/hunk-notes-review-unstaged
  "i" #'my/hunk-notes-review-staged
  "h" #'my/hunk-notes-review-last-commit
  "r" #'hunk-notes-git-review-revision
  "m" #'my/hunk-notes-magit-review-current
  "o f" #'my/hunk-notes-review-file-since-head
  "o r" #'hunk-notes-git-review-range
  "o d" #'hunk-notes-current-diff-buffer)

;;; hunk-notes

;; Reviewing agent-generated changes with hunk-notes: inline comments
;; on diffs (magit included: diff buffers auto-enable review mode per
;; custom.el), collected into a Markdown prompt for handoff.
(use-package hunk-notes
  :vc (:url "https://github.com/ArthurHeymans/emacs-hunk-notes" :rev :newest)
  :demand t)

;; Guard: hunk-notes' review buffers are diff-mode, so C-c , m falls
;; through hunk-notes' own menu (which has no "m") to the entry map's
;; `hunk-notes-magit-review-current' — whose diff-mode branch then
;; re-keys the CURRENT buffer to magit:<buffer-name>: the comments
;; vanish from the buffer and auto-save orphans the old storage file.
;; Shadow "m" in hunk-notes' own map with a wrapper that errors in
;; review buffers, and route the entry map's "m" through the same
;; wrapper; from magit-status (no hunk-notes-mode there) it still
;; delegates to the real review.  C-c , r opens a fresh buffer and
;; was always safe.
(defun my/hunk-notes-magit-review-current ()
  "Start (or resume) a hunk-notes review for the magit buffer at point.
In a review buffer — a diff-mode buffer with hunk-notes already
on — error instead: re-running the magit review would re-key the
current review to magit:<buffer-name> and orphan its comments.
C-c , w reviews the working copy; C-c , r another revision."
  (interactive)
  (if (and (derived-mode-p 'diff-mode) hunk-notes-mode)
      (user-error "Already in a review buffer — C-c , w to review the working copy, C-c , r for another revision")
    (hunk-notes-magit-review-current)))

(with-eval-after-load 'hunk-notes
  (keymap-set hunk-notes-mode-map "C-c , m" #'my/hunk-notes-magit-review-current))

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

;; The auto-enable trap: RET on a commit keys hunk-notes in magit's own
;; revision buffer as "magit:<buffer-name>", a per-buffer key that goes
;; stale when magit reuses the buffer for another commit — while C-c , m
;; keys the same commit as "git-revision:<sha>".  Rewrite the inferred
;; metadata wherever a git key is derivable, so RET and the review
;; commands share one island of comments: a single-revision buffer joins
;; git-revision, an explicit X..Y diff joins git-range, and a
;; working-tree-vs-HEAD diff joins the working-copy review.  Anything
;; else (unstaged, staged, a diff against an arbitrary base) keeps
;; hunk-notes' own magit:<buffer> metadata.
(defun my/hunk-notes--magit-git-metadata (plist)
  "Return git-keyed review metadata for this magit buffer, or nil.
PLIST is hunk-notes' inferred metadata; :repo-root and
:preserve-major-mode carry over so magit's buffer stays magit's.
Nil means no git key is derivable — keep PLIST as is."
  (let* ((common (list :repo-root (plist-get plist :repo-root)
                       :backend 'git
                       :preserve-major-mode t))
         (diff-range (and (derived-mode-p 'magit-diff-mode)
                          magit-buffer-diff-range
                          (not (equal magit-buffer-diff-typearg "--no-index"))
                          (not (equal magit-buffer-diff-typearg "--cached"))
                          (not (member "-R" magit-buffer-diff-args))
                          magit-buffer-diff-range)))
    (cond
     ;; A revision buffer (RET on a commit): one commit.
     ((and (derived-mode-p 'magit-revision-mode)
           magit-buffer-revision)
      (let ((rev (my/hunk-notes-canonical-rev magit-buffer-revision)))
        (append common
                (list :target-revision rev
                      :diff-id (format "git-revision:%s" rev)))))
     ;; A range diff (X..Y, or X...Y via its merge base).
     ((and diff-range
           (string-match magit-range-re diff-range)
           (magit-split-range diff-range))
      (let* ((pair (magit-split-range diff-range))
             (base (my/hunk-notes-canonical-rev (car pair)))
             (target (my/hunk-notes-canonical-rev (cdr pair))))
        (append common
                (list :base-revision base
                      :target-revision target
                      :diff-id (format "git-range:%s..%s" base target)))))
     ;; A single-revision diff naming HEAD: the working tree vs HEAD,
     ;; the same relation the C-c , w review shows.
     ((and diff-range
           (not (string-match magit-range-re diff-range))
           (equal (my/hunk-notes-canonical-rev diff-range)
                  (my/hunk-notes-canonical-rev "HEAD")))
      (append common
              (list :base-revision "HEAD"
                    :target-revision "working-copy"
                    :diff-id "git-working-copy"))))))

(defun my/hunk-notes--infer-auto-metadata--git-keys (fn context)
  "Advice: key magit diff/revision buffers with the git storage keys.
FN is `hunk-notes--infer-auto-metadata' with its CONTEXT; call it,
then, when CONTEXT is magit and a git key is derivable here,
replace the magit:<buffer-name> metadata with the git-keyed
revision, range or working-copy metadata."
  (let ((plist (funcall fn context)))
    (if (and (eq context 'magit) (derived-mode-p 'magit-mode))
        (or (my/hunk-notes--magit-git-metadata plist) plist)
      plist)))

(advice-add 'hunk-notes--infer-auto-metadata :around
            #'my/hunk-notes--infer-auto-metadata--git-keys)

;; diff-hl's flydiff mode refreshes fringe bars on a 0.3 s idle timer,
;; rendering every diff through the hidden " *diff-hl-diff*" scratch
;; buffer, whose diff-mode call re-runs on each refresh.  A major-mode
;; re-run switches hunk-notes-mode off, so diff-mode-hook re-arms its
;; auto-enable there: 55 of the 59 auto-enables in the 2026-11-30
;; evening freeze trace were in that buffer, each toggling the minor
;; mode, loading review storage and printing the "Hunk notes enabled
;; (auto)" hint for a buffer nobody visits.  Gate the enable instead:
;; skip just that constant name.  Not a general leading-space rule —
;; diff-hl's " *diff-hl-stage*" is popped for the user to edit, and the
;; magit and vc diff buffers stay annotatable as before.
(defun my/hunk-notes--maybe-auto-enable--skip-flydiff-scratch (fn)
  "Advice: do not auto-enable hunk-notes in diff-hl's flydiff scratch.
FN is `hunk-notes--maybe-auto-enable'.  \" *diff-hl-diff*\" is the
hidden buffer diff-hl renders fringes from (diff-hl-flydiff's idle
timer calls into it); it is never displayed, so a review and its
enable hint there are dead weight."
  (unless (string= (buffer-name) " *diff-hl-diff*")
    (funcall fn)))

(advice-add 'hunk-notes--maybe-auto-enable :around
            #'my/hunk-notes--maybe-auto-enable--skip-flydiff-scratch)

;; Timing: hunk-notes registers its auto-enable on magit's mode hooks,
;; which run before magit sets the buffer's revision/range locals, so
;; the inferred metadata cannot see what the buffer reviews (and the
;; original metadata's rev is always nil).  Re-register the check on
;; `magit-refresh-buffer-hook', which runs once the locals are set and
;; the diff is inserted.  `magit-setup-buffer-hook' (the earlier
;; choice) also sees the locals, but runs on the still-empty buffer
;; between display and refresh: comments rendered against nothing, and
;; the enable message landed mid-construction, just before the NS
;; redisplay freeze of 2026-11-29.  Reusing a buffer for another commit
;; re-runs the major mode, which turns hunk-notes-mode off, so the next
;; refresh re-keys the review instead of leaving the stale one.  Later
;; refreshes (g) erase the overlays with the text; re-render them.
;; Restricted to the diff/revision modes hunk-notes' own hooks covered.
(defun my/hunk-notes--magit-refresh ()
  "Enable hunk-notes in a freshly refreshed magit diff, or re-render it.
Restricted to the diff/revision modes whose mode hooks hunk-notes
uses itself; status, log and the other magit buffers stay plain."
  (when (derived-mode-p 'magit-diff-mode 'magit-revision-mode)
    (if hunk-notes-mode
        (hunk-notes-render-comments)
      (hunk-notes--maybe-auto-enable))))

(with-eval-after-load 'magit
  (remove-hook 'magit-diff-mode-hook #'hunk-notes--maybe-auto-enable)
  (remove-hook 'magit-revision-mode-hook #'hunk-notes--maybe-auto-enable)
  (add-hook 'magit-refresh-buffer-hook #'my/hunk-notes--magit-refresh))

;; Which ECA chat a review goes to.  `eca-chat-send-prompt' sends to
;; the last-touched chat of `(eca-session)' in the sending buffer, and
;; that session comes from the buffer's sticky `eca--session-id-cache'
;; or, failing it, from the buffer's file/default-directory — nothing
;; about the repository under review, so a stale cache in a reused
;; review buffer, or a default-directory in another checkout, lands
;; the review in the wrong chat.  Resolve the session from the
;; reviewed repository instead (hunk-notes' :repo-root, else the
;; buffer's git toplevel) and pin it buffer-locally before both the
;; chat-open below and hunk-notes' own `eca-chat-send-prompt' read
;; `(eca-session)'.  With `eca-worktree-mode' isolated each worktree is
;; its own session: the most specific workspace folder containing the
;; root wins, so a worktree nested under its main checkout picks its
;; own session.  No owning session is an error, not a guess.
(defun my/hunk-notes--review-root ()
  "Return the root of the repository this buffer reviews.
hunk-notes' :repo-root when the review recorded one, else the git
toplevel of the buffer's file or `default-directory', else that
directory itself."
  (let ((dir (or (and (boundp 'hunk-notes-repo-root) hunk-notes-repo-root)
                 (and buffer-file-name (file-name-directory buffer-file-name))
                 default-directory)))
    (or (and (not (and (boundp 'hunk-notes-repo-root) hunk-notes-repo-root))
             (ignore-errors
               (require 'magit)
               (let ((default-directory (file-name-as-directory dir)))
                 (magit-toplevel))))
        dir)))

(defun my/hunk-notes--eca-session-for-root (root)
  "Return the ECA session whose workspace folder most closely owns ROOT.
A folder owns ROOT when it is ROOT or one of its ancestors; among
owners across all sessions the longest folder wins.  Nil if none."
  (let ((root (directory-file-name (expand-file-name root)))
        best best-length)
    (dolist (session (eca-vals eca--sessions))
      (dolist (folder (eca--session-workspace-folders session))
        (when (and (or (f-same? folder root) (f-ancestor-of? folder root))
                   (or (null best) (> (length folder) best-length)))
          (setq best session
                best-length (length folder)))))
    best))

(defun my/hunk-notes-pin-eca-session ()
  "Pin this review buffer to the ECA session owning the reviewed repo.
Sets `eca--session-id-cache' buffer-locally, overriding any stale
value, so `(eca-session)' here answers that session.  Return it;
signal a user-error when no session owns the repository."
  (let* ((root (my/hunk-notes--review-root))
         (session (my/hunk-notes--eca-session-for-root root)))
    (unless session
      (user-error "No ECA session owns %s — start one there first (M-x eca)"
                  (abbreviate-file-name root)))
    (setq-local eca--session-id-cache (eca--session-id session))
    session))

(defun my/hunk-notes-ensure-eca-chat (agent _prompt)
  "Before a review goes to AGENT eca, pin its session and open its chat.
The session is the one owning the reviewed repository (see
`my/hunk-notes-pin-eca-session'); pinning first makes hunk-notes'
`eca-chat-send-prompt' send to that session's chat too."
  (when (and (eq agent 'eca) (require 'eca nil t))
    (let ((session (my/hunk-notes-pin-eca-session)))
      (ignore-errors (eca-chat-open session)))))
(add-hook 'hunk-notes-before-send-functions #'my/hunk-notes-ensure-eca-chat)

;; Batch sending: `hunk-notes-send-prompt-to-agent' works on whichever
;; review buffer is current, so several live reviews otherwise mean
;; visiting each one for `s'.  This loop sends them all at once, and
;; keeps what `s' sends intact: each review stays its own prompt —
;; metadata, commented hunks, comments — landing as its own message in
;; the session owning that review's repository.  Reviews with no
;; comments are skipped, and a single failure (no ECA session owns that
;; review's repository, say) is collected and reported at the end
;; rather than aborting the rest of the batch.
(defun my/hunk-notes-review-buffers ()
  "Return every live review buffer carrying at least one comment."
  (let (buffers)
    (dolist (buf (buffer-list))
      (when (and (buffer-local-value 'hunk-notes-mode buf)
                 (buffer-local-value 'hunk-notes-comments buf))
        (push buf buffers)))
    (nreverse buffers)))

(defun my/hunk-notes-send-all-to-eca ()
  "Send every open hunk-notes review's comments to its ECA chat.
Each review becomes its own prompt, metadata and diff hunks included,
sent to the session owning its repository (see
`my/hunk-notes-ensure-eca-chat') — what typing `s' in that buffer
would send.  Reviews without comments are skipped.  Per-buffer
failures are reported at the end instead of aborting the batch."
  (interactive)
  (let ((buffers (my/hunk-notes-review-buffers))
        (sent 0)
        (problems nil))
    (dolist (buf buffers)
      (condition-case err
          (with-current-buffer buf
            (hunk-notes-send-prompt-to-agent 'eca)
            (setq sent (1+ sent)))
        ((user-error error)
         (push (format "%s: %s" (buffer-name buf)
                       (error-message-string err))
               problems))))
    (unless buffers
      (user-error "No open review buffer has comments"))
    (message "Sent %d review prompt%s%s"
             sent (if (= sent 1) "" "s")
             (if problems
                 (format "; failed %s"
                         (mapconcat #'identity (nreverse problems) "; "))
               ""))))

;; Sending is one round of a loop: comment, send, the agent fixes,
;; review the next diff.  hunk-notes keeps comments after a send, and
;; its key for the staged/unstaged/working-copy diffs never changes, so
;; earlier rounds pile up under it.  Typing `s' (any interactive send,
;; after the agent is chosen) therefore also asks whether to include
;; the literal diff and whether to clear the comments once sent.  The
;; batch send above calls non-interactively and is left as it was.
(defvar hunk-notes-prompt-diff-scope)    ; let-bound below; keep it dynamic
(defvar hunk-notes-prompt-response-format)
(defvar hunk-notes-storage-directory)
(defvar hunk-notes-comments)

(defconst my/hunk-notes--no-diff-note
  "The diff itself is not included.  In the comments below, \"old line N\" is line N of the file before the change and \"new line N\" is line N after it.  The base and target revisions above name the two sides when given (\"index\" is the staged version, \"working-copy\" the file on disk); with no base, \"before\" is the parent of the target."
  "Appended to the prompt's instructions when the literal diff is left out.
Worded for every kind of review: staged, unstaged, working copy, one
commit (no base revision) and magit's own buffers (neither revision).")

(defun my/hunk-notes--read-saved-review (file)
  "Return (METADATA . COMMENT-COUNT) read from review FILE, or nil.
Nil when FILE is unreadable or not shaped like a saved review."
  (ignore-errors
    (let ((data (with-temp-buffer
                  (insert-file-contents file)
                  (goto-char (point-min))
                  (read (current-buffer)))))
      (cons (cdr (assq 'metadata data))
            (length (cdr (assq 'comments data)))))))

(defun my/hunk-notes--saved-reviews ()
  "Return an alist (LABEL . FILE) of saved reviews that have comments.
LABEL names the repository, the diff and the comment count, plus the
start of the file name when another review would read the same."
  (let (alist)
    (dolist (file (and (file-directory-p hunk-notes-storage-directory)
                       (directory-files hunk-notes-storage-directory t
                                        "\\.el\\'")))
      (pcase (my/hunk-notes--read-saved-review file)
        (`(,meta . ,(and count (pred (< 0))))
         (let ((label (format "%s  %s  (%d comment%s)"
                              (abbreviate-file-name
                               (or (cdr (assq 'repo-root meta)) "?"))
                              (or (cdr (assq 'diff-id meta)) "?")
                              count (if (= count 1) "" "s"))))
           (when (assoc label alist)
             (setq label (format "%s [%s]" label
                                 (string-limit (file-name-base file) 7))))
           (push (cons label file) alist)))))
    (nreverse alist)))

(defun my/hunk-notes--clear-key (file)
  "Drop every comment saved under review FILE, and in any live buffer on it.
Live review buffers keyed to FILE are emptied and re-rendered; FILE
itself is deleted, so the next review under that key starts clean."
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (and (bound-and-true-p hunk-notes-mode)
                 (equal (expand-file-name (hunk-notes-storage-file))
                        (expand-file-name file)))
        (setq hunk-notes-comments nil)
        (hunk-notes--sync-id-counter nil)
        (hunk-notes--maybe-refresh))))
  (when (file-exists-p file)
    (delete-file file)))

(defun my/hunk-notes-clear-review ()
  "Clear every comment saved under one review key, after confirming.
Choose among the saved reviews that have comments, defaulting to the
current buffer's review.  For when you sent without clearing and the
agent's fixes are now in."
  (interactive)
  (let* ((reviews (or (my/hunk-notes--saved-reviews)
                      (user-error "No saved review has comments")))
         (current (and (bound-and-true-p hunk-notes-mode)
                       (expand-file-name (hunk-notes-storage-file))))
         (default (car (rassoc current reviews)))
         (label (completing-read
                 (format-prompt "Clear the comments of review" default)
                 reviews nil t nil nil default))
         (file (or (cdr (assoc label reviews))
                   (user-error "No review chosen"))))
    (when (y-or-n-p (format "Clear %s? " label))
      (my/hunk-notes--clear-key file)
      (message "Cleared %s" label))))

(defun my/hunk-notes--send-with-options (fn agent)
  "Around advice: ask about the diff and about clearing, then send.
FN is `hunk-notes-send-prompt-to-agent' and AGENT its argument.
Only interactive sends ask; the answers are not remembered.  The
comments are cleared only after FN returns, so a failed send keeps
them.  That is when FN returns, not when the agent has the prompt:
ECA delivers asynchronously, and `copy' and `buffer' submit nothing."
  (if (not (called-interactively-p 'any))
      (funcall fn agent)
    (let* ((with-diff (y-or-n-p "Include the literal diff in the prompt? "))
           (clear (y-or-n-p "Clear the comments after sending? "))
           (review (current-buffer))
           (file (hunk-notes-storage-file))
           (hunk-notes-prompt-diff-scope
            (cond ((not with-diff) 'none)
                  ((eq hunk-notes-prompt-diff-scope 'none) 'commented-hunks)
                  (t hunk-notes-prompt-diff-scope)))
           (hunk-notes-prompt-response-format
            (if with-diff
                hunk-notes-prompt-response-format
              (concat hunk-notes-prompt-response-format
                      "\n\n" my/hunk-notes--no-diff-note))))
      (funcall fn agent)
      (when clear
        (with-current-buffer review
          (my/hunk-notes--clear-key file))))))

(with-eval-after-load 'hunk-notes
  (advice-add 'hunk-notes-send-prompt-to-agent :around
              #'my/hunk-notes--send-with-options))

(defun my/hunk-notes--git-output (&rest args)
  "Return the output of `git ARGS' run in `default-directory'."
  (require 'magit)                     ; magit-git-insert
  (with-temp-buffer
    (apply #'magit-git-insert args)
    (buffer-string)))

(defun my/hunk-notes--has-hunk-p (diff)
  "Return non-nil when the DIFF text has at least one hunk."
  (string-match-p "^@@" diff))

(defun my/hunk-notes-review-working-copy ()
  "Review the working copy against HEAD with `git diff HEAD'.
Staged and unstaged changes appear together, unlike
`hunk-notes-git-review-working-copy' (plain `git diff', which
skips what is staged).  Metadata mirrors the per-file reviews
(base HEAD, target working-copy), so the prompt shows the same
HEAD-to-worktree relation; storage stays on one key,
`git-working-copy'.  A clean working copy errors, opening nothing.
Opens on the file and line at point, like C-c , u / i / h."
  (interactive)
  (my/hunk-notes--open-at-location
   (lambda ()
     (my/hunk-notes--review-git-diff
      "*hunk-notes git working copy*"
      '("diff" "--no-ext-diff" "HEAD" "--")
      "No changes since HEAD"
      :base-revision "HEAD"
      :target-revision "working-copy"
      :diff-id "git-working-copy"))))

(defun my/hunk-notes-review-file-since-head (file)
  "Open a hunk-notes review of FILE's changes since HEAD.
Interactive use reads FILE relative to the repository root,
defaulting to the current buffer's file, or in a buffer visiting
no file (magit) to the file at point; whatever spelling comes in is
normalized to that relative name, so the buffer and its comment
storage stay stable per file (`git-file:FILE').  Staged and
unstaged changes to FILE appear together, like the working-copy
review (`git diff HEAD') narrowed to FILE; the storage stays
separate from the working-copy review's (`git-working-copy')."
  (interactive
   (let* ((root (or (ignore-errors (require 'magit) (magit-toplevel))
                    default-directory))
          ;; The current buffer's file is the likeliest pick; only
          ;; buffers without one (magit) fall back to the file at point.
          (default (or (buffer-file-name)
                       (ignore-errors (magit-file-at-point)))))
     (list (read-file-name "Review file since HEAD: "
                           (file-name-as-directory root)
                           (and default (expand-file-name default root))))))
  (require 'magit)                     ; magit-toplevel
  (let* ((root (or (magit-toplevel) (user-error "Not in a Git repository")))
         (rel (file-relative-name (expand-file-name file root) root)))
    (my/hunk-notes--review-git-diff
     (format "*hunk-notes git HEAD -- %s*" rel)
     (list "diff" "--no-ext-diff" "HEAD" "--" rel)
     (format "No changes to %s since HEAD" rel)
     :base-revision "HEAD"
     :target-revision "working-copy"
     :diff-id (format "git-file:%s" rel))))

(defun my/hunk-notes--require-commit-patches (rev)
  "Signal a user-error unless REV's patch has at least one hunk.
`git show --format=fuller --stat --patch' emits no patch for merge
and empty commits, so reviewing one would pop up a buffer holding
only the commit message.  Check `git show --format= --patch'
for a hunk header before anything opens."
  (unless (my/hunk-notes--has-hunk-p
           (my/hunk-notes--git-output "show" "--format=" "--patch" rev))
    (user-error "No changes to review in %s" rev)))

;; Three diffs, each in its own hunk-notes review buffer: C-c , u the
;; unstaged changes (`git diff'), C-c , i the staged ones, the index
;; (`git diff --cached'), and C-c , h the last commit (HEAD).  Not
;; C-c , s for staged: in review buffers and magit diffs, where
;; hunk-notes is on, its own C-c , s (send) wins.  Each opens on the
;; file point was on — in a magit buffer, or the file a buffer visits —
;; and on the same line number when point was in a magit hunk or a
;; file.  Review buffers rather than magit's own diff buffers: magit's
;; share one diff-id ("magit:<buffer-name>") for whatever they show,
;; while these keep stable storage keys — git-unstaged, git-staged,
;; git-revision:<full-sha>.
(defun my/hunk-notes--magit-location ()
  "Return (FILE LINE) for point in a magit buffer, or nil off a file.
LINE is the new-side line number when point is in a hunk, else nil."
  (when-let* ((file (magit-file-at-point)))
    (let ((section (magit-current-section)))
      (list file (and (magit-section-match 'hunk section)
                      (magit-diff-hunk-line section nil))))))

(defun my/hunk-notes--file-location ()
  "Return (FILE LINE) for the file this buffer shows, or nil.
`magit-file-relative-name' also covers indirect buffers and magit
blob buffers; LINE counts from the start of the file, ignoring any
narrowing."
  (when-let* ((file (magit-file-relative-name)))
    (list file (line-number-at-pos nil t))))

(defun my/hunk-notes--location-at-point ()
  "Return (FILE LINE) for point, or nil when point is on no file.
FILE is relative to the repository root; LINE may be nil.  See
`my/hunk-notes--magit-location' and `my/hunk-notes--file-location'."
  (require 'magit)                     ; magit-file-at-point etc.
  (if (derived-mode-p 'magit-mode)
      (my/hunk-notes--magit-location)
    (my/hunk-notes--file-location)))

(defun my/hunk-notes--diff-file-bounds (file)
  "Return (START . END) of FILE's part of this buffer's diff, or nil.
START is its `diff --git' line, END the next one or `point-max'.
Names git quotes (non-ASCII, tab, quote, backslash) are not
unquoted, so they are not found."
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward
           (concat "^diff --git a/.* b/" (regexp-quote file) "$") nil t)
      (cons (pos-bol)
            (if (re-search-forward "^diff --git " nil t)
                (pos-bol)
              (point-max))))))

(defun my/hunk-notes--hunk-line-position (line end)
  "Return the first diff line before END whose new-side number is >= LINE.
Scan the hunks from point; removed lines have no new-side number,
so they are skipped.  Nil when every hunk ends before LINE."
  (save-excursion
    (catch 'found
      (while (re-search-forward "^@@ -[0-9,]+ \\+\\([0-9]+\\)" end t)
        (let ((new (string-to-number (match-string 1))))
          (forward-line 1)
          (while (and (< (point) end)
                      (memq (char-after) '(?\s ?- ?+ ?\\)))
            (when (memq (char-after) '(?\s ?+))
              (when (>= new line) (throw 'found (point)))
              (setq new (1+ new)))
            (forward-line 1)))))))

(defun my/hunk-notes--diff-position (file line)
  "Return where FILE's LINE is in this buffer's unified diff, or nil.
The first non-removed line of FILE whose new-side number is at
least LINE; FILE's `diff --git' header when LINE is nil or past
its hunks.  Nil when FILE is not in the diff."
  (when-let* ((bounds (my/hunk-notes--diff-file-bounds file)))
    (or (and line
             (save-excursion
               (goto-char (car bounds))
               (my/hunk-notes--hunk-line-position line (cdr bounds))))
        (car bounds))))

(defun my/hunk-notes--open-at-location (open)
  "Call OPEN, then go to the file and line at point in its buffer.
See `my/hunk-notes--location-at-point'.
OPEN opens a review buffer and returns it.  Point stays at the top
when the file is not in that diff."
  (pcase-let* ((`(,file ,line) (my/hunk-notes--location-at-point))
               (buf (funcall open)))
    (with-current-buffer buf
      (goto-char (or (and file (my/hunk-notes--diff-position file line))
                     (point-min))))
    buf))

(defun my/hunk-notes--review-git-diff (name args empty-message &rest metadata)
  "Review the output of `git ARGS' in review buffer NAME.
Signal a user-error with EMPTY-MESSAGE when it has no hunk, before
any buffer opens.  METADATA goes to `hunk-notes-open-diff-buffer'
along with the repository root."
  (require 'magit)                     ; magit-toplevel
  (let* ((root (magit-toplevel))
         (default-directory (or root (user-error "Not in a Git repository")))
         (diff (apply #'my/hunk-notes--git-output args)))
    (unless (my/hunk-notes--has-hunk-p diff)
      (user-error "%s" empty-message))
    (apply #'hunk-notes-open-diff-buffer name diff
           :repo-root root :backend 'git metadata)))

(defun my/hunk-notes-review-unstaged ()
  "Review the unstaged changes (`git diff'), at the file and line at point."
  (interactive)
  (my/hunk-notes--open-at-location
   (lambda ()
     (my/hunk-notes--review-git-diff
      "*hunk-notes git unstaged*"
      '("diff" "--no-ext-diff" "--")
      "No unstaged changes"
      :base-revision "index"
      :target-revision "working-copy"
      :diff-id "git-unstaged"))))

(defun my/hunk-notes-review-staged ()
  "Review the staged changes (`git diff --cached'), at the file and line at point."
  (interactive)
  (my/hunk-notes--open-at-location
   (lambda ()
     (my/hunk-notes--review-git-diff
      "*hunk-notes git staged*"
      '("diff" "--no-ext-diff" "--cached" "--")
      "Nothing staged"
      :base-revision "HEAD"
      :target-revision "index"
      :diff-id "git-staged"))))

(defun my/hunk-notes-review-last-commit ()
  "Review the last commit (HEAD), at the file and line at point.
The same review as `C-c , r HEAD': keyed by HEAD's full SHA."
  (interactive)
  (my/hunk-notes--open-at-location
   (lambda ()
     (my/hunk-notes--require-commit-patches "HEAD")
     (hunk-notes-git-review-revision "HEAD"))))

;;; Key bindings

;; Bound into personal-map, which editing.el — loaded just before this
;; file by core.el — defines.
(keymap-set personal-map "," my/hunk-notes-entry-map)
