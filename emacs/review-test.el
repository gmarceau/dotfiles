;;; review-test.el --- Tests for review.el -*- lexical-binding: t -*-

;; Run: emacs -Q --batch -l ~/dotfiles/emacs/review-test.el -f ert-run-tests-batch-and-exit
;; Each test works in its own temporary git repository and
;; `hunk-notes-comment-dwim' is stubbed, so no comment is written and
;; nothing is sent to an agent.  The expected storage keys are computed
;; with plain `git rev-parse', not with the code under test.

;;; Code:

(require 'ert)
(require 'cl-lib)
(package-initialize)
(load (expand-file-name "editing"
                        (file-name-directory (or load-file-name
                                                 buffer-file-name))))
(load (expand-file-name "review"
                        (file-name-directory (or load-file-name
                                                 buffer-file-name))))
(require 'magit)
(require 'hunk-notes)

;;;; Helpers

(defvar review-test-root nil
  "Root of the temporary repository the current test is running in.")

(defvar review-test-comment-buffer nil
  "Buffer the `hunk-notes-comment-dwim' stub ran in, nil if never called.")

(defvar review-test-comment-line nil
  "Line content at point when the `hunk-notes-comment-dwim' stub ran.")

(defvar review-test-dispatch-files
  '(("seed.txt" . "seed\n")
    ("d.txt" . "d 1\nd 2\nd 3\nd 4\nd 5\nd 6\nd 7\nd 8\n")))

(defmacro review-test-with-repo (files &rest body)
  "Run BODY in a temporary git repository seeded with FILES.
FILES is a list of (NAME . CONTENT), all committed as \"commit-one\".
Skip the test unless git, magit and hunk-notes are available.  Kill
the buffers BODY creates and delete the repository afterwards."
  (declare (indent 1))
  `(progn
     (skip-unless (executable-find "git"))
     (skip-unless (locate-library "magit"))
     (skip-unless (locate-library "hunk-notes"))
     (let ((review-test-root (file-name-as-directory
                              (make-temp-file "review-test-repo-" t))))
       (let ((previous-buffers (buffer-list)))
         (unwind-protect
             (let ((default-directory review-test-root))
               (dolist (file ,files)
                 (review-test-write (car file) (cdr file)))
               (review-test-git "init" "--quiet" "-b" "main")
               (review-test-git "config" "user.name" "review-test")
               (review-test-git "config" "user.email" "review-test@example.com")
               (review-test-git "add" ".")
               (review-test-git "commit" "--quiet" "-m" "commit-one")
               ,@body)
           (dolist (buffer (buffer-list))
             (unless (memq buffer previous-buffers)
               (with-current-buffer buffer (set-buffer-modified-p nil))
               (ignore-errors (kill-buffer buffer))))
           (delete-directory review-test-root t))))))

(defun review-test-write (name content)
  "Write CONTENT to NAME in the test repository."
  (let ((file (expand-file-name name review-test-root)))
    (when (file-name-directory file)
      (make-directory (file-name-directory file) t))
    (write-region content nil file nil 'silent)))

(defun review-test-git (&rest args)
  "Run git ARGS in the test repository."
  (let ((default-directory review-test-root))
    (unless (eq 0 (apply #'process-file "git" nil nil nil args))
      (error "git %s failed" args))))

(defun review-test-rev-parse (rev)
  "Return the full sha git gives for REV in the test repository.
This is what `my/hunk-notes-canonical-rev' must produce; computed
independently of the code under test."
  (with-temp-buffer
    (let ((default-directory review-test-root))
      (process-file "git" nil t nil "rev-parse" rev)
      (string-trim (buffer-string)))))

(defmacro review-test-comment-spy (&rest body)
  "Run BODY with `hunk-notes-comment-dwim' stubbed out.
Record the buffer and the line at point the stub is called on."
  (declare (indent 0))
  `(let (review-test-comment-buffer review-test-comment-line)
     (cl-letf (((symbol-function 'hunk-notes-comment-dwim)
                ;; call-interactively insists on a command, so the stub
                ;; carries an interactive form.
                (lambda (&rest _)
                  (interactive)
                  (setq review-test-comment-buffer (current-buffer)
                        review-test-comment-line (buffer-substring
                                                  (line-beginning-position)
                                                  (line-end-position))))))
       ,@body)))

(defun review-test-review-buffers ()
  "The review buffers hunk-notes review commands have created."
  (seq-filter (##string-prefix-p "*hunk-notes" (buffer-name %))
              (buffer-list)))

(defun review-test-error-message (thunk)
  "Call THUNK; return the message of the user-error it signals.
Fail the surrounding test when THUNK does not signal one."
  (car (cdr (should-error (funcall thunk) :type 'user-error))))

(defun review-test-magit-status ()
  "Open a magit-status buffer on the test repository."
  (magit-status-setup-buffer review-test-root))

(defun review-test-magit-log-patch ()
  "Open a `magit-log' buffer of the test repository showing diffs.
With -p, magit washes each commit's patch into file and hunk sections
nested under the commit section — the [file commit] / [hunk file
commit] sections `my/hunk-notes-comment-from-magit-status' dispatches
on."
  (magit-log-setup-buffer (list "HEAD") '("-p" "--patch" "-n256") '()))

(defun review-test-lines (changed)
  "Return fifteen lines \"line N\", with the lines in CHANGED marked.
Two marks on opposite ends of the file give `git diff' two distinct
hunks (with the default three lines of context they would merge)."
  (mapconcat (lambda (index)
               (if (memq index changed)
                   (format "line %d changed" index)
                 (format "line %d" index)))
             (number-sequence 1 15) "\n"))

(defun review-test-dispatch-fixture ()
  "Finish the dispatch fixture: empty commit, staged, unstaged, untracked."
  ;; Nothing is staged yet, so --allow-empty really commits nothing.
  (review-test-git "commit" "--quiet" "--allow-empty" "-m" "commit-two")
  (review-test-write "s.txt" "staged line one\nstaged line two\n")
  (review-test-git "add" "s.txt")
  (review-test-write "d.txt" "d 1\nd 2 changed\nd 3\nd 4\nd 5\nd 6\nd 7\nd 8\n")
  (review-test-write "untracked.txt" "untracked content\n"))

;;;; my/hunk-notes-review-file-since-head

(ert-deftest my/hunk-notes-review-file-since-head/reviews-with-full-two-hunk-diff ()
  (review-test-with-repo
      (list (cons "file.txt" (review-test-lines nil)))
    (review-test-write "file.txt" (review-test-lines '(3 12)))
    (let ((review (my/hunk-notes-review-file-since-head "file.txt")))
      (should (eq review (get-buffer "*hunk-notes git HEAD -- file.txt*")))
      (with-current-buffer review
        (should (equal hunk-notes-diff-id "git-file:file.txt"))
        (should (equal hunk-notes-base-revision "HEAD"))
        (should (equal hunk-notes-target-revision "working-copy"))
        (should (equal hunk-notes-repo-root review-test-root))
        (should hunk-notes-mode)
        ;; The whole diff, not just its first line: both hunks and both
        ;; changed lines (the first-line-only truncation would leave the
        ;; buffer without any @@ header at all).
        (should (equal (how-many "^@@" (point-min) (point-max)) 2))
        (should (string-search "line 3 changed" (buffer-string)))
        (should (string-search "line 12 changed" (buffer-string)))))))

(ert-deftest my/hunk-notes-review-file-since-head/no-changes-errors-leaves-no-buffer ()
  (review-test-with-repo
      (list (cons "file.txt" (review-test-lines '(3 12)))
            (cons "calm.txt" (review-test-lines '(0))))
    (should (equal (review-test-error-message
                    (lambda () (my/hunk-notes-review-file-since-head "calm.txt")))
                   "No changes to calm.txt since HEAD"))
    (should (null (review-test-review-buffers)))))

;;;; my/hunk-notes-comment-from-magit-status, dispatch by section

(ert-deftest my/hunk-notes-comment-from-magit-status/commit-line-reviews-the-commit ()
  (review-test-with-repo review-test-dispatch-files
    (let* ((status (review-test-magit-status))
           (sha (review-test-rev-parse "HEAD")))
      (review-test-comment-spy
        (with-current-buffer status
          (goto-char (point-min))
          ;; The status header ("Head:     main commit-one") also
          ;; contains the message; anchored to the hashed log line.
          (re-search-forward "^[0-9a-f]+ main commit-one$")
          (my/hunk-notes-comment-from-magit-status))
        (should review-test-comment-buffer)
        (should (equal (buffer-name review-test-comment-buffer)
                       (format "*hunk-notes git %s*" sha)))
        ;; Canonicalized: keyed by the full sha — not the short one the
        ;; status buffer shows, not a per-buffer magit:<name> key.
        (should (equal (with-current-buffer review-test-comment-buffer
                         hunk-notes-diff-id)
                       (format "git-revision:%s" sha)))
        ;; The comment command put point on the first changed line.
        (should-not (string-prefix-p "@@" review-test-comment-line))))))

(ert-deftest my/hunk-notes-comment-from-magit-status/empty-commit-errors-leaves-no-buffer ()
  (review-test-with-repo review-test-dispatch-files
    (review-test-dispatch-fixture)
    ;; commit-two is empty; in the log -p buffer its commit section is
    ;; the first one, under point-min.
    (let ((log (review-test-magit-log-patch)))
      (review-test-comment-spy
        (with-current-buffer log
          (goto-char (point-min))
          (should (equal (review-test-error-message
                          (lambda ()
                            (my/hunk-notes-comment-from-magit-status)))
                         (format "No changes to review in %s"
                                 ;; The error cites the revision the
                                 ;; buffer at point names.
                                 (magit-commit-at-point)))))
        (should (null review-test-comment-buffer))
        (should (null (review-test-review-buffers)))))))

(ert-deftest my/hunk-notes-comment-from-magit-status/file-in-expanded-commit-reviews-the-commit ()
  "A file inside an expanded log commit reviews that commit.
So magit's log -p sections [file commit] do not strand access to the
comments of `C-c , m' on the commit line itself."
  (review-test-with-repo review-test-dispatch-files
    (let* ((log (review-test-magit-log-patch))
           (sha (review-test-rev-parse "HEAD"))
           commit file)
      (with-current-buffer log
        (goto-char (point-min))
        (re-search-forward "^[0-9a-f]+ commit-one$")
        (setq commit (magit-current-section))
        (should (magit-section-match 'commit commit))
        (setq file (car (oref commit children)))
        (should (magit-section-match '[file commit] file))
        (goto-char (oref file start)))
      (review-test-comment-spy
        (with-current-buffer log
          (my/hunk-notes-comment-from-magit-status))
        (should review-test-comment-buffer)
        (should (equal (buffer-name review-test-comment-buffer)
                       (format "*hunk-notes git %s*" sha)))
        (should (equal (with-current-buffer review-test-comment-buffer
                         hunk-notes-diff-id)
                       (format "git-revision:%s" sha)))))))

(ert-deftest my/hunk-notes-comment-from-magit-status/hunk-in-expanded-commit-reviews-the-commit ()
  "A hunk inside an expanded log commit reviews that commit."
  (review-test-with-repo review-test-dispatch-files
    (let* ((log (review-test-magit-log-patch))
           (sha (review-test-rev-parse "HEAD"))
           commit file hunk)
      (with-current-buffer log
        (goto-char (point-min))
        (re-search-forward "^[0-9a-f]+ commit-one$")
        (setq commit (magit-current-section))
        (setq file (car (oref commit children)))
        (should (magit-section-match '[file commit] file))
        (setq hunk (car (oref file children)))
        (should (magit-section-match '[hunk file commit] hunk))
        (goto-char (oref hunk start)))
      (review-test-comment-spy
        (with-current-buffer log
          (my/hunk-notes-comment-from-magit-status))
        (should review-test-comment-buffer)
        (should (equal (buffer-name review-test-comment-buffer)
                       (format "*hunk-notes git %s*" sha)))
        (should (equal (with-current-buffer review-test-comment-buffer
                         hunk-notes-diff-id)
                       (format "git-revision:%s" sha)))))))

(ert-deftest my/hunk-notes-comment-from-magit-status/untracked-file-errors ()
  (review-test-with-repo review-test-dispatch-files
    (review-test-dispatch-fixture)
    (let ((status (review-test-magit-status)))
      (review-test-comment-spy
        (with-current-buffer status
          (goto-char (point-min))
          (re-search-forward "^Untracked files")
          (magit-section-toggle (magit-current-section))
          (re-search-forward "untracked.txt")
          (beginning-of-line)
          (should (equal (review-test-error-message
                          (lambda ()
                            (my/hunk-notes-comment-from-magit-status)))
                         "Untracked file: stage it first, then comment")))
        (should (null review-test-comment-buffer))
        (should (null (review-test-review-buffers)))))))

(ert-deftest my/hunk-notes-comment-from-magit-status/staged-file-reviews-file-since-head ()
  (review-test-with-repo review-test-dispatch-files
    (review-test-dispatch-fixture)
    (let ((status (review-test-magit-status)))
      (review-test-comment-spy
        (with-current-buffer status
          (goto-char (point-min))
          (re-search-forward "^new file\\s-+s.txt$")
          (my/hunk-notes-comment-from-magit-status))
        (should review-test-comment-buffer)
        (should (equal (buffer-name review-test-comment-buffer)
                       "*hunk-notes git HEAD -- s.txt*"))
        (should (equal (with-current-buffer review-test-comment-buffer
                         hunk-notes-diff-id)
                       "git-file:s.txt"))
        (should (string-prefix-p "+staged" review-test-comment-line))))))

(ert-deftest my/hunk-notes-comment-from-magit-status/staged-header-errors ()
  (review-test-with-repo review-test-dispatch-files
    (review-test-dispatch-fixture)
    (let ((status (review-test-magit-status)))
      (review-test-comment-spy
        (with-current-buffer status
          (goto-char (point-min))
          ;; re-search-forward with a ^ anchor: plain search-forward
          ;; would land inside "Unstaged changes" (case-fold-search
          ;; matches "staged changes" there).
          (re-search-forward "^Staged changes")
          (should (equal (review-test-error-message
                          (lambda ()
                            (my/hunk-notes-comment-from-magit-status)))
                         "Point is not on a staged file")))
        (should (null review-test-comment-buffer))
        (should (null (review-test-review-buffers)))))))

(ert-deftest my/hunk-notes-comment-from-magit-status/unstaged-file-reviews-file-since-head ()
  (review-test-with-repo review-test-dispatch-files
    (review-test-dispatch-fixture)
    (let ((status (review-test-magit-status)))
      (review-test-comment-spy
        (with-current-buffer status
          (goto-char (point-min))
          (re-search-forward "^modified\\s-+d.txt$")
          (my/hunk-notes-comment-from-magit-status))
        (should review-test-comment-buffer)
        (should (equal (buffer-name review-test-comment-buffer)
                       "*hunk-notes git HEAD -- d.txt*"))
        (should (equal (with-current-buffer review-test-comment-buffer
                         hunk-notes-diff-id)
                       "git-file:d.txt"))
        ;; Point went to the first changed or context line of the
        ;; first hunk — not to its @@ header.
        (should-not (string-prefix-p "@@" review-test-comment-line))
        (should (string-search "d 2 changed"
                               (with-current-buffer review-test-comment-buffer
                                 (buffer-string))))))))

(ert-deftest my/hunk-notes-comment-from-magit-status/unstaged-header-reviews-working-copy ()
  (review-test-with-repo review-test-dispatch-files
    (review-test-dispatch-fixture)
    (let ((status (review-test-magit-status)))
      (review-test-comment-spy
        (with-current-buffer status
          (goto-char (point-min))
          (re-search-forward "^Unstaged changes")
          (beginning-of-line)
          (my/hunk-notes-comment-from-magit-status))
        (should review-test-comment-buffer)
        (should (equal (buffer-name review-test-comment-buffer)
                       "*hunk-notes git working copy*"))
        (should (equal (with-current-buffer review-test-comment-buffer
                         hunk-notes-diff-id)
                       "git-working-copy"))
        (should (equal (with-current-buffer review-test-comment-buffer
                         hunk-notes-base-revision)
                       "HEAD"))
        (should (equal (with-current-buffer review-test-comment-buffer
                         hunk-notes-target-revision)
                       "working-copy"))))))

(ert-deftest my/hunk-notes-comment-from-magit-status/elsewhere-errors ()
  (review-test-with-repo review-test-dispatch-files
    (let ((status (review-test-magit-status)))
      (review-test-comment-spy
        (with-current-buffer status
          ;; Point above every section: no section at point, so no
          ;; branch of the dispatch can fire.
          (goto-char (point-min))
          (beginning-of-line)
          (should (equal (review-test-error-message
                          (lambda ()
                            (my/hunk-notes-comment-from-magit-status)))
                         "Point is not on a commit or a changed file")))
        (should (null review-test-comment-buffer))
        (should (null (review-test-review-buffers)))))))

;;;; Keymap resolution

(ert-deftest review-keymaps/personal-bindings-reach-the-review-maps ()
  ;; review.el hangs the hunk-notes entry map into personal-map, which
  ;; editing.el binds to C-c globally, and the diff-hl reference
  ;; revision commands onto VC's C-x v prefix.
  ;; keymap-lookup answers prefix keys with an aggregate keymap, so the
  ;; entry map is asserted through the commands behind its keys.
  (should (keymapp (keymap-lookup global-map "C-c ,")))
  (should (eq (keymap-lookup global-map "C-c , o f")
              'my/hunk-notes-review-file-since-head))
  (should (eq (keymap-lookup global-map "C-c , w")
              'my/hunk-notes-review-working-copy))
  (should (eq (keymap-lookup my/hunk-notes-entry-map "o f")
              'my/hunk-notes-review-file-since-head))
  (should (eq (keymap-lookup global-map "C-c v") 'view-mode))
  (should (eq (keymap-lookup global-map "C-x v r")
              'diff-hl-set-reference-rev-in-project))
  (should (eq (keymap-lookup global-map "C-x v R")
              'diff-hl-set-reference-rev)))

(ert-deftest review-keymaps/diff-hl-buffers-stage-on-s-reference-on-r ()
  ;; In a diff-hl buffer, diff-hl's minor-mode C-x v map (stage on s
  ;; and S) merges with VC's prefix map, which carries the reference.
  (with-temp-buffer
    (diff-hl-mode 1)
    (should (eq (key-binding (kbd "C-x v s")) 'diff-hl-stage-dwim))
    (should (eq (key-binding (kbd "C-x v S")) 'diff-hl-stage-dwim))
    (should (eq (key-binding (kbd "C-x v r"))
                'diff-hl-set-reference-rev-in-project))
    (should (eq (key-binding (kbd "C-x v R")) 'diff-hl-set-reference-rev))))

(ert-deftest review-keymaps/magit-status-bindings-resolve-through-the-entry-map ()
  ;; C-c , c is magit-status's own comment command; the rest of the
  ;; prefix falls through to the entry map, the parent of the sparse
  ;; map review.el binds on magit-status-mode-map.
  (should (eq (keymap-lookup magit-status-mode-map "C-c , c")
              'my/hunk-notes-comment-from-magit-status))
  (should (eq (keymap-lookup magit-status-mode-map "C-c , w")
              'my/hunk-notes-review-working-copy))
  (should (eq (keymap-lookup magit-status-mode-map "C-c , m")
              'my/hunk-notes-magit-review-current))
  (should (eq (keymap-lookup magit-status-mode-map "C-c , o f")
              'my/hunk-notes-review-file-since-head))
  (should (eq (keymap-lookup magit-status-mode-map "C-c , o m")
              'hunk-notes-magit-review-commit)))

(ert-deftest review-keymaps/in-a-review-buffer-minor-mode-precedes ()
  (review-test-with-repo review-test-dispatch-files
    (let ((review (my/hunk-notes-review-working-copy)))
      (with-current-buffer review
        (should (equal (buffer-name) "*hunk-notes git working copy*"))
        (should (equal hunk-notes-diff-id "git-working-copy"))
        (should hunk-notes-mode)
        ;; hunk-notes' own map shadows personal-map's whole C-c ,
        ;; prefix inside its review buffers.
        (should (eq (key-binding (kbd "C-c , c")) 'hunk-notes-comment-dwim))
        (should (eq (key-binding (kbd "C-c , o f"))
                    'my/hunk-notes-review-file-since-head))
        ;; review.el shadows C-c , m inside review buffers (bead .3).
        (should (eq (key-binding (kbd "C-c , m"))
                    'my/hunk-notes-magit-review-current))
        (should-error (my/hunk-notes-magit-review-current)
                      :type 'user-error)))))

;;;; ECA routing (bead dotfiles-p3q)

(defmacro review-test-with-eca-sessions (bindings &rest body)
  "Run BODY with fake ECA sessions as the only running ones.
BINDINGS is a list of (VAR ID FOLDER...): each VAR is bound to a
session with ID owning FOLDERs.  Nothing talks to an ECA server."
  (declare (indent 1))
  `(progn
     (skip-unless (locate-library "eca"))
     (require 'eca)
     (let* (,@(mapcar (lambda (b)
                        ;; Constructor keywords, not setf: the struct's
                        ;; setf expanders exist only once eca is loaded,
                        ;; after this macro has expanded.
                        `(,(car b) (make-eca--session
                                    :id ,(nth 1 b)
                                    :workspace-folders (list ,@(nthcdr 2 b)))))
                      bindings)
            (eca--sessions nil))
       ,@(mapcar (lambda (b)
                   `(setq eca--sessions
                          (eca-assoc eca--sessions ,(nth 1 b) ,(car b))))
                 bindings)
       ,@body)))

(ert-deftest review-eca/pins-the-session-owning-the-reviewed-worktree ()
  "From worktree X's review, the send goes to X's session, not another."
  (review-test-with-repo review-test-dispatch-files
    (let* ((main (directory-file-name review-test-root))
           (wt (expand-file-name "wt" review-test-root)))
      (review-test-git "worktree" "add" "--quiet" "-b" "side" wt)
      (review-test-write "wt/d.txt" "changed in the worktree\n")
      ;; Hash order puts the main session first: a first-match lookup
      ;; (`eca-session-for-root') would pick it for the nested worktree.
      (review-test-with-eca-sessions ((s-main 1 main) (s-wt 2 wt))
        (let* ((default-directory (file-name-as-directory wt))
               (review (my/hunk-notes-review-working-copy))
               opened sent-session sent-prompt)
          (with-current-buffer review
            ;; A stale pin from an earlier send must not win.
            (setq-local eca--session-id-cache 1)
            ;; The reviewed root is the worktree, even when the buffer
            ;; itself sits elsewhere.
            (setq default-directory (file-name-as-directory main))
            (cl-letf (((symbol-function 'hunk-notes--prompt-for-send)
                       (lambda () "review prompt"))
                      ((symbol-function 'eca-chat-open)
                       (lambda (s) (setq opened s)))
                      ((symbol-function 'eca-assert-session-running) #'ignore)
                      ((symbol-function 'eca-chat--get-last-buffer)
                       (lambda (_s) (current-buffer)))
                      ((symbol-function 'eca-chat--send-prompt)
                       (lambda (s p) (setq sent-session s sent-prompt p))))
              (hunk-notes-send-prompt-to-agent 'eca))
            (should (eq opened s-wt))
            (should (eq sent-session s-wt))
            (should (equal sent-prompt "review prompt"))
            (should (eq eca--session-id-cache 2))
            (should (eq (eca-session) s-wt))))))))

(ert-deftest review-eca/no-owning-session-refuses-to-send ()
  "With no session for the reviewed repo, error instead of misrouting."
  (review-test-with-repo review-test-dispatch-files
    (review-test-write "d.txt" "changed\n")
    (review-test-with-eca-sessions ((s-other 1 (make-temp-name "/tmp/elsewhere-")))
      (with-current-buffer (my/hunk-notes-review-working-copy)
        (setq-local eca--session-id-cache 1)
        (cl-letf (((symbol-function 'eca-chat-open)
                   (lambda (_s) (error "Should not open a chat"))))
          (should-error (my/hunk-notes-ensure-eca-chat 'eca "p")
                        :type 'user-error))))))

(ert-deftest review-eca/other-agents-are-left-alone ()
  (review-test-with-eca-sessions ()
    (with-temp-buffer
      (should-not (my/hunk-notes-ensure-eca-chat 'copy "p"))
      (should-not eca--session-id-cache))))

;;;; my/hunk-notes--maybe-auto-enable--skip-flydiff-scratch

(defvar review-test-diff-text
  "diff --git a/f b/f\n--- a/f\n+++ b/f\n@@ -1 +1 @@\n-a\n+b\n"
  "Minimal unified diff text for auto-enable tests.")

(ert-deftest review-hunk-notes-auto-enable/skips-diff-hl-flydiff-scratch ()
  "diff-hl's hidden flydiff scratch buffer is never review-annotated."
  (with-temp-buffer
    (insert review-test-diff-text)
    (rename-buffer " *diff-hl-diff*" t)
    (let ((hunk-notes-auto-enable-in-diff-buffers t))
      (diff-mode)
      (should-not hunk-notes-mode)
      (should-not hunk-notes--auto-enabled))))

(ert-deftest review-hunk-notes-auto-enable/still-enables-in-a-visible-diff ()
  "Ordinary diff-mode buffers auto-enable, as the Customize setting says."
  (with-temp-buffer
    (insert review-test-diff-text)
    (rename-buffer "*hunk-notes-auto-enable*")
    (let ((hunk-notes-auto-enable-in-diff-buffers t))
      (diff-mode)
      (should hunk-notes-mode)
      (should hunk-notes--auto-enabled))))

(provide 'review-test)
;;; review-test.el ends here
