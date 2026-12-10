;;; review-test.el --- Tests for review.el -*- lexical-binding: t -*-

;; Run: emacs -Q --batch -l ~/dotfiles/emacs/review-test.el -f ert-run-tests-batch-and-exit
;; Each test works in its own temporary git repository; nothing is
;; sent to an agent.  The expected storage keys are computed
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

(defvar review-test-status-files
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
                              (make-temp-file "review-test-repo-" t)))
           ;; Comments are saved as they are added: keep them out of
           ;; the real ~/.emacs.d/hunk-notes/reviews/.
           (hunk-notes-storage-directory
            (file-name-as-directory
             (make-temp-file "review-test-store-" t))))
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
           (delete-directory review-test-root t)
           (delete-directory hunk-notes-storage-directory t))))))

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

(defun review-test-lines (changed)
  "Return fifteen lines \"line N\", with the lines in CHANGED marked.
Two marks on opposite ends of the file give `git diff' two distinct
hunks (with the default three lines of context they would merge)."
  (mapconcat (lambda (index)
               (if (memq index changed)
                   (format "line %d changed" index)
                 (format "line %d" index)))
             (number-sequence 1 15) "\n"))

(defun review-test-status-fixture ()
  "Finish the status fixture: empty commit, staged, unstaged, untracked."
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

;;;; Unstaged / staged / last-commit diffs from magit-status

(defun review-test-status-goto (file-re line-re)
  "In the current magit-status buffer, go to LINE-RE inside FILE-RE.
Expand the file section first so its hunks are visible; LINE-RE nil
leaves point on the file line."
  (goto-char (point-min))
  (re-search-forward file-re)
  (beginning-of-line)
  (magit-section-show (magit-current-section))
  (when line-re
    (re-search-forward line-re)
    (beginning-of-line)))

(defun review-test-current-line (buffer)
  "The line at BUFFER's point."
  (with-current-buffer buffer
    (buffer-substring-no-properties (pos-bol) (pos-eol))))

(ert-deftest my/hunk-notes-review-unstaged/opens-on-the-magit-line ()
  (review-test-with-repo review-test-status-files
    (review-test-status-fixture)
    (let* ((status (review-test-magit-status))
           (review (with-current-buffer status
                     (review-test-status-goto "^modified\\s-+d.txt$"
                                              "^\\+d 2 changed$")
                     (my/hunk-notes-review-unstaged))))
      (should (equal (buffer-name review) "*hunk-notes git unstaged*"))
      (with-current-buffer review
        (should hunk-notes-mode)
        (should (equal hunk-notes-diff-id "git-unstaged"))
        ;; Plain `git diff': the staged s.txt is not in it.
        (should-not (string-search "s.txt" (buffer-string))))
      (should (equal (review-test-current-line review) "+d 2 changed")))))

(ert-deftest my/hunk-notes-review-staged/opens-on-the-magit-line ()
  (review-test-with-repo review-test-status-files
    (review-test-status-fixture)
    (let* ((status (review-test-magit-status))
           (review (with-current-buffer status
                     (review-test-status-goto "^new file\\s-+s.txt$"
                                              "^\\+staged line two$")
                     (my/hunk-notes-review-staged))))
      (should (equal (buffer-name review) "*hunk-notes git staged*"))
      (with-current-buffer review
        (should (equal hunk-notes-diff-id "git-staged"))
        (should-not (string-search "d 2 changed" (buffer-string))))
      (should (equal (review-test-current-line review) "+staged line two")))))

(ert-deftest my/hunk-notes-review-staged/file-line-lands-on-file-header ()
  (review-test-with-repo review-test-status-files
    (review-test-status-fixture)
    (let* ((status (review-test-magit-status))
           (review (with-current-buffer status
                     (review-test-status-goto "^new file\\s-+s.txt$" nil)
                     (my/hunk-notes-review-staged))))
      (should (equal (review-test-current-line review)
                     "diff --git a/s.txt b/s.txt")))))

(ert-deftest my/hunk-notes-review-working-copy/opens-on-the-magit-line ()
  (review-test-with-repo review-test-status-files
    (review-test-status-fixture)
    (let* ((status (review-test-magit-status))
           (review (with-current-buffer status
                     (review-test-status-goto "^new file\\s-+s.txt$"
                                              "^\\+staged line two$")
                     (my/hunk-notes-review-working-copy))))
      (should (equal (buffer-name review) "*hunk-notes git working copy*"))
      (should (equal (review-test-current-line review) "+staged line two")))))

(ert-deftest my/hunk-notes-review-unstaged/file-not-in-diff-stays-at-top ()
  (review-test-with-repo review-test-status-files
    (review-test-status-fixture)
    (let* ((status (review-test-magit-status))
           (review (with-current-buffer status
                     (review-test-status-goto "^new file\\s-+s.txt$" nil)
                     (my/hunk-notes-review-unstaged))))
      (should (= (with-current-buffer review (point)) 1)))))

(ert-deftest my/hunk-notes-review-unstaged/from-a-file-buffer-opens-on-its-line ()
  (review-test-with-repo review-test-status-files
    (review-test-status-fixture)
    (let ((review (with-current-buffer
                      (find-file-noselect (expand-file-name "d.txt" review-test-root))
                    (goto-char (point-min))
                    (forward-line 1)    ; line 2, "d 2 changed"
                    ;; Narrowed: the line still counts from the file's top.
                    (narrow-to-region (pos-bol) (point-max))
                    (my/hunk-notes-review-unstaged))))
      (should (equal (buffer-name review) "*hunk-notes git unstaged*"))
      (should (equal (review-test-current-line review) "+d 2 changed")))))

(ert-deftest my/hunk-notes-review-staged/from-a-plain-buffer-opens-at-top ()
  (review-test-with-repo review-test-status-files
    (review-test-status-fixture)
    (let ((review (with-temp-buffer
                    (setq default-directory review-test-root)
                    (my/hunk-notes-review-staged))))
      (should (equal (buffer-name review) "*hunk-notes git staged*"))
      (should (= (with-current-buffer review (point)) 1)))))

(ert-deftest my/hunk-notes-review-staged/nothing-staged-errors-leaves-no-buffer ()
  (review-test-with-repo review-test-status-files
    (let ((status (review-test-magit-status)))
      (with-current-buffer status
        (should (equal (review-test-error-message
                        #'my/hunk-notes-review-staged)
                       "Nothing staged")))
      (should (null (review-test-review-buffers))))))

(ert-deftest my/hunk-notes-review-last-commit/keyed-by-sha-lands-on-line-number ()
  (review-test-with-repo review-test-status-files
    (review-test-write "d.txt" "d 1\nd 2\nd 3\nd 4\nd 5 committed\nd 6\nd 7\nd 8\n")
    (review-test-git "commit" "--quiet" "-am" "commit-two")
    (review-test-write "d.txt" "d 1\nd 2 changed\nd 3\nd 4\nd 5 committed\nd 6\nd 7\nd 8\n")
    (let* ((sha (review-test-rev-parse "HEAD"))
           (status (review-test-magit-status))
           (review (with-current-buffer status
                     (review-test-status-goto "^modified\\s-+d.txt$"
                                              "^\\+d 2 changed$")
                     (my/hunk-notes-review-last-commit))))
      (should (equal (buffer-name review) (format "*hunk-notes git %s*" sha)))
      (with-current-buffer review
        (should (equal hunk-notes-diff-id (format "git-revision:%s" sha))))
      ;; "d 2 changed" is not in the commit; its line 2 is.
      (should (equal (review-test-current-line review) " d 2")))))

(ert-deftest my/hunk-notes--diff-position/first-kept-line-at-or-past-line ()
  (with-temp-buffer
    (insert "diff --git a/f b/f\n--- a/f\n+++ b/f\n"
            "@@ -1,3 +1,3 @@\n a\n-old\n+new\n c\n")
    (let ((line-at (lambda (line)
                     (buffer-substring-no-properties
                      (goto-char (my/hunk-notes--diff-position "f" line))
                      (pos-eol)))))
      (should (equal (funcall line-at 2) "+new"))
      (should (equal (funcall line-at 3) " c"))
      ;; Past every hunk, or no line: the file header.
      (should (equal (funcall line-at 9) "diff --git a/f b/f"))
      (should (equal (funcall line-at nil) "diff --git a/f b/f")))
    (should (null (my/hunk-notes--diff-position "g" 1)))
    ;; With a second file after f, a line past f's hunks still stops at
    ;; f's header rather than running into g.
    (goto-char (point-max))
    (insert "diff --git a/g b/g\n--- a/g\n+++ b/g\n@@ -1 +1 @@\n-x\n+y\n")
    (should (equal (buffer-substring-no-properties
                    (goto-char (my/hunk-notes--diff-position "f" 9)) (pos-eol))
                   "diff --git a/f b/f"))
    (should (equal (buffer-substring-no-properties
                    (goto-char (my/hunk-notes--diff-position "g" 1)) (pos-eol))
                   "+y"))
    ;; A path with a directory matches on its b/ side.
    (insert "diff --git a/sub/x b/sub/x\n--- a/sub/x\n+++ b/sub/x\n"
            "@@ -1 +1 @@\n-p\n+q\n")
    (should (equal (buffer-substring-no-properties
                    (goto-char (my/hunk-notes--diff-position "sub/x" 1)) (pos-eol))
                   "+q"))))

(ert-deftest my/hunk-notes-review-last-commit/empty-head-errors-leaves-no-buffer ()
  (review-test-with-repo review-test-status-files
    ;; The status fixture's HEAD, commit-two, is an empty commit.
    (review-test-status-fixture)
    (with-current-buffer (review-test-magit-status)
      (should (equal (review-test-error-message
                      #'my/hunk-notes-review-last-commit)
                     "No changes to review in HEAD")))
    (should (null (review-test-review-buffers)))))

(ert-deftest my/hunk-notes-review-working-copy/clean-tree-errors-leaves-no-buffer ()
  (review-test-with-repo review-test-status-files
    (should (equal (review-test-error-message
                    #'my/hunk-notes-review-working-copy)
                   "No changes since HEAD"))
    (should (null (review-test-review-buffers)))))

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

(ert-deftest review-keymaps/diff-keys-are-global-and-reach-magit-status ()
  ;; C-c , u / i / h live in the entry map, so they work everywhere;
  ;; magit-status binds no C-c , of its own to shadow them.
  (should (eq (keymap-lookup global-map "C-c , u")
              'my/hunk-notes-review-unstaged))
  (should (eq (keymap-lookup global-map "C-c , i")
              'my/hunk-notes-review-staged))
  (should (eq (keymap-lookup global-map "C-c , h")
              'my/hunk-notes-review-last-commit))
  (should-not (keymap-lookup magit-status-mode-map "C-c ,"))
  (review-test-with-repo review-test-status-files
    (with-current-buffer (review-test-magit-status)
      (should (eq (key-binding (kbd "C-c , u"))
                  'my/hunk-notes-review-unstaged))
      (should-not (key-binding (kbd "C-c , c")))
      (should (eq (key-binding (kbd "C-c , m"))
                  'my/hunk-notes-magit-review-current))
      (should-not (key-binding (kbd "C-c , o m"))))))

(ert-deftest review-keymaps/in-a-review-buffer-minor-mode-precedes ()
  (review-test-with-repo review-test-status-files
    ;; Something to review: a clean working copy opens no buffer.
    (review-test-status-fixture)
    (let ((review (my/hunk-notes-review-working-copy)))
      (with-current-buffer review
        (should (equal (buffer-name) "*hunk-notes git working copy*"))
        (should (equal hunk-notes-diff-id "git-working-copy"))
        (should hunk-notes-mode)
        ;; hunk-notes' own map wins on the keys it binds — s sends
        ;; rather than reviewing staged changes, hence C-c , i for
        ;; those; the rest of C-c , falls through to the entry map.
        (should (eq (key-binding (kbd "C-c , s"))
                    'hunk-notes-send-prompt-to-agent))
        (should (eq (key-binding (kbd "C-c , i"))
                    'my/hunk-notes-review-staged))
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
  (review-test-with-repo review-test-status-files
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
  (review-test-with-repo review-test-status-files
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

;;;; Sending with options, and clearing a review

(defun review-test-comment-first-addition ()
  "In the current review buffer, comment on its first added line."
  (goto-char (point-min))
  (re-search-forward "^\\+[^+]")
  (beginning-of-line)
  (hunk-notes-comment-dwim "fix it"))

(defun review-test-commented-working-copy ()
  "Return a working-copy review of a changed d.txt, with one comment."
  (review-test-write "d.txt" "d 1\nd 2 changed\nd 3\nd 4\nd 5\nd 6\nd 7\nd 8\n")
  (let ((review (my/hunk-notes-review-working-copy)))
    (with-current-buffer review
      (review-test-comment-first-addition))
    review))

(defun review-test-send (agent with-diff clear)
  "Send the current review to AGENT as `C-c , s' does.
Answer the \"include the diff\" question WITH-DIFF and the \"clear\"
question CLEAR; return what the `copy' agent put on the kill ring."
  (let ((answers (list with-diff clear))
        (kill-ring nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) (symbol-name agent)))
              ((symbol-function 'y-or-n-p)
               (lambda (&rest _) (pop answers))))
      (call-interactively #'hunk-notes-send-prompt-to-agent))
    (car kill-ring)))

(ert-deftest review-send/without-diff-explains-the-lines-and-clears ()
  (review-test-with-repo review-test-status-files
    (with-current-buffer (review-test-commented-working-copy)
      (let* ((file (hunk-notes-storage-file))
             (prompt (progn (should (file-exists-p file))
                            (review-test-send 'copy nil t))))
        (should-not (string-match-p "```diff" prompt))
        (should (string-search my/hunk-notes--no-diff-note prompt))
        (should (string-match-p "new line 2:\nfix it" prompt))
        (should-not hunk-notes-comments)
        (should-not (file-exists-p file))))))

(ert-deftest review-send/with-diff-and-no-clear-keeps-everything ()
  (review-test-with-repo review-test-status-files
    (with-current-buffer (review-test-commented-working-copy)
      (let ((prompt (review-test-send 'copy t nil)))
        (should (string-match-p "```diff" prompt))
        (should (string-match-p "^\\+d 2 changed" prompt))
        (should-not (string-search my/hunk-notes--no-diff-note prompt))
        (should (= 1 (length hunk-notes-comments)))
        (should (file-exists-p (hunk-notes-storage-file)))))))

(ert-deftest review-send/non-interactive-asks-nothing-and-keeps-comments ()
  "The batch send calls it this way."
  (review-test-with-repo review-test-status-files
    (with-current-buffer (review-test-commented-working-copy)
      (let ((kill-ring nil))
        (cl-letf (((symbol-function 'y-or-n-p)
                   (lambda (&rest _) (error "Asked a question"))))
          (hunk-notes-send-prompt-to-agent 'copy))
        (should (string-match-p "```diff" (car kill-ring)))
        (should (= 1 (length hunk-notes-comments)))))))

(ert-deftest review-send/failed-send-keeps-the-comments ()
  "The shell agent with no command configured signals before sending."
  (review-test-with-repo review-test-status-files
    (with-current-buffer (review-test-commented-working-copy)
      (let ((hunk-notes-agent-shell-command nil))
        (should-error (review-test-send 'shell t t) :type 'user-error)
        (should (= 1 (length hunk-notes-comments)))
        (should (file-exists-p (hunk-notes-storage-file)))))))

(ert-deftest review-send/agent-that-switches-buffers-still-clears-the-review ()
  "The buffer agent leaves another buffer current; clear the review anyway."
  (review-test-with-repo review-test-status-files
    (let ((review (review-test-commented-working-copy)))
      (with-current-buffer review
        (review-test-send 'buffer t t)
        (should-not (eq (current-buffer) review)))
      (should-not (buffer-local-value 'hunk-notes-comments review)))))

(ert-deftest review-clear-key/empties-the-buffer-and-leaves-other-reviews ()
  (review-test-with-repo review-test-status-files
    (review-test-status-fixture)
    (let ((unstaged (my/hunk-notes-review-unstaged))
          (staged (my/hunk-notes-review-staged)))
      (dolist (review (list unstaged staged))
        (with-current-buffer review (review-test-comment-first-addition)))
      (let ((file (with-current-buffer unstaged (hunk-notes-storage-file))))
        (my/hunk-notes--clear-key file)
        (should-not (file-exists-p file)))
      (with-current-buffer unstaged
        (should-not hunk-notes-comments)
        ;; Numbering starts over, not from the cleared comments' ids.
        (review-test-comment-first-addition)
        (should (equal "R1" (hunk-notes-comment-id
                             (car hunk-notes-comments)))))
      (with-current-buffer staged
        (should (= 1 (length hunk-notes-comments)))
        (should (file-exists-p (hunk-notes-storage-file)))))))

(defun review-test-write-saved-review (name text)
  "Write TEXT as saved review NAME in `hunk-notes-storage-directory'."
  (write-region text nil (expand-file-name name hunk-notes-storage-directory)
                nil 'silent))

(ert-deftest review-saved-reviews/lists-only-readable-reviews-with-comments ()
  (let ((hunk-notes-storage-directory
         (file-name-as-directory (make-temp-file "review-test-store-" t)))
        (review "((metadata (repo-root . \"/r/\") (diff-id . \"d\")) (comments (:id \"R1\") (:id \"R2\")))"))
    (unwind-protect
        (progn
          (review-test-write-saved-review "aaaaaaaaa.el" review)
          ;; Same repo, diff and count: the labels must still differ.
          (review-test-write-saved-review "bbbbbbbbb.el" review)
          (review-test-write-saved-review
           "empty.el" "((metadata (diff-id . \"e\")) (comments))")
          (review-test-write-saved-review "number.el" "42")
          (review-test-write-saved-review "garbage.el" "(((")
          (let ((reviews (my/hunk-notes--saved-reviews)))
            (should (equal (mapcar (lambda (r) (file-name-nondirectory (cdr r)))
                                   reviews)
                           '("aaaaaaaaa.el" "bbbbbbbbb.el")))
            (should (string-suffix-p "/r/  d  (2 comments)" (car (car reviews))))
            (should (string-suffix-p "[bbbbbbb]" (car (cadr reviews))))))
      (delete-directory hunk-notes-storage-directory t))))

(ert-deftest review-clear-review/defaults-to-the-current-buffers-review ()
  (review-test-with-repo review-test-status-files
    (review-test-status-fixture)
    (let ((unstaged (my/hunk-notes-review-unstaged))
          (staged (my/hunk-notes-review-staged))
          offered-default)
      (dolist (review (list unstaged staged))
        (with-current-buffer review (review-test-comment-first-addition)))
      (with-current-buffer unstaged
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt _collection _pred _require _initial _hist
                            default)
                     (setq offered-default default)))
                  ((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
          (my/hunk-notes-clear-review))
        (should (string-match-p "git-unstaged" offered-default))
        (should-not hunk-notes-comments))
      (with-current-buffer staged
        (should (= 1 (length hunk-notes-comments)))))))

(ert-deftest review-send-all/no-review-with-comments-is-a-user-error ()
  (cl-letf (((symbol-function 'my/hunk-notes-review-buffers) (lambda () nil))
            ((symbol-function 'hunk-notes-send-prompt-to-agent)
             (lambda (&rest _) (error "Sent something"))))
    (should (equal "No open review buffer has comments"
                   (review-test-error-message #'my/hunk-notes-send-all-to-eca)))))

(ert-deftest review-send-all/sends-each-review-and-reports-failures ()
  (let (sent)
    (cl-letf (((symbol-function 'my/hunk-notes-review-buffers)
               (lambda () (list (current-buffer) (current-buffer))))
              ((symbol-function 'hunk-notes-send-prompt-to-agent)
               (lambda (agent)
                 (push agent sent)
                 (when (= 2 (length sent)) (user-error "No session")))))
      (my/hunk-notes-send-all-to-eca)
      (should (equal sent '(eca eca))))))

(ert-deftest review-clear-review/nothing-chosen-or-saved-is-a-user-error ()
  (review-test-with-repo review-test-status-files
    (should (equal "No saved review has comments"
                   (review-test-error-message #'my/hunk-notes-clear-review)))
    (let ((review (review-test-commented-working-copy)))
      (with-current-buffer review
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "")))
          (should (equal "No review chosen"
                         (review-test-error-message
                          #'my/hunk-notes-clear-review))))
        (should (= 1 (length hunk-notes-comments)))))))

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
