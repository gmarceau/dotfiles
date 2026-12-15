;;; agent-tools-test.el --- Tests for agent-tools.el -*- lexical-binding: t -*-

;; Run: emacs -Q --batch -l ~/dotfiles/lisp/agent-tools-test.el -f ert-run-tests-batch-and-exit
;; The git repository is a fake made in a temporary directory.

;;; Code:

(require 'ert)
(require 'ert-x)
(package-initialize)
(load (expand-file-name "agent-tools" (file-name-directory (or load-file-name buffer-file-name))))

;;;; Helpers

(defmacro agent-tools-test-with-repo (files &rest body)
  "Run BODY with $JUMP_CODE_HOME set to a temporary git repository.
The repository holds FILES, a list of (NAME . CONTENT). Skip the test
unless `git' and `fzf' are found. Delete the repository afterwards."
  (declare (indent 1))
  `(progn
     (skip-unless (and (executable-find "git") (executable-find "fzf")))
     (let ((root (file-name-as-directory (make-temp-file "agent-tools-repo-" t))))
       (unwind-protect
           (progn
             (dolist (file ,files)
               (let ((name (expand-file-name (car file) root)))
                 (make-directory (file-name-directory name) t)
                 (write-region (cdr file) nil name nil 'silent)))
             (let ((default-directory root))
               (call-process "git" nil nil nil "init" "--quiet")
               (call-process "git" nil nil nil "add" "."))
             (with-environment-variables (("JUMP_CODE_HOME" root))
               ,@body))
         (delete-directory root t)))))

;;;; jump-to-code-form-at-point

(defun agent-tools-test-form-at (text)
  "Return `jump-to-code-form-at-point' in emacs-lisp-mode TEXT at its \"|\"."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert text)
    (goto-char (point-min))
    (search-forward "|")
    (delete-char -1)
    (jump-to-code-form-at-point)))

(ert-deftest jump-to-code-form-at-point/on-open-paren ()
  (should (equal (agent-tools-test-form-at "x |(jump-to-code \"a.ts\" 3) y")
                 '("a.ts" 3))))

(ert-deftest jump-to-code-form-at-point/after-close-paren ()
  (should (equal (agent-tools-test-form-at "x (jump-to-code \"a.ts\" 3)| y")
                 '("a.ts" 3))))

(ert-deftest jump-to-code-form-at-point/in-string-argument ()
  (should (equal (agent-tools-test-form-at "(jump-to-code \"a.|ts\" \"anchor\")")
                 '("a.ts" "anchor"))))

(ert-deftest jump-to-code-form-at-point/other-form-is-nil ()
  (should-not (agent-tools-test-form-at "(message \"a.|ts\")"))
  (should-not (agent-tools-test-form-at "plain| text")))

(ert-deftest jump-to-code-form-at-point/non-string-argument-is-nil ()
  (should-not (agent-tools-test-form-at "(jump-to-code| name)")))

;;;; jump-to-code-file and jump-to-code

(ert-deftest jump-to-code-file/first-fzf-match ()
  (agent-tools-test-with-repo '(("src/ClientQueueClock.ts" . "") ("doc/notes.md" . ""))
    (let ((root (getenv "JUMP_CODE_HOME")))
      (should (equal (jump-to-code-file "ClientQueueClock" root)
                     (expand-file-name "src/ClientQueueClock.ts" root))))))

(ert-deftest jump-to-code-file/no-match-is-user-error ()
  (agent-tools-test-with-repo '(("a.ts" . ""))
    (should-error (jump-to-code-file "zzz" (getenv "JUMP_CODE_HOME"))
                  :type 'user-error)))

(ert-deftest jump-to-code-file/git-failure-is-user-error-not-a-file ()
  (skip-unless (and (executable-find "git") (executable-find "fzf")))
  (let ((root (file-name-as-directory (make-temp-file "agent-tools-no-repo-" t))))
    (unwind-protect
        (should-error (jump-to-code-file "a" root) :type 'user-error)
      (delete-directory root t))))

(defmacro agent-tools-test-jumping (&rest body)
  "Run BODY in a temporary buffer; kill the buffers it visits."
  `(let ((buffers (buffer-list)))
     (unwind-protect
         (with-temp-buffer
           (save-window-excursion ,@body))
       (dolist (buffer (buffer-list))
         (unless (memq buffer buffers) (kill-buffer buffer))))))

(defconst agent-tools-test-files
  '(("src/a.ts" . "one\ntwo\nthree\n")))

(ert-deftest jump-to-code/opens-file-at-line-anchor ()
  (agent-tools-test-with-repo agent-tools-test-files
    (agent-tools-test-jumping
     (jump-to-code "a.ts" 2)
     (should (equal (file-name-nondirectory buffer-file-name) "a.ts"))
     (should (= (line-number-at-pos) 2)))))

(ert-deftest jump-to-code/opens-file-at-search-anchor ()
  (agent-tools-test-with-repo agent-tools-test-files
    (agent-tools-test-jumping
     (jump-to-code "a.ts" "three")
     (should (= (line-number-at-pos) 3)))))

(ert-deftest jump-to-code/other-window ()
  (agent-tools-test-with-repo agent-tools-test-files
    (agent-tools-test-jumping
     (let ((window (selected-window)))
       (jump-to-code "a.ts" nil t)
       (should-not (eq (selected-window) window))
       (should (equal (file-name-nondirectory buffer-file-name) "a.ts"))))))

(ert-deftest jump-to-code/pushes-mark ()
  (agent-tools-test-with-repo agent-tools-test-files
    (agent-tools-test-jumping
     (let ((from (current-buffer)))
       (jump-to-code "a.ts")
       (should (eq (marker-buffer (car global-mark-ring)) from))))))

(ert-deftest jump-to-code/no-form-at-point-is-user-error ()
  (with-temp-buffer
    (insert "plain text")
    (should-error (advice-eval-interactive-spec (cadr (interactive-form 'jump-to-code)))
                  :type 'user-error)))

(ert-deftest jump-to-code/unset-home-is-user-error ()
  (with-environment-variables (("JUMP_CODE_HOME" nil))
    (should-error (jump-to-code "a.ts") :type 'user-error)))

;;; agent-tools-test.el ends here
