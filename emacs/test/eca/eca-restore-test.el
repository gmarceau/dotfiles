;;; eca-restore-test.el --- Tests for eca-restore.el  -*- lexical-binding: t -*-

;; Run: emacs -Q --batch -l ~/dotfiles/emacs/test/eca/eca-restore-test.el -f ert-run-tests-batch-and-exit
;; ECA itself is stubbed: sessions are plists, and `chat/open' requests are
;; queued so each test decides when and how they answer.

;;; Code:

(require 'ert)
(require 'cl-lib)
(load (expand-file-name "../../eca-restore"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)

(defvar eca--sessions nil)
(defvar eca-chat-history-page-size nil)
(defvar my/eca-test-requests nil
  "Pending stubbed `chat/open' requests, oldest first: (ID SUCCESS ERROR).")

(defun my/eca-test-session (root chats &optional status)
  "A fake session for ROOT with CHATS, an alist of (ID . BUFFER)."
  (list :root root :chats chats :status (or status 'started)))

(defmacro my/eca-test-with-stubs (sessions &rest body)
  "Run BODY with ECA stubbed over SESSIONS, and snapshot files in a temp dir."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "eca-restore-test" t))
          (my/eca-open-chats-file (expand-file-name "snap.eld" dir))
          (my/eca-open-chats-previous-file (expand-file-name "snap.prev.eld" dir))
          (my/eca--last-snapshot nil)
          (my/eca-test-requests nil)
          (eca--sessions ,sessions))
     (unwind-protect
         (cl-letf (((symbol-function 'eca-vals) #'identity)
                   ((symbol-function 'eca-get)
                    (lambda (alist key) (cdr (assoc key alist))))
                   ((symbol-function 'eca--session-chats)
                    (lambda (s) (plist-get s :chats)))
                   ((symbol-function 'eca--session-workspace-folders)
                    (lambda (s) (list (plist-get s :root))))
                   ((symbol-function 'eca--session-status)
                    (lambda (s) (plist-get s :status)))
                   ((symbol-function 'eca--session-last-chat-buffer) #'ignore)
                   ((symbol-function 'eca-chat-title)
                    (lambda () (buffer-name)))
                   ((symbol-function 'eca-chat--begin-opening) #'ignore)
                   ((symbol-function 'eca-chat--finish-opening) #'ignore)
                   ((symbol-function 'eca-chat--handle-open-response)
                    (lambda (_s _from id _res) id))
                   ((symbol-function 'eca-api-request-async)
                    (lambda (_s &rest args)
                      (setq my/eca-test-requests
                            (append my/eca-test-requests
                                    (list (list (plist-get (plist-get args :params) :chatId)
                                                (plist-get args :success-callback)
                                                (plist-get args :error-callback))))))))
           ,@body)
       (delete-directory dir t))))

(defun my/eca-test-answer (&optional fail)
  "Answer the oldest pending request, as a failure when FAIL."
  (pcase-let ((`(,_id ,ok ,err) (pop my/eca-test-requests)))
    (if fail (funcall err "boom") (funcall ok '(:found t)))))

;;;; Snapshot

(ert-deftest my/eca-open-chats-lists-live-chats-per-workspace ()
  (let ((a (generate-new-buffer "chat A"))
        (dead (generate-new-buffer "dead")))
    (kill-buffer dead)
    (unwind-protect
        (my/eca-test-with-stubs
            (list (my/eca-test-session "/w/one" `(("a" . ,a) ("d" . ,dead)))
                  (my/eca-test-session "/w/two" `(("x" . ,dead))))
          (should (equal (my/eca--open-chats) '(("/w/one" ("a" . "chat A"))))))
      (kill-buffer a))))

(ert-deftest my/eca-snapshot-skips-empty-and-unchanged ()
  (let ((a (generate-new-buffer "chat A")))
    (unwind-protect
        (my/eca-test-with-stubs
            (list (my/eca-test-session "/w/one" nil))
          ;; No open chat: nothing written, so an earlier list survives.
          (my/eca-snapshot-open-chats)
          (should-not (file-exists-p my/eca-open-chats-file))
          (setq eca--sessions (list (my/eca-test-session "/w/one" `(("a" . ,a)))))
          (my/eca-snapshot-open-chats)
          (should (equal (plist-get (my/eca--read-snapshot my/eca-open-chats-file) :chats)
                         '(("/w/one" ("a" . "chat A")))))
          (delete-file my/eca-open-chats-file)
          (my/eca-snapshot-open-chats)
          (should-not (file-exists-p my/eca-open-chats-file)))
      (kill-buffer a))))

(ert-deftest my/eca-first-write-keeps-the-earlier-emacs-snapshot ()
  (my/eca-test-with-stubs nil
    (with-temp-file my/eca-open-chats-file
      (prin1 '(:pid -1 :time "then" :chats (("/w/old" ("o" . "old")))) (current-buffer)))
    ;; Before this Emacs writes, the earlier snapshot is the current file.
    (should (equal (plist-get (my/eca--snapshot-to-restore) :time) "then"))
    (my/eca--write-snapshot '(("/w/new" ("n" . "new"))))
    ;; After, it has moved aside and is still what restore uses.
    (should (equal (plist-get (my/eca--snapshot-to-restore) :chats)
                   '(("/w/old" ("o" . "old")))))
    ;; A second write by this Emacs does not overwrite it.
    (my/eca--write-snapshot '(("/w/new2" ("n" . "new"))))
    (should (equal (plist-get (my/eca--snapshot-to-restore) :time) "then"))))

;;;; Restore

(ert-deftest my/eca-open-chat-ids-opens-one-at-a-time ()
  (let ((live (generate-new-buffer "live")) result)
    (unwind-protect
        (my/eca-test-with-stubs nil
          (let ((s (my/eca-test-session "/w" `(("b" . ,live)))))
            (my/eca--open-chat-ids s '("a" "b" "c" "d")
                                   (lambda (n already) (setq result (list n already))))
            (should (equal (mapcar #'car my/eca-test-requests) '("a")))
            (my/eca-test-answer)
            ;; "b" already has a buffer, so "c" is next.
            (should (equal (mapcar #'car my/eca-test-requests) '("c")))
            (my/eca-test-answer t)
            (should (equal (mapcar #'car my/eca-test-requests) '("d")))
            (should-not result)
            (my/eca-test-answer)
            (should (equal result (list 2 1)))))
      (kill-buffer live))))

(ert-deftest my/eca-open-chat-ids-continues-after-a-synchronous-error ()
  (let (result)
    (my/eca-test-with-stubs nil
      (cl-letf (((symbol-function 'eca-chat--begin-opening)
                 (lambda (_s id) (when (equal id "a") (user-error "Another chat is already opening")))))
        (my/eca--open-chat-ids (my/eca-test-session "/w" nil) '("a" "b")
                               (lambda (n already) (setq result (list n already))))
        (should (equal (mapcar #'car my/eca-test-requests) '("b")))
        (my/eca-test-answer)
        (should (equal result (list 1 0)))))))

(ert-deftest my/eca-restore-starts-sessions-and-skips-missing-workspaces ()
  (let ((root (make-temp-file "eca-ws" t)) started created)
    (unwind-protect
        (my/eca-test-with-stubs nil
          (with-temp-file my/eca-open-chats-file
            (prin1 `(:pid -1 :time "then"
                          :chats ((,root ("a" . "A") ("b" . "B"))
                                  ("/no/such/dir" ("z" . "Z"))))
                   (current-buffer)))
          (cl-letf (((symbol-function 'require) #'ignore)
                    ((symbol-function 'eca-session-for-root) #'ignore)
                    ((symbol-function 'eca-create-session)
                     (lambda (roots) (push roots created)
                       (my/eca-test-session (car roots) nil 'stopped)))
                    ((symbol-function 'eca-start-session)
                     (lambda (s on-ready) (push (plist-get s :root) started)
                       (funcall on-ready s))))
            (my/eca-restore-open-chats)
            (should (equal started (list root)))
            (should (equal created (list (list root))))
            (should (equal (mapcar #'car my/eca-test-requests) '("a")))))
      (delete-directory root t))))

;;; eca-restore-test.el ends here
