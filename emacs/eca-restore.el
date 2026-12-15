;;; eca-restore.el --- Reopen ECA chats after Emacs dies  -*- lexical-binding: t -*-

;; A force quit skips `kill-emacs-hook', so the list of open ECA chats is
;; written while Emacs runs: on a timer and whenever sessions change.
;; After a restart, M-x my/eca-restore-open-chats starts each workspace's
;; session and reopens its chats; agents.el also runs it after
;; `desktop-read'.  It is never run at startup: a chat that was
;; mid-tool-call when Emacs died could jam it again before it is usable.
;;
;; Tests: emacs -Q --batch -l ~/dotfiles/emacs/test/eca/eca-restore-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'cl-lib)

(declare-function eca-vals "eca-util")
(declare-function eca-get "eca-util")
(declare-function eca-session-for-root "eca-util")
(declare-function eca-create-session "eca-util")
(declare-function eca-start-session "eca")
(declare-function eca--session-status "eca-util")
(declare-function eca--session-chats "eca-util")
(declare-function eca--session-workspace-folders "eca-util")
(declare-function eca-api-request-async "eca-api")
(declare-function eca-chat-title "eca-chat")
(declare-function eca-chat--begin-opening "eca-chat")
(declare-function eca-chat--finish-opening "eca-chat")
(declare-function eca-chat--handle-open-response "eca-chat")
(declare-function eca--session-last-chat-buffer "eca-util")
(defvar eca--sessions)
(defvar eca-chat-history-page-size)

(defvar my/eca-open-chats-file
  (locate-user-emacs-file "eca-open-chats.eld")
  "Where the open ECA chats are written.  The previous Emacs's copy is
kept beside it as `my/eca-open-chats-previous-file'.")

(defvar my/eca-open-chats-previous-file
  (locate-user-emacs-file "eca-open-chats.prev.eld")
  "The snapshot left by an earlier Emacs, moved aside on this Emacs's first write.")

(defvar my/eca-snapshot-interval 60
  "Seconds between snapshots of the open ECA chats.")

(defvar my/eca--snapshot-timer nil)
(defvar my/eca--last-snapshot nil
  "The chats last written, so an unchanged list is not rewritten.")

;;;; Snapshot

(defun my/eca--open-chats ()
  "Return ((ROOT (ID . TITLE)...)...) for the chats with live buffers."
  (cl-loop
   for session in (eca-vals eca--sessions)
   for chats = (cl-loop for (id . buf) in (eca--session-chats session)
                        when (and (stringp id) (buffer-live-p buf))
                        collect (cons id (with-current-buffer buf
                                           (or (ignore-errors
                                                 (substring-no-properties
                                                  (eca-chat-title)))
                                               ""))))
   when chats
   collect (cons (car (eca--session-workspace-folders session)) chats)))

(defun my/eca--read-snapshot (file)
  "Return the plist in FILE, or nil when FILE is missing or unreadable."
  (when (file-readable-p file)
    (ignore-errors
      (with-temp-buffer
        (insert-file-contents file)
        (read (current-buffer))))))

(defun my/eca--write-snapshot (chats)
  "Write CHATS to `my/eca-open-chats-file' atomically.
The first write of this Emacs moves an earlier Emacs's file aside to
`my/eca-open-chats-previous-file', so starting one session before
restoring does not overwrite the full list."
  (let ((old (my/eca--read-snapshot my/eca-open-chats-file)))
    (when (and old (not (equal (plist-get old :pid) (emacs-pid))))
      (rename-file my/eca-open-chats-file my/eca-open-chats-previous-file t)))
  (let ((tmp (concat my/eca-open-chats-file ".tmp")))
    (with-temp-file tmp
      (let ((print-length nil) (print-level nil))
        (prin1 (list :pid (emacs-pid)
                     :time (format-time-string "%F %T")
                     :chats chats)
               (current-buffer))))
    (rename-file tmp my/eca-open-chats-file t)))

(defun my/eca-snapshot-open-chats ()
  "Record the open ECA chats in `my/eca-open-chats-file'.
Writes nothing when no chat is open, so a fresh Emacs keeps the last
list, and nothing when the list has not changed."
  (interactive)
  (with-demoted-errors "my/eca-snapshot-open-chats: %S"
    (when (bound-and-true-p eca--sessions)
      (let ((chats (my/eca--open-chats)))
        (when (and chats (not (equal chats my/eca--last-snapshot)))
          (my/eca--write-snapshot chats)
          (setq my/eca--last-snapshot chats))))))

(defun my/eca-snapshot-enable ()
  "Start snapshotting open ECA chats on a timer and on session changes."
  (add-hook 'eca-sessions-updated-hook #'my/eca-snapshot-open-chats)
  (unless (timerp my/eca--snapshot-timer)
    (setq my/eca--snapshot-timer
          (run-with-timer my/eca-snapshot-interval my/eca-snapshot-interval
                          #'my/eca-snapshot-open-chats))))

;;;; Restore

(defun my/eca--snapshot-to-restore ()
  "Return the snapshot an earlier Emacs wrote, or nil.
That is the current file unless this Emacs has already written it, in
which case the earlier one was moved to the previous file."
  (let ((cur (my/eca--read-snapshot my/eca-open-chats-file)))
    (if (and cur (not (equal (plist-get cur :pid) (emacs-pid))))
        cur
      (my/eca--read-snapshot my/eca-open-chats-previous-file))))

(defun my/eca--open-chat-ids (session ids done)
  "Reopen chat IDS in SESSION one after another.
Then call DONE with the number reopened and the number already open.
ECA opens one chat at a time per session, so each `chat/open' is sent
from the previous one's callback.  Nothing here waits."
  (let ((opened 0) (already 0))
    (cl-labels
        ((next (rest)
           (let ((id (car rest)))
             (cond
              ((null rest) (funcall done opened already))
              ((buffer-live-p (eca-get (eca--session-chats session) id))
               (cl-incf already)
               (next (cdr rest)))
              (t
               (condition-case err
                   (open id (cdr rest))
                 (error
                  (eca-chat--finish-opening session id)
                  (message "ECA restore: could not reopen %s: %S" id err)
                  (next (cdr rest))))))))
         (open (id rest)
               (let ((from-buf (eca--session-last-chat-buffer session)))
                 (eca-chat--begin-opening session id)
                 (eca-api-request-async
                  session
                  :method "chat/open"
                  :params (append (list :chatId id)
                                  (when (bound-and-true-p eca-chat-history-page-size)
                                    (list :limit eca-chat-history-page-size)))
                  :success-callback
                  (lambda (res)
                    (with-demoted-errors "my/eca-restore-open-chats: %S"
                      (when (eca-chat--handle-open-response
                             session from-buf id res)
                        (cl-incf opened)))
                    (next rest))
                  :error-callback
                  (lambda (err)
                    (eca-chat--finish-opening session id)
                    (message "ECA restore: could not reopen %s: %S" id err)
                    (next rest))))))
      (next ids))))

(defun my/eca-restore-open-chats ()
  "Start the ECA session of each workspace in the last snapshot and
reopen the chats that were open.  Returns right away; a message
reports each workspace as its chats come back."
  (interactive)
  (require 'eca)
  (require 'eca-chat)
  (let* ((snap (my/eca--snapshot-to-restore))
         (entries (plist-get snap :chats)))
    (if (null entries)
        (message "ECA restore: no snapshot of open chats to restore")
      (message "ECA restore: %d workspace(s) from the snapshot of %s"
               (length entries) (plist-get snap :time))
      (dolist (entry entries)
        (let* ((root (car entry))
               (ids (mapcar #'car (cdr entry))))
          (if (not (file-directory-p root))
              (message "ECA restore: skipping %s, which no longer exists" root)
            (let* ((default-directory (file-name-as-directory root))
                   (session (or (eca-session-for-root root)
                                (eca-create-session (list root)))))
              (if (eq (eca--session-status session) 'starting)
                  (message "ECA restore: %s is still starting; run again when it is up" root)
                (eca-start-session
                 session
                 (lambda (s)
                   (my/eca--open-chat-ids
                    s ids
                    (lambda (n already)
                      (message "ECA restore: %s: reopened %d, %d already open, %d failed"
                               (file-name-nondirectory root) n already
                               (- (length ids) n already))))))))))))))

(provide 'eca-restore)
;;; eca-restore.el ends here
