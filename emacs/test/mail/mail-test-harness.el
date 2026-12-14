;;; mail-test-harness.el --- Synthetic Maildir and notmuch sandbox for mail tests  -*- lexical-binding: t -*-

;; Shared by the mail tests.  Load it with
;;   (load (expand-file-name "mail-test-harness" <this directory>))
;;
;; Privacy rule: tests never reach real mail.  Loading this file points
;; NOTMUCH_CONFIG at a file that doesn't exist, so a stray notmuch call
;; fails instead of falling back to ~/.notmuch-config.  Real notmuch
;; work happens only inside `my/mail-test-with-notmuch', which builds a
;; Maildir and a notmuch config in a temporary directory, refuses any
;; database under /opt/mail, and indexes with `notmuch new --no-hooks'.

;;; Code:

(require 'cl-lib)
(require 'ert)

(defconst my/mail-test-directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory of the mail tests (test/mail/).")

(defconst my/mail-test-emacs-directory
  (expand-file-name "../../" my/mail-test-directory)
  "The dotfiles emacs/ directory, where mail*.el live.")

(defconst my/mail-test-forbidden-roots '("/opt/mail/")
  "The harness refuses a notmuch database under any of these directories.")

;; A notmuch run outside `my/mail-test-with-notmuch' finds no config
;; file and stops with an error.
(setenv "NOTMUCH_CONFIG"
        (expand-file-name "no-such-notmuch-config"
                          (make-temp-file "mail-test-noconfig-" t)))
(setenv "NOTMUCH_PROFILE" nil)

;; mail.el binds a key in editing.el's `personal-map', which the full
;; config loads first.
(defvar personal-map (make-sparse-keymap))

;;;; Loading

(defun my/mail-test-use-markdown-mode ()
  "Put markdown-mode, from the user's ELPA directory, on `load-path'.
emacs -Q doesn't.  Signal an error if it isn't installed."
  (push (or (car (file-expand-wildcards
                  (expand-file-name "~/.emacs.d/elpa/markdown-mode-*")))
            (error "markdown-mode is not installed in ~/.emacs.d/elpa"))
        load-path))

;; The show and compose hooks of mail.el turn on `olivetti-mode'.
;; emacs -Q has no package autoloads, so load olivetti from the user's ELPA.
(push (or (car (file-expand-wildcards
                (expand-file-name "~/.emacs.d/elpa/olivetti-*")))
          (error "olivetti is not installed in ~/.emacs.d/elpa"))
      load-path)
(require 'olivetti)

;;;; No network

(defmacro my/mail-test-no-network (&rest body)
  "Run BODY with every way to reach the network or a browser signalling.
If BODY starts with :keep-browse-url, `browse-url' stays real (for tests
of mailto links, which set the web browser to a recorder)."
  (declare (indent 0) (debug t))
  (let ((functions '(url-retrieve url-retrieve-synchronously
                     url-queue-retrieve)))
    (if (eq (car body) :keep-browse-url)
        (pop body)
      (push 'browse-url functions))
    `(cl-letf ,(mapcar (lambda (f)
                         `((symbol-function ',f)
                           (lambda (&rest _) (error "Network call: %s" ',f))))
                       functions)
       ,@body)))

;;;; Messages

(defvar my/mail-test-message-counter 0
  "Counter for unique Maildir file names.")

(cl-defun my/mail-test-message (&key (from "Alice Example <alice@example.com>")
                                     (to "Test User <test@example.com>")
                                     (subject "Test message")
                                     (date "Mon, 07 Dec 2026 10:00:00 +0000")
                                     message-id in-reply-to references
                                     (content-type "text/plain; charset=utf-8")
                                     (extra-headers nil)
                                     (body "Hello.\n"))
  "Return the text of a synthetic RFC 822 message.
MESSAGE-ID, IN-REPLY-TO and REFERENCES are given without angle brackets.
EXTRA-HEADERS is a list of (NAME . VALUE).  CONTENT-TYPE goes in the
Content-Type header as is; BODY must already be encoded to match it."
  (concat
   (format "From: %s\nTo: %s\nSubject: %s\nDate: %s\n" from to subject date)
   (format "Message-ID: <%s>\n"
           (or message-id
               (format "msg-%d@example.com"
                       (cl-incf my/mail-test-message-counter))))
   (if in-reply-to (format "In-Reply-To: <%s>\n" in-reply-to) "")
   (if references
       (format "References: %s\n"
               (mapconcat (lambda (id) (format "<%s>" id)) references " "))
     "")
   "MIME-Version: 1.0\n"
   (format "Content-Type: %s\n" content-type)
   (mapconcat (lambda (h) (format "%s: %s\n" (car h) (cdr h))) extra-headers "")
   "\n"
   body))

(defun my/mail-test-fixture-thread ()
  "Return a three-message synthetic thread (Alice, Bob's reply, Alice's reply).
Its messages are a@example.com, b@example.com and c@example.com."
  (list
   (my/mail-test-message
    :subject "Lunch on Friday" :message-id "a@example.com"
    :date "Mon, 07 Dec 2026 10:00:00 +0000"
    :body "Shall we have lunch on Friday?\n")
   (my/mail-test-message
    :from "Bob Example <bob@example.com>"
    :subject "Re: Lunch on Friday" :message-id "b@example.com"
    :date "Mon, 07 Dec 2026 11:00:00 +0000"
    :in-reply-to "a@example.com" :references '("a@example.com")
    :body "Yes, noon works for me.\n\n> Shall we have lunch on Friday?\n")
   (my/mail-test-message
    :subject "Re: Lunch on Friday" :message-id "c@example.com"
    :date "Mon, 07 Dec 2026 12:00:00 +0000"
    :in-reply-to "b@example.com"
    :references '("a@example.com" "b@example.com")
    :body "Great, see you at noon.\n")))

;;;; Maildir

(defun my/mail-test-build-maildir (maildir messages)
  "Create MAILDIR (with cur/, new/, tmp/) and write MESSAGES into new/.
Each message is either a string (the message text, written as UTF-8) or
\(file . PATH) to copy an .eml fixture byte for byte."
  (dolist (sub '("cur" "new" "tmp"))
    (make-directory (expand-file-name sub maildir) t))
  (dolist (message messages)
    (let ((target (expand-file-name
                   (format "new/%d.%d.fixture"
                           (cl-incf my/mail-test-message-counter)
                           (emacs-pid))
                   maildir)))
      (if (and (consp message) (eq (car message) 'file))
          (copy-file (cdr message) target)
        (let ((coding-system-for-write 'utf-8-unix))
          (write-region message nil target nil 'silent))))))

;;;; notmuch sandbox

(defun my/mail-test-check-database-path (path)
  "Signal an error if PATH resolves to a directory under /opt/mail."
  (let ((true (file-name-as-directory (file-truename path))))
    (dolist (root my/mail-test-forbidden-roots)
      (when (or (string-prefix-p root true)
                (string-prefix-p (file-name-as-directory (file-truename root))
                                 true))
        (error "Refusing to run notmuch on %s: it is under %s" true root)))
    true))

(defun my/mail-test-write-config (config maildir)
  "Write a notmuch CONFIG file whose database is MAILDIR."
  (with-temp-file config
    (insert "[database]\n"
            "path=" maildir "\n"
            "[user]\n"
            "name=Test User\n"
            "primary_email=test@example.com\n"
            "[new]\n"
            "tags=unread;inbox;\n"
            "ignore=\n"
            "[search]\n"
            "exclude_tags=deleted;spam;trash;\n"
            "[maildir]\n"
            "synchronize_flags=false\n")))

(defun my/mail-test-notmuch (&rest args)
  "Run notmuch with ARGS in the current sandbox; return its output.
Signal an error, with the output, if it exits non-zero."
  (unless (getenv "MY_MAIL_TEST_SANDBOX")
    (error "my/mail-test-notmuch called outside `my/mail-test-with-notmuch'"))
  (with-temp-buffer
    (let ((status (apply #'call-process "notmuch" nil t nil args)))
      (unless (eq status 0)
        (error "notmuch %s failed (%s): %s"
               (string-join args " ") status (buffer-string)))
      (buffer-string))))

(defmacro my/mail-test-with-notmuch (messages &rest body)
  "Run BODY with notmuch indexing a fresh Maildir of MESSAGES.
MESSAGES is evaluated; see `my/mail-test-build-maildir'.  Inside BODY,
NOTMUCH_CONFIG names a temporary config whose database is that Maildir,
and `notmuch new --no-hooks' has run.  Skip the test when notmuch isn't
installed.  The temporary directory and the buffers BODY creates are
removed afterwards."
  (declare (indent 1) (debug t))
  `(progn
     (skip-unless (executable-find "notmuch"))
     (let* ((root (file-name-as-directory
                   (file-truename (make-temp-file "mail-test-" t))))
            (maildir (expand-file-name "Maildir" root))
            (config (expand-file-name "notmuch-config" root))
            (previous-buffers (buffer-list))
            (process-environment
             (append (list (concat "NOTMUCH_CONFIG=" config)
                           "MY_MAIL_TEST_SANDBOX=1")
                     process-environment)))
       (unwind-protect
           (progn
             (my/mail-test-build-maildir maildir ,messages)
             (my/mail-test-check-database-path maildir)
             (my/mail-test-write-config config maildir)
             (my/mail-test-notmuch "new" "--no-hooks" "--quiet")
             ,@body)
         (dolist (buffer (buffer-list))
           (unless (memq buffer previous-buffers)
             (with-current-buffer buffer (set-buffer-modified-p nil))
             (kill-buffer buffer)))
         (delete-directory root t)))))

(provide 'mail-test-harness)
;;; mail-test-harness.el ends here
