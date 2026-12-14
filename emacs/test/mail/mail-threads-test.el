;;; mail-threads-test.el --- Saved searches and thread reading (B7)  -*- lexical-binding: t -*-

;; Run: emacs -Q --batch -l ~/dotfiles/emacs/test/mail/mail-threads-test.el -f ert-run-tests-batch-and-exit
;; Only synthetic messages, in a temporary Maildir (see mail-test-harness.el).
;;
;; Checks that notmuch.el's stock thread reading works on a deep and a
;; branching thread (point after n, p, N, P, M-n, M-p), that the hello
;; screen lists the six saved searches with counts, and that mail.el's
;; key leaves notmuch's reply and compose keys alone.

;;; Code:

(require 'ert)
(require 'cl-lib)

;; In the full config editing.el defines `personal-map' before mail.el
;; loads; under -Q, stand one in so mail.el's key can be checked.
(defvar personal-map (make-sparse-keymap))

(eval-and-compile
  (load (expand-file-name "mail-test-harness"
                          (file-name-directory (or load-file-name
                                                   byte-compile-current-file
                                                   buffer-file-name))))
  (load (expand-file-name "mail" my/mail-test-emacs-directory) nil t))

(defvar notmuch-saved-searches)
(defvar notmuch-show-mode-map)
(defvar notmuch-search-mode-map)
(defvar notmuch-common-keymap)
(defvar notmuch-show-thread-id)
(declare-function notmuch-hello "notmuch-hello")
(declare-function notmuch-search "notmuch")
(declare-function notmuch-search-show-thread "notmuch")
(declare-function notmuch-search-find-thread-id "notmuch")
(declare-function notmuch-show-get-message-id "notmuch-show")
(declare-function notmuch-show-message-visible-p "notmuch-show")
(declare-function notmuch-show-move-to-message-top "notmuch-show")
(declare-function notmuch-tree "notmuch-tree")
(declare-function notmuch-tree-get-message-id "notmuch-tree")
(declare-function notmuch-tree-next-message "notmuch-tree")

;;;; Fixtures

(defconst my/mail-threads-test-saved-searches
  '((:name "inbox" :query "tag:inbox" :key "i")
    (:name "personal" :query "tag:inbox and tag:personal" :key "p")
    (:name "updates" :query "tag:inbox and tag:updates" :key "u")
    (:name "forums" :query "tag:inbox and tag:forums" :key "f")
    (:name "promotions" :query "tag:inbox and tag:promotions" :key "o")
    (:name "social" :query "tag:inbox and tag:social" :key "s"))
  "The value of `notmuch-saved-searches' in custom.el (README.md has it too).")

(defun my/mail-threads-test-chain (prefix n day subject)
  "Return N messages PREFIX1..PREFIXn@example.com, each replying to the last.
They are dated December DAY, one hour apart."
  (cl-loop for i from 1 to n
           for id = (format "%s%d@example.com" prefix i)
           collect (my/mail-test-message
                    :from (if (cl-oddp i) "Alice Example <alice@example.com>"
                            "Bob Example <bob@example.com>")
                    :subject (if (= i 1) subject (concat "Re: " subject))
                    :message-id id
                    :date (format "Mon, %02d Dec 2026 %02d:00:00 +0000"
                                  day (+ 9 i))
                    :in-reply-to (and (> i 1)
                                      (format "%s%d@example.com" prefix (1- i)))
                    :references (cl-loop for j from 1 below i
                                         collect (format "%s%d@example.com"
                                                         prefix j))
                    :body (format "Body of %s%d.\n" prefix i))))

(defun my/mail-threads-test-branching ()
  "A branching thread: r, replies r1 and r2 to it, and r1a replying to r1.
Dated so that date order (r r1 r2 r1a) differs from thread order (r r1 r1a r2)."
  (cl-flet ((msg (id date parents)
              (my/mail-test-message
               :subject (if parents "Re: Branching plan" "Branching plan")
               :message-id (concat id "@example.com")
               :date (format "Tue, 08 Dec 2026 %s:00:00 +0000" date)
               :in-reply-to (and parents (concat (car (last parents))
                                                 "@example.com"))
               :references (mapcar (lambda (p) (concat p "@example.com"))
                                   parents)
               :body (format "Body of %s.\n" id))))
    (list (msg "r" "10" nil)
          (msg "r1" "11" '("r"))
          (msg "r2" "12" '("r"))
          (msg "r1a" "13" '("r" "r1")))))

(defun my/mail-threads-test-messages ()
  "The deep thread d1..d5, the branching thread, and three lone messages."
  (append (my/mail-threads-test-chain "d" 5 7 "Deep discussion")
          (my/mail-threads-test-branching)
          (cl-loop for tab in '("forums" "promotions" "social")
                   for i from 1
                   collect (my/mail-test-message
                            :subject (concat "Lone " tab)
                            :message-id (concat tab "@example.com")
                            :date (format "Tue, 0%d Dec 2026 09:00:00 +0000" i)))))

(defun my/mail-threads-test-tag-tabs ()
  "Tag the fixture with Gmail tabs, as lieer would, inside the sandbox."
  (my/mail-test-notmuch "tag" "+personal" "--" "subject:Deep")
  (my/mail-test-notmuch "tag" "+updates" "--" "subject:Branching")
  (dolist (tab '("forums" "promotions" "social"))
    (my/mail-test-notmuch "tag" (concat "+" tab) "--"
                          (format "id:%s@example.com" tab))))

;;;; Helpers

(defun my/mail-threads-test-wait ()
  "Wait until the current buffer's notmuch process has finished."
  (while (get-buffer-process (current-buffer))
    (accept-process-output (get-buffer-process (current-buffer)) 0.1)))

(defun my/mail-threads-test-keys (keys)
  "Run KEYS through the command loop, as typed; make the shown buffer current."
  (execute-kbd-macro (kbd keys))
  (set-buffer (window-buffer (selected-window))))

(defun my/mail-threads-test-at (id)
  "Assert point is at the top of message ID@example.com."
  (should (equal (notmuch-show-get-message-id t) (concat id "@example.com")))
  (should (= (point) (save-excursion (notmuch-show-move-to-message-top)
                                     (point)))))

(defun my/mail-threads-test-unread-p (id)
  "Non-nil when message ID@example.com still has the unread tag."
  (equal "1" (string-trim
              (my/mail-test-notmuch "count" (format "id:%s@example.com and tag:unread"
                                                    id)))))

;;;; Tests

(ert-deftest my/mail-threads-key-leaves-notmuch-keys ()
  "C-c m m opens notmuch; notmuch's reply and compose keys stay stock."
  (skip-unless (file-directory-p my/mail-notmuch-lisp-directory))
  (should (eq (keymap-lookup personal-map "m m") #'notmuch))
  (require 'notmuch)
  (should (eq (keymap-lookup global-map "C-x m") 'compose-mail))
  (should (eq (keymap-lookup notmuch-common-keymap "m") 'notmuch-mua-new-mail))
  (should (eq (keymap-lookup notmuch-show-mode-map "r") 'notmuch-show-reply-sender))
  (should (eq (keymap-lookup notmuch-show-mode-map "R") 'notmuch-show-reply))
  (should (eq (keymap-lookup notmuch-show-mode-map "SPC") #'notmuch-show-advance))
  (should (eq (keymap-lookup notmuch-search-mode-map "r")
              'notmuch-search-reply-to-thread-sender))
  (should (eq (keymap-lookup notmuch-search-mode-map "R")
              'notmuch-search-reply-to-thread)))

(ert-deftest my/mail-threads-hello-lists-saved-searches ()
  "The hello screen lists inbox and the five tabs, each with its count."
  (skip-unless (file-directory-p my/mail-notmuch-lisp-directory))
  (my/mail-test-with-notmuch (my/mail-threads-test-messages)
    (my/mail-threads-test-tag-tabs)
    (require 'notmuch)
    (let ((notmuch-saved-searches my/mail-threads-test-saved-searches))
      (notmuch-hello)
      (should (eq major-mode 'notmuch-hello-mode))
      ;; inbox: 12 messages; personal: the 5 deep-thread messages;
      ;; updates: the 4 branching messages.
      (dolist (expected '(("inbox" . 12) ("personal" . 5) ("updates" . 4)
                          ("forums" . 1) ("promotions" . 1) ("social" . 1)))
        (goto-char (point-min))
        (should (re-search-forward
                 (format "\\_<%d %s\\_>" (cdr expected) (car expected)) nil t))))))

(ert-deftest my/mail-threads-navigate ()
  "Stock n, p, N, P, M-n, M-p on a deep and a branching thread.
d3 is taken out of the inbox, so opened from the inbox search it is
collapsed: n and p skip it, N and P stop on it, and it stays unread."
  (skip-unless (file-directory-p my/mail-notmuch-lisp-directory))
  (my/mail-test-with-notmuch (my/mail-threads-test-messages)
    (my/mail-threads-test-tag-tabs)
    (my/mail-test-notmuch "tag" "-inbox" "--" "id:d3@example.com")
    (require 'notmuch)
    ;; Two threads: branching (newer, first line) then deep.
    (notmuch-search "tag:inbox and (tag:personal or tag:updates)")
    (my/mail-threads-test-wait)
    (goto-char (point-min))
    (should (= 2 (cl-loop while (notmuch-search-find-thread-id)
                          count t do (forward-line 1))))
    (goto-char (point-min))
    (let ((branching (notmuch-search-find-thread-id)))
      (my/mail-threads-test-keys "RET")
      (should (eq major-mode 'notmuch-show-mode))
      ;; Branching thread, in thread order r r1 r1a r2.
      (my/mail-threads-test-at "r")
      (my/mail-threads-test-keys "n") (my/mail-threads-test-at "r1")
      (my/mail-threads-test-keys "n") (my/mail-threads-test-at "r1a")
      (my/mail-threads-test-keys "n") (my/mail-threads-test-at "r2")
      (my/mail-threads-test-keys "P") (my/mail-threads-test-at "r1a")
      (my/mail-threads-test-keys "p") (my/mail-threads-test-at "r1")
      ;; Moving onto a message marks it read (notmuch's default).
      (should-not (my/mail-threads-test-unread-p "r1a"))
      ;; M-n: the next thread of the search, the deep one.
      (my/mail-threads-test-keys "M-n")
      (should (eq major-mode 'notmuch-show-mode))
      (my/mail-threads-test-at "d1")
      (let ((d3-body (save-excursion
                       (goto-char (point-min))
                       (search-forward "Body of d3.")
                       (match-beginning 0))))
        (should (invisible-p d3-body)))
      (my/mail-threads-test-keys "n") (my/mail-threads-test-at "d2")
      (my/mail-threads-test-keys "n") (my/mail-threads-test-at "d4")
      (my/mail-threads-test-keys "n") (my/mail-threads-test-at "d5")
      (my/mail-threads-test-keys "p") (my/mail-threads-test-at "d4")
      (my/mail-threads-test-keys "P") (my/mail-threads-test-at "d3")
      (should-not (notmuch-show-message-visible-p))
      (my/mail-threads-test-keys "N") (my/mail-threads-test-at "d4")
      ;; Collapsed messages are passed over but not marked read.
      (should (my/mail-threads-test-unread-p "d3"))
      ;; M-p: back to the branching thread.
      (my/mail-threads-test-keys "M-p")
      (should (eq major-mode 'notmuch-show-mode))
      (should (equal (notmuch-show-get-message-id t) "r@example.com"))
      (should (equal notmuch-show-thread-id branching)))))

(ert-deftest my/mail-threads-tree-order ()
  "notmuch-tree lists the branching thread in thread order and N walks it."
  (skip-unless (file-directory-p my/mail-notmuch-lisp-directory))
  (my/mail-test-with-notmuch (my/mail-threads-test-messages)
    (require 'notmuch)
    (notmuch-tree "subject:Branching")
    (my/mail-threads-test-wait)
    (goto-char (point-min))
    (let ((ids nil))
      (while (notmuch-tree-get-message-id)
        (push (notmuch-tree-get-message-id t) ids)
        (forward-line 1))
      (should (equal (nreverse ids)
                     '("r@example.com" "r1@example.com"
                       "r1a@example.com" "r2@example.com"))))
    (goto-char (point-min))
    (notmuch-tree-next-message)
    (should (equal (notmuch-tree-get-message-id t) "r1@example.com"))))

;;; mail-threads-test.el ends here
