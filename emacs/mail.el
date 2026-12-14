;;; mail.el --- Reading mail with notmuch  -*- lexical-binding: t -*-

;; notmuch.el comes from Homebrew's notmuch formula (never from MELPA),
;; so the Emacs side always matches the notmuch command it talks to.
;; Loading this file only puts notmuch's autoloads in place: notmuch
;; itself loads the first time a notmuch command runs (M-x notmuch).
;; If the directory is missing (no notmuch installed), a warning says so.
;; Tests: test/mail/ (see README.md, "Mail").

;;; Code:

(defgroup my/mail nil
  "Reading mail with notmuch."
  :group 'mail)

(defcustom my/mail-notmuch-lisp-directory
  "/opt/homebrew/share/emacs/site-lisp/notmuch"
  "Directory holding the notmuch.el that ships with the notmuch command.
When it doesn't exist, mail.el warns and sets nothing up."
  :type 'directory)

(declare-function notmuch-cli-version "notmuch-lib")
(defvar notmuch-emacs-version)

(defun my/mail-check-notmuch-version ()
  "Warn when notmuch.el and the notmuch command differ in version.
Run once, when notmuch first loads; it starts one `notmuch --version'."
  (let ((cli (notmuch-cli-version)))
    (unless (equal cli notmuch-emacs-version)
      (display-warning
       'my/mail
       (format "notmuch.el is %s but the notmuch command is %s; \
check `my/mail-notmuch-lisp-directory' and `notmuch-command'"
               notmuch-emacs-version cli)))))

(if (not (file-directory-p my/mail-notmuch-lisp-directory))
    (display-warning
     'my/mail
     (format "No notmuch.el in %s; install notmuch (brew install notmuch) \
or set `my/mail-notmuch-lisp-directory'"
             my/mail-notmuch-lisp-directory))
  (add-to-list 'load-path my/mail-notmuch-lisp-directory)
  (load "notmuch-autoloads" nil t)
  (with-eval-after-load 'notmuch
    (my/mail-check-notmuch-version)))

;;; B7: saved searches and keys

;; Threads read with notmuch.el's own keys and options, unchanged (see
;; README.md, "Saved searches and thread reading").  The saved searches
;; (inbox and the five Gmail tabs) are `notmuch-saved-searches' in
;; custom.el.  One key here: C-c m m opens the notmuch hello screen.  It
;; leaves `C-x m' (compose) and notmuch's own keys alone.
(defvar personal-map)                   ; from editing.el, loaded first
(declare-function notmuch "notmuch")
(keymap-set personal-map "m m" #'notmuch)

;; SPC in a thread scrolls and moves to the next message, but never
;; archives: notmuch's default, `notmuch-show-advance-and-archive',
;; removes inbox at the end of the thread, which lieer pushes to Gmail.
;; Archive on purpose with a, A, x or X.
(defvar notmuch-show-mode-map)
(declare-function notmuch-show-advance "notmuch-show")
(with-eval-after-load 'notmuch-show
  (keymap-set notmuch-show-mode-map "SPC" #'notmuch-show-advance))

;;; HTML mail as Markdown

;; How an HTML part reaches the screen.  In notmuch-show buffers,
;; `my/mail-show-setup' sets `mm-text-html-renderer' buffer-locally to
;; `my/mail-render-html-part'.  Since that isn't `shr', notmuch hands
;; HTML parts to Gnus' mm, which calls `my/mail-render-html-part' with
;; the part's handle: it decodes the HTML, converts it to Markdown with
;; pandoc and inserts it.

(defconst my/mail-pandoc-filter
  (expand-file-name "mail-pandoc-minimal.lua"
                    (file-name-directory
                     (or load-file-name byte-compile-current-file
                         buffer-file-name)))
  "Lua filter for pandoc: flattens tables.")

(defconst my/mail-pandoc-format
  (concat "markdown"
          "-raw_html-raw_attribute-native_divs-native_spans-fenced_divs"
          "-bracketed_spans-link_attributes-header_attributes"
          "-inline_code_attributes"
          "-escaped_line_breaks-smart")
  "Pandoc's Markdown without raw HTML or attribute syntax.
Without escaped_line_breaks a line break is two trailing spaces, not a
backslash; without smart, -- and quotes aren't backslash-escaped.")

(defun my/mail-html-to-markdown (html)
  "Convert HTML to Markdown with pandoc and `my/mail-pandoc-filter'.
Signal an error, with pandoc's messages, when pandoc is missing, fails
or warns (for example about input that isn't valid UTF-8)."
  (with-temp-buffer
    (insert html)
    (let* ((coding-system-for-write 'utf-8-unix)
           (coding-system-for-read 'utf-8-unix)
           ;; stderr goes into the buffer too: with --fail-if-warnings
           ;; pandoc writes nothing to stderr when it succeeds.
           (status (call-process-region
                    (point-min) (point-max) "pandoc" t t nil
                    ;; html+raw_html: an <iframe> stays raw HTML (dropped
                    ;; by the writer) instead of pandoc fetching its src.
                    "--sandbox" "--fail-if-warnings" "--from=html+raw_html"
                    (concat "--to=" my/mail-pandoc-format)
                    "--wrap=none"
                    (concat "--lua-filter=" my/mail-pandoc-filter))))
      (unless (eq status 0)
        (error "pandoc failed (exit status %s): %s"
               status (string-trim (buffer-string))))
      (buffer-string))))

;; mm (Gnus' MIME library) is loaded by notmuch; the macros
;; `mm-with-part' and `mm-handle-type' are needed only to compile.  When
;; mail.el is loaded as source, mm is not loaded at startup: the macros
;; expand when the functions first run, after notmuch has loaded mm.
(eval-when-compile
  (when (bound-and-true-p byte-compile-current-file)
    (require 'mm-decode)))
(declare-function mm-charset-to-coding-system "mm-util")
(declare-function mm-insert-inline "mm-view")
(declare-function mm-decode-content-transfer-encoding "mm-bodies")
(declare-function mm-disable-multibyte "mm-util")
(declare-function mail-content-type-get "mail-parse")
(defvar mm-text-html-renderer)

(defun my/mail-html-part-string (handle)
  "Return the HTML of the mm HANDLE as a decoded string.
The charset comes from the part's Content-Type, else UTF-8.  An
unknown charset is an error."
  (let* ((charset (mail-content-type-get (mm-handle-type handle) 'charset))
         (coding (if charset
                     (or (mm-charset-to-coding-system charset nil t)
                         (error "Unknown charset %s in HTML part" charset))
                   'utf-8)))
    (mm-with-part handle
      (decode-coding-string (buffer-string) coding))))

(declare-function notmuch-wash-excerpt-citations "notmuch-wash")

(defun my/mail-render-html-part (handle)
  "Insert the HTML part HANDLE at point as Markdown.
This is the `mm-text-html-renderer' of notmuch-show buffers.  If pandoc
fails, notmuch shows the error in place of the part.
Quoted text (Markdown `>' lines, as pandoc writes an HTML blockquote,
Gmail's quoted replies included) is folded like a plain-text citation,
and a short signature after `-- ' too: notmuch's own citation regexp
does it, so any Markdown blockquote in the mail is folded as well."
  (let ((beg (point)))
    (mm-insert-inline handle (my/mail-html-to-markdown
                              (my/mail-html-part-string handle)))
    (save-restriction
      (narrow-to-region beg (point))
      (notmuch-wash-excerpt-citations nil nil))))

(declare-function notmuch-show-mime-type "notmuch-show")
(declare-function notmuch-match-content-type "notmuch-lib")
(defvar notmuch-show-insert-header-p-function)

(defun my/mail-part-button-p (part _hide)
  "Non-nil when PART gets a part button: only attachments do.
An attachment is a part with a file name, or one that is neither text/*
nor multipart/*.  This is `notmuch-show-insert-header-p-function' in
notmuch-show buffers.  A part notmuch hides and gives no button (the
alternative not chosen) isn't inserted at all."
  (let ((type (notmuch-show-mime-type part)))
    (or (plist-get part :filename)
        (not (or (notmuch-match-content-type type "text/*")
                 (notmuch-match-content-type type "multipart/*"))))))

(defun my/mail-show-setup ()
  "Show this notmuch-show buffer's HTML parts as Markdown.
Part buttons only for attachments (see `my/mail-part-button-p')."
  (setq-local mm-text-html-renderer #'my/mail-render-html-part)
  (setq-local notmuch-show-insert-header-p-function #'my/mail-part-button-p))

(add-hook 'notmuch-show-mode-hook #'my/mail-show-setup)

;;; mail.el ends here
