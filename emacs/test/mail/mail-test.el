;;; mail-test.el --- Tests for mail.el's HTML conversion glue  -*- lexical-binding: t -*-

;; Run: emacs -Q --batch -l ~/dotfiles/emacs/test/mail/mail-test.el -f ert-run-tests-batch-and-exit
;; Only synthetic messages, in a temporary Maildir (see mail-test-harness.el).
;; Tests that run pandoc are skipped when pandoc isn't installed.

;;; Code:

(require 'ert)
(require 'cl-lib)
(eval-and-compile
  (load (expand-file-name "mail-test-harness"
                          (file-name-directory (or load-file-name
                                                   byte-compile-current-file
                                                   buffer-file-name))))
  (load (expand-file-name "mail" my/mail-test-emacs-directory) nil t))

(declare-function notmuch-show "notmuch-show")
(declare-function notmuch-show-handlers-for "notmuch-show")
(defvar mm-text-html-renderer)
(defvar notmuch-multipart/alternative-discouraged)
(defvar notmuch-show-insert-header-p-function)

;;;; Helpers

(defmacro my/mail-test-no-network (&rest body)
  "Run BODY with every way to reach the network or a browser signalling."
  (declare (indent 0) (debug t))
  `(cl-letf ,(mapcar (lambda (f)
                       `((symbol-function ',f)
                         (lambda (&rest _) (error "Network call: %s" ',f))))
                     '(url-retrieve url-retrieve-synchronously
                       url-queue-retrieve browse-url))
     ,@body))

(defun my/mail-test-thread-of (id)
  "Return the thread id of the message ID in the current sandbox."
  (string-trim (my/mail-test-notmuch "search" "--output=threads"
                                     (concat "id:" id))))

(defun my/mail-test-show-text (id)
  "Open the thread of message ID; return the buffer's text."
  (require 'notmuch)
  (notmuch-show (my/mail-test-thread-of id))
  (buffer-substring-no-properties (point-min) (point-max)))

(defun my/mail-test-body (text)
  "Return the part of TEXT after the message headers (its first blank line)."
  (substring text (+ (string-search "\n\n" text) 2)))

(defun my/mail-test-show-only ()
  "Open the only thread in the current sandbox; return the text after
its headers."
  (require 'notmuch)
  (notmuch-show (string-trim (my/mail-test-notmuch "search" "--output=threads"
                                                   "*")))
  (my/mail-test-body (buffer-substring-no-properties (point-min) (point-max))))

(defun my/mail-test-eml (name)
  "Return the fixture eml/NAME as a message for `my/mail-test-with-notmuch'."
  (cons 'file (expand-file-name (concat "eml/" name) my/mail-test-directory)))

(defconst my/mail-test-newsletter-html
  (concat
   "<html><head><style>.x{color:red}</style>"
   "<script>alert('x')</script></head><body>"
   "<table role=\"presentation\" width=\"600\"><tr><td>"
   "<table><tr><td><h1>Weekly News</h1></td></tr><tr><td>"
   "<p>Hello <b>reader</b>, see <a href=\"https://example.com/a\">our site</a>"
   " and <a href=\"https://example.com/b\">another</a>.</p>"
   "<img src=\"https://example.com/logo.png\" alt=\"Logo\">"
   "<p>Again <a href=\"https://example.com/a\">our site</a>.</p>"
   "</td><td>Side column</td></tr></table></td></tr></table>"
   "</body></html>\n")
  "A layout-table newsletter with an image and three links, two the same.")

(defun my/mail-test-html-message (id html)
  "Return an HTML-only message with Message-ID ID and body HTML."
  (my/mail-test-message :message-id id :subject "Weekly News"
                        :content-type "text/html; charset=utf-8"
                        :body html))

(defun my/mail-test-alternative-message (id)
  "Return a multipart/alternative message ID: plain and HTML parts."
  (my/mail-test-message
   :message-id id :subject "Both parts"
   :content-type "multipart/alternative; boundary=\"b1\""
   :body (concat "--b1\nContent-Type: text/plain; charset=utf-8\n\n"
                 "Plain version.\n"
                 "--b1\nContent-Type: text/html; charset=utf-8\n\n"
                 "<p>HTML <b>version</b>.</p>\n"
                 "--b1--\n")))

;;;; Sentinel

(ert-deftest my/mail-stock-html-handler-exists ()
  "notmuch still has the text/html handler that mail.el relies on.
If this fails, notmuch.el changed how it shows HTML: mail.el's
`mm-text-html-renderer' route must be re-checked."
  (skip-unless (file-directory-p my/mail-notmuch-lisp-directory))
  (require 'notmuch)
  (should (fboundp 'notmuch-show-insert-part-text/html))
  (should (fboundp 'notmuch-mm-display-part-inline))
  (should (member 'notmuch-show-insert-part-text/html
                  (notmuch-show-handlers-for "text/html")))
  (should (boundp 'notmuch-multipart/alternative-discouraged)))

;;;; Wiring

(ert-deftest my/mail-renderer-is-buffer-local ()
  "The renderer is set only in notmuch-show buffers, not globally."
  (skip-unless (file-directory-p my/mail-notmuch-lisp-directory))
  (my/mail-test-with-notmuch (my/mail-test-fixture-thread)
    (require 'notmuch)
    (let ((global (default-value 'mm-text-html-renderer)))
      (my/mail-test-show-text "a@example.com")
      (should (eq mm-text-html-renderer #'my/mail-render-html-part))
      (should (local-variable-p 'mm-text-html-renderer))
      (should (eq (default-value 'mm-text-html-renderer) global))
      (should-not (eq global #'my/mail-render-html-part)))))

(ert-deftest my/mail-html-only-message-shows-markdown ()
  "An HTML-only message shows as Markdown: flat tables, inline links."
  (skip-unless (executable-find "pandoc"))
  (my/mail-test-no-network
    (my/mail-test-with-notmuch
        (list (my/mail-test-html-message "news@example.com"
                                         my/mail-test-newsletter-html))
      (let ((text (my/mail-test-body
                   (my/mail-test-show-text "news@example.com"))))
        (should (string-search "# Weekly News" text))
        (should (string-search "Hello **reader**, see [our site](https://example.com/a) and [another](https://example.com/b)."
                               text))
        (should (string-search "Again [our site](https://example.com/a)." text))
        (should (string-search "Side column" text))
        (should (string-search "![Logo](https://example.com/logo.png)" text))
        (should-not (string-search "alert" text))
        (should-not (string-search "<" text))
        (should-not (string-search "|" text))))))

(ert-deftest my/mail-converter-receives-and-inserts ()
  "The converter gets the decoded HTML; its Markdown is inserted."
  (skip-unless (file-directory-p my/mail-notmuch-lisp-directory))
  (let ((seen nil))
    (cl-letf (((symbol-function 'my/mail-html-to-markdown)
               (lambda (html) (push html seen) "Converted *text*\n")))
      (my/mail-test-no-network
        (my/mail-test-with-notmuch
            (list (my/mail-test-html-message "s@example.com"
                                             "<p>Café ✓</p>\n"))
          (let ((text (my/mail-test-show-text "s@example.com")))
            (should (equal seen '("<p>Café ✓</p>\n")))
            (should (string-search "Converted *text*" text))))))))

(ert-deftest my/mail-windows-1252-quoted-printable ()
  "A windows-1252 quoted-printable HTML part reaches the converter decoded."
  (skip-unless (file-directory-p my/mail-notmuch-lisp-directory))
  (let ((seen nil))
    (cl-letf (((symbol-function 'my/mail-html-to-markdown)
               (lambda (html) (push html seen) "ok\n")))
      (my/mail-test-no-network
        (my/mail-test-with-notmuch
            (list (cons 'file (expand-file-name "eml/html-windows-1252-qp.eml"
                                                my/mail-test-directory)))
          (my/mail-test-show-text "cp1252@example.com")
          (should (= (length seen) 1))
          (should (string-search "<h1>Café menu</h1>" (car seen)))
          (should (string-search "Espresso € 2 – “fresh” daily. <a href=\"https://example.com/menu\">"
                                 (car seen))))))))

(ert-deftest my/mail-alternative-hides-html-by-default ()
  "With notmuch's stock rule, a plain+HTML message shows the plain part
and its HTML part is not converted when the thread opens."
  (skip-unless (file-directory-p my/mail-notmuch-lisp-directory))
  (let ((calls 0))
    (cl-letf (((symbol-function 'my/mail-html-to-markdown)
               (lambda (_html) (cl-incf calls) "Converted HTML\n")))
      (my/mail-test-no-network
        (my/mail-test-with-notmuch (list (my/mail-test-alternative-message
                                          "alt@example.com"))
          (let ((text (my/mail-test-show-text "alt@example.com")))
            (should (string-search "Plain version." text))
            (should-not (string-search "Converted HTML" text))
            (should (= calls 0))))))))

(ert-deftest my/mail-discouraged-setting-chooses-the-part ()
  "notmuch's discouraged-types setting decides which alternative is shown."
  (skip-unless (file-directory-p my/mail-notmuch-lisp-directory))
  (let* ((msgs nil)
         (notmuch-multipart/alternative-discouraged
          (lambda (msg) (push msg msgs) '("text/plain"))))
    (cl-letf (((symbol-function 'my/mail-html-to-markdown)
               (lambda (_html) "Converted HTML\n")))
      (my/mail-test-no-network
        (my/mail-test-with-notmuch (list (my/mail-test-alternative-message
                                          "alt@example.com"))
          (let ((text (my/mail-test-show-text "alt@example.com")))
            (should (string-search "Converted HTML" text))
            (should-not (string-search "Plain version." text))
            (should (equal (plist-get (car msgs) :id) "alt@example.com"))))))))

(ert-deftest my/mail-conversion-failure-shows-the-error ()
  "When the converter fails, notmuch shows its error and fetches nothing."
  (skip-unless (file-directory-p my/mail-notmuch-lisp-directory))
  (cl-letf (((symbol-function 'my/mail-html-to-markdown)
             (lambda (_html) (error "pandoc failed with exit status 1"))))
    (my/mail-test-no-network
      (my/mail-test-with-notmuch
          (list (my/mail-test-html-message
                 "f@example.com"
                 (concat "<p>Secret</p>"
                         "<img src=\"https://example.com/t.gif\" alt=\"T\">\n")))
        (let ((text (my/mail-test-show-text "f@example.com")))
          (should (string-search "pandoc failed with exit status 1" text))
          (should-not (string-search "Secret" text))
          (should-not (string-search "t.gif" text)))))))

(ert-deftest my/mail-gmail-line-breaks-leave-no-backslashes ()
  "Gmail's <br> and <div><br></div> give clean Markdown, without backslashes."
  (skip-unless (executable-find "pandoc"))
  (should (equal (my/mail-html-to-markdown
                  (concat "<div dir=\"ltr\">First line.<br><div><br></div>"
                          "<div><a href=\"https://example.com/x\">"
                          "https://example.com/x</a><br></div>"
                          "<div><br></div>-- <br><div>Name</div>"
                          "<div>One<br>Two</div></div>"))
                 (concat "First line.\n\nhttps://example.com/x\n\n--\n\n"
                         "Name\n\nOne  \nTwo\n"))))

(ert-deftest my/mail-link-to-itself-is-bare ()
  "A link whose text is its own address shows as the bare address,
unescaped; other links stay [text](URL)."
  (skip-unless (executable-find "pandoc"))
  (should (equal (my/mail-html-to-markdown
                  (concat "<p><a href=\"https://example.com/x_y?a=1&amp;b=2\">"
                          "https://example.com/x_y?a=1&amp;b=2</a> "
                          "<a href=\"mailto:a@example.com\">a@example.com</a> "
                          "<a href=\"https://example.com\">site</a></p>"))
                 (concat "https://example.com/x_y?a=1&b=2 a@example.com "
                         "[site](https://example.com)\n"))))

(ert-deftest my/mail-iframe-is-dropped-not-fetched ()
  "An <iframe> (a tracking frame) is dropped: pandoc doesn't try to fetch
it, so there is no warning and no error."
  (skip-unless (executable-find "pandoc"))
  (should (equal (my/mail-html-to-markdown
                  (concat "<p>Before</p>"
                          "<iframe src=\"http://example.com/st?x=1\"></iframe>"
                          "<p>After</p>"))
                 "Before\n\nAfter\n")))

(ert-deftest my/mail-pandoc-warning-signals ()
  "Input pandoc warns about (bytes that aren't UTF-8) is an error with
pandoc's message, not a guess."
  (skip-unless (executable-find "pandoc"))
  (let ((err (should-error (my/mail-html-to-markdown
                            (string-to-multibyte "<p>Caf\351</p>")))))
    (should (string-search "not UTF-8" (cadr err)))))

(ert-deftest my/mail-unknown-charset-signals ()
  "An HTML part with a charset Emacs doesn't know is an error."
  (require 'mm-decode)
  (with-temp-buffer
    (insert "<p>x</p>")
    (should-error (my/mail-html-part-string
                   (mm-make-handle (current-buffer)
                                   '("text/html" (charset . "no-such-charset")))))))

(ert-deftest my/mail-pandoc-missing-signals ()
  "The converter signals an error when pandoc is missing."
  (let ((exec-path nil))
    (should-error (my/mail-html-to-markdown "<p>x</p>"))))

(ert-deftest my/mail-loading-does-not-load-mm ()
  "Loading mail.el (as source) loads neither notmuch nor Gnus' mm."
  (with-temp-buffer
    (should (eq 0 (call-process
                   (expand-file-name invocation-name invocation-directory)
                   nil t nil "-Q" "--batch"
                   "--eval" "(defvar personal-map (make-sparse-keymap))"
                   "-l" (expand-file-name "mail.el" my/mail-test-emacs-directory)
                   "--eval" "(prin1 (list 'result (featurep 'notmuch) \
(featurep 'mm-decode) (featurep 'mm-view)))")))
    (goto-char (point-min))
    (search-forward "(result ")
    (goto-char (match-beginning 0))
    (should (equal (read (current-buffer)) '(result nil nil nil)))))

;;;; Always the HTML, no alternative buttons, quote folding (B5)

;; notmuch-multipart/alternative-discouraged is the user's Customize
;; value (custom.el, B11); the tests let-bind it.

(defun my/mail-test-stub-markdown (html)
  "Stand-in converter: mark HTML as converted."
  (concat "Converted: " html))

(ert-deftest my/mail-alternative-shows-only-the-html ()
  "A plain+HTML message shows the HTML, no plain text, no part buttons."
  (skip-unless (file-directory-p my/mail-notmuch-lisp-directory))
  (let ((notmuch-multipart/alternative-discouraged '("text/plain")))
    (cl-letf (((symbol-function 'my/mail-html-to-markdown)
               #'my/mail-test-stub-markdown))
      (my/mail-test-no-network
        (my/mail-test-with-notmuch (list (my/mail-test-eml
                                          "alternative-plain-html.eml"))
          (should (equal (my/mail-test-show-only)
                         "Converted: <p>HTML <b>version</b>.</p>\n")))))))

(ert-deftest my/mail-plain-only-shows-the-text ()
  "A plain-only message shows its text, without a button."
  (skip-unless (file-directory-p my/mail-notmuch-lisp-directory))
  (let ((notmuch-multipart/alternative-discouraged '("text/plain")))
    (my/mail-test-no-network
      (my/mail-test-with-notmuch (list (my/mail-test-eml "plain-only.eml"))
        (should (equal (my/mail-test-show-only)
                       "Only a plain part here.\n"))))))

(ert-deftest my/mail-html-only-has-no-button ()
  "An HTML-only message shows its Markdown, without a button."
  (skip-unless (file-directory-p my/mail-notmuch-lisp-directory))
  (let ((notmuch-multipart/alternative-discouraged '("text/plain")))
    (cl-letf (((symbol-function 'my/mail-html-to-markdown)
               (lambda (_html) "Converted HTML\n")))
      (my/mail-test-no-network
        (my/mail-test-with-notmuch (list (my/mail-test-eml
                                          "html-windows-1252-qp.eml"))
          (should (equal (my/mail-test-show-only)
                         "Converted HTML\n")))))))

(ert-deftest my/mail-alternative-with-related-shows-the-html ()
  "multipart/related (HTML + inline image) is chosen over text/plain.
The image keeps its hidden button and is never shown."
  (skip-unless (file-directory-p my/mail-notmuch-lisp-directory))
  (let ((notmuch-multipart/alternative-discouraged '("text/plain")))
    (cl-letf (((symbol-function 'my/mail-html-to-markdown)
               (lambda (_html) "Converted HTML\n")))
      (my/mail-test-no-network
        (my/mail-test-with-notmuch (list (my/mail-test-eml
                                          "alternative-related.eml"))
          (should (equal (my/mail-test-show-only)
                         "Converted HTML\n[ image/png (hidden) ]\n")))))))

(ert-deftest my/mail-attachments-keep-their-buttons ()
  "Attachments keep a button, a text/plain one too; the alternative has none."
  (skip-unless (file-directory-p my/mail-notmuch-lisp-directory))
  (let ((notmuch-multipart/alternative-discouraged '("text/plain")))
    (cl-letf (((symbol-function 'my/mail-html-to-markdown)
               (lambda (_html) "Converted HTML\n")))
      (my/mail-test-no-network
        (my/mail-test-with-notmuch (list (my/mail-test-eml "attachment.eml"))
          (should (equal (my/mail-test-show-only)
                         (concat "Converted HTML\n"
                                 "[ report.pdf: application/pdf ]\n"
                                 "[ notes.txt: text/plain ]\n"
                                 "Some notes.\n"))))))))

(ert-deftest my/mail-gmail-quote-is-folded ()
  "Gmail's quoted reply comes out of pandoc as > lines and is folded:
the first lines show, the middle is hidden behind a citation button."
  (skip-unless (executable-find "pandoc"))
  (let ((notmuch-multipart/alternative-discouraged '("text/plain")))
    (my/mail-test-no-network
      (my/mail-test-with-notmuch (list (my/mail-test-eml
                                        "gmail-quoted-reply.eml"))
        (let ((text (my/mail-test-show-only)))
          (should (string-prefix-p "Sounds good, see you then.\n" text))
          (should-not (string-search "> Line one of the quote.\n> Line two."
                                     text))
          (should (string-search "more citation lines" text))
          (goto-char (point-min))
          (search-forward "> Line one of the quote.")
          (should-not (invisible-p (match-beginning 0)))
          (search-forward "> Line four.")
          (should (invisible-p (match-beginning 0)))
          (search-forward "> Line eight.")
          (should-not (invisible-p (match-beginning 0))))))))

(ert-deftest my/mail-part-button-rule-is-buffer-local ()
  "The button rule is set only in notmuch-show buffers."
  (skip-unless (file-directory-p my/mail-notmuch-lisp-directory))
  (my/mail-test-with-notmuch (list (my/mail-test-eml "plain-only.eml"))
    (my/mail-test-show-only)
    (should (eq notmuch-show-insert-header-p-function #'my/mail-part-button-p))
    (should (eq (default-value 'notmuch-show-insert-header-p-function)
                'notmuch-show-insert-header-p))))

;;; mail-test.el ends here
