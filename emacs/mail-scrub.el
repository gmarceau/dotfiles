;;; mail-scrub.el --- Turn a badly rendered HTML mail into a content-free fixture  -*- lexical-binding: t -*-

;; When an HTML message renders badly, `my/mail-scrub-message' (in a
;; notmuch-show buffer) or `my/mail-scrub-file' (on a saved .html file)
;; writes a copy that keeps the message's structure and loses its
;; content: every text node, URL and attribute value becomes filler of
;; the same shape (letters become x or X, digits become 9, spaces and
;; punctuation stay).  Only the tag names in `my/mail-scrub-kept-tags'
;; and the attributes in `my/mail-scrub-kept-attributes' keep their
;; names; other tags are removed but their contents stay, and
;; `my/mail-scrub-dropped-tags' go with everything inside them.
;; Inspect the file before committing it.
;;
;; `my/mail-scrub-render-file' shows an HTML file the way the mail
;; reader would (with mail.el's converter), so you can check that the scrubbed copy still shows
;; the defect.  Known limit: libxml repairs broken markup while
;; parsing, so a defect caused by malformed HTML may not survive.
;;
;; Tests: test/mail/mail-scrub-test.el.

;;; Code:

(require 'cl-lib)
(require 'dom)

(declare-function my/mail-html-to-markdown "mail")

(defgroup my/mail-scrub nil
  "Turning badly rendered HTML mail into content-free test fixtures."
  :group 'mail)

(defcustom my/mail-scrub-kept-tags
  '(html head title body
    div span p br hr center font blockquote pre code
    h1 h2 h3 h4 h5 h6
    a img b strong i em u s strike small big sub sup
    ul ol li dl dt dd
    table caption thead tbody tfoot tr td th colgroup col
    section article header footer nav main aside figure figcaption)
  "Tags the scrubbed copy keeps.
Any other tag is removed and its children take its place, except the
tags in `my/mail-scrub-dropped-tags'."
  :type '(repeat symbol))

(defcustom my/mail-scrub-dropped-tags
  '(script style noscript template object embed iframe svg math
    meta link base form input textarea select button)
  "Tags removed together with everything inside them."
  :type '(repeat symbol))

(defcustom my/mail-scrub-kept-attributes
  '(colspan rowspan role width)
  "Structural attributes the scrubbed copy keeps with their values."
  :type '(repeat symbol))

(defcustom my/mail-scrub-url-attributes
  '(href src)
  "Attributes holding a URL: kept, with the URL replaced by filler.
The scheme (https:, mailto:, ...) stays so that link handling can be
tested; the rest becomes filler of the same shape."
  :type '(repeat symbol))

(defcustom my/mail-scrub-text-attributes
  '(alt title)
  "Attributes holding readable text: kept, with the text replaced by filler.
Attributes in none of these lists are removed."
  :type '(repeat symbol))

(defcustom my/mail-scrub-directory
  (expand-file-name "test/mail/html/"
                    (file-name-directory (or load-file-name
                                             buffer-file-name
                                             "~/dotfiles/emacs/")))
  "Directory the scrub commands offer for the scrubbed file."
  :type 'directory)

(defconst my/mail-scrub-void-tags
  '(area base br col embed hr img input link meta source track wbr)
  "HTML elements written without an end tag.")

;;;; Filler

(defun my/mail-scrub-filler (string)
  "Return STRING with its content replaced by filler of the same shape.
Lower-case letters (of any script) become x, upper-case ones X, digits
9; whitespace and punctuation stay."
  (let ((case-fold-search nil))
    (replace-regexp-in-string
     "[[:alnum:]]"
     (lambda (char)
       (cond ((string-match-p "[0-9]" char) "9")
             ((string-match-p "[[:upper:]]" char) "X")
             (t "x")))
     string t t)))

(defun my/mail-scrub-url (url)
  "Return URL with everything after its scheme replaced by filler."
  (if (string-match "\\`[[:space:]]*\\([a-zA-Z][a-zA-Z0-9+.-]*:\\)" url)
      (concat (downcase (match-string 1 url))
              (my/mail-scrub-filler (substring url (match-end 0))))
    (my/mail-scrub-filler url)))

;;;; Scrubbing the tree

(defun my/mail-scrub-attributes (attributes)
  "Return ATTRIBUTES with only the kept ones, their values scrubbed."
  (mapcan
   (pcase-lambda (`(,name . ,value))
     (let ((value (or value "")))
       (cond ((memq name my/mail-scrub-kept-attributes)
              (list (cons name value)))
             ((memq name my/mail-scrub-url-attributes)
              (list (cons name (my/mail-scrub-url value))))
             ((memq name my/mail-scrub-text-attributes)
              (list (cons name (my/mail-scrub-filler value)))))))
   attributes))

(defun my/mail-scrub-node (node)
  "Return the list of nodes that replace NODE in the scrubbed tree."
  (cond
   ((stringp node) (list (my/mail-scrub-filler node)))
   ((eq (dom-tag node) 'comment) nil)
   ((memq (dom-tag node) my/mail-scrub-dropped-tags) nil)
   (t
    (let ((children (mapcan #'my/mail-scrub-node (dom-children node))))
      (if (memq (dom-tag node) my/mail-scrub-kept-tags)
          (list (apply #'dom-node (dom-tag node)
                       (my/mail-scrub-attributes (dom-attributes node))
                       children))
        children)))))

(defun my/mail-scrub-html (html)
  "Return a scrubbed HTML document with the structure of the string HTML."
  (let ((dom (with-temp-buffer
               (insert html)
               (libxml-parse-html-region (point-min) (point-max)))))
    (unless dom
      (user-error "libxml could not parse this HTML"))
    (with-temp-buffer
      (insert "<!DOCTYPE html>\n")
      (dolist (node (my/mail-scrub-node dom))
        (my/mail-scrub-print node))
      (insert "\n")
      (buffer-string))))

;;;; Writing HTML

(defun my/mail-scrub-escape (string)
  "Escape &, <, > and \" in STRING for HTML."
  (replace-regexp-in-string
   "[&<>\"]"
   (lambda (char)
     (pcase char ("&" "&amp;") ("<" "&lt;") (">" "&gt;") (_ "&quot;")))
   string t t))

(defun my/mail-scrub-print (node)
  "Insert NODE (a string or a DOM element) as HTML at point.
No whitespace is added: the line breaks of the original survive as
whitespace text, so scrubbing a scrubbed file changes nothing."
  (if (stringp node)
      (insert (my/mail-scrub-escape node))
    (let ((tag (dom-tag node)))
      (insert "<" (symbol-name tag))
      (pcase-dolist (`(,name . ,value) (dom-attributes node))
        (insert (format " %s=\"%s\"" name (my/mail-scrub-escape value))))
      (insert ">")
      (unless (memq tag my/mail-scrub-void-tags)
        (mapc #'my/mail-scrub-print (dom-children node))
        (insert "</" (symbol-name tag) ">")))))


;;;; Commands

(defun my/mail-scrub--write (html default-name)
  "Scrub HTML, ask where to write it (offering DEFAULT-NAME), open it."
  (let* ((scrubbed (my/mail-scrub-html html))
         (target (read-file-name "Write scrubbed HTML to: "
                                 (file-name-as-directory
                                  my/mail-scrub-directory)
                                 nil nil default-name)))
    (when (file-directory-p target)
      (setq target (expand-file-name default-name target)))
    (when (and (file-exists-p target)
               (not (yes-or-no-p (format "%s exists; overwrite? " target))))
      (user-error "Not overwritten"))
    (make-directory (file-name-directory target) t)
    (let ((coding-system-for-write 'utf-8-unix))
      (write-region scrubbed nil target nil 'silent))
    (find-file-other-window target)
    (message "Inspect %s before committing it; M-x my/mail-scrub-render-file shows how it renders"
             (abbreviate-file-name target))
    target))

;;;###autoload
(defun my/mail-scrub-file (file)
  "Write a content-free copy of the HTML FILE, then open it.
See `my/mail-scrub-html' for what is kept."
  (interactive "fHTML file to scrub: ")
  (my/mail-scrub--write
   (with-temp-buffer
     (insert-file-contents file)
     (buffer-string))
   (concat (file-name-base file) "-scrubbed.html")))

(declare-function notmuch-show-get-message-properties "notmuch-show")
(declare-function notmuch-get-bodypart-text "notmuch-lib")
(defvar notmuch-show-process-crypto)

(defun my/mail-scrub--html-part (part)
  "Return the first text/html part in the part tree PART, or nil."
  (let ((type (downcase (or (plist-get part :content-type) ""))))
    (cond ((equal type "text/html") part)
          ((listp (plist-get part :content))
           (cl-some (lambda (child)
                      (and (consp child) (my/mail-scrub--html-part child)))
                    (plist-get part :content))))))

;;;###autoload
(defun my/mail-scrub-message ()
  "Write a content-free copy of the HTML part of the message at point.
Run it in a notmuch-show buffer, on the message that renders badly."
  (interactive)
  (unless (derived-mode-p 'notmuch-show-mode)
    (user-error "Run this in a notmuch-show buffer"))
  (let* ((msg (notmuch-show-get-message-properties))
         (part (cl-some #'my/mail-scrub--html-part (plist-get msg :body))))
    (unless part
      (user-error "This message has no text/html part"))
    (my/mail-scrub--write
     (notmuch-get-bodypart-text msg part notmuch-show-process-crypto)
     "message-scrubbed.html")))

;;;###autoload
(defun my/mail-scrub-render-file (file)
  "Show the HTML FILE the way the mail reader renders HTML mail.
It uses the same converter as a message, `my/mail-html-to-markdown'
in mail.el.  Use it to check that a scrubbed copy still shows the
defect."
  (interactive "fHTML file to render: ")
  (unless (fboundp 'my/mail-html-to-markdown)
    (user-error "No HTML converter: `my/mail-html-to-markdown' \
is not defined (is mail.el loaded?)"))
  (let* ((html (with-temp-buffer
                 (insert-file-contents file)
                 (buffer-string)))
         (text (my/mail-html-to-markdown html))
         (buffer (get-buffer-create
                  (format "*rendered %s*" (file-name-nondirectory file)))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert text)
        (goto-char (point-min)))
      (special-mode))
    (pop-to-buffer buffer)
    buffer))

(provide 'mail-scrub)
;;; mail-scrub.el ends here
