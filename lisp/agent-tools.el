;;; agent-tools.el --- Jump to code by a short name -*- lexical-binding: t -*-

;;; Commentary:

;; `jump-to-code' opens a file in $JUMP_CODE_HOME by a short name.
;; The herdr and beads helpers moved to the bagatelle--eca-herdr-beads
;; package (emacs/dev-tools.el loads it).

;;; Code:

(require 'exec-path-from-shell)
(require 'ol)
(exec-path-from-shell-copy-env "JUMP_CODE_HOME")

;;;; Jump to code

(defun jump-to-code-form-at-point ()
  "Return the arguments of the `jump-to-code' form at point, or nil.
Point may be on the form's \"(\", after its \")\", or inside it, in a
string argument too. Return nil unless the first argument is a string."
  (save-excursion
    (when (eq (char-before) ?\)) (backward-sexp))
    (when (eq (char-after) ?\() (forward-char))
    (let ((form (ignore-errors
                  (backward-up-list 1 t t)
                  ;; From inside a string, the first step only leaves the string.
                  (when (eq (char-after) ?\") (backward-up-list 1 t t))
                  (and (looking-at-p "(jump-to-code\\_>")
                       (read (current-buffer))))))
      (and (stringp (nth 1 form)) (cdr form)))))

(defun jump-to-code-file (name root)
  "Return the absolute name of the first file in ROOT that NAME matches.
The match is the first line of `fzf --filter NAME' over `git ls-files'
in ROOT. Signal `user-error' when the command fails or nothing matches.
Keep the command's stderr out of the result."
  (let ((default-directory root))
    (with-temp-buffer
      (unless (eq 0 (call-process "git" nil '(t nil) nil "ls-files"))
        (user-error "`git ls-files' failed in %s" root))
      (unless (eq 0 (call-process-region nil nil "fzf" t '(t nil) nil "--filter" name))
        (user-error "No file in %s matches %s" root name))
      (goto-char (point-min))
      (expand-file-name (buffer-substring-no-properties (point) (line-end-position))
                        root))))

(defun jump-to-code (name &optional anchor other-window)
  "Open the file in $JUMP_CODE_HOME that NAME matches, at ANCHOR.
NAME is short, such as \"ClientQueueClock.ts\" or \"m/ClientQueue\".
The file is the first match of `fzf --filter NAME' over `git ls-files'.
ANCHOR is a line number or a search string, as after \"::\" in an Org
file link. Open the file in this window, or in the other window when
OTHER-WINDOW is non-nil. Push the mark first, so `pop-global-mark'
returns here. Pulse the line.

Interactively, use the `jump-to-code' form at point, or signal
`user-error' when there is none. A prefix argument opens the other
window."
  (interactive (let ((args (or (jump-to-code-form-at-point)
                               (user-error "No `jump-to-code' form at point"))))
                 (list (nth 0 args) (nth 1 args) current-prefix-arg)))
  (let* ((root (file-name-as-directory
                (or (getenv "JUMP_CODE_HOME") (user-error "JUMP_CODE_HOME is not set"))))
         (file (jump-to-code-file name root))
         (org-link-frame-setup
          (cons (cons 'file (if other-window #'find-file-other-window #'find-file))
                org-link-frame-setup)))
    (push-mark nil t)
    (org-link-open-from-string
     (org-link-make-string
      (concat "file+emacs:" file (if anchor (format "::%s" anchor) ""))))
    (recenter)
    (pulse-momentary-highlight-one-line (point))))

(provide 'agent-tools)
;;; agent-tools.el ends here


(require 'generic-x)
(define-generic-mode allium-mode
  '("--")
  '("entity" "external" "value" "variant" "rule" "when" "requires" "ensures" "let" "for"
    "in" "if" "else" "where" "with" "surface" "facing" "context" "exposes" "provides"
    "contracts" "demands" "fulfils" "related" "timeout" "contract" "config" "default"
    "invariant" "given" "use" "as" "deferred" "open" "question" "transitions" "terminal"
    "actor" "identified_by" "within" "not" "and" "or" "implies" "exists"
    "transitions_to" "becomes" "created" "this" "now")
  '(("@[a-z]+" . font-lock-preprocessor-face)
    ("\\_<[A-Z][A-Za-z0-9]*\\_>" . font-lock-type-face))
  '("\\.allium\\'")
  nil
  "Major mode for Allium specification files.")
