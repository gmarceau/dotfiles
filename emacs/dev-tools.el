;;; dev-tools.el --- Compilation, formatting and syntax checking  -*- lexical-binding: t -*-

;;; Compilation

(require 'compile)

                                        ;(add-to-list
                                        ; 'compilation-error-regexp-alist
                                        ; '("^\\([^ \n]+\\)(\\([0-9]+\\)): \\(?:error\\|.\\|warnin\\(g\\)\\|remar\\(k\\)\\)"
                                        ;   1 2 nil (3 . 4)))

;; Add NodeJS error format
(add-to-list 'compilation-error-regexp-alist-alist
             '(node "^[  ]+at \\(?:[^\(\n]+ \(\\)?\\([a-zA-Z\.0-9_/-]+\\):\\([0-9]+\\):\\([0-9]+\\)\)?$"
                    1 ;; file
                    2 ;; line
                    3 ;; column
                    ))
(add-to-list 'compilation-error-regexp-alist 'node)

(require 'ansi-color)
(add-hook 'compilation-filter-hook #'ansi-color-compilation-filter)

;; Keep the text scale across `recompile': it re-runs `compilation-mode' in
;; the buffer, and the mode's `kill-all-local-variables' would reset it.
;; The amount survives as a permanent-local; the hook re-applies it.
(require 'face-remap)
(put 'text-scale-mode-amount 'permanent-local t)
(add-hook 'compilation-mode-hook
          (lambda () (unless (zerop text-scale-mode-amount) (text-scale-mode 1))))

(defun display-ansi-colors ()
  (interactive)
  (let ((inhibit-read-only t))
    (ansi-color-apply-on-region (point-min) (point-max))))

(defun switch-to-compilation ()
  (interactive)
  (switch-to-buffer "*compilation*"))

;; Python binds C-c C-p to run-python; other modes reach the global
;; C-c C-p in personal-map.
(with-eval-after-load 'python
  (keymap-set python-base-mode-map "C-c C-p" #'compile))

;;; Formatting

;; Apheleia and treesit setup from https://www.ovistoica.com/blog/2024-7-05-modern-emacs-typescript-web-tsx-config
;;
;; Format on save only where the project uses that formatter, so editing
;; one line in someone else's repo doesn't reformat the whole file.
;; Elsewhere ws-butler (core.el) just trims the lines I touched.
;; `M-x apheleia-format-buffer' still works anywhere.

(defconst my/prettier-config-files
  '(".prettierrc" ".prettierrc.json" ".prettierrc.json5" ".prettierrc.yaml"
    ".prettierrc.yml" ".prettierrc.toml" ".prettierrc.js" ".prettierrc.cjs"
    ".prettierrc.mjs" ".prettierrc.ts" ".prettierrc.cts" ".prettierrc.mts"
    "prettier.config.js" "prettier.config.cjs" "prettier.config.mjs"
    "prettier.config.ts" "prettier.config.cts" "prettier.config.mts")
  "Files whose presence means a project uses Prettier.")

(defun my/file-above-matches-p (name regexp)
  "Non-nil if a file NAME in this or a parent directory contains REGEXP."
  (let ((start (or buffer-file-name default-directory)))
    (locate-dominating-file
     start
     (lambda (dir)
       (let ((file (expand-file-name name dir)))
         (and (file-readable-p file)
              (with-temp-buffer
                (insert-file-contents file)
                (re-search-forward regexp nil t))))))))

(defun my/file-above-p (names)
  "Non-nil if any of NAMES exists in this or a parent directory."
  (let ((start (or buffer-file-name default-directory)))
    (seq-some (lambda (name) (locate-dominating-file start name)) names)))

(defun my/project-uses-formatter-p (formatter)
  "Non-nil if the current buffer's project is set up for FORMATTER."
  (let ((name (symbol-name formatter)))
    (cond
     ((string-prefix-p "prettier" name)
      (or (my/file-above-p my/prettier-config-files)
          ;; A "prettier" key or dependency in package.json.
          (my/file-above-matches-p "package.json" "\"prettier\"[[:space:]]*:")))
     ((eq formatter 'black)
      (my/file-above-matches-p "pyproject.toml" "^\\[tool\\.black\\]"))
     ((eq formatter 'isort)
      (or (my/file-above-p '(".isort.cfg"))
          (my/file-above-matches-p "pyproject.toml" "^\\[tool\\.isort\\]")))
     ((string-prefix-p "ruff" name)
      (or (my/file-above-p '("ruff.toml" ".ruff.toml"))
          (my/file-above-matches-p "pyproject.toml" "^\\[tool\\.ruff")))
     ((eq formatter 'clang-format)
      (my/file-above-p '(".clang-format" "_clang-format")))
     ;; These are the standard formatters for their languages, so every
     ;; project in them is assumed to use them.  lisp-indent is Emacs's
     ;; own indentation, which Emacs Lisp projects follow.
     ((memq formatter '(gofmt goimports gofumpt rustfmt terraform lisp-indent))
      t))))

(defun my/apheleia-no-project-formatter-p ()
  "For `apheleia-inhibit-functions': non-nil unless the project uses
every formatter Apheleia would run on this buffer."
  (let ((formatters (and (fboundp 'apheleia--get-formatters)
                         (apheleia--get-formatters))))
    (not (and formatters
              (seq-every-p #'my/project-uses-formatter-p formatters)))))

;;; APHELEIA
;; auto-format different source code files extremely intelligently
;; https://github.com/radian-software/apheleia
(use-package apheleia
  :ensure apheleia
  :diminish ""
  :defines
  apheleia-formatters
  apheleia-mode-alist
  :functions
  apheleia-global-mode
  :config
  (setf (alist-get 'prettier-json apheleia-formatters)
        '("prettier" "--stdin-filepath" filepath))
  (setf (alist-get 'markdown-mode apheleia-mode-alist) 'prettier)
  (setf (alist-get 'terraform-mode apheleia-mode-alist) 'terraform)
  (add-hook 'apheleia-inhibit-functions #'my/apheleia-no-project-formatter-p)
  (apheleia-global-mode +1))


;;; Checking

(use-package flycheck
  :commands flycheck-next-error)
(use-package coverlay :defer t)          ; M-x coverlay-watch-file on an lcov file

;; (use-package flycheck
;;   :ensure t
;;   :init (global-flycheck-mode)
;;   :bind (:map flycheck-mode-map
;;               ("M-n" . flycheck-next-error) ; optional but recommended error navigation
;;               ("M-p" . flycheck-previous-error)))

;;; Debugging

;; Debug Adapter Protocol client.  M-x dape (C-x C-a d) asks for a config:
;;   js-debug-node, js-debug-node-ts   Node, TypeScript (node 22.18+)
;;   js-debug-tsx, js-debug-ts-node    TypeScript via tsx / ts-node
;;   js-debug-node-attach              attach to node --inspect
;;   debugpy                           Python (uv add --dev debugpy)
;; C-x C-a b toggles a breakpoint; then n/s/c repeat without the prefix.
;; Adapters live in ~/.emacs.d/debug-adapters (see emacs/README.md).
(use-package dape
  :defer t
  :config
  ;; Node 22.18+ runs .ts files itself, so offer plain node in TS buffers
  ;; (dape's ts configs need tsx or ts-node installed).
  (let ((config (copy-tree (alist-get 'js-debug-node dape-configs))))
    (setf (plist-get config 'modes) '(typescript-mode typescript-ts-mode))
    (add-to-list 'dape-configs (cons 'js-debug-node-ts config)))
  ;; Save modified buffers without asking before a session starts, so the
  ;; program runs the code on screen.
  (advice-add 'dape :before (lambda (&rest _) (save-some-buffers t))
              '((name . save-buffers-before-debugging))))

(repeat-mode 1)

;;; Version control

(use-package magit
  :defer t)
;; Syntax-aware diffs (needs the difft binary: brew install difftastic).
;; Adds M-d (diff) and M-c (show) to magit's diff menu (d), M-RET in
;; magit-blame, M-d in magit-file-dispatch, and M-= in dired.
(use-package difftastic
  :defer t
  :init (difftastic-bindings-mode 1))
(use-package lab :defer t)

;;; Beads (bd issue tracker)

;; A `bead-id' thing-at-point, an expand-region stop on it,
;; `my/beads-show-bead-at-point', `my/beads-show-bead', `my/beads-show-beads',
;; and clickable bead IDs in compilation buffers.  IDs are recognized only
;; with the issue prefix of the beads database above `default-directory'
;; (e.g. dotfiles-ee5.10), so hyphenated words don't match.

(require 'thingatpt)

(defvar my/bead-prefix-cache (make-hash-table :test #'equal)
  "Beads root directory -> issue prefix, or nil when bd reports none.")

(defun my/beads-root ()
  "Directory holding the beads database for `default-directory', or nil."
  (and (not (file-remote-p default-directory))
       (locate-dominating-file default-directory ".beads/metadata.json")))

(defun my/bead-prefix ()
  "Issue prefix of the beads database for `default-directory', or nil."
  (when-let* ((root (my/beads-root)))
    (let ((prefix (gethash root my/bead-prefix-cache 'unset)))
      (when (eq prefix 'unset)
        (setq prefix
              (ignore-errors
                (let ((default-directory root))
                  (with-temp-buffer
                    (and (eql 0 (call-process "bd" nil '(t nil) nil
                                              "config" "get" "issue_prefix"))
                         (string-trim (buffer-string)))))))
        (when (equal prefix "") (setq prefix nil))
        (puthash root prefix my/bead-prefix-cache))
      prefix)))

(defun my/bead-id-regexp ()
  "Regexp matching a bead ID of this project, or nil."
  (when-let* ((prefix (my/bead-prefix)))
    ;; Hash of 3-8 base36 chars (or a sequential number), then .N children.
    ;; \> so a hash starting with a digit (arch-5st) isn't cut to arch-5.
    (concat (regexp-quote prefix)
            "-\\(?:[0-9]+\\>\\|[a-z0-9]\\{3,8\\}\\)\\(?:\\.[0-9]+\\)*")))

(defun my/bead-id-boundaries-p (start end)
  "Non-nil if START..END is not part of a longer word or a file path."
  (and (not (and (char-before start)
                 (string-match-p "[[:alnum:]_/-]" (string (char-before start)))))
       (not (and (char-after end)
                 (string-match-p "[[:alnum:]_/-]" (string (char-after end)))))))

(defun my/bounds-of-bead-id-at-point ()
  "Bounds of the bead ID at point, for `bounds-of-thing-at-point'."
  (when-let* ((regexp (my/bead-id-regexp)))
    (let ((case-fold-search nil))
      (save-excursion
        (and (thing-at-point-looking-at regexp 40)
             (my/bead-id-boundaries-p (match-beginning 0) (match-end 0))
             (cons (match-beginning 0) (match-end 0)))))))

(put 'bead-id 'bounds-of-thing-at-point #'my/bounds-of-bead-id-at-point)

;; Expand-region stop at the whole bead ID.  Added to the default list as
;; soon as it is built, before the mode-specific lists copy it.
(defun my/er-mark-bead-id ()
  "Mark the bead ID around point."
  (when-let* ((bounds (bounds-of-thing-at-point 'bead-id)))
    (goto-char (car bounds))
    (set-mark (cdr bounds))))

;; An ID that ends a sentence ("dotfiles-ee5.10.") still loses to a smaller
;; expansion that includes the period, so also clamp any expansion that
;; would pass over the ID.  (Advice runs after the original pushed the
;; contract-region history.)
(defun my/er-stop-at-bead-id (orig &rest args)
  "Around `er--expand-region-1': stop at the bead ID the region is in."
  (let* ((start (if (use-region-p) (region-beginning) (point)))
         (end (if (use-region-p) (region-end) (point)))
         (bounds (bounds-of-thing-at-point 'bead-id)))
    (prog1 (apply orig args)
      (when (and bounds
                 (<= (car bounds) start) (<= end (cdr bounds))
                 (not (and (= start (car bounds)) (= end (cdr bounds))))
                 (or (< (region-beginning) (car bounds))
                     (> (region-end) (cdr bounds))))
        (goto-char (car bounds))
        (set-mark (cdr bounds))))))

(defvar er/try-expand-list)
(with-eval-after-load 'er-basic-expansions
  (setq-default er/try-expand-list
                (append (default-value 'er/try-expand-list)
                        '(my/er-mark-bead-id)))
  (advice-add 'er--expand-region-1 :around #'my/er-stop-at-bead-id))

(defun my/beads-compile (args &optional name-function)
  "Run bd with ARGS (a string) in color, from the beads root.
NAME-FUNCTION names the buffer, as in `compilation-start'."
  (let ((default-directory (or (my/beads-root) default-directory))
        ;; Keep the window at the top of bd's output.
        (compilation-scroll-output nil))
    ;; In the command, not `compilation-environment', so `recompile' keeps
    ;; it.  </dev/null: compile runs in a pty, where bd queries the terminal
    ;; and waits ~4s for a reply; without a tty stdin it skips the query.
    (compilation-start (concat "CLICOLOR_FORCE=1 bd " args " </dev/null")
                       nil name-function)))

;; bd prints a paragraph as one long line, which compilation mode would hide
;; behind a "[…]" button (`compilation-max-output-line-length').  A hook on
;; the buffer, not a `let' around `compilation-start': output arrives
;; asynchronously, and `recompile' bypasses `my/beads-compile'.
(defun my/beads-show-long-lines (_process)
  "In bd compilation buffers, don't hide long output lines."
  (when (string-prefix-p "CLICOLOR_FORCE=1 bd " (car compilation-arguments))
    (setq-local compilation-max-output-line-length nil)))
(add-hook 'compilation-start-hook #'my/beads-show-long-lines)

(defun my/beads-show-bead-run (id)
  "Run `bd show ID' in color, in a compilation buffer named after ID."
  (my/beads-compile (concat "show " (shell-quote-argument id))
                    (lambda (_mode) (format "*bd show %s*" id))))

(defun my/beads-show-bead-at-point (id)
  "Run `bd show ID' for the bead in the region, at point, or read.
Interactively, ID is the region, else the bead ID at point, else read."
  (interactive
   (list (or (and (use-region-p)
                  (string-trim (buffer-substring-no-properties
                                (region-beginning) (region-end))))
             (thing-at-point 'bead-id t)
             (read-string "Bead: "))))
  (my/beads-show-bead-run id))

(defun my/beads-list-candidates ()
  "The beads `bd list' shows, as (ID . SUBJECT) pairs, or nil.
Nil when there is no beads database, no prefix, or bd fails; SUBJECT
is the rest of the line (priority and title)."
  (when-let* ((regexp (my/bead-id-regexp))
              (root (my/beads-root)))
    (let ((default-directory root)
          pairs)
      (with-temp-buffer
        ;; `call-process' pipes, so like with </dev/null in
        ;; `my/beads-compile', bd skips its terminal query.
        (call-process "bd" nil '(t nil) nil "list" "--limit" "0")
        (goto-char (point-min))
        (while (< (point) (point-max))
          (let ((end (line-end-position)))
            (when (re-search-forward regexp end t)
              (push (cons (match-string-no-properties 0)
                          (string-trim (buffer-substring (match-end 0) end)))
                    pairs)))
          (forward-line 1))
        (nreverse pairs)))))

(defun my/beads-show-bead (id)
  "Prompt for a bead ID with completion, then `my/beads-show-bead-run' it.
Candidates are `bd list'\'s IDs, annotated with their subject line.
When candidates can't be built, fall back to plain `read-string'."
  (interactive
   (let ((candidates (my/beads-list-candidates)))
     (list (if candidates
               (completing-read
                "Bead: "
                (completion-table-with-metadata
                 (mapcar #'car candidates)
                 `((annotation-function
                    . ,(lambda (candidate)
                         (cdr (assoc candidate candidates)))))))
             (read-string "Bead: ")))))
  (my/beads-show-bead-run id))

(defun my/beads-show-beads (&optional parent)
  "Run `bd list' in color, in the *compilation* buffer.
With PARENT (an epic's ID), list only its children, `bd list --parent'.
Interactively, a prefix argument prompts for PARENT, with completion."
  (interactive
   (list (when current-prefix-arg
           (let ((candidates (my/beads-list-candidates)))
             (if candidates
                 (completing-read
                  "Epic: "
                  (completion-table-with-metadata
                   (mapcar #'car candidates)
                   `((annotation-function
                      . ,(lambda (candidate)
                           (cdr (assoc candidate candidates)))))))
               (read-string "Epic: "))))))
  (my/beads-compile (concat "list --limit 0"
                            (when parent
                              (concat " --parent " (shell-quote-argument parent))))))

;; Clickable bead IDs in compilation output (bd list, bd show, ...).
(define-button-type 'my/bead-id
  'mouse-face 'highlight
  'follow-link t
  'help-echo "mouse-1, RET: bd show"
  'action (lambda (button) (my/beads-show-bead-at-point (button-label button))))

(defun my/buttonize-bead-ids ()
  "Make bead IDs in the latest compilation output into buttons."
  (when-let* ((regexp (my/bead-id-regexp)))
    (let ((case-fold-search nil))
      (let ((end (point)))              ; end of the new output
        (save-excursion
          (goto-char compilation-filter-start)
          (forward-line 0)              ; IDs split across output chunks
          (while (re-search-forward regexp end t)
            (when (my/bead-id-boundaries-p (match-beginning 0) (match-end 0))
              ;; No underline: the color and mouse-face mark the link.  An
              ;; explicit face, since buttons otherwise inherit `button'.
              ;; ansi-color colors with an overlay (wins over this face) or
              ;; a `font-lock-face', which this face would hide, so copy it.
              (make-text-button (match-beginning 0) (match-end 0)
                                :type 'my/bead-id
                                'face (or (get-text-property (match-beginning 0)
                                                             'font-lock-face)
                                          '(:underline nil))))))))))

;; Depth 90: after `ansi-color-compilation-filter' removes the escapes,
;; which would otherwise sit against the IDs and fail the boundary check.
(add-hook 'compilation-filter-hook #'my/buttonize-bead-ids 90)
