;;; freeze-trace.el --- Tripwire log for the NS redisplay freeze  -*- lexical-binding: t -*-

;; Temporary.  On 2026-11-29 Emacs froze idle at top level, inside
;; ns_flush_display -> [NSApp run], waiting for a Cocoa event that never
;; came: no Lisp on the stack, emacsclient unreachable, keys ignored,
;; resizing still redrawn.  A frozen Emacs can't say what it did last,
;; so log it as it happens: every command (start ">" and end "<"),
;; every timer that fires, and each hunk-notes enable and magit refresh,
;; appended line by line to `my/freeze-trace-file'.  After the next
;; freeze, `tail' that file.  The previous session's log is kept as
;; <file>.1.  Remove this file (and its load in core.el) once the
;; trigger is found.

(require 'cl-lib)

(defvar my/freeze-trace-file (expand-file-name "freeze-trace.log" user-emacs-directory)
  "Where `my/freeze-trace' appends its lines.")

(defvar my/freeze-trace--lines 0
  "Lines written since the log was last rotated.")

(defun my/freeze-trace--rotate ()
  "Move the current log to <file>.1 and start a fresh one."
  (when (file-exists-p my/freeze-trace-file)
    (rename-file my/freeze-trace-file (concat my/freeze-trace-file ".1") t))
  (setq my/freeze-trace--lines 0))

(defun my/freeze-trace--name (fn)
  "A short printed name for FN: the symbol, else a truncated print."
  (if (symbolp fn)
      (symbol-name fn)
    (truncate-string-to-width (prin1-to-string fn) 80)))

(defun my/freeze-trace (fmt &rest args)
  "Append a timestamped line, formatted from FMT and ARGS, to the log.
Never signals: a broken tripwire must not break the command loop."
  (ignore-errors
    (when (> (cl-incf my/freeze-trace--lines) 50000)
      (my/freeze-trace--rotate))
    (let ((inhibit-message t)
          (coding-system-for-write 'utf-8-unix))
      (write-region (concat (format-time-string "%T.%3N ")
                            (apply #'format fmt args)
                            "\n")
                    nil my/freeze-trace-file t 'silent))))

(defun my/freeze-trace--pre-command ()
  (my/freeze-trace "> %s %s" this-command (buffer-name)))

(defun my/freeze-trace--post-command ()
  (my/freeze-trace "< %s %s" this-command (buffer-name)))

(defun my/freeze-trace--timer (timer)
  "Advice: log TIMER's function as `timer-event-handler' runs it."
  (my/freeze-trace "t %s" (my/freeze-trace--name (timer--function timer))))

(defvar hunk-notes-mode)

(defun my/freeze-trace--hunk-notes ()
  (my/freeze-trace "hunk-notes-mode %s in %s" hunk-notes-mode (buffer-name)))

(defun my/freeze-trace--magit-refresh ()
  (my/freeze-trace "magit-refresh %s" (buffer-name)))

(my/freeze-trace--rotate)
(my/freeze-trace "start %s" (emacs-version))
(add-hook 'pre-command-hook #'my/freeze-trace--pre-command -100)
(add-hook 'post-command-hook #'my/freeze-trace--post-command 100)
(advice-add 'timer-event-handler :before #'my/freeze-trace--timer)
(add-hook 'hunk-notes-mode-hook #'my/freeze-trace--hunk-notes)
(add-hook 'magit-refresh-buffer-hook #'my/freeze-trace--magit-refresh)

;;; freeze-trace.el ends here
