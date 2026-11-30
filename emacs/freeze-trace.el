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
;;
;; 2026-11-30: the tripwire itself caused the day's freezes.  "%s"ing
;; `this-command' for an anonymous byte-compiled lambda -- the
;; mouse-drag-line transient command from lisp/mouse.el -- printed
;; 138-151 MB per pre/post-command hook call (its constant vector
;; embeds the whole window-drag keymap recursively).  Each print
;; stalled input for seconds: log shows two pairs of such records
;; (10:31:03 and 10:44:35) costing ~9 s each.  All object prints are
;; now bounded by `print-length'/`print-level' and hard-capped at
;; `my/freeze-trace--max-line', so a monster lambda costs a few
;; hundred bytes and no time.

(require 'cl-lib)

(defvar my/freeze-trace-file (expand-file-name "freeze-trace.log" user-emacs-directory)
  "Where `my/freeze-trace' appends its lines.")

(defvar my/freeze-trace--lines 0
  "Lines written since the log was last rotated.")

(defconst my/freeze-trace--max-line 400
  "Hard cap on the length of one printed trace record.")

(defun my/freeze-trace--rotate ()
  "Move the current log to <file>.1 and start a fresh one."
  (when (file-exists-p my/freeze-trace-file)
    (rename-file my/freeze-trace-file (concat my/freeze-trace-file ".1") t))
  (setq my/freeze-trace--lines 0))

(defun my/freeze-trace--print (obj max)
  "Print OBJ bounded and truncate it to MAX columns.
`print-length' and `print-level' keep prin1 cheap on self-expanded
structures (`this-command' and timer functions are often anonymous
lambdas -- see the header).  Without the binding, prin1 pays for
the whole object even when the caller truncates afterwards."
  (let ((print-length 12)
        (print-level 3)
        (print-circle t)
        (print-gensym t))
    (truncate-string-to-width (prin1-to-string obj) max nil nil "...")))

(defun my/freeze-trace--name (fn)
  "A short printed name for FN: the symbol, else a bounded print."
  (if (symbolp fn)
      (symbol-name fn)
    (my/freeze-trace--print fn 80)))

(defun my/freeze-trace (fmt &rest args)
  "Append a timestamped line, formatted from FMT and ARGS, to the log.
Never signals: a broken tripwire must not break the command loop.
The formatted record is hard-capped at `my/freeze-trace--max-line'
columns, with prints bounded (see `my/freeze-trace--print')."
  (ignore-errors
    (when (> (cl-incf my/freeze-trace--lines) 50000)
      (my/freeze-trace--rotate))
    (let ((inhibit-message t)
          (coding-system-for-write 'utf-8-unix)
          (print-length 12)
          (print-level 3)
          (print-circle t)
          (print-gensym t))
      (write-region (concat (format-time-string "%T.%3N ")
                            (truncate-string-to-width
                             (apply #'format fmt args)
                             my/freeze-trace--max-line nil nil "..."))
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
