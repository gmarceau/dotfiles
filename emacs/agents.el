;;; agents.el --- AI coding agents: ECA  -*- lexical-binding: t -*-

(use-package eca
  :defer t
  :config

  (defun my-eca--graceful-process-stop (session)
    "Stop SESSION's process without defaulting to SIGKILL."
    (when session
      (let ((proc (ignore-errors (eca--session-process session))))
        (when (and proc (process-live-p proc))
          ;; 1) give it a moment to exit after shutdown/exit
          (let ((deadline (+ (float-time) 0.5)))
            (while (and (process-live-p proc) (< (float-time) deadline))
              (accept-process-output proc 0.05)))
          ;; 2) SIGTERM
          (when (process-live-p proc)
            (ignore-errors (terminate-process proc))
            (let ((deadline (+ (float-time) 2.0)))
              (while (and (process-live-p proc) (< (float-time) deadline))
                (accept-process-output proc 0.05))))
          ;; 3) SIGKILL fallback
          (when (process-live-p proc)
            (ignore-errors (kill-process proc)))))))

  ;; Override only the process-kill step.
  (advice-add 'eca-process-stop :override #'my-eca--graceful-process-stop))

;; The block below is the Install block of the package's README,
;; verbatim; keep the two identical:
;; https://github.com/gmarceau/emacs-bagatelle--desktop-read-eca
;; ECA, the Editor Code Assistant (from MELPA).
(use-package eca
  :ensure t
  :defer t)

;; Save the layout (desktop.el, every 30 minutes and at quit) and the open
;; ECA chats while Emacs runs; M-x desktop-read brings both back after a
;; crash.  Loading the package sets it all up, so load it at startup.
(use-package bagatelle--desktop-read-eca
  :vc (:url "https://github.com/gmarceau/emacs-bagatelle--desktop-read-eca"
       :rev :newest)
  :demand t)
;; End of the Install block.

;; Defined below once eca-chat loads; this lets C-c e e load it.
(autoload 'eca-chat-add-region-to-user-prompt "eca-chat" nil t)

(with-eval-after-load 'eca-chat
  ;; F3/S-F3 cycle through every ECA chat of every session, like
  ;; `next-buffer' / `previous-buffer'.
  (defun eca-next-chat (&optional n)
    "Switch to the next ECA chat across all sessions, wrapping around.
With prefix N, move N chats forward (backward if negative), like
`next-buffer'.  Outside a chat, go to the first chat."
    (interactive "p")
    (let* ((chats (cl-loop for session in (sort (eca-vals eca--sessions)
                                                :key #'eca--session-id)
                           append (eca-chat-buffers session)))
           (pos (cl-position (current-buffer) chats)))
      (unless chats (user-error "No ECA chats"))
      (switch-to-buffer
       (nth (mod (cond (pos (+ pos n)) ((> n 0) (1- n)) (t n))
                 (length chats))
            chats))))

  (defun eca-previous-chat (&optional n)
    "Switch to the previous ECA chat; see `eca-next-chat'."
    (interactive "p")
    (eca-next-chat (- n)))

  (defun eca-chat-run-shell-command (command)
    "Run COMMAND and send both it and its output to the current agent."
    (interactive (list (read-shell-command "Run and send to ECA chat: ")))
    (when (string-empty-p (string-trim command))
      (user-error "Shell command cannot be empty"))
    (let ((session (eca-session)))
      (eca-assert-session-running session)
      (when eca-chat--chat-loading
        (user-error "Chat is busy, wait or stop the running prompt"))
      (let* ((output (shell-command-to-string command))
             (indented-command
              (replace-regexp-in-string "^" "    " command))
             (indented-output
              (if (string-empty-p output)
                  "    (no output)"
                (replace-regexp-in-string "^" "    " output))))
        (eca-chat--send-prompt
         session
         (format "Shell command run:\n\n%s\n\nOutput:\n\n%s"
                 indented-command indented-output)))))

  (defun eca-chat-clear-with-confirm ()
    "Clear the current chat buffer, asking for confirmation first."
    (interactive)
    (when (yes-or-no-p "Clear chat and context? ")
      (call-interactively #'eca-chat-clear)))

  (defun eca-chat-compact ()
    "Compact the current chat buffer by sending the /compact command."
    (interactive)
    (let ((session (eca-session)))
      (eca-assert-session-running session)
      (when eca-chat--chat-loading
        (user-error "Chat is busy, wait or stop the running prompt"))
      (let ((extra (string-trim (read-string "Compact prompt (optional): "))))
        (eca-chat--send-prompt session
                               (string-trim (concat "/compact " extra))))))

  (defun eca-chat-add-region-to-user-prompt (beg end &optional arg)
    "Insert the region text literally in the chat prompt, unsent.
With prefix ARG, keep point where it was."
    (interactive "r\nP")
    (unless (use-region-p) (user-error "No active region"))
    (let ((session (eca-session))
          (text (buffer-substring-no-properties beg end)))
      (eca-assert-session-running session)
      (eca-chat--with-current-buffer (eca-chat--get-last-buffer session)
        (eca-chat--insert-prompt (concat text " "))
        (unless arg
          (eca-chat--select-window)
          (goto-char (point-max))))))

  (defun eca-chat-edit-steer ()
    "Cancel the pending steer (or else the queued prompt) and edit it.
Its full text goes back into the prompt, ahead of anything already
typed there; RET steers again.  Too late if the server already
consumed the steer."
    (interactive)
    (let ((session (eca-session)))
      (eca-assert-session-running session)
      (eca-chat--with-current-buffer (if (derived-mode-p 'eca-chat-mode)
                                         (current-buffer)
                                       (eca-chat--get-last-buffer session))
        (let ((text (or eca-chat--steered-prompt eca-chat--queued-prompt
                        (user-error "No steering or queued prompt")))
              (typed (or (eca-chat--prompt-content) "")))
          (if eca-chat--steered-prompt
              (eca-chat--remove-steered-prompt session)
            (eca-chat--remove-queued-prompt))
          (eca-chat--set-prompt
           (string-join (seq-remove #'string-empty-p (list text typed)) "\n"))
          (eca-chat--select-window)
          (goto-char (point-max))))))

  (defun eca-chat-yes ()
    "Insert \" : yes\" in the chat prompt, unsent.
Point lands at the beginning of the line after it, for
qualifications.  RET then sends the prompt — as the answer to a
pending question, a steer while the agent runs, or a plain prompt
otherwise."
    (interactive)
    (goto-char (eca-chat--insert-prompt ": yes\n")))

  (defun eca-chat-no ()
    "Insert \" : no\" in the chat prompt, unsent.
Point lands at the beginning of the line after it, for
qualifications.  RET then sends the prompt — as the answer to a
pending question, a steer while the agent runs, or a plain prompt
otherwise."
    (interactive)
    (goto-char (eca-chat--insert-prompt ": no\n")))

  (defun my/eca-chat-for-buffer ()
    "Return (SESSION . CHAT) for the most recently used live chat in this repo.
A chat qualifies when one of its session's workspace folders contains
the current buffer's directory."
    (let ((dir (expand-file-name default-directory)))
      (cl-loop for buf in (buffer-list)
               thereis (cl-loop for session in (eca-vals eca--sessions)
                                thereis (and (memq buf (eca-chat-buffers session))
                                             (not (buffer-local-value 'eca-chat--closed buf))
                                             (--some (or (f-same? it dir) (f-ancestor-of? it dir))
                                                     (eca--session-workspace-folders session))
                                             (cons session buf))))))

  (defun my/eca-prompt-text (chat)
    "Return (START . TEXT): CHAT's prompt start and the text from there on."
    (with-current-buffer chat
      (let ((start (or (eca-chat--prompt-field-start-point) (point-min))))
        (cons start (buffer-substring-no-properties start (point-max))))))

  (defun my/eca-use-repo-chat (orig &rest args)
    "Run ORIG with ARGS against the last used chat open in this buffer's repo.
Then deactivate the source region; when the chat window got selected,
leave point after what ORIG inserted in the prompt, unmarked."
    (let* ((source (current-buffer))
           (target (my/eca-chat-for-buffer))
           (session (if target (car target) (eca-session)))
           (chat (if target (cdr target)
                   (and session (eca-chat--get-last-buffer session))))
           (before (and (buffer-live-p chat) (my/eca-prompt-text chat)))
           (chat-point (and before (with-current-buffer chat (point)))))
      (when target
        ;; Not the slot accessor: this file's eager macroexpansion runs
        ;; before eca-util defines the struct's setf expander.
        (setf (cl-struct-slot-value 'eca--session 'last-chat-buffer session)
              chat))
      ;; Outside the prompt, ORIG would insert at the end of its first line.
      (when before
        (with-current-buffer chat
          (unless (eca-chat--point-at-prompt-field-p)
            (goto-char (point-max)))))
      ;; Insert without `eca-chat--insert' emptying the undo list.
      (cl-letf (((symbol-function 'eca-session) (lambda () session))
                ((symbol-function 'eca-chat--insert)
                 (lambda (&rest contents)
                   (let ((inhibit-read-only t)) (apply #'insert contents)))))
        (apply orig args))
      (with-current-buffer source (deactivate-mark))
      (when before
        (pcase-let* ((`(,start . ,after) (my/eca-prompt-text chat))
                     (old (cdr before))
                     (prefix (or (cl-mismatch old after) (length old)))
                     (suffix (min (- (length old)
                                     (or (cl-mismatch old after :from-end t) 0))
                                  (- (length old) prefix)))
                     (beg (+ start prefix))
                     (end (+ start (- (length after) suffix))))
          (cond ((and (< beg end) (eq (window-buffer) chat))
                 (goto-char end))
                ;; Nothing inserted: undo the jump to the prompt.
                ((equal old after)
                 (with-current-buffer chat (goto-char chat-point))
                 (message "Nothing to add to the ECA prompt from %s"
                          (buffer-name source))))))))

  (dolist (fn '(eca-chat-add-context-to-user-prompt
                eca-chat-add-filepath-to-user-prompt
                eca-chat-add-region-to-user-prompt))
    (advice-add fn :around #'my/eca-use-repo-chat))

  ;; Upstream only builds a lines range out of an active region, so
  ;; `C-c e #' with no mark sends a bare filepath and the agent reads
  ;; the whole file even though we mean "look here".  When there is
  ;; no region, anchor the filepath to the line at point: fake a
  ;; region spanning just that line for the DWIM (it reads only
  ;; region-beginning/end; the mark is not touched).  Dired, treemacs,
  ;; the chat buffer and active regions behave as upstream.
  (defun my/eca-add-filepath-line-anchor (orig &optional arg)
    "Run ORIG (`eca-chat-add-filepath-to-user-prompt') with ARG.

With no active region in a file-visiting buffer, first fake one
spanning only the line at point, so the filepath inserted gets
that line as anchor instead of none."
    (if (and (buffer-file-name) (not (use-region-p)))
        (let ((at-point (lambda () (point))))
          (cl-letf (((symbol-function 'use-region-p) (lambda () t))
                    ((symbol-function 'region-beginning) at-point)
                    ((symbol-function 'region-end) at-point))
            (funcall orig arg)))
      (funcall orig arg)))
  (advice-add 'eca-chat-add-filepath-to-user-prompt :around #'my/eca-add-filepath-line-anchor)

  (defun my/eca-shift-undo-list (list delta)
    "Shift the buffer positions in undo LIST by DELTA, in place.
In place, so `pending-undo-list' and `undo-equiv-table', which share
LIST's conses, stay consistent."
    (cl-loop for cell on list
             for e = (car cell)
             do (pcase e
                  ((pred integerp) (setcar cell (+ e delta)))
                  (`(,(pred integerp) . ,(pred integerp))
                   (setcar e (+ (car e) delta))
                   (setcdr e (+ (cdr e) delta)))
                  (`(,(pred stringp) . ,(and pos (pred integerp)))
                   (setcdr e (if (< pos 0) (- pos delta) (+ pos delta))))
                  (`(nil ,_ ,_ ,(pred integerp) . ,(pred integerp))
                   (let ((range (nthcdr 3 e)))
                     (setcar range (+ (car range) delta))
                     (setcdr range (+ (cdr range) delta))))
                  (`(apply ,(pred integerp) ,(pred integerp) ,(pred integerp) . ,_)
                   (let ((range (nthcdr 2 e)))
                     (setcar range (+ (car range) delta))
                     (setcar (cdr range) (+ (cadr range) delta)))))))

  (defun my/eca-keep-prompt-undo (orig &rest args)
    "Run ORIG with ARGS, keeping the prompt's undo history.
`eca-chat--refresh-context' redraws the context line through
`eca-chat--insert', which empties `buffer-undo-list'.  The idle cursor
tracker calls it whenever point or the region moves in the last
visited file, so C-c e e/@/# followed by C-_ found nothing to undo.
The entries only cover the prompt, after the context line, so shift
them by how much the redraw moved the prompt."
    (let ((undo buffer-undo-list)
          (start (eca-chat--prompt-field-start-point)))
      (prog1 (apply orig args)
        (when-let* (((consp undo))
                    (start)
                    (new-start (eca-chat--prompt-field-start-point)))
          (my/eca-shift-undo-list undo (- new-start start))
          (setq buffer-undo-list undo)))))
  (advice-add 'eca-chat--refresh-context :around #'my/eca-keep-prompt-undo)

  (keymap-global-set "<f3>" #'eca-next-chat)
  (keymap-global-set "S-<f3>" #'eca-previous-chat)
  (keymap-global-set "S-<f8>" #'eca-chat-go-to-next-attention-in-project)
  (keymap-global-set "<f8>" #'eca-chat-go-to-next-attention)

  ;; Keep the *eca-workspaces* dashboard's point on the chat we are in,
  ;; whenever a window starts showing an ECA chat (F3, switch-buffer...).
  (defun my-eca-workspaces-follow-chat (&optional frame)
    "Move *eca-workspaces* point to the line of FRAME's selected chat."
    (when-let* (((boundp 'eca-workspaces-buffer-name)) ; once its file is loaded
                (dash (get-buffer eca-workspaces-buffer-name))
                (chat (window-buffer (frame-selected-window frame)))
                (chat-id (and (not (eq chat dash))
                              (buffer-local-value 'eca-chat--id chat))))
      (with-current-buffer dash
        (when-let* ((pos (save-excursion
                           (goto-char (point-min))
                           (let (found)
                             (while (and (not found) (not (eobp)))
                               (if (equal chat-id (get-text-property
                                                   (point) 'eca-workspaces-chat-id))
                                   (setq found (point))
                                 (forward-line 1)))
                             found))))
          (goto-char pos)
          (dolist (win (get-buffer-window-list dash nil t))
            (set-window-point win pos))))))
  (add-hook 'window-buffer-change-functions #'my-eca-workspaces-follow-chat)

  (keymap-set eca-chat-mode-map "C-c C-S-l" #'eca-chat-compact)
  (keymap-set eca-chat-mode-map "C-c C-l" #'eca-chat-clear-with-confirm)
  (keymap-set eca-chat-mode-map "C-c M-!" #'eca-chat-run-shell-command)
  (keymap-set eca-chat-mode-map "C-c C-e" #'eca-chat-edit-steer)
  (keymap-set eca-chat-mode-map "C-c C-g" #'eca-chat-stop-prompt)
  ;; C-c y types the " : yes" answer; RET sends it.
  (keymap-set eca-chat-mode-map "C-c y" #'eca-chat-yes)
  ;; C-c Y types the " : no" answer; RET sends it.
  (keymap-set eca-chat-mode-map "C-c Y" #'eca-chat-no)
  ;; C-c C-p runs compile like everywhere else; eca-chat-repeat-prompt
  ;; is redundant with M-p history.
  (keymap-set eca-chat-mode-map "C-c C-p" #'compile)
  ;; Prompt history on M-p/M-n; unbind eca's C-up/C-down so they fall
  ;; through to their usual scrolling bindings.
  (keymap-set eca-chat-mode-map "M-p" #'eca-chat--key-pressed-previous-prompt-history)
  (keymap-set eca-chat-mode-map "M-n" #'eca-chat--key-pressed-next-prompt-history)
  (keymap-unset eca-chat-mode-map "C-<up>")
  (keymap-unset eca-chat-mode-map "C-<down>")

  ;; dotfiles-fue: `pixel-scroll-precision-mode' sets
  ;; `make-cursor-line-fully-visible' to nil globally (bug#65214).
  ;; When streamed output pushes the prompt caret (the last row) down,
  ;; `scroll-conservatively' then scrolls only until the caret row
  ;; is *partially* visible, leaving the bottom of the prompt clipped
  ;; under the mode line.  Require full visibility only while point
  ;; sits in the prompt field (i.e. we are following the chat), so
  ;; pixel scrolling through history keeps the precision-mode
  ;; behavior.
  (defun my-eca-chat-cursor-line-fully-visible-p (win)
    "Non-nil when WIN's point is in the ECA prompt field."
    (ignore-errors
      (with-current-buffer (window-buffer win)
        (when-let* ((start (eca-chat--prompt-field-start-point)))
          (>= (window-point win) start)))))

  (defun my-eca-chat-fully-visible-prompt ()
    (setq-local make-cursor-line-fully-visible
                #'my-eca-chat-cursor-line-fully-visible-p))
  (add-hook 'eca-chat-mode-hook #'my-eca-chat-fully-visible-prompt)

  ;; Unclosed "(" in truncated tool-call lines of the history make
  ;; `electric-pair-skip-if-helps-balance' refuse to skip over a typed
  ;; ")", yielding "())".
  (defun my-eca-chat-electric-pair-no-balance ()
    (setq-local electric-pair-preserve-balance nil))
  (add-hook 'eca-chat-mode-hook #'my-eca-chat-electric-pair-no-balance)

  (add-hook 'eca-chat-mode-hook #'olivetti-mode)
  )

(require 'agent-tools)
