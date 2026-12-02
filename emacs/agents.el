;;; agents.el --- AI coding agents: Claude Code, ECA, agent-shell  -*- lexical-binding: t -*-

(use-package monet
  :vc (:url "https://github.com/stevemolitor/monet" :rev :newest))

;; install claude-code.el
(use-package claude-code :ensure t
  :vc (:url "https://github.com/stevemolitor/claude-code.el" :rev :newest)
  :config
  ;; optional IDE integration with Monet
  (add-hook 'claude-code-process-environment-functions #'monet-start-server-function)
  (monet-mode 1)

  (claude-code-mode)
  :bind-keymap ("C-c k" . claude-code-command-map)

  ;; Optionally define a repeat map so that "M" will cycle thru Claude auto-accept/plan/confirm modes after invoking claude-code-cycle-mode / C-c M.
  :bind
  (:repeat-map my-claude-code-map ("M" . claude-code-cycle-mode)))
(use-package ghostel :defer t)
(setq claude-code-terminal-backend 'ghostel)

(defun osx-claude-notify (title message)
  "Display a macOS notification with sound."
  (call-process "osascript" nil nil nil
                "-e" (format "display notification \"%s\" with title \"%s\" sound name \"Glass\""
                             message title)))

(setq claude-code-notification-function #'osx-claude-notify)
(setq claude-code-optimize-window-resize nil)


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
    (interactive (list (read-shell-command "Shell command: ")))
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

  (keymap-global-set "<f3>" #'eca-next-chat)
  (keymap-global-set "S-<f3>" #'eca-previous-chat)
  (keymap-global-set "S-<f8>" #'eca-chat-go-to-next-attention-in-project)
  (keymap-global-set "<f8>" #'eca-chat-go-to-next-attention)

  (keymap-set eca-chat-mode-map "C-c C-S-l" #'eca-chat-compact)
  (keymap-set eca-chat-mode-map "C-c C-l" #'eca-chat-clear-with-confirm)
  (keymap-set eca-chat-mode-map "C-c M-!" #'eca-chat-run-shell-command)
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
  )

(use-package agent-shell :commands agent-shell-send-dwim)
(setq agent-shell-elicitation--experimental-feature-enabled t)

(require 'agent-tools)


;; Clickable bead ids (triefocals-4az.14.5) in compilation output, e.g. from
;; `unbuffer bd show ...'.  The id prefix comes from `bd config get
;; issue_prefix', cached per .beads root.  The type inherits face
;; `button' (underline through `link') from `default-button'; say
;; :underline nil so there is no underline, and the ANSI colors
;; underneath stay visible.  Clicking (or RET)
;; runs `bd show ID' in its own *bd ID* compilation buffer.
(defvar my/bead-prefix-cache (make-hash-table :test #'equal)
  "Map a .beads root directory to its issue prefix, or `none'.")

(defun my/bead-prefix ()
  "Issue prefix of the beads repo containing `default-directory', or nil."
  (when-let* ((root (locate-dominating-file default-directory ".beads")))
    (let ((prefix (or (gethash root my/bead-prefix-cache)
                      (puthash root
                               (let ((default-directory root))
                                 (or (car (ignore-errors
                                            (process-lines "bd" "config" "get"
                                                           "issue_prefix")))
                                     'none))
                               my/bead-prefix-cache))))
      (and (stringp prefix) (not (string-empty-p prefix)) prefix))))

(define-button-type 'my/bead
  'face '(:underline nil)
  'mouse-face 'highlight
  'follow-link t
  'help-echo "mouse-1, RET: bd show"
  'action #'my/bead-button-show)

(defun my/bead-button-show (button)
  "Show the bead of BUTTON in a *bd ID* compilation buffer."
  (let ((id (button-get button 'bead-id)))
    (compilation-start (concat (if (executable-find "unbuffer") "unbuffer " "")
                               "bd show " (shell-quote-argument id))
                       nil (lambda (_) (format "*bd %s*" id)))))

(defun my/bead-buttonize-compilation ()
  "Make bead ids in the latest compilation output clickable."
  (when-let* ((prefix (my/bead-prefix)))
    ;; Rescan from the start of the line: an id may be split across chunks.
    (let ((beg (save-excursion (goto-char compilation-filter-start)
                               (line-beginning-position)))
          (end (point))
          (re (concat "\\(?:^\\|[^[:alnum:]_.-]\\)\\("
                      (regexp-quote prefix)
                      "-[[:alnum:]]+\\(?:\\.[0-9]+\\)*\\)")))
      (remove-overlays beg end 'my/bead t)
      (save-excursion
        (goto-char beg)
        (while (re-search-forward re end t)
          (make-button (match-beginning 1) (match-end 1)
                       :type 'my/bead 'my/bead t 'evaporate t
                       'bead-id (match-string-no-properties 1)))))))

;; Depth 90: after `ansi-color-compilation-filter' has removed escapes.
(add-hook 'compilation-filter-hook #'my/bead-buttonize-compilation 90)
