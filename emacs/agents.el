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

;; Bound at startup: both commands are autoloaded from eca.
(keymap-global-set "S-<f8>" #'eca-chat-go-to-next-attention-in-project)
(keymap-global-set "<f8>" #'eca-chat-go-to-next-attention)

(with-eval-after-load 'eca-chat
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

  (keymap-set eca-chat-mode-map "C-c C-S-l" #'eca-chat-compact)
  (keymap-set eca-chat-mode-map "C-c C-l" #'eca-chat-clear-with-confirm)
  (keymap-set eca-chat-mode-map "C-c C-!" #'eca-chat-run-shell-command)
  ;; C-c C-p runs compile like everywhere else; eca-chat-repeat-prompt
  ;; is redundant with M-p history.
  (keymap-set eca-chat-mode-map "C-c C-p" #'compile)
  ;; Prompt history on M-p/M-n; unbind eca's C-up/C-down so they fall
  ;; through to their usual scrolling bindings.
  (keymap-set eca-chat-mode-map "M-p" #'eca-chat--key-pressed-previous-prompt-history)
  (keymap-set eca-chat-mode-map "M-n" #'eca-chat--key-pressed-next-prompt-history)
  (keymap-unset eca-chat-mode-map "C-<up>")
  (keymap-unset eca-chat-mode-map "C-<down>")
  )

;; Reviewing agent-generated changes with hunk-notes: inline comments
;; on diffs (magit included: diff buffers auto-enable review mode per
;; custom.el), collected into a Markdown prompt for handoff.
(use-package hunk-notes
  :vc (:url "https://github.com/ArthurHeymans/emacs-hunk-notes" :rev :newest)
  :demand t)

(defun my/hunk-notes-ensure-eca-chat (agent _prompt)
  "Open or create the session's ECA chat, before the review goes to AGENT."
  (when (eq agent hunk-notes-default-agent)
    (ignore-errors (eca-chat-open (eca-session)))))
(add-hook 'hunk-notes-before-send-functions #'my/hunk-notes-ensure-eca-chat)

;; Comment on agent changes without leaving magit-status: opens the
;; diff in a hunk-notes review buffer and prompts for the comment
;; there.  Reviews open in hunk-notes' own buffers (not magit's):
;; their comment storage is keyed by revision, while magit's
;; revision/diff buffers share one diff-id ("magit:<buffer-name>"),
;; which goes stale when magit reuses a buffer for another commit.
(defun my/hunk-notes--goto-first-hunk-line ()
  "Move point to the first changed or context line of the first hunk."
  (goto-char (point-min))
  (unless (re-search-forward "^@@" nil t)
    (user-error "No changed lines in this diff"))
  (forward-line 1))

(defun my/hunk-notes-review-file-since-head (file)
  "Open a hunk-notes review of FILE's changes since HEAD.
Staged and unstaged changes to FILE appear together.  The buffer and
its comment storage are stable per file (`git-file:FILE'), separate
from the working-copy review."
  (let* ((root (magit-toplevel))
         (default-directory root)
         (diff (with-temp-buffer
                 (magit-git-insert "diff" "--no-ext-diff" "HEAD" "--" file)
                 (buffer-string))))
    (unless (and diff (string-match-p "\\(^\\|\n\\)@@" diff))
      (user-error "No changes to %s since HEAD" file))
    (hunk-notes-open-diff-buffer
     (format "*hunk-notes git HEAD -- %s*" file)
     diff
     :repo-root root
     :backend 'git
     :base-revision "HEAD"
     :diff-id (format "git-file:%s" file))))

(defun my/hunk-notes-comment-from-magit-status ()
  "Open the diff at point in a review buffer and comment on it.
On a commit line, open that commit's review — the same buffer `C-c ,
m' uses, so the comments live together.  On a file (or hunk inside
it) under Staged or Unstaged changes, open a review of that file's
changes since HEAD, at its first hunk; on the Unstaged section
header, review the working copy.  Then read the comment body, as
`C-c , c' does in a review buffer."
  (interactive)
  (let ((buf (cond
              ((magit-commit-at-point)
               (hunk-notes-magit-review-current))
              ((magit-section-match [* untracked])
               (user-error "Untracked file: stage it first, then comment"))
              ((magit-section-match [* unstaged])
               (let ((file (magit-file-at-point)))
                 (if file
                     (my/hunk-notes-review-file-since-head file)
                   (hunk-notes-git-review-working-copy))))
              ((magit-section-match [* staged])
               (let ((file (magit-file-at-point)))
                 (if file
                     (my/hunk-notes-review-file-since-head file)
                   (user-error "Point is not on a staged file"))))
              (t
               (user-error "Point is not on a commit or a changed file")))))
    (with-current-buffer buf
      (my/hunk-notes--goto-first-hunk-line)
      (call-interactively #'hunk-notes-comment-dwim))))

(with-eval-after-load 'magit
  ;; C-c , c comments on the commit or file at point; the rest of the
  ;; C-c , prefix keeps its global meaning (the entry map as parent).
  (keymap-set magit-status-mode-map "C-c ,"
              (let ((map (make-sparse-keymap)))
                (set-keymap-parent map hunk-notes-entry-map)
                (keymap-set map "c" #'my/hunk-notes-comment-from-magit-status)
                map)))

(use-package agent-shell :commands agent-shell-send-dwim)
(setq agent-shell-elicitation--experimental-feature-enabled t)

(require 'agent-tools)
