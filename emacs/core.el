;;; -*- lexical-binding: t -*-

(add-to-list 'load-path "~/dotfiles/lisp")

(unless (bound-and-true-p dotfiles-early-init-loaded)
  (display-warning
   'dotfiles
   "~/.emacs.d/early-init.el was not loaded: MELPA is missing, so packages may fail to install.
Fix: ln -s ../dotfiles/emacs/early-init.el ~/.emacs.d/early-init.el"))

;; The settings of the bagatelle packages and their companions (options
;; and faces) are set in their use-package block with `:custom' and
;; `:custom-face', the same lines as the package's README Install block
;; (personal values aside).  Every other option stays in custom.el, which
;; Customize owns; edit those with M-x customize-variable.  custom.el is
;; loaded first so packages see its options as they load.  Plain `setq'
;; is fine for things that aren't options.
(setq custom-file "~/dotfiles/emacs/custom.el")
(load custom-file nil t)

;;; Packages
;; Every package is declared with `use-package' next to its config and
;; installed on first use.  `package-selected-packages' is built from
;; those declarations instead of being saved in custom.el, so
;; `package-autoremove' removes whatever is no longer declared.

(require 'use-package-ensure)
(setq use-package-always-ensure t)

(defvar declared-packages nil
  "Packages declared with `use-package', for `package-selected-packages'.")

(defun ensure-and-record-package (name args state &optional no-refresh)
  "Record the packages NAME's declaration installs, then install them."
  (dolist (ensure args)
    (let ((package (if (eq ensure t) (use-package-as-symbol name) ensure)))
      (when package
        (push (if (consp package) (car package) package) declared-packages))))
  (use-package-ensure-elpa name args state no-refresh))
(setq use-package-ensure-function #'ensure-and-record-package)

;; :vc declarations skip `use-package-ensure-function'.
(advice-add 'use-package-vc-install :before
            (lambda (arg &rest _) (push (car arg) declared-packages))
            '((name . record-declared-package)))

;; Keep package.el from saving its list to custom.el.
(advice-add 'package--save-selected-packages :override
            (lambda (&optional value)
              (when value (setq package-selected-packages value)))
            '((name . selected-packages-not-in-custom-file)))

(use-package exec-path-from-shell
  :demand t
  :config
  ;; FZF_DEFAULT_COMMAND is set in ~/.zshrc (oh-my-zsh fzf plugin), which
  ;; only an interactive shell reads.
  (setq exec-path-from-shell-arguments '("-l" "-i"))
  (add-to-list 'exec-path-from-shell-variables "FZF_DEFAULT_COMMAND")
  (exec-path-from-shell-initialize))


(load "~/dotfiles/emacs/editing.el" nil t)
(load "~/dotfiles/emacs/review.el" nil t)

(ido-mode 1)
(ido-everywhere 1)                      ; ido for file/buffer args in any command
;; ido for every other completing-read prompt (C-h f, magit, lsp...).
(use-package ido-completing-read+
  :demand t
  :config
  (ido-ubiquitous-mode 1)
  ;; Ido treats a REQUIRE-MATCH function (Emacs 30+, e.g. magit's new
  ;; branch name) as "must match", so no new name can be entered.
  (define-advice ido-completing-read+ (:around (orig &rest args) function-require-match)
    (if (functionp (nth 3 args))
        (apply ido-cr+-fallback-function args)
      (apply orig args))))
;; ido for M-x, most recently used commands first.
(use-package amx
  :demand t
  :config (amx-mode 1))
(use-package yasnippet
  :demand t
  :init (setq yas-snippet-dirs '("~/dotfiles/snippets"))
  :config (yas-global-mode 1))
(show-paren-mode 1)
(electric-pair-mode 1)

(delete-selection-mode)

(setq inhibit-startup-screen t)
(defalias 'yes-or-no-p 'y-or-n-p)
(setq ring-bell-function #'ignore)
;; (global-linum-mode t)

                                        ;(custom-set-faces
                                        ; ;; custom-set-faces was added by Custom.
                                        ; ;; If you edit it by hand, you could mess it up, so be careful.
                                        ; ;; Your init file should contain only one such instance.
                                        ; ;; If there is more than one, they won't work right.
                                        ; '(default ((t (:inherit nil :stipple nil :background "#2e3436" :foreground "#eeeeec" :inverse-video nil :box nil :strike-through nil :overline nil :underline nil :slant normal :weight normal :height 110 :width normal :foundry "nil" :family "Aurulent Sans Mono"))))
                                        ; '(ack-match ((t (:background "orange" :foreground "black")))))

(put 'eval-expression 'disabled nil)
(put 'erase-buffer 'disabled nil)
(put 'narrow-to-region 'disabled nil)
(put 'downcase-region 'disabled nil)
(put 'upcase-region 'disabled nil)
(put 'downcase-word 'disabled nil)
(put 'edit-kbd-macro 'disabled nil)
(put 'dired-find-alternate-file 'disabled nil)

                                        ;(projectile-mode t)
                                        ;(projectile-register-project-type 'npm '("package.json") "npm run lint" "npm run test" "npm start")

                                        ;(when (memq window-system '(mac ns))
                                        ;  (exec-path-from-shell-initialize))

(setq shell-command-switch "-c") ;; removing "-i" otherwise zsh complain that the terminal is not interactive


;; The layout autosave (desktop.el) lives in bagatelle--desktop-read-eca,
;; loaded from agents.el.

;; Strip trailing whitespace only on lines I edited, so saving a file in
;; someone else's repo doesn't turn into a whole-file whitespace diff.
;; (Apheleia reformats the whole buffer anyway where a project has a
;; formatter; see dev-tools.el.)
(use-package ws-butler
  :diminish
  :hook ((prog-mode text-mode conf-mode) . ws-butler-mode))



;; Always end files with a newline.
(setq require-final-newline t)




(load "~/dotfiles/emacs/languages.el" nil t)
(load "~/dotfiles/emacs/dev-tools.el" nil t)
(load "~/dotfiles/emacs/treesit-lsp.el" nil t)
(load "~/dotfiles/emacs/agents.el" nil t)
;; Mail: notmuch + lieer + pandoc, from its own repo (README.md, "Mail").
;; The package gives my setup by default: C-c m m, sending through
;; lieer, the saved searches, the colors.  custom.el names my labels.
;; The block below is the Install block of the package's README, with my
;; lieer directory in place of the example one; keep the two the same:
;; https://github.com/gmarceau/emacs-bagatelle--notmuch-lieer-pandoc-openrouter
(use-package bagatelle--notmuch-lieer-pandoc-openrouter
  :vc (:url "https://github.com/gmarceau/emacs-bagatelle--notmuch-lieer-pandoc-openrouter"
       :rev :newest)
  :demand t
  :custom
  ;; Send mail through lieer from this directory, the one `gmi init'
  ;; made.  It has no default: the path names your own account.
  (gm/bagatelle-notmuch-lieer-directory "/opt/mail/gmarceau.gmail")
  :custom-face
  ;; A faint blue current line in the lists.  hl-line is a shared face:
  ;; it also colors hl-line-mode elsewhere (I use it only in notmuch).
  (hl-line ((t :inherit nil :background "#1c2b3d"))))
;; End of the Install block.

(defun my/gmi-sync--wanted-p (arg)
  "Whether to run `gmi sync', from the raw prefix ARG.
Prefix 1 means yes, prefix 0 means no; otherwise ask."
  (pcase (and arg (prefix-numeric-value arg))
    (1 t)
    (0 nil)
    (_ (y-or-n-p "Run gmi sync first? "))))

(defun my/gmi-sync--filter (proc string)
  "Insert STRING from PROC, replaying the \\r that redraws the progress bar."
  (with-current-buffer (process-buffer proc)
    (goto-char (point-max))
    (let ((start (point)))
      (insert (ansi-color-filter-apply string))
      (comint-carriage-motion start (point)))
    (when-let* ((window (get-buffer-window (current-buffer) t)))
      (set-window-point window (point-max)))))

(defun my/gmi-sync--sentinel (then)
  "A sentinel that closes the sync window and calls THEN on success.
On failure the window stays, to show the error."
  (lambda (proc _event)
    (when (memq (process-status proc) '(exit signal))
      (if (not (zerop (process-exit-status proc)))
          (message "gmi sync failed")
        (when-let* ((window (get-buffer-window (process-buffer proc) t)))
          (quit-window nil window))
        (funcall then)))))

(defun my/gmi-sync (then)
  "Run `gmi sync' in the lieer directory, then call THEN if it succeeds.
The output and progress bar show in *gmi sync*, a side window at the
bottom.  gmi runs in a pty: it draws its progress bar only on a terminal."
  (require 'comint)
  (let* ((default-directory (file-name-as-directory
                             gm/bagatelle-notmuch-lieer-directory))
         (buf (get-buffer-create "*gmi sync*"))
         (window (progn
                   (with-current-buffer buf (erase-buffer))
                   (display-buffer-in-side-window
                    buf '((side . bottom) (window-height . 8)))))
         (proc (make-process :name "gmi sync"
                             :buffer buf
                             :connection-type 'pty
                             :command '("gmi" "sync")
                             :filter #'my/gmi-sync--filter
                             :sentinel (my/gmi-sync--sentinel then))))
    ;; The pty has no width otherwise; size the bar to the window.
    (when window
      (set-process-window-size proc 24 (window-max-chars-per-line window)))))

(defun my/notmuch-maybe-sync (arg)
  "Open notmuch, after a `gmi sync' if wanted.
With prefix 1, sync without asking; with prefix 0, do not sync.
Otherwise ask.  See `my/gmi-sync'."
  (interactive "P")
  (if (my/gmi-sync--wanted-p arg)
      (my/gmi-sync #'notmuch)
    (notmuch)))

(keymap-global-set "C-c m m" #'my/notmuch-maybe-sync)

(dolist (init (file-expand-wildcards "~/dotfiles/*/init.el"))
  (load (file-name-sans-extension init) nil t))

(setq package-selected-packages (sort (delete-dups declared-packages)))
