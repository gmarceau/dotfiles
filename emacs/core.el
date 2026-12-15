;;; -*- lexical-binding: t -*-

(add-to-list 'load-path "~/dotfiles/lisp")

(unless (bound-and-true-p dotfiles-early-init-loaded)
  (display-warning
   'dotfiles
   "~/.emacs.d/early-init.el was not loaded: MELPA is missing, so packages may fail to install.
Fix: ln -s ../dotfiles/emacs/early-init.el ~/.emacs.d/early-init.el"))

;; Customize owns every user option (variables, themes, faces): they live
;; in custom.el, loaded first so packages see them as they load.  Don't set
;; options with `setopt', `customize-set-variable' or use-package `:custom'
;; in the other files: Customize would write them back here as duplicates.
;; Plain `setq' is fine for things that aren't options.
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
(setq mouse-wheel-scroll-amount '(1 ((shift) . 1)))
(setq mouse-wheel-progressive-speed nil)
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


;; Save the buffers and window layout every 30 minutes and at quit, so
;; M-x desktop-read can bring them back after a crash (which skips
;; `kill-emacs-hook').  `desktop-save-mode' stays off: nothing is restored
;; at startup.
(use-package desktop
  :ensure nil
  :init
  (defun my/desktop-autosave ()
    "Save the desktop to `user-emacs-directory' without asking anything."
    (unless noninteractive
      (with-demoted-errors "my/desktop-autosave: %S"
        (require 'desktop)
        ;; Until desktop-read runs, `desktop-save' asks "Overwrite this
        ;; desktop file?"; from a timer that blocks Emacs, so answer yes.
        ;; RELEASE (t) leaves no lock for `desktop-read' to ask about.
        (cl-letf (((symbol-function 'yes-or-no-p) #'always))
          (desktop-save user-emacs-directory t)))))

  (add-hook 'kill-emacs-hook #'my/desktop-autosave)
  (unless noninteractive
    (run-with-timer 1800 1800 #'my/desktop-autosave)))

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
;; My settings (sending through lieer, saved searches, colors) are in
;; custom.el.
(defvar personal-map)                   ; from editing.el, loaded first
(declare-function notmuch "notmuch")
(use-package bagatelle-notmuch
  ;; :branch until initial-import is merged into the repo's main; then
  ;; drop it.
  :vc (:url "https://github.com/gmarceau/emacs-bagatelle--notmuch-lieer-pandoc-openrouter"
       :branch "initial-import" :rev :newest)
  :demand t
  :config
  (keymap-set personal-map "m m" #'notmuch))

(dolist (init (file-expand-wildcards "~/dotfiles/*/init.el"))
  (load (file-name-sans-extension init) nil t))

(setq package-selected-packages (sort (delete-dups declared-packages)))
