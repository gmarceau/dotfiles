;;; custom.el --- Customize owns the options here: variables, theme, font  -*- lexical-binding: t -*-

(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(ag-ignore-list '("node_modules"))
 '(auto-revert-interval 3)
 '(auto-save-default nil)
 '(blink-cursor-mode nil)
 '(column-number-mode t)
 '(company-idle-delay 0.2)
 '(company-minimum-prefix-length 1)
 '(compilation-ask-about-save nil nil nil "Save all buffers without asking.")
 '(compilation-message-face 'default)
 '(compilation-scroll-output 'first-error)
 '(compile-command "bd list")
 '(confirm-kill-emacs 'y-or-n-p)
 '(create-lockfiles nil)
 '(custom-enabled-themes '(tango-dark))
 '(dape-buffer-window-arrangement 'right)
 '(dape-inlay-hints t)
 '(eca-chat-expandable-block-bg-shift-1 17 nil nil "Default 5 made user prompts barely distinguishable from the background.")
 '(eca-chat-use-side-window nil)
 '(eca-send-process-id t)
 '(eca-worktree-mode 'isolated)
 '(ediff-window-setup-function 'ediff-setup-windows-plain)
 '(electric-pair-preserve-balance nil)
 '(exec-path-from-shell-arguments '("-l"))
 '(ffap-file-name-with-spaces 1)
 '(fill-column 80)
 '(flycheck-display-errors-delay 0)
 '(flycheck-sql-sqlint-executable "/opt/homebrew/bin/sql-lint")
 '(fzf/window-height 15)
 '(global-display-line-numbers-mode t)
 '(gm/bagatelle-notmuch-lieer-directory "/opt/mail/gmarceau.gmail" nil nil "Send mail through lieer from this directory (bagatelle--notmuch-lieer-pandoc-openrouter).")
 '(ido-auto-merge-work-directories-length -1 nil nil "Don't search other directories.")
 '(indent-tabs-mode nil)
 '(initial-major-mode 'text-mode)
 '(initial-scratch-message "")
 '(ispell-program-name "~/bin/ispell")
 '(js-indent-level 2)
 '(load-prefer-newer t nil nil "The bagatelle packages run from their checkouts in ~/code: load an edited .el, not its stale .elc.")
 '(lsp-diagnostics-provider :flycheck)
 '(lsp-disabled-clients '(ts-ls jsts-ls) nil nil "TypeScript 7 no longer ships tsserver.js, which ts-ls (typescript-language-server) wraps; use tsgo, TS 7's native server (M-x lsp-install-server RET tsgo).  jsts-ls is the unmaintained sourcegraph server, which would otherwise outrank tsgo.")
 '(lsp-enable-indentation nil nil nil "Indent with the major mode.")
 '(lsp-keymap-prefix "C-c l")
 '(magit-git-global-arguments
   '("--no-pager" "--literal-pathspecs" "-c" "core.preloadindex=true" "-c"
     "log.showSignature=false" "-c" "status.showUntrackedFiles=no") nil nil "Faster status in big repos: preload the index, skip signature checks and untracked files.")
 '(magit-section-initial-visibility-alist '((stashes . hide)))
 '(make-backup-files nil)
 '(notmuch-hello-sections
   '(notmuch-hello-insert-header notmuch-hello-insert-saved-searches
                                 (notmuch-hello-insert-searches "Labels"
                                                                (("CHAOC"
                                                                  . "tag:CHAOC")
                                                                 ("cold-outreach"
                                                                  . "tag:cold-outreach")
                                                                 ("main"
                                                                  . "tag:main")
                                                                 ("marketing"
                                                                  . "tag:marketing")
                                                                 ("newsletter"
                                                                  . "tag:newsletter")
                                                                 ("paton-family"
                                                                  . "tag:paton-family")
                                                                 ("transaction"
                                                                  . "tag:transaction"))
                                                                :filter-count
                                                                "tag:unread"
                                                                :show-empty-searches
                                                                t)
                                 notmuch-hello-insert-search
                                 notmuch-hello-insert-recent-searches
                                 notmuch-hello-insert-alltags
                                 notmuch-hello-insert-footer) nil nil "The stock sections, plus a Labels section after the saved searches, as in Gmail's sidebar.  Counts are unread messages.")
 '(ns-command-modifier 'super)
 '(olivetti-body-width 140)
 '(package-vc-selected-packages
   '((bagatelle--notmuch-lieer-pandoc-openrouter :url
                                                 "https://github.com/gmarceau/emacs-bagatelle--notmuch-lieer-pandoc-openrouter")
     (bagatelle--desktop-read-eca :url
                                  "https://github.com/gmarceau/emacs-bagatelle--desktop-read-eca")
     (bagatelle--eca-herdr-beads :url
                                 "https://github.com/gmarceau/emacs-bagatelle--eca-herdr-beads")
     (bagatelle--eca-diff-hl-hunk-notes :url
                                        "https://github.com/gmarceau/emacs-bagatelle--eca-diff-hl-hunk-notes")
     (bagatelle--osx-cmd-windmove :url
                                  "https://github.com/gmarceau/emacs-bagatelle--osx-cmd-windmove")
     (hunk-notes :url "https://github.com/ArthurHeymans/emacs-hunk-notes")))
 '(persp-state-default-file "~/.emacs.perspective")
 '(persp-suppress-no-prefix-key-warning t)
 '(safe-local-eval-forms '((text-scale-mode t)))
 '(safe-local-variable-values
   '((text-scale-mode-amount . 2) (text-scale-mode-amount . 3)))
 '(scroll-conservatively 101 nil nil "Scroll a line at a time.  Leave scroll-margin at 0: a margin fights pixel-scroll-precision-mode and snaps the window back during slow scrolls.")
 '(server-mode t)
 '(split-width-threshold 260 nil nil "Split side by side only on very wide frames.")
 '(tags-add-tables nil)
 '(tags-revert-without-query t)
 '(yas-also-auto-indent-first-line t))

(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(default ((t (:inherit nil :extend nil :stipple nil :background "#161819" :foreground "#eeeeec" :inverse-video nil :box nil :strike-through nil :overline nil :underline nil :slant normal :weight regular :height 180 :width normal :foundry "nil" :family "Menlo"))))
 '(hl-line ((t :inherit nil :background "#1c2b3d")) nil "A faint blue current line (only notmuch lists use hl-line)."))
