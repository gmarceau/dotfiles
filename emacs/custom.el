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
 '(flycheck-indication-mode 'right-fringe nil nil "Leave the left fringe to diff-hl's hunk markers.")
 '(flycheck-sql-sqlint-executable "/opt/homebrew/bin/sql-lint")
 '(fzf/window-height 15)
 '(global-display-line-numbers-mode t)
 '(hunk-notes-auto-enable-in-diff-buffers t nil nil "Magit and other diff buffers start annotatable: C-c , c comments, C-c , t shows the comments.")
 '(hunk-notes-auto-submit-to-agent t)
 '(hunk-notes-default-agent 'eca nil nil "Send review prompts to the ECA chat.")
 '(ido-auto-merge-work-directories-length -1 nil nil "Don't search other directories.")
 '(indent-tabs-mode nil)
 '(initial-major-mode 'text-mode)
 '(initial-scratch-message "")
 '(ispell-program-name "~/bin/ispell")
 '(js-indent-level 2)
 '(lsp-diagnostics-provider :flycheck)
 '(lsp-disabled-clients '(ts-ls jsts-ls) nil nil "TypeScript 7 no longer ships tsserver.js, which ts-ls (typescript-language-server) wraps; use tsgo, TS 7's native server (M-x lsp-install-server RET tsgo).  jsts-ls is the unmaintained sourcegraph server, which would otherwise outrank tsgo.")
 '(lsp-enable-indentation nil nil nil "Indent with the major mode.")
 '(lsp-keymap-prefix "C-c l")
 '(magit-git-global-arguments
   '("--no-pager" "--literal-pathspecs" "-c" "core.preloadindex=true" "-c"
     "log.showSignature=false" "-c" "status.showUntrackedFiles=no") nil nil "Faster status in big repos: preload the index, skip signature checks and untracked files.")
 '(magit-section-initial-visibility-alist '((stashes . hide)))
 '(mail-user-agent 'notmuch-user-agent)
 '(make-backup-files nil)
 '(message-confirm-send t)
 '(message-send-mail-function 'message-send-mail-with-sendmail)
 '(message-sendmail-extra-arguments '("send" "--quiet" "-t" "-C" "/opt/mail/gmarceau.gmail"))
 '(notmuch-fcc-dirs nil)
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
 '(notmuch-mua-send-hook '(notmuch-mua-attachment-check))
 '(notmuch-multipart/alternative-discouraged '("text/plain") nil nil "Show the HTML part of a message with both, never the plain part.")
 '(notmuch-saved-searches
   '((:name "Primary" :query
            "tag:inbox and not tag:social and not tag:updates and not tag:forums and not tag:promotions"
            :key [105] :count-query
            "tag:inbox and not tag:social and not tag:updates and not tag:forums and not tag:promotions and tag:unread")
     (:name "Inbox (all tabs)" :query "tag:inbox" :count-query "tag:inbox")
     (:name "Starred" :query "tag:flagged" :key [115] :count-query
            "tag:flagged and tag:unread")
     (:name "Sent" :query "tag:sent" :count-query "tag:sent and tag:unread")
     (:name "Drafts" :query "tag:draft")
     (:name "All Mail" :query "*" :key [97] :count-query "tag:unread")
     (:name "Updates" :query "tag:inbox and tag:updates" :key [117] :count-query
            "tag:inbox and tag:updates and tag:unread")
     (:name "Forums" :query "tag:inbox and tag:forums" :count-query
            "tag:inbox and tag:forums and tag:unread")
     (:name "Primary (by sender)" :query
            "(tag:inbox and not tag:social and not tag:updates and not tag:forums and not tag:promotions)"
            :count-query
            "tag:inbox and not tag:social and not tag:updates and not tag:forums and not tag:promotions and tag:unread")
     (:name "Updates (by sender)" :query "(tag:inbox and tag:updates)"
            :count-query "tag:inbox and tag:updates and tag:unread")
     (:name "Forums (by sender)" :query "(tag:inbox and tag:forums)"
            :count-query "tag:inbox and tag:forums and tag:unread")) nil nil "Gmail's sidebar, in its order.  Counts are unread messages, except Drafts (all).  Inbox is Gmail's Primary tab.  The three (by sender) entries repeat Primary, Updates and Forums with threads grouped by sender (bagatelle-notmuch); their queries are wrapped in parentheses so they do not share a buffer with the plain ones.")
 '(notmuch-search-oldest-first nil nil nil "Newest first, as in Gmail.  Messages inside a thread stay oldest first.")
 '(notmuch-show-empty-saved-searches t nil nil "Keep searches with no unread messages on the hello screen.")
 '(notmuch-tag-formats
   '(("\\(?:inbox\\|unread\\|sent\\|draft\\|attachment\\|signed\\|encrypted\\|important\\|personal\\|social\\|updates\\|forums\\|promotions\\|new\\|replied\\|passed\\|YELLOW_STAR\\)")
     ("flagged" (propertize tag 'face 'notmuch-tag-flagged)
      (notmuch-tag-format-image-data tag (notmuch-tag-star-icon)))) nil nil "Hide system tags and Gmail tabs, as Gmail does; show labels.  flagged stays a star (the notmuch default).")
 '(ns-command-modifier 'super)
 '(olivetti-body-width 140)
 '(package-vc-selected-packages
   '((hunk-notes :url "https://github.com/ArthurHeymans/emacs-hunk-notes")
     (monet :url "https://github.com/stevemolitor/monet")
     (claude-code :url "https://github.com/stevemolitor/claude-code.el")))
 '(persp-state-default-file "~/.emacs.perspective")
 '(persp-suppress-no-prefix-key-warning t)
 '(pixel-scroll-precision-mode t)
 '(safe-local-eval-forms '((text-scale-mode t)))
 '(safe-local-variable-values
   '((text-scale-mode-amount . 2) (text-scale-mode-amount . 3)))
 '(scroll-conservatively 101 nil nil "Scroll a line at a time.  Leave scroll-margin at 0: a margin fights pixel-scroll-precision-mode and snaps the window back during slow scrolls.")
 '(sendmail-program "gmi")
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
 '(hl-line ((t :inherit nil :background "#1c2b3d")) nil "A faint blue current line (only notmuch lists use hl-line).")
 '(hunk-notes-comment-face ((((class color) (min-colors 88)) :background "#d9ecff" :foreground "#222222" :extend t)))
 '(hunk-notes-comment-id-face ((((class color) (min-colors 88)) :background "#a9d1f5" :foreground "#111111" :weight bold :extend t)))
 '(hunk-notes-comment-line-face ((t :background "#a9d1f5" :extend t)))
 '(notmuch-message-summary-face ((t :background "#1f2225" :extend t)) nil "A soft bar for each message header in a thread.")
 '(notmuch-search-count ((t :foreground "#8a8f94")) nil "Grey, as Gmail's dates.")
 '(notmuch-search-date ((t :foreground "#8a8f94")) nil "Grey, as Gmail's dates.")
 '(notmuch-search-flagged-face ((t)) nil "Starred threads keep the normal colors; the star icon marks them.")
 '(notmuch-search-unread-face ((t :background "#1f2224" :extend t)) nil "Unread threads: a shade lighter background, no bold, as in Gmail.")
 '(notmuch-tag-face ((t :foreground "#8a8f94")) nil "Labels in soft grey."))
