# Emacs config

Emacs 31. `~/.emacs` → `.emacs` → `emacs/core.el`; `~/.emacs.d/early-init.el`
→ `emacs/early-init.el` (setup in the top-level `README.md`).

| File | What's in it |
|---|---|
| `early-init.el` | Runs before packages and the first frame: no toolbar, Menlo 18, package archives, silent native-comp |
| `core.el` | Package machinery, defaults, layout autosave (desktop.el). Loads the files below |
| `editing.el` | Editing and navigation commands, editing and UI settings, global keys, the `C-c` personal map |
| `review.el` | Review of agent-generated changes: installs diff-hl, eca, hunk-notes and [bagatelle--eca-diff-hl-hunk-notes](https://github.com/gmarceau/emacs-bagatelle--eca-diff-hl-hunk-notes), with the colors and options in the `use-package` forms |
| `dev-tools.el` | Compilation, apheleia formatting, flycheck, coverage, magit |
| `languages.el` | File types and per-language settings |
| `treesit-lsp.el` | Tree-sitter grammars and mode remapping, lsp-mode |
| `agents.el` | Claude Code, ECA |
| `mail.el` | Reading mail with notmuch (see [Mail](#mail)) |
| `custom.el` | Owned by Customize (`custom-file`, loaded first): every user option, theme, default face and safe local variable. Edit with `M-x customize-variable`. Do not use `setopt` or `use-package :custom` in the other files, because Customize would write them back as duplicates |

## What changed (Nov 2026 modernization, epic dotfiles-117)

### Keys

| Before | Now |
|---|---|
| `M-]` find tag at point, `M-[` pop tag | **Unbound.** Use `M-.` (`xref-find-definitions`; it does not ask for the symbol at point; it uses LSP in TS buffers, the Lisp backend in Elisp, and TAGS elsewhere) and `M-,` (`xref-go-back`) |
| `C-c >` only in old `js-mode` | Also works in `.js`, `.ts` and `.tsx` buffers. It inserts ` //-> 0 ` at the end of the line |
| `C-c C-p` in Python ran `run-python` | Runs `compile`, as in every other mode. Start a REPL with `M-x run-python`. `C-c C-z` switches to it |
| `C-z` (GUI) macro: TAB then down | Same, now a command: `C-u 5 C-z` indents 5 lines |
| `C-c l` `font-lock-fontify-buffer` | **Unbound.** Font-lock keeps up on its own now. In LSP buffers `C-c l` is the LSP prefix |
| `C-c c` Claude Code prefix (shadowed `calculator`) | `C-c c` is `calculator` again. Claude Code moved to **`C-c k`** |
| `C-c <tab>` set tab width (GUI only) | `C-c TAB`: same command, now also in terminal Emacs |
| `M-'` symbol search | Same behaviour (jumps to the next occurrence and wraps) |
| `M-j` ace-jump-word-mode | `avy-goto-word-1`, with the same feel: type the first character of the word, then the label. Labels are home-row keys. `C-u M-j` limits the jump to the current window (ace-jump ignored `C-u` here). ace-jump-mode has had no updates since 2013 |

### Behaviour

- **Difftastic in magit** (structural diffs; needs `difft`:
  `brew install difftastic`): in the magit diff menu (`d`), `M-d` diffs and
  `M-c` shows a commit. `M-RET` works in `magit-blame`, `M-d` in the file
  menu (`C-c M-g`), and `M-=` in dired diffs the file at point.
- **SQL buffers indent by syntax** (`sql-indent`'s `sqlind-minor-mode`
  turns on in `sql-mode`).
- **ido completes every prompt**, not only files and buffers: `C-h f`,
  `C-h v`, magit, lsp and other `completing-read` prompts
  (`ido-completing-read+`), and `M-x`, with the most recently used commands
  first (`amx`). `C-f` inside an ido prompt still falls back to plain
  completion.
- **Python buffers have flycheck on.** It was silently off, because `.py`
  opens in `python-ts-mode`. `C-c n` jumps to the next error. Flycheck now
  knows all current checkers: ruff, flake8, mypy, pyright, tflint, yamllint,
  hadolint, markdownlint…
- **Killing `*scratch*`** still leaves a new, empty buffer behind (buried).
- **Scrolling**: the screen moves one line at a time (built in; replaces
  `smooth-scrolling`). There is no `scroll-margin`: it fought
  `pixel-scroll-precision-mode` and snapped the window back during slow
  scrolls. Trackpad and mouse scrolling are pixel-smooth
  (`pixel-scroll-precision-mode`). `C-<up>` and `C-<down>` still scroll 3
  lines.
- **Compilation colours** apply only to new output, so long builds stay fast.
- **The command key** is Meta, as before. A dead line that said Control is
  removed.
- **The layout is saved every 30 minutes and on quit**, with desktop.el.
  Restore it with `M-x desktop-read`; see "Recovering the layout after
  Emacs dies". (This replaced perspective, which is uninstalled.)
- **`C-x p g` (`project-find-regexp`) and `dired-do-find-regexp` search with ag**
  instead of grep (custom `xref-search-program` entry in `editing.el`).
  Two differences from grep. Use `\b` for word boundaries (`\<` and `\>`
  silently match nothing under ag). Files with `:` in their name are
  skipped. If one of them holds the first match, the search fails
  ("Search failed").
- **`C-x C-f` no longer opens `http://` URLs** (`url-handler-mode` is off).
- **`.als` files** open in `alloy-mode`. **`.prisma`** files open in
  `prisma-ts-mode` (it used to error).
- **Dockerfiles** (`Dockerfile`, `*.Dockerfile`) open in the built-in
  `dockerfile-ts-mode`. The `dockerfile-mode` package is gone.
- **TypeScript/TSX highlighting is complete again.** The grammars were
  rebuilt from the recipes of Emacs 31 (the old v0.20 pins did not match the
  font-lock rules of Emacs 31).
- The first frame opens without a toolbar and at its final size (no flash).

### Commands

| Before | Now |
|---|---|
| `M-x debug-on-error`, `M-x truncate-lines` | The same names still work (aliases of `toggle-debug-on-error`, `toggle-truncate-lines`) |
| `C-c f i` with empty input | Now inserts the file name of the current buffer, as documented (it was broken) |
| `M-x indent-buffer` | Now indents the whole buffer correctly |
| `C-c j` reformatted JSON with `python -m json.tool` (broken: no `python` on PATH) | Built-in `json-pretty-print` on the region (2-space indent). Invalid JSON: truncated input does nothing. Trailing junk reformats the valid part, then signals an error |
| `C-u C-o` errored | Opens a line 4 lines down. `C-u C-u` gives 16 lines. `M-- C-o` opens 1 line up |
| `C-c m b` ran an undefined `bind-last-kdb-macro` | `kmacro-bind-to-key` (same as `C-x C-k b`): binds the last macro to a key for this session. To keep a macro, name it (`C-x C-k n`), then run `M-x insert-kbd-macro` in your config |
| `M-x ack` (full-ack) | Removed. Use `C-c f a` (`ag`) |
| `M-x find-file-in-project` | Removed. Use `C-c f z f` (fzf) |
| `C-c p` projectile prefix, `<f4>` projectile-ag | Removed with projectile. `<f4>` is back to the Emacs default (end/call keyboard macro). Use `C-c f z f` (fzf) and `C-c f a` (ag) |
| `M-x swiper` | Removed. Use `C-s` or `M-'` |
| `M-x multi-term` | Removed. Use ghostel |
| `M-x nodejs-repl`, `M-x pylint`, elpy, aider, paredit, smartparens, origami | Removed |
| `C-c n`, `<f8>`, `S-<f8>` | Now work right after startup (they did nothing until flycheck or ECA had loaded) |
| Other removed packages | groovy-mode, bazel, typescript-mode (typescript-ts-mode replaces it), tree-sitter + tree-sitter-langs (the built-in treesit replaces them), flymake-shellcheck (flycheck has shellcheck), flx-ido, corfu, prettier.el (apheleia runs Prettier), elmacro, xterm-color, smartrep, fill-column-indicator, smooth-scrolling, the ELPA which-key (built in, still off), monokai and solarized themes |
| pycoverage | Removed. Run `coverage lcov`, then `M-x coverlay-watch-file` on the `.lcov` file. It highlights uncovered lines and refreshes when the file changes. It works for JS/TS too |

### Packages

- Declare every package with `use-package` next to its config. It installs
  itself on first start. **To add a package**, add
  `(use-package NAME :defer t)` (or with `:config …`) to the topic file.
  Do not use `M-x package-install` alone: the next autoremove deletes the
  package.
- **To remove one**, delete its `use-package` form, restart, then run
  `M-x package-autoremove`.
- Emacs computes `package-selected-packages` from the declarations at
  startup. It no longer saves the variable in `custom.el`. `save-packages`
  is gone.
- Declare built-in libraries with `:ensure nil`.
- Machine-specific config goes in `~/dotfiles/<name>/init.el`, which loads
  last. Declare its packages with `use-package` too, before you run
  `package-autoremove` there. Libraries that are not on ELPA (a local
  `.el` file) need `:ensure nil`. Otherwise every start tries to install
  them.
- **Packages kept for M-x only** (no binding, on purpose): `lab`
  (GitLab: `M-x lab-…`), `ucs-utils`, `pyvenv` (`M-x pyvenv-activate`,
  needed for `debugpy` in dape), `coverlay` (`M-x coverlay-watch-file`).
- If `~/.emacs.d/early-init.el` is missing, startup shows a `dotfiles`
  warning with the `ln -s` command. Without that file, MELPA is not
  configured.

### Tree-sitter

- The modes of Emacs 31 carry their own grammar recipes, pinned to commits
  that match their highlighting. When a grammar is missing, Emacs **asks to
  install it** the first time you open such a file (it needs a C compiler).
  Reinstall one by hand with `M-x treesit-install-language-grammar`.
- The only custom recipe left is prisma (`treesit-lsp.el`). The old
  `os/setup-install-grammars` (it installed old pinned grammars at startup)
  is gone.
- `treesit-enabled-modes` sets which languages use tree-sitter modes:
  Python, CSS, TypeScript, C/C++, Bash, JSON, Dockerfile. JavaScript (`.js`,
  `.mjs`, `.cjs`, `.jsx`, and `js-mode`) still opens in the TypeScript
  modes, and `json-mode` maps to `json-ts-mode`. YAML, Go, Rust, TOML and
  Markdown keep their regular modes.

### TypeScript language server

TypeScript 7 (July 2026) is the Go rewrite. It no longer ships
`tsserver.js`, so `typescript-language-server` (the `ts-ls` of lsp-mode)
cannot start with it. The config disables `ts-ls` and uses **tsgo**, the
native server of TypeScript 7. On each machine:

1. `M-x package-refresh-contents`, then `M-x package-upgrade RET lsp-mode`.
   lsp-mode must be from Oct 2026 or later (PR #5113). Older versions send
   `null` fields that tsgo rejects ("cannot unmarshal … inlineCompletion").
2. `M-x lsp-install-server RET tsgo` installs `@typescript/native-preview`
   under `~/.emacs.d/.cache/lsp/`.

Then opening a `.ts`, `.tsx`, `.js` or `.jsx` file starts tsgo. You get
completion (company), `M-?` references, `M-.` definitions and flycheck
diagnostics. If lsp-mode is too old, a `dotfiles` warning says so when it
loads.

tsgo always checks with its own TypeScript 7, never with the version that
the project installed. A repo that is still on TypeScript 5 can show errors
for options that TS 7 removed, for example
`TS5102 Option 'baseUrl' has been removed`,
`TS5108 Option 'target=ES5' has been removed`, `moduleResolution: node` and
`esModuleInterop: false`. These are real TS 7 incompatibilities in the
`tsconfig.json` of the project. They are not an Emacs problem.

### Debugging (dape)

`M-x dape` (`C-x C-a d`) starts a debug session. `C-x C-a b` toggles a
breakpoint. While a session runs, `n` (next), `s` (step in), `o` (out) and
`c` (continue) repeat without the prefix (`repeat-mode`). Emacs saves
modified buffers first. Configs to type at the prompt:

| Config | For |
|---|---|
| `js-debug-node` / `js-debug-node-ts` | A `.js` / `.ts` file that node runs (node 22.18+ runs TypeScript itself) |
| `js-debug-tsx`, `js-debug-ts-node` | TypeScript through `tsx` / `ts-node` (you must install them) |
| `js-debug-node-attach` | A running `node --inspect` process (port 9229) |
| `debugpy` | Python. Needs `uv add --dev debugpy` in the project and its venv active (`M-x pyvenv-activate`) |

**Walkthrough**

- *TypeScript / Node file*: open the `.ts` (or `.js`) file, put point on a
  line and press `C-x C-a b`. Then press `C-x C-a d` and pick
  `js-debug-node-ts` (`js-debug-node` for `.js`). Step with `n` / `s` / `o` /
  `c`. The info and REPL windows open on the right, and variable values
  show inline in the buffer.
- *A Node server that already runs*: start it with `node --inspect …`, set
  breakpoints in the `.ts` sources (source maps map them), then press
  `C-x C-a d` and pick `js-debug-node-attach`.
- *Python*: in the project, run `uv add --dev debugpy` once. In Emacs, run
  `M-x pyvenv-activate` and pick its `.venv`. Then set a breakpoint with
  `C-x C-a b`, press `C-x C-a d`, and pick `debugpy`.
- *Done*: `C-x C-a q` quits the session (`dape-quit`).

Override options after the name, for example
`js-debug-node-ts :program "src/main.ts"`. To set the default for a
project, set `dape-command` in its `.dir-locals.el`. The JS adapter lives
in `~/.emacs.d/debug-adapters/js-debug` (machine-local). To install it,
extract the `js-debug-dap-v*.tar.gz` asset of the latest
[vscode-js-debug release](https://github.com/microsoft/vscode-js-debug/releases)
into `~/.emacs.d/debug-adapters/`. Afterwards, `js-debug/src/dapDebugServer.js`
should exist.

### Refactoring the config

`bin/emacs-config-snapshot` prints every binding, variable, dotfiles
function, advice and saved face after it loads the config. Diff two runs:

```sh
bin/emacs-config-snapshot > before.txt
# … edit …
LC_ALL=C diff -a before.txt <(bin/emacs-config-snapshot)
```

The snapshot also loads the review libraries (magit, hunk-notes,
diff-hl), so it covers the review keymaps: the `C-c ,` entry map, the
hunk-notes menu and the `C-x v` prefix of diff-hl.

To test a real startup in batch mode, run `emacs --batch -u $USER --eval '…'`
(`--batch` alone skips early-init and package activation).

## Key reference

### `C-c` personal map

| Key | Command | Key | Command |
|---|---|---|---|
| `C-c a` | magit-status | `C-c b b` | magit-blame |
| `C-c c` | calculator | `C-c d` | duplicate line/region |
| `C-c i`, `C-c '` | iedit-mode (`RET` exits) | `C-c j` | json-pretty-print (region) |
| `C-c n` | flycheck-next-error | `C-c o` | occur |
| `C-c q` / `C-c C-q` | unfill / fill-region | | |
| `C-c r` | revert buffer, no questions | `C-c t` | auto-revert-tail-mode |
| `C-c v` | view-mode | | |
| `C-c y` | flyspell buffer | `C-c 0` | insert console log line |
| `C-c h` / `C-c C-h` | highlight phrase / regexp | `C-c k` | Claude Code prefix |
| `C-c ,` | hunk-notes review entry points (`w`/`u`/`i`/`h`/`r`/`m`; more on `o`) | `C-c C-p` | compile |
| `C-c -` / `C-c =` | text scale down / up | `C-c TAB` | set tab width (prefix arg) |
| `C-c <up>` / `C-c <down>` | up-list (pushes) / pop back | | |
| `C-c m b` | bind last macro to a key (session; `C-x C-k b`) | `C-c m d` | global-unset-key |

`C-c f`: files and search:

| Key | Command | Key | Command |
|---|---|---|---|
| `C-c f f` | find-file-at-point | `C-c f i` | insert file name |
| `C-c f g` | lgrep | `C-c f a` | ag |
| `C-c f b` | browse-url-at-point | `C-c f d` | find-name-dired |
| `C-c f j` | jump-to-code | `C-c f z f/d/b` | fzf / fzf in dir / fzf buffer |

`C-c ,` (and diff-hl on `C-x v`) handle the review of agent-generated
changes. See [Reviewing agent-generated changes](#reviewing-agent-generated-changes).

### Global

| Key | Command | Key | Command |
|---|---|---|---|
| `M-o` | other-window | `M-j` | avy-goto-word-1 (char, then label) |
| `M-=` / `M-+` | expand / contract region | `M-S-<up>/<down>` | move line/region |
| `M-B` | bring-sexp | `M-r` | repeat |
| `M-z` | zap-up-to-char | `M-<delete>` | kill-word |
| `M-'` | search symbol at point | `C-j` | join line backward |
| `C-o` | open line above (`C-u C-o`: 4 lines down, `M-3 C-o`: 3, `M-- C-o`: 1 up) | `C-M-<return>` | unmark-sexp |
| `C-<up>/<down>` | scroll 3 lines | `M-s-<left>/<right>` | previous/next buffer |
| `<f2>` / `M-<f2>` | call macro / on region lines | `<f4>` | end/call macro (Emacs default) |
| `<f9>` / `M-<f9>` | recompile / go to *compilation* | `<f8>` / `S-<f8>` | ECA next attention (/ in project) |
| `<f3>` / `S-<f3>` | ECA next / previous chat, all workspaces (like `next-buffer`). It used to record a macro; record one with `C-x (` now | | |
| `C-x w <arrow>` | windmove: select the window in that direction (arrows repeat) | `C-x w S-<arrow>` | windmove: swap buffers with the window in that direction (arrows repeat) |
| `C-x n i` | narrow to indirect buffer | `C-x $` | selective display at column |
| `C-h n` | man | `C-z` (GUI) | indent line, next line |
| `M-.` / `M-,` | xref definition / back | `C-c l` (LSP buffers) | LSP prefix |

### Super (Cmd) keys

`ns-command-modifier` is `super` (in `custom.el`), so Cmd+key is `s-<key>`. Dictation tools paste with a synthetic Cmd+V, which must reach Emacs as `s-v` (yank); with Cmd as Meta it would be `M-v` (scroll). Option is Meta. The bindings are Emacs's own macOS defaults, except where marked.

| Key | Command | Key | Command |
|---|---|---|---|
| `s-z` | undo | `s-Z` | undo-redo (mine) |
| `s-x` | kill-region | `s-c` | copy region (ns-copy-including-secondary) |
| `s-v` | yank | `s-a` | mark-whole-buffer |
| `s-s` | save-buffer | `s-S` | save as (panel) |
| `s-o` | open file (panel) | `s-f` / `s-F` | isearch forward / backward |
| `s-g` / `s-d` | isearch repeat forward / backward | `s-e` | isearch-yank-kill |
| `s-l` | goto-line | `s-j` | exchange-point-and-mark |
| `s-k` / `s-&` | kill-current-buffer | `s-^` | kill-some-buffers |
| `s-n` | make-frame | `s-m` | iconify-frame |
| `s-h` / `s-H` | hide Emacs / hide others | `` s-` `` / `s-~` | other-frame / previous frame |
| `s-'` | next-window-any-frame | `s-,` | customize |
| `s-0`, `s-=`, `s-+`, `s--` | text-scale-adjust | `s-t` | menu-set-font |
| `s-u` | revert-buffer | `s-p` | ns-print-buffer |
| `s-D` | dired | `s-L` | shell-command |
| `s-\|` | shell-command-on-region | `s-?` | info |
| `s-:` | ispell | `s-E` | edit-abbrevs |
| `s-M` | manual-entry | `s-C` | color panel |
| `s-y` | ns-paste-secondary | `C-s-SPC` | character palette |
| `s-q` / `s-w` | unbound (mine): quit Emacs and delete-frame were too easy to hit | `M-s-<left>/<right>` | previous/next buffer (mine) |

## Recovering the layout after Emacs dies

`core.el` saves the buffers and window layout with desktop.el to
`~/.emacs.d/.emacs.desktop` every 30 minutes and at quit; a crash skips
`kill-emacs-hook`, hence the timer. `desktop-save-mode` stays off, so nothing
is restored at startup: run `M-x desktop-read`. The save never prompts
and always overwrites, so restore within 30 minutes of restarting.

## Recovering ECA chats after Emacs dies

`eca-restore.el` (loaded from `agents.el`) writes the open ECA chats, per
workspace, to `~/.emacs.d/eca-open-chats.eld` every 60 s and whenever a
session starts or stops. It writes while Emacs runs because a force quit skips
`kill-emacs-hook`. It writes nothing when no chat is open, and the first write
of a new Emacs moves the earlier file to `eca-open-chats.prev.eld`.

After a restart, `M-x my/eca-restore-open-chats` starts each workspace's
session and reopens its chats one by one, asynchronously.
`M-x desktop-read` runs it too, so restoring the layout brings the
chats back. It never runs at startup: a chat that was mid-tool-call when Emacs died
could jam it again.

Tests:

```sh
emacs -Q --batch -l ~/dotfiles/emacs/test/eca/eca-restore-test.el -f ert-run-tests-batch-and-exit
```

## Reviewing agent-generated changes

Review what a coding agent changed without leaving the editor. `diff-hl`
marks the changed lines with fringe bars in the file itself. `hunk-notes`
lets you annotate the diff, magit's included, with inline comments. One
command hands all comments to the agent as a single Markdown prompt in its
chat (ECA by default).

The code lives in its own package, `bagatelle--eca-diff-hl-hunk-notes`, in
[gmarceau/emacs-bagatelle--eca-diff-hl-hunk-notes](https://github.com/gmarceau/emacs-bagatelle--eca-diff-hl-hunk-notes)
(its README documents every command and option; its tests run there).
It is a tuning on top of Arthur Heymans'
[hunk-notes](https://github.com/ArthurHeymans/emacs-hunk-notes) and
diff-hl, not a fork. `review.el` holds only the install block, the same
text as the Install section of the package's README: the `use-package`
forms for diff-hl, eca, hunk-notes and the package. Everything Customize
can set is in that block, under `:custom` and `:custom-face`, not in
`custom.el`: the colors of the fringe bars and of the comments, and the
hunk-notes options (auto-enable in diff buffers, ECA as the default
agent, submit on send), and flycheck's marks in the right fringe. The package sets the keys, `C-c ,` included,
when it loads. Until the package's `initial-import` branch is merged
into its main, `review.el` installs from that branch.

### Entry points

The keys of diff-hl are active in every file buffer, and they repeat
(`C-x v ] ] ]`):

| Key | Command |
|---|---|
| `C-x v ]` / `C-x v [` | next / previous changed hunk |
| `C-x v *` | popup of the hunk at point (or click a fringe bar) |
| `C-x v n` | revert the hunk at point |
| `C-x v s` (or `S`) | stage the hunk at point (region: choose hunks) |

Start a review with hunk-notes. It uses the same `C-c ,` prefix as its
review buffers. Inside a review buffer or a magit diff, where hunk-notes is
on, its own keys win: `C-c , s` sends and `C-c , r` resolves:

| Key | Command |
|---|---|
| `C-c , r` | review any git revision |
| `C-c , m` | review what point is on in magit: a file or hunk under Unstaged or Staged changes opens that review at the file and line; a commit opens its review; in a magit diff or revision buffer, the review is in that buffer; anywhere else, and inside a review buffer, it shows an error |
| `C-c , o f` | review the changes to one file since HEAD (staged and unstaged together) |
| `C-c , o r` | review a git range (`base..target`, for example the whole branch of an agent) |
| `C-c , o d` | review the diff buffer you are in (any unified diff) |
| `C-c , w` / `u` / `i` / `h` | review all changes since HEAD / unstaged / staged (**i**ndex) / last commit |

All four open at the file and line at point. That is a magit file or hunk,
or the file that you visit.

Point the fringe bars at a revision. After an agent commits, `C-x v r`
(**r**eference) keeps the bars showing its changes. The capital letter sets
it for every repository, and `C-u` resets it. From a log-view or annotate
buffer, the default is the revision at point:

| Key | Command |
|---|---|
| `C-x v r` / `C-u C-x v r` | set / reset the reference revision in this project |
| `C-x v R` / `C-u C-x v R` | set / reset it for every repository (`C-u C-u`: also clear the per-project ones) |

### In a review buffer (`hunk-notes-mode`, magit diffs included)

| Key | Command |
|---|---|
| `C-c , c` | comment on the current line, or the selected line range |
| `C-c , C` | same, with a multi-line editor |
| `C-c , t` | show / hide the comments |
| `C-c , n` / `C-c , p` | next / previous comment |
| `C-c , x` | remove the comment at point |
| `C-c , r` | resolve / reopen the comment |
| `C-c , l` | list the review comments |
| `C-c , g` / `C-c , y` | show / copy the generated review prompt |
| `C-c , s` | send the review prompt to an agent (default: ECA) |
| `C-c , d` / `C-c , ?` | transient menu of all review commands |
| `C-c , q` | leave the review |

- **diff-hl** marks uncommitted changes with fringe bars in every visited
  file (flycheck moved to the right fringe). Highlighting, LSP and the rest
  stay untouched. The bars cover uncommitted changes. After an agent
  commits, point them at any revision with `C-x v r`
  (`diff-hl-set-reference-rev-in-project`).
- **hunk-notes** keeps the comments and saves them locally for each diff.
  Magit and other diff buffers start annotatable automatically. Sending the
  prompt opens the ECA chat if none is open. `C-c , u` / `i` / `h` open the
  unstaged, staged or last-commit diff at the file and line at point.
  Every review keeps its own comments, keyed by its review key under
  `~/.emacs.d/hunk-notes/reviews/`: the working copy (`git-working-copy`),
  unstaged (`git-unstaged`), staged (`git-staged`), a single file
  (`git-file:<file>`), a commit (`git-revision:<full-sha>`) or a range
  (`git-range:<base>..<target>`). So a comment made in one review does not
  show in another.

## Mail

Reading mail with notmuch: HTML mail shown as Markdown, and threads.
Plan: epic `gmail-llm-labeler-0e8` (beads in `~/code/gmail-llm-labeler-notmuch`).

### Loading notmuch (B0)

- notmuch.el comes from the Homebrew `notmuch` formula
  (`/opt/homebrew/share/emacs/site-lisp/notmuch`, option
  `my/mail-notmuch-lisp-directory`), never from MELPA. `mail.el` only puts
  its autoloads in place. notmuch loads on the first `M-x notmuch`, so
  startup costs nothing and starts no process. Without that directory,
  `mail.el` shows a warning at startup and sets nothing up.
- When notmuch first loads, a warning appears if notmuch.el and the
  `notmuch` command have different versions.
- Tests run only on synthetic mail, in a temporary Maildir with its own
  notmuch config (`test/mail/mail-test-harness.el`). The harness refuses a
  database under `/opt/mail`. Run them with:

  ```sh
  emacs -Q --batch -l ~/dotfiles/emacs/test/mail/mail-harness-test.el -f ert-run-tests-batch-and-exit
  ```

### Pandoc wiring (B1)

- **HTML mail shows as Markdown.** It needs pandoc (`brew install pandoc`;
  tested with 3.14). In notmuch-show buffers, `mail.el` sets
  `mm-text-html-renderer` buffer-locally (from `notmuch-show-mode-hook`)
  to `my/mail-render-html-part`. notmuch then hands HTML parts to the mm
  library of Gnus, which calls that function. The global value stays
  unchanged, so Gnus and eww render HTML as before. Set nothing in
  `custom.el`, and do not set `mm-text-html-renderer` globally.
- pandoc reads with `--from=html+raw_html`, so an `<iframe>` (usually a
  tracking frame) stays raw HTML and is dropped. Plain `html` makes pandoc
  fetch the `src` of the iframe to inline it.
- pandoc runs with `--sandbox`, the HTML on stdin, and a small Lua filter
  (`mail-pandoc-minimal.lua`). The filter flattens tables and drops raw
  HTML. Links and images stay normal Markdown, `[text](https://…)` and
  `![alt](https://…)`. The reader never fetches images. A link whose text
  is its own address shows as the bare address (no `<…>`). notmuch makes
  it clickable.
- `custom.el` sets the `notmuch-multipart/alternative-discouraged` option
  of notmuch. A message with both a plain part and an HTML part therefore
  shows only the HTML part (see B5).
- Gmail's `<br>` line breaks do not leave backslashes. The converter drops
  breaks at the edge of a paragraph. A break inside a paragraph becomes two
  trailing spaces.
- Fail loud, no guessing. If pandoc is missing, fails or warns, or if the
  charset of the part is unknown, notmuch shows the error, with the pandoc
  message, in place of the part. A warning can come, for example, from bytes
  that are not valid UTF-8, which means a wrong charset label. There is no
  fallback renderer.
- Tests:

  ```sh
  emacs -Q --batch -l ~/dotfiles/emacs/test/mail/mail-test.el -f ert-run-tests-batch-and-exit
  ```

### pandoc + Lua converter (B3)

- pandoc is the only converter: one plain function,
  `my/mail-html-to-markdown`, with no setting to choose another. (An
  html2text converter and a converter setting were planned and dropped,
  because the pandoc output was good enough.)
- `mail-pandoc-minimal.lua` does four things, and a test in
  `test/mail/mail-test.el` covers each one. It flattens tables (layout
  tables read as prose). It drops line breaks at the edges of a paragraph.
  It labels a link around a lone image with the alt text of the image. It
  writes a link to itself as the bare address.
- Not handled: empty-text links; `javascript:` and `data:` URLs in the
  Markdown (they never open: only `http` and `https` links open, see B6);
  tables worth keeping; and `display:none` elements.

### Always the HTML, no alternative buttons, quote folding (B5)

- **A message with both a plain part and an HTML part shows only the HTML**
  (as Markdown), never the plain text, whatever the plain part looks like.
  This is the `notmuch-multipart/alternative-discouraged` option of
  notmuch, set to `("text/plain")` in `custom.el`. A `multipart/related`
  (HTML plus inline images) also wins over the plain part. Plain-only mail
  shows its text as before.
- **Part buttons only for attachments.** There are no
  `[ multipart/alternative ]`, `[ text/plain ]` or `[ text/html ]` buttons.
  In notmuch-show buffers, `mail.el` sets
  `notmuch-show-insert-header-p-function` buffer-locally to
  `my/mail-part-button-p`. That function gives a button only to parts with a
  file name or whose type is neither `text/*` nor `multipart/*` (PDFs,
  images, `.txt` attachments...). The alternative that is not chosen has no
  button, so notmuch does not insert it at all. That variable is a
  `defvar`, not a Customize option, so it is not in `custom.el`. Reply
  buffers keep the own rule of notmuch.
- **Quoted text folds.** After it inserts the Markdown, `mail.el` runs
  `notmuch-wash-excerpt-citations` of notmuch over it. It does not run the
  whole text/plain hook, which would wrap the Markdown again. pandoc writes
  the quoted reply of Gmail (`<blockquote class="gmail_quote">`) as `>`
  lines, so it folds like a plain-text citation. The first and last 3 lines
  show, and the middle is behind a `[ N more citation lines ]` button. Any
  other Markdown blockquote in the mail folds the same way, and a short
  signature after a `--` line folds too.
- `custom.el` sets `notmuch-multipart/alternative-discouraged` to
  `("text/plain")` (see "Settings in custom.el" below).

- Tests: the B5 section of `test/mail/mail-test.el`, with fixtures in
  `test/mail/eml/`.

### Markdown fontification and safe links (B6)

- **HTML mail looks as it does in `markdown-view-mode`.** Headings,
  bold, italics, code, lists (bullets) and quotes are styled, and the
  markup (`**`, `[`, `](URL)`, `# `) is hidden. The thread buffer is not
  put in a Markdown mode. It does turn on `olivetti-mode`, which centers
  the text in a narrow column, as in a composer. `my/mail-fontify-markdown`
  fontifies each part in
  a temporary `markdown-view-mode` buffer and copies it back with the text
  properties of markdown-mode (faces, hidden markup, link keymap,
  help-echo). The thread hides the `markdown-markup` invisibility spec, as
  markdown-view-mode does. (`markdown-mode` comes from ELPA and loads with
  the first HTML part. You must install it.)
- notmuch puts a URL button on every URL in the thread, including the
  hidden URL of a Markdown link, and its underline showed around the link
  text. `my/mail-unbutton-hidden-urls` (advice after
  `notmuch-show-buttonise-links`) removes the buttons on hidden text.
- **Links.** The text of a link is clickable as in markdown-view-mode (link
  keymap and help-echo of markdown-mode). `RET`, mouse-1 or mouse-2 open the
  URL in the browser, and `RET` on a link does not toggle the message. They
  go through `my/mail-follow-link`, not through the command of
  markdown-mode. Only `http`, `https` and `mailto` links open. A `mailto`
  link opens a new message in the notmuch composer (see "Sending mail").
  Anything else (`javascript:`, `cid:`, a relative link) is an error.
  markdown-mode
  would open a relative link or a mailto address as a local file, and
  `markdown-follow-link-functions` (`gm/markdown-open-externally`) could
  hand it to macOS `open`. A link in mail is untrusted. A bare URL keeps the
  own button of notmuch (goto-address: `RET` and mouse-2 open it).
- **The reader never shows or fetches images.** `![alt](URL)` shows as its
  alt text, a link to the image. An image without alt text shows nothing. A
  linked image (`<a><img></a>`) shows as a link to the URL of the link. Its
  label is the alt text of the image, else its title, else `image`. The Lua
  filter does this, so pandoc writes a plain `[label](URL)`.
- Quote folding (B5) runs on the styled text and works as before. Replies
  keep the indentation of notmuch. pandoc writes paragraphs on one line
  (`--wrap=none`), so long lines need `visual-line-mode`.
- Nothing for `custom.el`. Tests: the B6 section of
  `test/mail/mail-test.el` (fixture `eml/markdown-styled-reply.eml`).

### Saved searches and thread reading (B7)

- **`C-c m m`** opens the notmuch hello screen (`notmuch`). The own keys
  of notmuch stay stock, except `SPC` in a thread (below). `C-x m` composes
  with notmuch (see "Sending mail").
- The hello screen mirrors the Gmail sidebar. Saved searches, in Gmail's
  order:

  | Entry | Query | `j` key |
  |---|---|---|
  | Inbox | Gmail's Primary tab: `tag:inbox` without `social`, `updates`, `forums`, `promotions` | `i` |
  | Inbox (all tabs) | `tag:inbox` | |
  | Starred | `tag:flagged` | `s` |
  | Important | `tag:important` | |
  | Sent | `tag:sent` | |
  | Drafts | `tag:draft` | |
  | All Mail | `*` (spam and trash left out, as in Gmail) | `a` |
  | Social / Updates / Forums / Promotions | `tag:inbox and tag:<tab>` | `c` / `u` / – / – |
  | Spam | `tag:spam` | |
  | Trash | `tag:trash` (lieer's `local_trash_tag`) | |

  Then a **Labels** section: CHAOC, cold-outreach, main, marketing,
  newsletter, paton-family, transaction (`tag:<label>`). Then the stock
  sections: Search, recent searches, and All tags, which lists every tag.
- **Counts are unread messages**, as Gmail's bold numbers are. Drafts is the
  exception and counts all its messages. Every entry stays on the screen,
  even at 0 (`notmuch-show-empty-saved-searches` t). notmuch lays the
  buttons out in columns, read top to bottom, then left to right.
- **Order**: newest first in every list (`notmuch-search-oldest-first`
  nil), as in Gmail. Inside a thread, messages stay oldest first.
- **By sender**: after Forums, three more entries repeat Primary, Updates and
  Forums as **Primary / Updates / Forums (by sender)**. notmuch can only sort
  by date, so `mail.el` sorts the threads itself: groups in alphabetical
  order of the sender's display name (a thread's first matching author),
  newest first within a group. Use them to act on all the mail of one
  newsletter: find its group, then `*` (tag every thread in the buffer) or
  `k d` on a region. The buffer stays empty until the search ends, then
  appears complete; `g` and `G` keep point on the same thread. An entry is
  "by sender" when its saved-search name ends in ` (by sender)`; its query
  is wrapped in parentheses, so it does not share a buffer with the plain
  entry. Names only, not addresses or domains: two senders with one name
  merge into a group.
  **`S` in any search buffer** turns the grouping on or off for that buffer
  and runs the search again; point stays on its thread. The choice survives
  `g` and `G`, and lasts as long as the buffer does (reopening a buried
  search keeps it).
- **Keys**: from any notmuch screen, `j` then the key opens the entry
  (`j i` for the Inbox). The key alone does nothing. `t` searches by tag,
  with completion over all tags (stock notmuch). Use it for labels.
- **Not in notmuch**: Gmail's Purchases and Snoozed are not labels in the
  Gmail API, so lieer has no tag for them. gmi-test is left out because it
  has no messages. The Gmail label **new** is left out too: notmuch uses
  `new` for mail that just arrived (`notmuch/config`), and lieer is told to
  ignore that tag. **Drafts** shows only drafts written in Gmail. Drafts
  saved in Emacs stay in `/opt/mail/drafts` (see "Sending mail").
- **Colors**, calm as Gmail's dark theme (faces in `custom.el`'s
  `custom-set-faces`). Nothing is bold. An unread thread has a background
  a shade lighter than the window (`notmuch-search-unread-face`); read
  threads keep the normal background. The current line is a faint blue
  (`hl-line`). Dates, `[n/m]` counts and tags are soft grey. Starred
  threads keep normal colors and show notmuch's star icon. In a thread,
  each message header is a soft bar (`notmuch-message-summary-face`).
- **Hidden tags** (`notmuch-tag-formats`), as Gmail hides them: inbox,
  unread, sent, draft, attachment, signed, encrypted, important, the tab
  tags (personal, social, updates, forums, promotions), new, replied,
  passed and YELLOW_STAR. Labels, spam and trash still show. To see every
  tag of a message, `+` or `-` then `TAB` completes over them.
- The settings are in `custom.el` (see "Settings in custom.el" below):
  `notmuch-tag-formats`, `notmuch-saved-searches`, `notmuch-hello-sections` (the Labels section),
  `notmuch-search-oldest-first`, `notmuch-show-empty-saved-searches`.

- Threads read with the defaults of notmuch.el. No notmuch option is
  changed. In a thread (`notmuch-show`), messages that match the search are
  open, and the others are collapsed to one header line:

  | Key | Command |
  |---|---|
  | `n` / `p` | next / previous open message (skips collapsed ones) |
  | `N` / `P` | next / previous message, open or collapsed |
  | `M-n` / `M-p` | next / previous thread of the search |
  | `SPC` / `DEL` | scroll down through the messages / back. `SPC` never archives: `mail.el` binds it to `notmuch-show-advance` instead of `notmuch-show-advance-and-archive` of notmuch, which archives the thread at its end |
  | `a` / `A` / `x` / `X` | archive (remove `inbox`, which lieer pushes to Gmail): message / thread / message then exit / thread then exit |
  | `RET` | open or collapse the message at point |
  | `r` / `R` | reply to sender / to all |
  | `+` / `-` | add / remove a tag on the message |
  | `Z` | the thread as a tree (`notmuch-tree`) |
  | `q` | back to the search |

  In a search, `RET` opens the thread, `M-RET` opens it as a tree, and `n` /
  `p` move between threads.
- **Unread**: stock notmuch. A message loses `unread` when point lands on
  it while it is open (after a command such as `n`, `N` or `SPC`).
  Collapsed messages that you pass over stay unread. lieer pushes the change
  to Gmail at the next `gmi push`. To mark a message unread again, press
  `+ unread RET` on it. notmuch then leaves it alone while the thread stays
  open.
- Tests (synthetic deep and branching threads: point after `n`, `p`,
  `N`, `P`, `M-n`, `M-p`; collapsed messages stay unread; hello entries
  and unread counts; newest first; tree order; the test copy of the
  settings matches `custom.el`):

  ```sh
  emacs -Q --batch -l ~/dotfiles/emacs/test/mail/mail-threads-test.el -f ert-run-tests-batch-and-exit
  ```
- **Your check** (after restarting Emacs, or `M-x load-file` on `custom.el`):
  1. `C-c m m`: the entries above appear in Gmail's order, then Labels.
     Compare a few unread counts with Gmail's bold numbers (they match
     after `gmi pull`).
  2. Open Inbox: no Social/Updates/Forums/Promotions mail, newest thread
     on top.
  3. `j a` opens All Mail, `j s` Starred, `j c` Social.
  4. `t`, type `CHA`, `TAB`: completes to CHAOC and opens it.

### Fixture extractor (B8)

When an HTML message renders badly, turn it into a test fixture that has no
content in it (`mail-scrub.el`):

- `M-x my/mail-scrub-message` in a notmuch-show buffer, on the bad
  message (or `M-x my/mail-scrub-file` on a saved `.html` file), writes a
  copy where every text node, URL and attribute value is filler of the
  same shape. Letters become `x`/`X`, digits become `9`, and spaces and
  punctuation stay. URLs keep their scheme. The command offers
  `test/mail/html/` (`my/mail-scrub-directory`) and opens the file. **Read
  it before you commit it.**
- What is kept: the tags in `my/mail-scrub-kept-tags` (other tags are
  removed and their contents kept; `script`, `style`, `meta`, forms… go
  with their contents, see `my/mail-scrub-dropped-tags`); the attributes
  `colspan`, `rowspan`, `role` and `width` with their values
  (`my/mail-scrub-kept-attributes`); `href`/`src` and `alt`/`title` as
  filler. All other attributes (`class`, `style`, `id`…) and comments
  are removed.
- `M-x my/mail-scrub-render-file` shows an HTML file the way the reader
  renders HTML mail. Use it to check that the scrubbed copy still shows the
  defect. It uses the same converter as a message
  (`my/mail-html-to-markdown`).
- Known limits: libxml repairs broken markup while it parses, so a defect
  that malformed HTML causes may not survive. Defects that come from CSS
  (`style`, `class`, `<style>`) do not survive either.
- Tests: `emacs -Q --batch -l ~/dotfiles/emacs/test/mail/mail-scrub-test.el -f ert-run-tests-batch-and-exit`
- `mail.el` autoloads the three commands from `mail-scrub.el`, which
  loads the first time you run one. No Customize values are needed.

### Sending mail

How it works:

1. Every way to write mail opens the notmuch composer: `r` and `R` in a
   thread, `m` on the hello screen, `C-x m`, a click on an address in a
   thread, and a `mailto:` link in an HTML mail.
2. Two send keys, as Gmail's two send buttons. Both close the buffer.
   - `C-c C-c` (the default): **send and archive**. After the send works,
     the whole thread you reply to leaves the inbox (`-inbox` on every
     message of the thread), as Gmail's "Send & archive" does. A new
     message (not a reply) is only sent.
   - `C-c C-S-c`: **send** only; the thread stays in the inbox. GUI Emacs
     only (a terminal cannot type `C-S-c`).
   - Both add `replied` to the message you answer (stock notmuch,
     `notmuch-message-replied-tags`).
   - Either one first checks the attachments (if the text mentions an
     attachment and there is none, notmuch asks), then asks "Send
     message?".
3. message.el pipes the message to `gmi send --quiet -t -C
   /opt/mail/gmarceau.gmail` (lieer), which sends it through the Gmail API.
4. Gmail keeps the Sent copy. Emacs writes no local copy (no `Fcc`), and the
   copy arrives in notmuch with the next `gmi pull`.
5. If gmi fails or prints anything, the send stops with gmi's error and the
   message stays open. There is no fallback (the local `sendmail` never
   reaches Gmail). gmi can print a warning on a send that worked, so look
   in Gmail's Sent before you send again. A failed send archives nothing.
6. The tag changes (`-inbox`, `+replied`) go to notmuch only. lieer
   pushes them to Gmail at the next `gmi push` or `gmi sync`. The send
   itself is immediate.

**Settings.** Customize options in `custom.el`: `mail-user-agent`
(`notmuch-user-agent`), `message-confirm-send` (`t`),
`message-send-mail-function` (`message-send-mail-with-sendmail`),
`message-sendmail-extra-arguments`, `notmuch-fcc-dirs` (`nil`),
`notmuch-mua-send-hook` (`notmuch-mua-attachment-check`) and
`sendmail-program` (`"gmi"`, found on `exec-path`). `--quiet` matters: any
output from gmi makes Emacs report a failure, and you might send twice.

- **Drafts stay local.** `C-x C-s` (or `C-c C-p` to postpone) saves a draft in
  `/opt/mail/drafts`, outside the lieer repository. lieer never uploads
  messages to Gmail, and its draft and sent labels only sync from Gmail
  down. So a draft saved in Emacs is not in Gmail or on the phone.
- **One line per paragraph.** `my/mail-compose-setup` (in `mail.el`, on
  `message-mode-hook`) turns auto-fill off and `visual-line-mode` and
  `olivetti-mode` on, so a paragraph wraps on screen in a centered column but
  goes out as one line, and Gmail wraps it when it shows it. No
  `format=flowed`. The hook also runs in other message-mode
  buffers (for example Gnus), which then do not hard-wrap either.
- **Quoting is stock notmuch** (`message-cite-original`). A plain message is
  quoted line by line. For an HTML-only message, notmuch renders the HTML
  with shr (the Markdown renderer of the thread view does not apply), and the
  quote is readable text: headings and paragraphs, no markup, no script. A
  link keeps its text but loses its URL, an image shows as its alt text, and
  shr fills each paragraph to the window width, so long paragraphs are
  quoted hard-wrapped.
- **mailto.** `RET` or a click on a `mailto:` link calls `browse-url`, which
  opens `browse-url-mail` with `mail-user-agent`. The link fills To, Subject,
  the body and any other header (Cc, Bcc...). Nothing is sent until you send.
  `?attach=PATH` becomes a plain `Attach:` header and attaches nothing.
  Known risk, kept on purpose (Gmail flags hostile links first): an MML tag
  in `?body=`, such as `<#part filename="/some/file"
  disposition=attachment><#/part>`, attaches that local file when you send.
  It shows in the compose buffer before you send. No off-the-shelf filter
  exists, so look at the buffer. `?fcc=FOLDER` adds an `Fcc:` header:
  notmuch then files a copy with `notmuch insert --folder=FOLDER` in the
  notmuch database (and asks what to do if that fails). It never runs a
  command: notmuch replaces the Fcc of message.el, whose `Fcc: |command`
  pipes the message to a shell.
- **Send and archive** is `my/mail-send-and-archive` in `mail.el`. It
  archives from `message-sent-hook`, which runs only after a successful
  send. It finds the thread from the `In-Reply-To` header (notmuch query
  `thread:{id:...}`).
- Tests: `emacs -Q --batch -l ~/dotfiles/emacs/test/mail/mail-send-test.el -f ert-run-tests-batch-and-exit`.
  They use a stub `sendmail-program` and a temporary Maildir and never send.

**Your check** (with real mail, by hand):

1. Restart Emacs, or `M-x load-file` `mail.el` and then `custom.el`
   (`C-x m` must give the notmuch composer).
2. On the hello screen (`C-c m m`), press `m` and write to yourself, with
   one long paragraph.
3. `C-c C-c`: the "Send message?" prompt appears. Answer `y`.
4. Run `gmi pull` in `/opt/mail/gmarceau.gmail`: the message shows under the
   `sent` tag in notmuch.
5. In Gmail, the long paragraph wraps to the window.
6. Reply (`r`) to a real HTML-only message and look at the quote.
7. Reply (`r`) to yourself in a thread that is in the inbox, and send
   with `C-c C-c`: the thread leaves the inbox in notmuch, and the
   message you answered has `replied`. After `gmi push`, the thread is
   archived in Gmail too.
8. Reply to another inbox thread and send with `C-c C-S-c`: the thread
   stays in the inbox.

### Settings in custom.el

The mail reader sets these Customize options in `custom.el`. Without them,
a restart brings back the values of notmuch: its stock saved searches, no
Labels section, oldest first, and the plain part of a message that has
both a plain part and an HTML part.

- `notmuch-multipart/alternative-discouraged` `("text/plain")`
- `notmuch-saved-searches`, `notmuch-hello-sections`,
  `notmuch-search-oldest-first` (nil), `notmuch-show-empty-saved-searches`
  (t). See "Saved searches and thread reading (B7)" for what they hold.
  `test/mail/mail-threads-test.el` has a copy and checks that it matches
  `custom.el`.

Known limits: the reader never shows or fetches images. Layout tables
flatten to their cells. notmuch groups threads by `References` and
`In-Reply-To` only, so its thread counts differ from those of Gmail.
Opening a thread removes `unread`, and lieer pushes that to Gmail at the
next push.
