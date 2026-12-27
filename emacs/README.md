# Emacs config

Emacs 31. `~/.emacs` → `.emacs` → `emacs/core.el`; `~/.emacs.d/early-init.el`
→ `emacs/early-init.el` (setup in the top-level `README.md`).

| File | What's in it |
|---|---|
| `early-init.el` | Runs before packages and the first frame: no toolbar, Menlo 18, package archives, silent native-comp |
| `core.el` | Package machinery and defaults. Loads the files below |
| `editing.el` | Editing and navigation commands, editing and UI settings, global keys, the `C-c` personal map |
| `review.el` | Review of agent-generated changes: installs diff-hl, eca, hunk-notes and [bagatelle--eca-diff-hl-hunk-notes](https://github.com/gmarceau/emacs-bagatelle--eca-diff-hl-hunk-notes), with the colors and options in the `use-package` forms |
| `dev-tools.el` | Compilation, apheleia formatting, flycheck, coverage, magit; loads the [bagatelle--eca-herdr-beads](https://github.com/gmarceau/emacs-bagatelle--eca-herdr-beads) package (bead ids and `bd` buffers, replace-with-pseudocode through an ECA chat, expand-region and its tweaks for ECA chats; the package binds `C-c f b`, `C-c f B`, `M-=` and `M-+`) |
| `languages.el` | File types and per-language settings |
| `treesit-lsp.el` | Tree-sitter grammars and mode remapping, lsp-mode |
| `agents.el` | ECA |
| `custom.el` | Owned by Customize (`custom-file`, loaded first): every user option, theme, default face and safe local variable, except the settings of the bagatelle packages and their companions. Those are set with `:custom` and `:custom-face` in their `use-package` block, the same lines as the package's README Install block (personal values aside). Edit the rest with `M-x customize-variable` |

## What changed (Nov 2026 modernization, epic dotfiles-117)

### Keys

| Before | Now |
|---|---|
| `M-]` find tag at point, `M-[` pop tag | **Unbound.** Use `M-.` (`xref-find-definitions`; it does not ask for the symbol at point; it uses LSP in TS buffers, the Lisp backend in Elisp, and TAGS elsewhere) and `M-,` (`xref-go-back`) |
| `C-c >` only in old `js-mode` | Also works in `.js`, `.ts` and `.tsx` buffers. It inserts ` //-> 0 ` at the end of the line |
| `C-c C-p` in Python ran `run-python` | Runs `compile`, as in every other mode. Start a REPL with `M-x run-python`. `C-c C-z` switches to it |
| `C-z` (GUI) macro: TAB then down | Same, now a command: `C-u 5 C-z` indents 5 lines |
| `C-c l` `font-lock-fontify-buffer` | **Unbound.** Font-lock keeps up on its own now. In LSP buffers `C-c l` is the LSP prefix |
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
  (`pixel-scroll-precision-mode`, turned on by bagatelle--osx-cmd-windmove). `C-<up>` and `C-<down>` still scroll 3
  lines.
- **Compilation colours** apply only to new output, so long builds stay fast.
- **The command key** is Meta, as before. A dead line that said Control is
  removed.
- **The layout is saved every 30 minutes and on quit**, with desktop.el, by
  the bagatelle--desktop-read-eca package. Restore it with `M-x desktop-read`; see
  "Recovering the layout and ECA chats after Emacs dies". (This replaced perspective, which is uninstalled.)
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
| `M-x multi-term` | Removed. Use the built-in `M-x ansi-term` or `M-x eshell` |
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
| `C-c h` / `C-c C-h` | highlight phrase / regexp | | |
| `C-c ,` | hunk-notes review entry points (`w`/`u`/`i`/`h`/`r`/`m`; more on `o`) | `C-c C-p` | compile |
| `C-c -` / `C-c =` | text scale down / up | `C-c TAB` | set tab width (prefix arg) |
| `C-c <up>` / `C-c <down>` | up-list (pushes) / pop back | | |
| `C-c m b` | bind last macro to a key (session; `C-x C-k b`) | `C-c m d` | global-unset-key |

`C-c f`: files and search:

| Key | Command | Key | Command |
|---|---|---|---|
| `C-c f f` | find-file-at-point | `C-c f i` | insert file name |
| `C-c f g` | lgrep | `C-c f a` | ag |
| `C-c f b` | bd show the bead id at point | `C-c f d` | find-name-dired |
| `C-c f B` | bd show a bead, with completion | `C-c f j` | jump-to-code |
| `C-c f z f/d/b` | fzf / fzf in dir / fzf buffer | | |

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
| `C-<up>/<down>` | scroll 3 lines | `M-s-<left>/<right>` | previous/next buffer (bagatelle--osx-cmd-windmove) |
| `<f2>` / `M-<f2>` | call macro / on region lines | `<f4>` | end/call macro (Emacs default) |
| `<f9>` / `M-<f9>` | recompile / go to *compilation* | `<f8>` / `S-<f8>` | ECA next attention (/ in project) |
| `<f3>` / `S-<f3>` | ECA next / previous chat, all workspaces (like `next-buffer`). It used to record a macro; record one with `C-x (` now | | |
| `C-x w <arrow>` | windmove: swap buffers with the window in that direction (arrows repeat; bagatelle--osx-cmd-windmove) | `C-x w S-<arrow>` | windmove: select the window in that direction (arrows repeat; bagatelle--osx-cmd-windmove) |
| `C-x n i` | narrow to indirect buffer | `C-x $` | selective display at column |
| `C-h n` | man | `C-z` (GUI) | indent line, next line |
| `M-.` / `M-,` | xref definition / back | `C-c l` (LSP buffers) | LSP prefix |

### Super (Cmd) keys

`ns-command-modifier` is `super` (in the `bagatelle--osx-cmd-windmove` block of `editing.el`), so Cmd+key is `s-<key>`. Dictation tools paste with a synthetic Cmd+V, which must reach Emacs as `s-v` (yank); with Cmd as Meta it would be `M-v` (scroll). Option is Meta.

The Super keys (`s-Z`, `s-q`/`s-w` unbound, `M-s-<left>/<right>`), the `C-x w <arrow>` windmove repeat map, the `C-c -`/`C-c =` text-scale repeat, `C-x <down>` (bury-buffer), the unbound `C-<wheel-up>/<wheel-down>` and the trackpad scrolling settings now come from [emacs-bagatelle--osx-cmd-windmove](https://github.com/gmarceau/emacs-bagatelle--osx-cmd-windmove) (`bagatelle--osx-cmd-windmove`, loaded in `editing.el`). Its README has the full table of Cmd keys.

## Recovering the layout and ECA chats after Emacs dies

`agents.el` installs
[emacs-bagatelle--desktop-read-eca](https://github.com/gmarceau/emacs-bagatelle--desktop-read-eca)
(package `bagatelle--desktop-read-eca`). It saves while Emacs runs, because a
crash skips `kill-emacs-hook`:

- the buffers and window layout, with desktop.el, to
  `~/.emacs.d/.emacs.desktop`, every 30 minutes and at quit;
- the open ECA chats, per workspace, to `~/.emacs.d/eca-open-chats.eld`,
  every 60 s and whenever a session starts or stops. The first write of a
  new Emacs moves the earlier file to `eca-open-chats.prev.eld`.

`desktop-save-mode` stays off, so nothing is restored at startup. After a
restart, run `M-x desktop-read`: it restores the layout, then starts each
workspace's ECA session and reopens its chats in the background.
`M-x gm/bagatelle-eca-restore-open-chats` reopens only the chats. The
desktop save never prompts and always overwrites, so restore within 30
minutes of restarting.

Settings, commands and tests are in the package's README.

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
when it loads.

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

Reading Gmail with notmuch. The code is in its own repo,
[emacs-bagatelle--notmuch-lieer-pandoc-openrouter](https://github.com/gmarceau/emacs-bagatelle--notmuch-lieer-pandoc-openrouter)
(package `bagatelle--notmuch-lieer-pandoc-openrouter`, prefix
`gm/bagatelle-notmuch-`). Its README explains what it does: HTML mail as
Markdown through pandoc, threads grouped by sender with `S`, send and
archive (`C-c C-c`), `SPC` that never archives, and the fixture scrubber.
Its tests live there too. `core.el` installs it with use-package `:vc`.
Setting up Gmail + notmuch + lieer: top-level README, "Mail setup", and
`notmuch/SETUP.md`.

The package gives my setup by default, so little stays here. From the
package (see its README, "Defaults it gives to notmuch and message.el"):

- **`C-c m m`** opens the notmuch hello screen.
- **`C-c m k`** runs `gmi sync`, then says how many mails it brought to
  Primary, Updates and Forums.
- **Sending** through lieer (`gmi send --quiet -t -C <lieer directory>`),
  with a "Send message?" prompt and the attachment check. Gmail keeps the
  Sent copy. Drafts saved in Emacs stay in `/opt/mail/drafts`, never in
  Gmail.
- **Always the HTML part** of a message with both.
- **The hello screen mirrors the Gmail sidebar.** Saved searches, in this
  order:

  | Entry | Query | `j` key |
  |---|---|---|
  | Primary | Gmail's Primary tab: `tag:inbox` without `social`, `updates`, `forums`, `promotions` | `i` |
  | Inbox (all tabs) | `tag:inbox` | |
  | Starred | `tag:flagged` | `s` |
  | Sent | `tag:sent` | |
  | Drafts | `tag:draft` | |
  | All Mail | `*` (spam and trash left out, as in Gmail) | `a` |
  | Updates / Forums | `tag:inbox and tag:<tab>` | `u` / – |
  | Primary / Updates / Forums (by sender) | the same queries, wrapped in parentheses | |

  Counts are unread messages, except Inbox (all tabs) and Drafts (all).
  Searches list the newest thread first, and every entry stays even at 0.
- **By sender**: the three "(by sender)" entries list their threads grouped
  by sender. Use them to act on all the mail of one newsletter: find its
  group, then `*` (tag every thread in the buffer) or `k d` on a region.
- **Colors**, calm as Gmail's dark theme. Nothing is bold. An unread
  thread has a background a shade lighter than the window; read threads
  keep the normal background. Dates, `[n/m]` counts and tags are soft
  grey. Starred threads keep normal colors and show notmuch's star icon.
  In a thread, each message header is a soft bar.
- **Hidden tags**, as Gmail hides them: inbox, unread, sent, draft,
  attachment, signed, encrypted, important, the tab tags (personal,
  social, updates, forums, promotions), new, replied, passed and
  YELLOW_STAR. Labels, spam and trash still show. To see every tag of a
  message, `+` or `-` then `TAB` completes over them.

The package's `use-package` block in `core.el` (the README's Install
block, with my directory) sets:

- **My lieer directory**: `gm/bagatelle-notmuch-lieer-directory` is
  `/opt/mail/gmarceau.gmail`. Setting it is what turns sending on.
- **The current line** is a faint blue (the `hl-line` face).

What stays in `custom.el` is what is mine alone:

- **A Labels section** on the hello screen, after the saved searches
  (`notmuch-hello-sections`): CHAOC, cold-outreach, main, marketing,
  newsletter, paton-family, transaction (`tag:<label>`), with unread
  counts. Then the stock sections: Search, recent searches, and All tags.
- `olivetti-body-width` (140) sets the width of the centered column, for
  mail (where the package sets the same width) and for the ECA chat.
- **Not in notmuch**: Gmail's Purchases and Snoozed are not labels in the
  Gmail API, so lieer has no tag for them. gmi-test is left out because it
  has no messages. The Gmail label **new** is left out too: notmuch uses
  `new` for mail that just arrived (`notmuch/config`), and lieer is told to
  ignore that tag. **Drafts** shows only drafts written in Gmail. Drafts
  saved in Emacs stay in `/opt/mail/drafts`.
