# dotfiles
Assorted Linux Configuration Files

## Emacs setup

The config lives in `emacs/` (details in `emacs/README.md`). After cloning,
fetch the submodules (`git submodule update --init`), then link it from the
home directory:

```sh
ln -s dotfiles/.emacs ~/.emacs                                  # .emacs -> emacs/core.el
ln -s ../dotfiles/emacs/early-init.el ~/.emacs.d/early-init.el
```

Packages are declared with `use-package` and install themselves on the
first start (network needed). Machine-specific config goes in
`~/dotfiles/<name>/init.el`, which `core.el` loads last.

The settings of the bagatelle packages and their companions (options and
faces) are set in their `use-package` block with `:custom` and
`:custom-face`, the same lines as the package's README Install block
(personal values aside). Every other option stays in `custom.el`, which
Customize owns (variables, theme, font, safe local variables); edit those
with `M-x customize-variable` (or `setopt` in a machine-specific
`init.el`). `bin/check-bagatelle-readmes` compares each Install block with
its copy in the dotfiles.

## ECA setup

ECA's config lives in `eca/config.json`. The Inco API key stays in
`~/.config/eca/inco.key`, outside the repo, and the config refers to it with
`${file:...}`. Link it:

```sh
ln -s ~/dotfiles/eca/config.json ~/.config/eca/config.json
```

## Mail setup (notmuch + lieer)

Gmail stays the source of truth; lieer (`gmi`) syncs it two ways with a
local Maildir indexed by notmuch. The full runbook, with the reasons and the
pitfalls, is in `notmuch/SETUP.md`.

```sh
brew install notmuch pandoc   # pandoc: HTML mail as Markdown in Emacs (emacs/README.md, "Mail")
# lieer needs brew's notmuch2 binding (brew Python 3.15); pipx's pip is
# too old for 3.15, so use a uv venv that sees brew's site-packages:
uv venv --system-site-packages --python /opt/homebrew/bin/python3.15 ~/.local/share/lieer-venv
uv pip install --python ~/.local/share/lieer-venv/bin/python --no-deps lieer
uv pip install --python ~/.local/share/lieer-venv/bin/python google_auth_oauthlib google-api-python-client tqdm
ln -s ~/.local/share/lieer-venv/bin/gmi ~/.local/bin/gmi

sudo mkdir -p /opt/mail && sudo chown $USER /opt/mail && chmod 700 /opt/mail
mkdir -p ~/.config/notmuch/default
ln -s ~/dotfiles/notmuch/config ~/.config/notmuch/default/config
notmuch new
notmuch config set --database new.tags new
```

The OAuth client is a Desktop ("installed") client from the Gmail labeler's
GCP project, kept outside any repo at `~/.config/lieer/client_secret.json`
(mode 600). lieer keeps its own token in the repo's
`.credentials.gmailieer.json`. Never commit either file.

The mail lives in `/opt/mail`, outside `$HOME`: lieer keeps every message as
one file in one flat `mail/cur/`, which is slow for tools that walk `~` once
it grows large. Spotlight may index `/opt/homebrew` on an Apple Silicon Mac;
check that it skips the mail (`mdfind -onlyin /opt/mail -count
'kMDItemFSName == "*"'` should print 0; if not, add `/opt/mail` in System
Settings > Spotlight > Search Privacy), and Time Machine needs
`tmutil addexclusion /opt/mail`. The scheduled tag backup (`notmuch dump`;
SETUP.md, "Tag backups") writes outside `/opt/mail` too.

The lieer repo is `/opt/mail/gmarceau.gmail` (Maildir in `mail/`, so notmuch
queries use `path:gmarceau.gmail/mail/**`):

```sh
mkdir -p /opt/mail/gmarceau.gmail && cd /opt/mail/gmarceau.gmail
gmi init --no-auth gmarceau@gmail.com
gmi set --ignore-tags-local new      # before the first push
gmi set --ignore-tags-remote ""      # before the first pull: tabs become tags
gmi auth -c ~/.config/lieer/client_secret.json
gmi pull                             # the initial pull is long
```

With `--ignore-tags-remote ""` Gmail's inbox tabs are pulled as the tags
`personal` / `social` / `promotions` / `updates` / `forums`, and changing one
and pushing moves the message to another tab.
