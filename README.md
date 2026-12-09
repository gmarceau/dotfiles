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

Every option lives in `custom.el`, which Customize owns (variables,
theme, font, safe local variables). Change them with `M-x customize-variable`
(or `setopt` in a machine-specific `init.el`), not with `setopt` or
`use-package :custom` in the shared topic files.

## ECA setup

ECA's config lives in `eca/config.json`. The Inco API key stays in
`~/.config/eca/inco.key`, outside the repo, and the config refers to it with
`${file:...}`. Link it:

```sh
ln -s ~/dotfiles/eca/config.json ~/.config/eca/config.json
```

## Mail setup (notmuch + lieer)

Gmail stays the source of truth; lieer (`gmi`) syncs it two ways with a
local Maildir indexed by notmuch.

```sh
brew install notmuch
# lieer needs brew's notmuch2 binding (brew Python 3.15); pipx's pip is
# too old for 3.15, so use a uv venv that sees brew's site-packages:
uv venv --system-site-packages --python /opt/homebrew/bin/python3.15 ~/.local/share/lieer-venv
uv pip install --python ~/.local/share/lieer-venv/bin/python --no-deps lieer
uv pip install --python ~/.local/share/lieer-venv/bin/python google_auth_oauthlib google-api-python-client tqdm
ln -s ~/.local/share/lieer-venv/bin/gmi ~/.local/bin/gmi

mkdir -p ~/.config/notmuch/default ~/.mail
ln -s ~/dotfiles/notmuch/config ~/.config/notmuch/default/config
notmuch new
notmuch config set --database new.tags new
```

The OAuth client is a Desktop ("installed") client from the Gmail labeler's
GCP project, kept outside any repo at `~/.config/lieer/client_secret.json`
(mode 600). lieer keeps its own token in the repo's
`.credentials.gmailieer.json`. Never commit either file.

The lieer repo is `~/.mail/gmarceau.gmail` (Maildir in `mail/`, so notmuch
queries use `path:gmarceau.gmail/mail/**`):

```sh
mkdir -p ~/.mail/gmarceau.gmail && cd ~/.mail/gmarceau.gmail
gmi init --no-auth gmarceau@gmail.com
gmi set --ignore-tags-local new      # before the first push
gmi auth -c ~/.config/lieer/client_secret.json
gmi pull                             # the initial pull is long
```

lieer's default ignore lists are kept: a local `updates` / `social` / ...
tag is pushed as the Gmail category, but categories are not pulled back as
tags.
