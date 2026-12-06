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
