# agent-profile — sets for the tool

The **tool** lives in a separate public repo:
[gmarceau/agent-profile](https://github.com/gmarceau/agent-profile) — its code,
tests, README and install instructions. This machine runs it as an editable
install from the local clone, so code edits there take effect immediately:

```sh
git clone https://github.com/gmarceau/agent-profile.git   # ~/code/agent-profile
uv tool install --force --editable ~/code/agent-profile
```

Other machines install straight from GitHub:

```sh
uv tool install git+https://github.com/gmarceau/agent-profile.git
```

(Upgrades from a hub install: `uv tool upgrade agent-profile`; from the
editable one, just `git -C ~/code/agent-profile pull`.)

## This directory is the tool's home

`$XDG_CONFIG_HOME/agent-profile` — default `~/.config/agent-profile` — is a
**symlink to this directory**, so there is no copy step: edits to the sets here
are the tool's live configuration, versioned by this monorepo.

| Live here (versioned)  | Seen by the tool as                       |
| ---------------------- | ----------------------------------------- |
| `profiles/*.profile`   | `~/.config/agent-profile/profiles/`        |
| `rules/<set>/*.md`     | `~/.config/agent-profile/rules/`           |

Set names activate with `agent-profile -g <set>` (home scope). `state.json`
(the tool's home-scope activation state) is written into this directory too,
and is git-ignored.

(Extracted from this monorepo on 2026-12-01; see the public repo for history.)
