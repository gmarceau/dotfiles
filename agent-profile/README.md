# agent-profile

Per-project switcher for sets of agent skills and ECA rules, built on
[agent-skills-cli](https://www.npmjs.com/package/agent-skills-cli).

```sh
agent-profile status            # which set is active in this project
agent-profile <set>             # install a set's skills and rules into the project
agent-profile off               # remove exactly what the set installed (not implemented yet)
agent-profile validate <set>    # parse and check a profile definition
agent-profile -C <dir> status   # operate on another project
```

## Profiles

`profiles/<set>.profile` lists one skill source per line; blank lines and `#`
comments (at line start or after whitespace) are ignored. Accepted forms:

```text
owner/repo                  # every skill in a GitHub repo
owner/repo@skill            # one skill from it
@owner/skill                # marketplace
npm:@scope/pkg@1.2.3        # npm package
https://gitlab.com/org/repo # any https or git@ URL
```

Notes from live-testing agent-skills-cli v1.2.0:

- GitHub shorthand is passed as `https://github.com/owner/repo -s skill`:
  the bare shorthand is looked up in the marketplace first (and can install an
  unrelated skill), and `owner/repo@skill` is read as a repo name.
- Git refs (`#branch`, `/tree/branch`) do not work, so they are rejected.
- The CLI exits 0 even when an install fails; a source that creates no new
  skill dir is treated as a failure. Never use `--dry-run`: it installs.
- Skills install into `<project>/.agents/skills/`, read by ECA and OpenCode.
  If a source fails partway, the state file still lists what landed.

Tests: `task check` (offline) and `task live` (real npx + GitHub).

## Rules

`rules/<set>/*.md` are ECA rules, copied into `<project>/.eca/rules/` when the
set is activated (a set without a rules dir just has no rules). If a file of
the same name already exists there, nothing is copied. Only one set can be
active per project; run `agent-profile off` before switching.

Profiles and rules are read from `--home` (or `$AGENT_PROFILE_HOME`), which
defaults to this directory.

State lives in `<project>/.agent-profile.json`, which records every file and
directory agent-profile created, so `off` touches nothing else.

Development: `task check` (pytest + mypy --strict).

Tracked in beads under `dotfiles-cvq`.
