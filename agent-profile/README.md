# agent-profile

Per-project switcher for sets of agent skills and ECA rules, built on
[agent-skills-cli](https://www.npmjs.com/package/agent-skills-cli).

```sh
agent-profile status            # which set is active in this project
agent-profile <set>             # activate a set (not implemented yet)
agent-profile off               # remove exactly what the set installed (not implemented yet)
agent-profile validate <set>    # parse and check a profile definition
agent-profile -C <dir> status   # operate on another project
```

## Profiles

`profiles/<set>.profile` lists one `skills add` source per line; blank lines
and `#` comments are ignored (`#` inside a source is a git ref). Accepted forms:

```text
owner/repo                  # every skill in a GitHub repo
owner/repo@skill            # one skill from it
owner/repo#ref              # a branch or tag
@owner/skill                # marketplace
npm:@scope/pkg@1.2.3        # npm package
https://gitlab.com/org/repo # any https or git@ URL
```

Profiles and rules are read from `--home` (or `$AGENT_PROFILE_HOME`), which
defaults to this directory.

State lives in `<project>/.agent-profile.json`, which records every file and
directory agent-profile created, so `off` touches nothing else.

Development: `task check` (pytest + mypy --strict).

Tracked in beads under `dotfiles-cvq`.
