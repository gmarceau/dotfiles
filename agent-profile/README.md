# agent-profile

Per-project switcher for sets of agent skills and ECA rules, built on
[agent-skills-cli](https://www.npmjs.com/package/agent-skills-cli).

```sh
agent-profile status            # which set is active in this project
agent-profile <set>             # activate a set (not implemented yet)
agent-profile off               # remove exactly what the set installed (not implemented yet)
agent-profile validate <set>    # check a profile definition (not implemented yet)
agent-profile -C <dir> status   # operate on another project
```

State lives in `<project>/.agent-profile.json`, which records every file and
directory agent-profile created, so `off` touches nothing else.

Development: `task check` (pytest + mypy --strict).

Tracked in beads under `dotfiles-cvq`.
