# agent-profile

Per-project switcher for sets of agent skills and ECA rules, built on
[agent-skills-cli](https://www.npmjs.com/package/agent-skills-cli).

```sh
agent-profile status            # which set is active in this project
agent-profile <set>             # install a set's skills and rules into the project
agent-profile off               # remove exactly what the set installed
agent-profile off --force       # ...even files you edited since activating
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

## Onboarding

Friends need only `git`, a current `node` + `npx`, and `uv`:

```sh
git clone https://github.com/gmarceau/dotfiles.git
cd dotfiles/agent-profile
uv run agent-profile -C ~/code/my-project conservative
```

- `uv run` has no install step; `uv tool install --editable .` gives a
  persistent `agent-profile` on your PATH instead.
- The first activation downloads agent-skills-cli through `npx -y`; later
  calls reuse the npm cache.
- agent-skills-cli sends one anonymous count per command to agentskills.in;
  agent-profile already sets `DISABLE_TELEMETRY=1` on every engine call.
- Swap sets inside a project: `agent-profile off`, then activate the other
  set. Skills of yours to share live in a GitHub repo of skill dirs
  (`<skill>/SKILL.md`), registered line-by-line in `profiles/*.profile` —
  a friend's repo is just another line, and every install still passes
  agent-skills-cli's security scan.

Development: `task check` (pytest + mypy --strict); `task live` for a real
npx + GitHub smoke.

Tracked in beads under `dotfiles-cvq`.
