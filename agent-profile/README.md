# agent-profile

`agent-profile` switches a project between named sets of agent skills and ECA
rules. Activating a set installs its skills and rules into the project, and
deactivating it removes exactly what was installed, nothing more. Skill
installation is handled by
[agent-skills-cli](https://www.npmjs.com/package/agent-skills-cli).

## Quick start

You need `git`, a recent `node` with `npx`, and `uv`.

```sh
git clone https://github.com/gmarceau/dotfiles.git
cd dotfiles/agent-profile
uv run agent-profile -C ~/code/my-project conservative
```

`uv run` needs no install step. To get a persistent `agent-profile` command on
your `PATH`, run `uv tool install --editable .` instead.

The first activation downloads agent-skills-cli with `npx -y`. Later runs reuse
the npm cache.

## Usage

```sh
agent-profile status            # show the set active in this project
agent-profile <set>             # install a set's skills and rules
agent-profile off               # remove everything the set installed
agent-profile off --force       # remove it even if you have edited those files
agent-profile validate <set>    # parse and check a profile definition
agent-profile -C <dir> status   # run against another project directory
```

A project can have only one active set. To switch sets, run
`agent-profile off` and then activate the new set.

## How it works

A set is made of two parts, both named after the set:

| Component | Source                   | Installed to                |
| --------- | ------------------------ | --------------------------- |
| Skills    | `profiles/<set>.profile` | `<project>/.agents/skills/` |
| Rules     | `rules/<set>/*.md`       | `<project>/.eca/rules/`     |

ECA and OpenCode both read skills from `.agents/skills/`.

Profiles and rules are read from the directory given by `--home` or
`$AGENT_PROFILE_HOME`. The default is this directory.

On activation, `agent-profile` writes `<project>/.agent-profile.json`. This
file records every file and directory the tool created, so `off` deletes those
paths and leaves everything else alone. If a source fails partway through, the
state file still lists whatever was installed, so `off` can clean it up.

### Profiles

A profile lists one skill source per line. Blank lines are ignored, and so are
`#` comments, whether they start the line or follow whitespace. The accepted
source forms are:

```text
owner/repo                  # every skill in a GitHub repo
owner/repo@skill            # a single skill from a GitHub repo
@owner/skill                # a marketplace skill
npm:@scope/pkg@1.2.3        # an npm package
https://gitlab.com/org/repo # any https:// or git@ URL
```

Git refs (`#branch`, `/tree/branch`) are rejected, because agent-skills-cli
does not support them.

### Rules

Each Markdown file in `rules/<set>/` is copied into `<project>/.eca/rules/`
when the set is activated. A file is skipped if a file with the same name
already exists in the project. A set with no rules directory installs no
rules.

## Publishing your own skills

To share skills, put them in a GitHub repository using the collection layout
that [`anthropics/skills`](https://github.com/anthropics/skills) uses:

```text
skills/<skill>/SKILL.md
```

Then add the repository to a profile as one more line. A friend's repository
works the same way. Every install still goes through agent-skills-cli's
security scan.

agent-skills-cli clones the repository and treats every directory that
contains a `SKILL.md`, up to three levels below the root, as a skill. Note
that:

- `@skill` (and the CLI's `-s` flag) matches the **directory name**, not the
  `name` field in the frontmatter.
- The flat layout `<skill>/SKILL.md` also works, but the collection layout is
  recommended.
- A `SKILL.md` nested more than three levels deep is silently ignored, and the
  CLI still exits successfully.

## agent-skills-cli quirks

`agent-profile` works around the following behaviours, observed in
agent-skills-cli v1.2.0:

- **GitHub shorthand is ambiguous.** The CLI looks up a bare `owner/repo` in
  the marketplace first, where it can match an unrelated skill. It also reads
  `owner/repo@skill` as a repository name. `agent-profile` therefore passes
  the full URL `https://github.com/owner/repo` to the CLI, adding
  `-s skill` when the profile names a single skill.
- **Failed installs report success.** The CLI exits with status 0 even when an
  install fails, so `agent-profile` treats a source as failed if it does not
  create a new skill directory.
- **`--dry-run` is not a dry run.** It installs the skills anyway. Never
  use it.
- **Telemetry.** The CLI sends an anonymous usage count to agentskills.in for
  each command. `agent-profile` sets `DISABLE_TELEMETRY=1` on every call to
  turn this off.

## Development

```sh
task check   # offline tests: pytest and mypy --strict
task live    # smoke test against real npx and GitHub
```

Work on this tool is tracked in beads under `dotfiles-cvq`.
