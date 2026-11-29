# agent-profile

`agent-profile` switches a project between named sets of agent skills and ECA
rules. Skills are installed for ECA, Claude Code, Codex and OpenCode. One set
is the main everyday default, another a more
ambitious experiment. Activating a set installs its skills and rules into the
project. Deactivating it removes exactly what was installed and leaves
everything else alone.

### Relationship to agent-skills-cli

[agent-skills-cli](https://www.npmjs.com/package/agent-skills-cli) is a
package manager for agent skills. It fetches a single skill source (a GitHub
repository, a marketplace skill or an npm package) and installs it.
`agent-profile` uses only its GitHub form, one named skill at a time.
`agent-profile` is a thin layer on top that adds what the CLI lacks:

- **Named sets.** A profile groups several skills under one name, so a
  single command installs all of them.
- **Rules.** The CLI only handles skills. `agent-profile` also installs ECA
  rule files alongside them.
- **Clean removal.** `agent-profile` records every file it creates and removes
  exactly those files, so you can try a set and then cleanly back it out.
- **Workarounds.** It avoids several agent-skills-cli bugs (see
  [agent-skills-cli quirks](#agent-skills-cli-quirks)).

Every skill install is still done by agent-skills-cli, through `npx`, with its
security scan. `agent-profile` never fetches skills itself, and it never
writes a skill into an agent's directory itself. Which agents get each skill,
and where it goes, is decided entirely by the CLI's own agent targets (see
[Supported agents](#supported-agents)).

### Project scope only

`agent-profile` manages **project-level** skills and rules only, inside a
single project directory. Your global setup is never read, changed or
removed. That includes the skills in `~/.agents/skills/` and
`~/.claude/skills/`, and your global ECA rules and configuration. Any set you activate is added on top of your global
setup.

This is deliberate. A set is meant for experimenting: open a project, activate
a set, deactivate it when you're done, and your other projects stay
unaffected. Global set switching is out of scope for now. One reason is that
agent-skills-cli's global mode installs to `~/.config/agents/skills/`, which
ECA does not read.

Rules are installed for ECA only, because agent-skills-cli has no way to
deliver rules to an agent. Claude Code, Codex and OpenCode still pick up the
project's conventions from `CLAUDE.md` or `AGENTS.md` as usual.

## Quick start

Prerequisites: `git`, `uv`, and a recent `node` that includes `npx`.

```sh
git clone https://github.com/gmarceau/dotfiles.git
cd dotfiles/agent-profile
uv run agent-profile -C ~/code/my-project main
```

`uv run` works without an install step. To put a persistent `agent-profile`
command on your `PATH`, run `uv tool install --editable .`.

The first activation downloads agent-skills-cli with `npx -y`. Later runs use
the npm cache.

## Usage

```sh
agent-profile <set>             # activate a set: install its skills and rules
agent-profile status            # show the active set and what it installed
agent-profile off               # remove everything the active set installed
agent-profile -C <dir> <cmd>    # run against another project directory
```

A project can have only one active set at a time. Activating a set while
another one is active switches: `agent-profile` runs `off` for the active set
first, then activates the new one. Activating the set that is already active
does nothing.

Errors are printed to stderr and exit with status 2.

## How it works

Each set has two parts, both named after the set:

| Part   | Source                   | Installed to                                            |
| ------ | ------------------------ | ------------------------------------------------------- |
| Skills | `profiles/<set>.profile` | `<project>/.agents/skills/` and `<project>/.claude/skills/` |
| Rules  | `rules/<set>/*.md`       | `<project>/.eca/rules/`                                 |

`agent-profile` reads `profiles/` and `rules/` from its home directory. That is
this directory unless you set `--home` or `$AGENT_PROFILE_HOME`.

### Supported agents

Every skill is installed with `agent-skills-cli add … -a amp claude`, which
writes one copy of the skill per agent target:

| CLI target | Installs to       | Read by               |
| ---------- | ----------------- | --------------------- |
| `amp`      | `.agents/skills/` | ECA, Codex, OpenCode  |
| `claude`   | `.claude/skills/` | Claude Code           |

The CLI also has `codex` and `opencode` targets, but `agent-profile` doesn't
use them:

- `codex` installs to `.codex/skills/`, which Codex does not read. Codex
  reads `.agents/skills/`.
- `opencode` installs to `.opencode/skill/`. OpenCode already reads
  `.agents/skills/`, so it would see every skill twice.

### Activation

Cheap checks run before anything in the project changes. Activation stops if:

- the profile is missing or malformed (the active set, if any, stays active),
- one of the set's skills already exists in `.agents/skills/` or
  `.claude/skills/`, or
- one of the set's rule files already exists in `.eca/rules/`.

Every conflicting skill and rule is listed in a single error. This is how
`agent-profile` never overwrites a file it did not create: agent-skills-cli
itself would silently merge a skill into an existing directory of the same
name.

If another set is active, it is switched off next (see
[Deactivation](#deactivation)); the conflict checks then run against the
cleaned project.

It then installs each skill in order and copies the rule files. Last, it
writes `<project>/.agent-profile.json`, a state file holding the set's name
and a flat list of every path it installed, relative to the project: each
agent's copy of each skill directory, and each rule file.

Activation stops at the first failure and exits with status 2; nothing is
rolled back. The state file is still written, and lists everything installed
before the failure, plus any partial copy the failing install left behind
(the conflict check proved those paths did not exist before). Run
`agent-profile off` to clean up, then try again.

### Deactivation

`off` deletes each path listed in the state file that still exists. Then it
removes `.agents/skills/`, `.claude/skills/`, `.eca/rules/` and their parents
`.agents/`, `.claude/` and `.eca/`, deepest first, but only if each one is now
empty. Files you added inside those directories are never deleted. The state
file is deleted last, so if `off` fails or is interrupted, fix the cause and
run it again: it picks up where it left off.

Installed skills and rules are copies, not meant to be edited in place: `off`
deletes them whatever they contain. Keep your changes elsewhere (for example
in your own skill repository).

The state file has a format version. If it was written by an older
`agent-profile`, every command refuses to touch it: remove the files it lists
by hand, then delete `.agent-profile.json`.

### Profiles

A profile lists one skill per line, and must list at least one. Blank lines
are ignored. A `#` starts a comment when it begins a line or follows
whitespace. Each line names a single skill from a GitHub repository:

```text
owner/repo@skill            # the skill directory <skill> in github.com/owner/repo
```

No other form is accepted. A whole repository (`owner/repo`), marketplace
skills (`@owner/skill`), npm packages and URLs are rejected, because
`agent-profile` must know each skill's name before installing to check it
against what is already in the project. The same skill name may appear only
once per profile.

Git refs such as `owner/repo@skill#branch` are rejected too, because
agent-skills-cli does not support them. Without this check, a ref would
quietly install the default branch.

Activation parses the whole profile before touching the project, so a bad
line fails fast with its line number.

### Rules

When a set is activated, each Markdown file in `rules/<set>/` is copied into
`<project>/.eca/rules/`. Rules are optional: if a set has no rules directory,
no rules are installed.

## Publishing your own skills

To share your skills, put them in a GitHub repository that uses the same
collection layout as [`anthropics/skills`](https://github.com/anthropics/skills):

```text
skills/<skill>/SKILL.md
```

Then add `owner/repo@skill` lines for its skills to a profile. Repositories from other
people work the same way. Every install still goes through agent-skills-cli's
security scan.

agent-skills-cli clones the repository and treats each directory that holds a
`SKILL.md` as a skill, if it is no more than three levels below the root. Keep
in mind:

- `@skill` (like the CLI's `-s` flag) matches the **directory name**, not the
  `name` field in the frontmatter.
- The flat layout, `<skill>/SKILL.md`, also works. The collection layout is
  the recommended one.
- A `SKILL.md` more than three levels deep is silently ignored, and the CLI
  still reports success.

## agent-skills-cli quirks

`agent-profile` works around these behaviours, observed in agent-skills-cli
v1.2.0:

- **GitHub shorthand is ambiguous.** The CLI first looks up a bare
  `owner/repo` in the marketplace, where it can match an unrelated skill. It
  also reads `owner/repo@skill` as a repository name. To avoid both problems,
  `agent-profile` passes the full URL `https://github.com/owner/repo`, plus
  `-s skill`.
- **Failed installs report success.** The CLI exits with status 0 even when
  an install fails. `agent-profile` therefore treats an install as failed
  unless the skill's directory exists in every agent's skill directory
  afterwards.
- **Existing skills are silently merged.** Installing a skill whose name is
  already in the project merges into that directory, replacing your
  `SKILL.md`. `agent-profile` refuses to activate instead (see
  [Activation](#activation)).
- **Some agent targets install to the wrong directory.** `-a codex` and
  `-a opencode` write to directories that those agents don't read, or that
  duplicate `.agents/skills/` (see [Supported agents](#supported-agents)).
  `agent-profile` uses only the `amp` and `claude` targets.
- **`--dry-run` is not a dry run.** It installs the skills anyway, so
  `agent-profile` never uses it. You shouldn't either.
- **Telemetry is on by default.** For every command, the CLI sends an
  anonymous usage count to agentskills.in. `agent-profile` sets
  `DISABLE_TELEMETRY=1` on every call to turn this off.

## Development

Requires Python 3.12 or later and [go-task](https://taskfile.dev).

```sh
task check   # offline checks: pytest, then mypy --strict
task live    # smoke test against the real npx and GitHub (needs network)
```

Work on this tool is tracked in beads under `dotfiles-cvq` (v0) and
`dotfiles-gv1` (multi-agent skills).
