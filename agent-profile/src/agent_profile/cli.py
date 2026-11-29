import sys
from collections.abc import Sequence

from plumbum import LocalPath, cli, local

from agent_profile.apply import apply_profile, revert_profile
from agent_profile.engine import NpxSkillsEngine, SkillsEngine
from agent_profile.errors import CLIError
from agent_profile.profile import default_home, load_profile
from agent_profile.state import ProfileState, load_state


class AgentProfile(cli.Application):
    """Switch the active set of agent skills and rules in a project.

    `agent-profile <set>` activates a set; see the sub-commands below.
    """

    PROGNAME = "agent-profile"
    VERSION = "0.1.0"

    engine: SkillsEngine = NpxSkillsEngine()
    """Class attribute so tests can swap in a fake."""

    _project: LocalPath | None = None

    @cli.switch(["-C", "--project"], cli.ExistingDirectory)
    def set_project(self, path: LocalPath) -> None:
        """Project directory to operate on (default: current directory)"""
        self._project = local.path(path)

    @property
    def project(self) -> LocalPath:
        return self._project if self._project is not None else local.cwd.getpath()

    _home: LocalPath | None = None

    @cli.switch(["--home"], cli.ExistingDirectory, envname="AGENT_PROFILE_HOME")
    def set_home(self, path: LocalPath) -> None:
        """Directory holding profiles/ and rules/ (default: this repo's agent-profile dir)"""
        self._home = local.path(path)

    @property
    def home(self) -> LocalPath:
        return self._home if self._home is not None else default_home()

    def main(self, *args: str) -> int | None:
        if self.nested_command:
            return None
        if not args:
            self.help()
            return 1
        if len(args) > 1:
            raise CLIError(f"expected one profile name, got {len(args)}: {' '.join(args)}")
        state = apply_profile(self.project, self.home, args[0], self.engine)
        print(f"activated profile {state.profile} in {self.project}")
        _print_state(state)
        return 0


def _print_state(state: ProfileState) -> None:
    for label, items in (("skills", state.skills), ("rules", state.rules)):
        print(f"{label}:" + "".join(f"\n  {i}" for i in items) if items else f"{label}: none")


def _root(sub: cli.Application) -> AgentProfile:
    parent = sub.parent
    assert isinstance(parent, AgentProfile), "subcommands run under AgentProfile"
    return parent


@AgentProfile.subcommand("status")
class Status(cli.Application):
    """Show the active profile and what it installed"""

    def main(self) -> int:
        state = load_state(_root(self).project)
        if state is None:
            print("no profile active")
            return 0
        print(f"active profile: {state.profile}")
        _print_state(state)
        return 0


@AgentProfile.subcommand("off")
class Off(cli.Application):
    """Remove exactly what the active profile installed"""

    force = cli.Flag(["-f", "--force"], help="Remove installed files even if edited since activation")

    def main(self) -> int:
        project = _root(self).project
        state = load_state(project)
        if state is None:
            print("no profile active")
            return 0
        revert_profile(project, state, force=self.force)
        print(f"removed profile {state.profile} from {project}")
        return 0


@AgentProfile.subcommand("validate")
class Validate(cli.Application):
    """Check a profile definition without installing anything"""

    def main(self, name: str) -> int:
        profile = load_profile(_root(self).home, name)
        print(f"profile {profile.name}: {len(profile.entries)} source(s)")
        for entry in profile.entries:
            print(f"  line {entry.line:<3} {entry.kind:<11} {entry.source}")
        return 0


def run(argv: Sequence[str] | None = None) -> int:
    """Entry point: CLIError -> message on stderr, exit code 2."""
    try:
        _, retcode = AgentProfile.run(list(argv) if argv is not None else sys.argv, exit=False)
    except CLIError as e:
        print(f"agent-profile: {e}", file=sys.stderr)
        return 2
    return int(retcode or 0)
