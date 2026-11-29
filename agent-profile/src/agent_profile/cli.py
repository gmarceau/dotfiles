import sys
from collections.abc import Sequence

from plumbum import LocalPath, cli, local

from agent_profile.errors import CLIError
from agent_profile.state import load_state


class AgentProfile(cli.Application):
    """Switch the active set of agent skills and rules in a project.

    `agent-profile <set>` activates a set; see the sub-commands below.
    """

    PROGNAME = "agent-profile"
    VERSION = "0.1.0"

    _project: LocalPath | None = None

    @cli.switch(["-C", "--project"], cli.ExistingDirectory)
    def set_project(self, path: LocalPath) -> None:
        """Project directory to operate on (default: current directory)"""
        self._project = local.path(path)

    @property
    def project(self) -> LocalPath:
        return self._project if self._project is not None else local.cwd.getpath()

    def main(self, *args: str) -> int | None:
        if self.nested_command:
            return None
        if not args:
            self.help()
            return 1
        if len(args) > 1:
            raise CLIError(f"expected one profile name, got {len(args)}: {' '.join(args)}")
        raise CLIError(f"applying profile {args[0]!r} is not implemented yet")


def _project_of(sub: cli.Application) -> LocalPath:
    parent = sub.parent
    assert isinstance(parent, AgentProfile), "subcommands run under AgentProfile"
    return parent.project


@AgentProfile.subcommand("status")
class Status(cli.Application):
    """Show the active profile and what it installed"""

    def main(self) -> int:
        state = load_state(_project_of(self))
        if state is None:
            print("no profile active")
            return 0
        print(f"active profile: {state.profile}")
        print("skills:" + "".join(f"\n  {s}" for s in state.skills) if state.skills else "skills: none")
        print("rules:" + "".join(f"\n  {r}" for r in state.rules) if state.rules else "rules: none")
        return 0


@AgentProfile.subcommand("off")
class Off(cli.Application):
    """Remove exactly what the active profile installed"""

    def main(self) -> int:
        raise CLIError("off is not implemented yet")


@AgentProfile.subcommand("validate")
class Validate(cli.Application):
    """Check a profile definition without installing anything"""

    def main(self, profile: str) -> int:
        raise CLIError(f"validate {profile!r} is not implemented yet")


def run(argv: Sequence[str] | None = None) -> int:
    """Entry point: CLIError -> message on stderr, exit code 2."""
    try:
        _, retcode = AgentProfile.run(list(argv) if argv is not None else sys.argv, exit=False)
    except CLIError as e:
        print(f"agent-profile: {e}", file=sys.stderr)
        return 2
    return int(retcode or 0)
