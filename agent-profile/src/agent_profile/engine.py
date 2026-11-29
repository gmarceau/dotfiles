"""Seam around agent-skills-cli, so tests never hit npm or the network.

NEVER add `--dry-run`: in agent-skills-cli v1.2.0 it installs for real.
"""

from collections.abc import Callable, Mapping, Sequence
from typing import Protocol

from plumbum import FG, LocalPath, local
from plumbum.commands.processes import ProcessExecutionError

from agent_profile.errors import EngineError

SKILLS_DIR = (".agents", "skills")

Runner = Callable[[Sequence[str], LocalPath, Mapping[str, str]], None]


class SkillsEngine(Protocol):
    def install(self, source: str, cwd: LocalPath) -> tuple[str, ...]:
        """Install `source` into the project at `cwd`; return new skill dir names."""
        ...


def plumbum_runner(argv: Sequence[str], cwd: LocalPath, env: Mapping[str, str]) -> None:
    """Run in the foreground so the user sees agent-skills-cli's output."""
    cmd = local[argv[0]][tuple(argv[1:])].with_cwd(cwd).with_env(**env)
    try:
        cmd & FG
    except ProcessExecutionError as e:
        raise EngineError(f"{' '.join(argv)} failed with exit code {e.retcode}") from e


def _skill_dirs(project: LocalPath) -> set[str]:
    root = project.join(*SKILLS_DIR)
    return {p.name for p in root.list() if p.is_dir()} if root.exists() else set()


class NpxSkillsEngine:
    def __init__(self, runner: Runner = plumbum_runner) -> None:
        self.runner = runner

    def command(self, source: str) -> list[str]:
        # `-a amp` = project scope, flat into .agents/skills/ (read by ECA and OpenCode).
        return ["npx", "-y", "agent-skills-cli", "add", source, "-a", "amp", "-y"]

    def install(self, source: str, cwd: LocalPath) -> tuple[str, ...]:
        before = _skill_dirs(cwd)
        self.runner(self.command(source), cwd, {"DISABLE_TELEMETRY": "1"})
        return tuple(sorted(_skill_dirs(cwd) - before))
