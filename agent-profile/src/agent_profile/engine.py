"""Seam around agent-skills-cli, so tests never hit npm or the network.

NEVER add `--dry-run`: in agent-skills-cli v1.2.0 it installs for real.
"""

from collections.abc import Callable, Mapping, Sequence
from typing import Protocol

from plumbum import FG, LocalPath, local
from plumbum.commands.processes import ProcessExecutionError

from agent_profile.errors import EngineError

AGENT_TARGETS: Mapping[str, tuple[str, str]] = {
    # agent-skills-cli `-a` name -> project skill dir it installs into (v1.2.0, live-tested).
    "amp": (".agents", "skills"),  # read by ECA, Codex and OpenCode
    "claude": (".claude", "skills"),  # Claude Code reads only this one
}
"""Not `codex` (.codex/skills, which Codex does not read) nor `opencode`
(.opencode/skill, a duplicate of .agents/skills for OpenCode)."""

SKILL_ROOTS: tuple[tuple[str, str], ...] = tuple(AGENT_TARGETS.values())

Runner = Callable[[Sequence[str], LocalPath, Mapping[str, str]], None]


class SkillsEngine(Protocol):
    def install(self, repo: str, skill: str, cwd: LocalPath) -> str:
        """Install `skill` from GitHub `repo` into the project at `cwd`; return its dir name."""
        ...


def plumbum_runner(argv: Sequence[str], cwd: LocalPath, env: Mapping[str, str]) -> None:
    """Run in the foreground so the user sees agent-skills-cli's output."""
    cmd = local[argv[0]][tuple(argv[1:])].with_cwd(cwd).with_env(**env)
    try:
        cmd & FG
    except ProcessExecutionError as e:
        raise EngineError(f"{' '.join(argv)} failed with exit code {e.retcode}") from e


class NpxSkillsEngine:
    def __init__(self, runner: Runner = plumbum_runner) -> None:
        self.runner = runner

    def command(self, repo: str, skill: str) -> list[str]:
        """v1.2.0 resolves `owner/repo` through the marketplace first (a live test
        got an unrelated skill) and reads `owner/repo@skill` as a repo name, so
        pass a full URL plus `-s <skill>`. Project scope (no -g): one copy of the
        skill per agent in AGENT_TARGETS."""
        return [
            "npx", "-y", "agent-skills-cli", "add", f"https://github.com/{repo}",
            "-s", skill, "-a", *AGENT_TARGETS, "-y",
        ]

    def install(self, repo: str, skill: str, cwd: LocalPath) -> str:
        self.runner(self.command(repo, skill), cwd, {"DISABLE_TELEMETRY": "1"})
        missing = ["/".join(parts) for parts in SKILL_ROOTS if not cwd.join(*parts, skill).exists()]
        if missing:
            # v1.2.0 exits 0 even when the clone fails or the skill does not exist.
            raise EngineError(
                f"{repo}@{skill} did not install {skill} into {', '.join(missing)} "
                "(see output above)"
            )
        return skill
