from collections.abc import Mapping, Sequence

import pytest
from plumbum import LocalPath

from agent_profile.engine import NpxSkillsEngine, SkillsEngine
from agent_profile.errors import EngineError


class FakeRunner:
    """Records invocations; optionally simulates the CLI creating skill dirs."""

    def __init__(self, creates: Sequence[str] = (), fail: bool = False) -> None:
        self.calls: list[tuple[list[str], LocalPath, dict[str, str]]] = []
        self.creates = creates
        self.fail = fail

    def __call__(
        self, argv: Sequence[str], cwd: LocalPath, env: Mapping[str, str]
    ) -> None:
        self.calls.append((list(argv), cwd, dict(env)))
        if self.fail:
            raise EngineError("boom")
        for name in self.creates:
            (cwd / ".agents" / "skills" / name).mkdir()


def test_real_engine_command_line(tmp: LocalPath) -> None:
    runner = FakeRunner()
    NpxSkillsEngine(runner=runner).install("vercel-labs/agent-skills", tmp)
    assert runner.calls == [
        (
            [
                "npx",
                "-y",
                "agent-skills-cli",
                "add",
                "vercel-labs/agent-skills",
                "-a",
                "amp",
                "-y",
            ],
            tmp,
            {"DISABLE_TELEMETRY": "1"},
        )
    ]


def test_never_passes_dry_run(tmp: LocalPath) -> None:
    # --dry-run is broken in agent-skills-cli v1.2.0: it installs for real.
    runner = FakeRunner()
    NpxSkillsEngine(runner=runner).install("owner/repo@skill", tmp)
    assert "--dry-run" not in runner.calls[0][0]


def test_returns_only_newly_created_skill_dirs(tmp: LocalPath) -> None:
    (tmp / ".agents" / "skills" / "preexisting").mkdir()
    runner = FakeRunner(creates=["zeta", "alpha"])
    created = NpxSkillsEngine(runner=runner).install("owner/repo", tmp)
    assert created == ("alpha", "zeta")


def test_runner_failure_propagates_as_engine_error(tmp: LocalPath) -> None:
    with pytest.raises(EngineError):
        NpxSkillsEngine(runner=FakeRunner(fail=True)).install("owner/repo", tmp)


def test_real_engine_satisfies_protocol() -> None:
    engine: SkillsEngine = NpxSkillsEngine(runner=FakeRunner())
    assert engine is not None
