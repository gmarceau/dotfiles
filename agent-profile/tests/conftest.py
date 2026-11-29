from collections.abc import Iterator, Mapping, Sequence
from pathlib import Path

import pytest
from plumbum import LocalPath, local

from agent_profile.cli import AgentProfile
from agent_profile.errors import EngineError


@pytest.fixture
def tmp(tmp_path: Path) -> LocalPath:
    return local.path(str(tmp_path))


class FakeEngine:
    """SkillsEngine double: each source "installs" the skill dirs mapped to it."""

    def __init__(
        self, installs: Mapping[str, Sequence[str]] | None = None, fail_on: str | None = None
    ) -> None:
        self.installs = installs or {}
        self.fail_on = fail_on
        self.calls: list[tuple[str, LocalPath]] = []

    def install(self, source: str, cwd: LocalPath) -> tuple[str, ...]:
        self.calls.append((source, cwd))
        if source == self.fail_on:
            # a failing install may leave debris; it must not be recorded
            (cwd / ".agents" / "skills" / "half-installed").mkdir()
            raise EngineError(f"npx exited 1 for {source}")
        names = tuple(self.installs.get(source, ()))
        for name in names:
            (cwd / ".agents" / "skills" / name).mkdir()
            (cwd / ".agents" / "skills" / name / "SKILL.md").write(f"# {name}\n")
        return names


@pytest.fixture(autouse=True)
def fake_cli_engine(monkeypatch: pytest.MonkeyPatch) -> Iterator[FakeEngine]:
    """No test reaches npm through the CLI unless it opts back in."""
    engine = FakeEngine()
    monkeypatch.setattr(AgentProfile, "engine", engine)
    yield engine
