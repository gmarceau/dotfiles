from collections.abc import Iterator
from pathlib import Path

import pytest
from plumbum import LocalPath, local

from agent_profile.cli import AgentProfile
from agent_profile.engine import SKILL_ROOTS
from agent_profile.errors import EngineError


@pytest.fixture
def tmp(tmp_path: Path) -> LocalPath:
    return local.path(str(tmp_path))


class FakeEngine:
    """SkillsEngine double: each install creates the skill's dir in every agent root."""

    def __init__(self, fail_on: str | None = None) -> None:
        self.fail_on = fail_on
        self.calls: list[tuple[str, LocalPath]] = []

    def install(self, repo: str, skill: str, cwd: LocalPath) -> str:
        source = f"{repo}@{skill}"
        self.calls.append((source, cwd))
        if source == self.fail_on:
            # a failing install can leave a partial copy in one root
            (cwd / ".agents" / "skills" / skill).mkdir()
            raise EngineError(f"npx exited 1 for {source}")
        # like agent-skills-cli: one copy per agent target
        for parts in SKILL_ROOTS:
            (cwd.join(*parts) / skill).mkdir()
            (cwd.join(*parts) / skill / "SKILL.md").write(f"# {skill}\n")
        return skill


@pytest.fixture(autouse=True)
def fake_cli_engine(monkeypatch: pytest.MonkeyPatch) -> Iterator[FakeEngine]:
    """No test reaches npm through the CLI unless it opts back in."""
    engine = FakeEngine()
    monkeypatch.setattr(AgentProfile, "engine", engine)
    yield engine
