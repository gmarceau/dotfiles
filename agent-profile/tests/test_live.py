"""Real network + npx smoke test. Deselected by default; run with `task live`."""

import pytest
from plumbum import LocalPath

from agent_profile.engine import NpxSkillsEngine
from agent_profile.errors import EngineError

pytestmark = pytest.mark.live


def test_real_install_of_one_small_skill(tmp: LocalPath) -> None:
    created = NpxSkillsEngine().install("anthropics/skills@skill-creator", tmp)
    assert created == ("skill-creator",)
    assert (tmp / ".agents" / "skills" / "skill-creator" / "SKILL.md").is_file()


def test_real_failure_is_detected_despite_exit_0(tmp: LocalPath) -> None:
    with pytest.raises(EngineError):
        NpxSkillsEngine().install("anthropics/skills@no-such-skill-xyz", tmp)
