from collections.abc import Mapping, Sequence

import pytest
from plumbum import LocalPath

from agent_profile.engine import AGENT_TARGETS, SKILL_ROOTS, NpxSkillsEngine, SkillsEngine
from agent_profile.errors import EngineError


class FakeRunner:
    """Records invocations; optionally simulates the CLI creating skill dirs."""

    def __init__(
        self,
        creates: Sequence[str] = (),
        fail: bool = False,
        roots: Sequence[tuple[str, str]] = SKILL_ROOTS,
    ) -> None:
        self.calls: list[tuple[list[str], LocalPath, dict[str, str]]] = []
        self.creates = creates
        self.fail = fail
        self.roots = roots

    def __call__(
        self, argv: Sequence[str], cwd: LocalPath, env: Mapping[str, str]
    ) -> None:
        self.calls.append((list(argv), cwd, dict(env)))
        if self.fail:
            raise EngineError("boom")
        for name in self.creates:
            for root in self.roots:
                (cwd.join(*root) / name).mkdir()


# v1.2.0 looks `owner/repo` up in the marketplace first (and installed an
# unrelated skill in a live test), and treats `owner/repo@skill` as a repo
# name. So the engine passes a full URL plus `-s <skill>`.
def test_real_engine_command_line(tmp: LocalPath) -> None:
    runner = FakeRunner(creates=["skill-creator"])
    NpxSkillsEngine(runner=runner).install("anthropics/skills", "skill-creator", tmp)
    assert runner.calls == [
        (
            [
                "npx", "-y", "agent-skills-cli", "add", "https://github.com/anthropics/skills",
                "-s", "skill-creator", "-a", "amp", "claude", "-y",
            ],
            tmp,
            {"DISABLE_TELEMETRY": "1"},
        )
    ]


def test_targets_agents_through_the_clis_own_dirs() -> None:
    # amp -> .agents/skills (ECA, Codex, OpenCode); claude -> .claude/skills.
    assert dict(AGENT_TARGETS) == {
        "amp": (".agents", "skills"),
        "claude": (".claude", "skills"),
    }


def test_never_passes_dry_run(tmp: LocalPath) -> None:
    # --dry-run is broken in agent-skills-cli v1.2.0: it installs for real.
    runner = FakeRunner(creates=["skill"])
    NpxSkillsEngine(runner=runner).install("owner/repo", "skill", tmp)
    assert "--dry-run" not in runner.calls[0][0]


def test_success_means_the_skill_dir_exists_in_every_root(tmp: LocalPath) -> None:
    runner = FakeRunner(creates=["alpha"])
    assert NpxSkillsEngine(runner=runner).install("owner/repo", "alpha", tmp) == "alpha"


def test_installing_nothing_is_a_failure(tmp: LocalPath) -> None:
    # v1.2.0 exits 0 even when the clone fails, so the missing dir is the signal.
    with pytest.raises(EngineError) as excinfo:
        NpxSkillsEngine(runner=FakeRunner()).install("owner/repo", "typo", tmp)
    assert "owner/repo@typo" in str(excinfo.value)


@pytest.mark.parametrize("present", SKILL_ROOTS)
def test_skill_missing_from_one_root_is_a_failure(
    tmp: LocalPath, present: tuple[str, str]
) -> None:
    runner = FakeRunner(creates=["alpha"], roots=[present])
    with pytest.raises(EngineError) as excinfo:
        NpxSkillsEngine(runner=runner).install("owner/repo", "alpha", tmp)
    (absent,) = ["/".join(r) for r in SKILL_ROOTS if r != present]
    assert absent in str(excinfo.value)


def test_a_differently_named_dir_is_a_failure(tmp: LocalPath) -> None:
    runner = FakeRunner(creates=["other-skill"])
    with pytest.raises(EngineError):
        NpxSkillsEngine(runner=runner).install("owner/repo", "alpha", tmp)


def test_runner_failure_propagates_as_engine_error(tmp: LocalPath) -> None:
    with pytest.raises(EngineError):
        NpxSkillsEngine(runner=FakeRunner(fail=True)).install("owner/repo", "alpha", tmp)


def test_real_engine_satisfies_protocol() -> None:
    engine: SkillsEngine = NpxSkillsEngine(runner=FakeRunner())
    assert engine is not None
