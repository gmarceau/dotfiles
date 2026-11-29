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
    runner = FakeRunner(creates=["x"])
    NpxSkillsEngine(runner=runner).install("@facebook/verify", tmp)
    assert runner.calls == [
        (
            ["npx", "-y", "agent-skills-cli", "add", "@facebook/verify", "-a", "amp", "-y"],
            tmp,
            {"DISABLE_TELEMETRY": "1"},
        )
    ]


# v1.2.0 looks `owner/repo` up in the marketplace first (and installed an
# unrelated skill in a live test), and treats `owner/repo@skill` as a repo
# name. So GitHub shorthand becomes a full URL plus `-s <skill>`.
@pytest.mark.parametrize(
    ("source", "args"),
    [
        ("anthropics/skills", ["https://github.com/anthropics/skills"]),
        (
            "anthropics/skills@skill-creator",
            ["https://github.com/anthropics/skills", "-s", "skill-creator"],
        ),
        ("@anthropics/xlsx", ["@anthropics/xlsx"]),
        ("npm:@co/skills@1.1.2", ["npm:@co/skills@1.1.2"]),
        ("https://gitlab.com/org/repo", ["https://gitlab.com/org/repo"]),
        ("git@github.com:team/repo.git", ["git@github.com:team/repo.git"]),
    ],
)
def test_source_translation(source: str, args: list[str]) -> None:
    assert NpxSkillsEngine().command(source) == [
        "npx", "-y", "agent-skills-cli", "add", *args, "-a", "amp", "-y"
    ]


def test_never_passes_dry_run(tmp: LocalPath) -> None:
    # --dry-run is broken in agent-skills-cli v1.2.0: it installs for real.
    runner = FakeRunner(creates=["skill"])
    NpxSkillsEngine(runner=runner).install("owner/repo@skill", tmp)
    assert "--dry-run" not in runner.calls[0][0]


def test_installing_nothing_is_a_failure(tmp: LocalPath) -> None:
    # v1.2.0 exits 0 even when the clone fails, so "no new skill dir" is the signal.
    with pytest.raises(EngineError) as excinfo:
        NpxSkillsEngine(runner=FakeRunner()).install("owner/repo@typo", tmp)
    assert "owner/repo@typo" in str(excinfo.value)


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
