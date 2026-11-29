import pytest
from conftest import FakeEngine
from plumbum import LocalPath

from agent_profile.apply import apply_profile
from agent_profile.errors import SyncError
from agent_profile.state import ProfileState, load_state

PROFILE = "# skills\nowner/repo@alpha\n\nother/pack@one\nthird/repo@beta\n"
ROOTS = (".agents/skills", ".claude/skills")


@pytest.fixture
def home(tmp: LocalPath) -> LocalPath:
    home = tmp / "home"
    (home / "profiles").mkdir()
    (home / "profiles" / "demo.profile").write(PROFILE)
    (home / "rules" / "demo").mkdir()
    (home / "rules" / "demo" / "scope.md").write("rule\n")
    return home


@pytest.fixture
def project(tmp: LocalPath) -> LocalPath:
    project = tmp / "project"
    project.mkdir()
    return project


def test_installs_each_entry_in_order_in_the_project(
    home: LocalPath, project: LocalPath
) -> None:
    engine = FakeEngine()
    apply_profile(project, home, "demo", engine)
    assert engine.calls == [
        ("owner/repo@alpha", project),
        ("other/pack@one", project),
        ("third/repo@beta", project),
    ]


def test_state_records_installed_skills_and_dirs(
    home: LocalPath, project: LocalPath
) -> None:
    state = apply_profile(project, home, "demo", FakeEngine())
    copies = tuple(f"{root}/{n}" for n in ("alpha", "one", "beta") for root in ROOTS)
    assert state == load_state(project) == ProfileState(
        profile="demo", installed=(*copies, ".eca/rules/scope.md")
    )


def test_engine_failure_stops_names_source_and_records_partial_copies(
    home: LocalPath, project: LocalPath
) -> None:
    engine = FakeEngine(fail_on="other/pack@one")
    with pytest.raises(SyncError) as excinfo:
        apply_profile(project, home, "demo", engine)
    message = str(excinfo.value)
    assert "other/pack@one" in message
    assert "line 4" in message
    assert [s for s, _ in engine.calls] == ["owner/repo@alpha", "other/pack@one"]
    assert "agent-profile off" in message
    # alpha fully, plus the partial copy the failing install left behind
    assert load_state(project) == ProfileState(
        profile="demo",
        installed=(".agents/skills/alpha", ".claude/skills/alpha", ".agents/skills/one"),
    )
    assert not (project / ".eca").exists()


def test_failure_on_first_entry_still_writes_state(
    home: LocalPath, project: LocalPath
) -> None:
    with pytest.raises(SyncError):
        apply_profile(project, home, "demo", FakeEngine(fail_on="owner/repo@alpha"))
    state = load_state(project)
    assert state is not None
    assert state.installed == (".agents/skills/alpha",)


def test_rule_conflict_aborts_before_any_install(
    home: LocalPath, project: LocalPath
) -> None:
    (project / ".eca" / "rules").mkdir()
    (project / ".eca" / "rules" / "scope.md").write("mine\n")
    engine = FakeEngine()
    with pytest.raises(SyncError):
        apply_profile(project, home, "demo", engine)
    assert engine.calls == []
    assert load_state(project) is None


@pytest.mark.parametrize(
    "roots",
    [(".agents/skills",), (".claude/skills",), (".agents/skills", ".claude/skills")],
    ids=["agents-only", "claude-only", "both"],
)
def test_skill_collision_aborts_before_any_install(
    home: LocalPath, project: LocalPath, roots: tuple[str, ...]
) -> None:
    # agent-skills-cli v1.2.0 merges into an existing skill dir without warning.
    for root in roots:
        (project / root / "one").mkdir()
        (project / root / "one" / "SKILL.md").write("mine\n")
    engine = FakeEngine()
    with pytest.raises(SyncError) as excinfo:
        apply_profile(project, home, "demo", engine)
    message = str(excinfo.value)
    for root in roots:
        assert f"{root}/one" in message
        assert (project / root / "one" / "SKILL.md").read() == "mine\n"
    assert engine.calls == []
    assert load_state(project) is None


def test_skill_and_rule_conflicts_are_listed_together(
    home: LocalPath, project: LocalPath
) -> None:
    (project / ".claude" / "skills" / "alpha").mkdir()
    (project / ".agents" / "skills" / "beta").mkdir()
    (project / ".eca" / "rules").mkdir()
    (project / ".eca" / "rules" / "scope.md").write("mine\n")
    engine = FakeEngine()
    with pytest.raises(SyncError) as excinfo:
        apply_profile(project, home, "demo", engine)
    message = str(excinfo.value)
    for path in (".claude/skills/alpha", ".agents/skills/beta", ".eca/rules/scope.md"):
        assert path in message
    assert engine.calls == []
    assert load_state(project) is None
