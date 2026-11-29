import pytest
from conftest import FakeEngine
from plumbum import LocalPath

from agent_profile.apply import apply_profile
from agent_profile.digest import content_hash
from agent_profile.errors import SyncError
from agent_profile.state import ProfileState, load_state

PROFILE = "# skills\nowner/repo\n\nother/pack@one\nnpm:@co/third\n"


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
        ("owner/repo", project),
        ("other/pack@one", project),
        ("npm:@co/third", project),
    ]


def test_state_records_installed_skills_and_dirs(
    home: LocalPath, project: LocalPath
) -> None:
    engine = FakeEngine(
        {"owner/repo": ["alpha", "beta"], "other/pack@one": ["one"], "npm:@co/third": []}
    )
    state = apply_profile(project, home, "demo", engine)
    assert state == load_state(project) == ProfileState(
        profile="demo",
        created_dirs=(".agents", ".agents/skills", ".eca", ".eca/rules"),
        skills=("alpha", "beta", "one"),
        rules=(".eca/rules/scope.md",),
        skill_hashes={n: content_hash(project / ".agents" / "skills" / n) for n in ("alpha", "beta", "one")},
        rule_hashes={".eca/rules/scope.md": content_hash(project / ".eca" / "rules" / "scope.md")},
    )


def test_preexisting_skills_dir_not_recorded(home: LocalPath, project: LocalPath) -> None:
    (project / ".agents" / "skills").mkdir()
    state = apply_profile(project, home, "demo", FakeEngine({"owner/repo": ["alpha"]}))
    assert state.created_dirs == (".eca", ".eca/rules")


def test_engine_failure_names_source_and_records_completed_subset(
    home: LocalPath, project: LocalPath
) -> None:
    engine = FakeEngine({"owner/repo": ["alpha"]}, fail_on="other/pack@one")
    with pytest.raises(SyncError) as excinfo:
        apply_profile(project, home, "demo", engine)
    message = str(excinfo.value)
    assert "other/pack@one" in message
    assert "line 4" in message
    assert [s for s, _ in engine.calls] == ["owner/repo", "other/pack@one"]
    assert load_state(project) == ProfileState(
        profile="demo",
        created_dirs=(".agents", ".agents/skills"),
        skills=("alpha",),
        skill_hashes={"alpha": content_hash(project / ".agents" / "skills" / "alpha")},
    )


def test_failure_on_first_entry_still_writes_state(
    home: LocalPath, project: LocalPath
) -> None:
    with pytest.raises(SyncError):
        apply_profile(project, home, "demo", FakeEngine(fail_on="owner/repo"))
    state = load_state(project)
    assert state is not None
    assert state.skills == ()


def test_rule_conflict_aborts_before_any_install(
    home: LocalPath, project: LocalPath
) -> None:
    (project / ".eca" / "rules").mkdir()
    (project / ".eca" / "rules" / "scope.md").write("mine\n")
    engine = FakeEngine({"owner/repo": ["alpha"]})
    with pytest.raises(SyncError):
        apply_profile(project, home, "demo", engine)
    assert engine.calls == []
    assert load_state(project) is None
