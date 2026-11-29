import pytest
from conftest import FakeEngine
from plumbum import LocalPath

from agent_profile.apply import apply_profile
from agent_profile.digest import content_hash
from agent_profile.errors import CLIError, ConfigError, SyncError
from agent_profile.state import ProfileState, load_state, save_state


@pytest.fixture
def home(tmp: LocalPath) -> LocalPath:
    home = tmp / "home"
    (home / "profiles").mkdir()
    (home / "profiles" / "ambitious.profile").write("owner/repo\n")
    (home / "profiles" / "norules.profile").write("owner/repo\n")
    (home / "rules" / "ambitious").mkdir()
    (home / "rules" / "ambitious" / "scope.md").write("# Scope\nGo big.\n")
    (home / "rules" / "ambitious" / "tests.md").write("# Tests\nLots.\n")
    (home / "rules" / "ambitious" / "notes.txt").write("not a rule\n")
    return home


@pytest.fixture
def project(tmp: LocalPath) -> LocalPath:
    project = tmp / "project"
    project.mkdir()
    return project


def test_copies_rules_into_eca_rules(home: LocalPath, project: LocalPath) -> None:
    apply_profile(project, home, "ambitious", FakeEngine())
    rules = project / ".eca" / "rules"
    assert sorted(p.name for p in rules.list()) == ["scope.md", "tests.md"]
    assert (rules / "scope.md").read() == "# Scope\nGo big.\n"


def test_state_records_copied_rules_and_created_dirs(
    home: LocalPath, project: LocalPath
) -> None:
    returned = apply_profile(project, home, "ambitious", FakeEngine())
    assert load_state(project) == returned == ProfileState(
        profile="ambitious",
        created_dirs=(".eca", ".eca/rules"),
        rules=(".eca/rules/scope.md", ".eca/rules/tests.md"),
        rule_hashes={
            r: content_hash(project / r) for r in (".eca/rules/scope.md", ".eca/rules/tests.md")
        },
    )


def test_existing_dirs_are_not_recorded_as_created(
    home: LocalPath, project: LocalPath
) -> None:
    (project / ".eca" / "rules").mkdir()
    state = apply_profile(project, home, "ambitious", FakeEngine())
    assert state.created_dirs == ()


def test_only_eca_rules_recorded_when_eca_exists(
    home: LocalPath, project: LocalPath
) -> None:
    (project / ".eca").mkdir()
    state = apply_profile(project, home, "ambitious", FakeEngine())
    assert state.created_dirs == (".eca/rules",)


def test_missing_rules_dir_is_skipped_silently(
    home: LocalPath, project: LocalPath
) -> None:
    state = apply_profile(project, home, "norules", FakeEngine())
    assert state == ProfileState(profile="norules")
    assert not (project / ".eca").exists()


def test_conflicting_rule_aborts_with_no_partial_copy(
    home: LocalPath, project: LocalPath
) -> None:
    rules = project / ".eca" / "rules"
    rules.mkdir()
    (rules / "tests.md").write("mine\n")  # sorts after scope.md
    with pytest.raises(SyncError) as excinfo:
        apply_profile(project, home, "ambitious", FakeEngine())
    assert ".eca/rules/tests.md" in str(excinfo.value)
    assert not (rules / "scope.md").exists()
    assert (rules / "tests.md").read() == "mine\n"
    assert load_state(project) is None


def test_refuses_when_a_profile_is_already_active(
    home: LocalPath, project: LocalPath
) -> None:
    save_state(project, ProfileState(profile="conservative"))
    with pytest.raises(SyncError) as excinfo:
        apply_profile(project, home, "ambitious", FakeEngine())
    assert "conservative" in str(excinfo.value)
    assert "off" in str(excinfo.value)
    assert not (project / ".eca").exists()


def test_invalid_profile_aborts_before_touching_project(
    home: LocalPath, project: LocalPath
) -> None:
    (home / "profiles" / "ambitious.profile").write("not a source\n")
    with pytest.raises(ConfigError):
        apply_profile(project, home, "ambitious", FakeEngine())
    assert not (project / ".eca").exists()
    assert load_state(project) is None


def test_failure_mid_copy_still_records_what_was_copied(
    home: LocalPath, project: LocalPath, monkeypatch: pytest.MonkeyPatch
) -> None:
    import agent_profile.apply as apply_mod

    real_copy = apply_mod._copy_file
    calls = []

    def flaky_copy(src: LocalPath, dst: LocalPath) -> None:
        calls.append(dst.name)
        if len(calls) == 2:
            raise OSError("disk full")
        real_copy(src, dst)

    monkeypatch.setattr(apply_mod, "_copy_file", flaky_copy)
    with pytest.raises(OSError):
        apply_profile(project, home, "ambitious", FakeEngine())
    state = load_state(project)
    assert state is not None
    assert state.rules == (".eca/rules/scope.md",)
    assert state.created_dirs == (".eca", ".eca/rules")


def test_sync_error_is_a_cli_error() -> None:
    assert issubclass(SyncError, CLIError)
