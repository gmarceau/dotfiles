"""`agent-profile off` deletes exactly what the state file recorded.

The decoy tests are the core: anything present in .agents/skills/,
.claude/skills/ or .eca/rules/ that the profile did not install must survive
untouched.
"""

import shutil

import pytest
from conftest import FakeEngine
from plumbum import LocalPath

from agent_profile import main
from agent_profile.apply import CLEANUP_DIRS
from agent_profile.state import STATE_FILE, load_state


def run(tmp: LocalPath, *args: str) -> int:
    return main(["agent-profile", "--project", str(tmp), *args])


def _ambitious_home(tmp: LocalPath) -> LocalPath:
    home = tmp / "home"
    (home / "profiles").mkdir()
    (home / "profiles" / "ambitious.profile").write("owner/repo@alpha\n")
    (home / "rules" / "ambitious").mkdir()
    (home / "rules" / "ambitious" / "scope.md").write("Go big.\n")
    return home


def _project(tmp: LocalPath) -> LocalPath:
    project = tmp / "project"
    project.mkdir()
    return project


def _activate(project: LocalPath, home: LocalPath) -> None:
    assert run(project, "--home", str(home), "ambitious") == 0
    assert load_state(project) is not None


def _decoys(tmp: LocalPath) -> None:
    """Files agent-profile did not install, planted after activation."""
    (tmp / ".agents" / "skills" / "decoy-skill").mkdir()
    (tmp / ".agents" / "skills" / "decoy-skill" / "SKILL.md").write("pre-existing\n")
    (tmp / ".agents" / "skills" / "strayskill.txt").write("pre-existing\n")
    (tmp / ".claude" / "skills" / "decoy-skill").mkdir()
    (tmp / ".eca" / "rules" / "decoy-rule.md").write("pre-existing\n")


def test_cleanup_dirs_derive_from_the_roots_deepest_first() -> None:
    assert CLEANUP_DIRS == [
        ".agents/skills", ".claude/skills", ".eca/rules", ".agents", ".claude", ".eca",
    ]


def test_off_removes_exactly_the_recorded_paths(
    tmp: LocalPath, capsys: pytest.CaptureFixture[str]
) -> None:
    project = _project(tmp)
    _activate(project, _ambitious_home(tmp))
    _decoys(project)
    assert run(project, "off") == 0
    assert "removed profile ambitious" in capsys.readouterr().out

    # recorded paths are gone
    assert not (project / ".agents" / "skills" / "alpha").exists()
    assert not (project / ".claude" / "skills" / "alpha").exists()
    assert not (project / ".eca" / "rules" / "scope.md").exists()
    assert not (project / STATE_FILE).exists()

    # decoys survive untouched, and so do the dirs that hold them
    assert (project / ".agents" / "skills" / "decoy-skill" / "SKILL.md").read() == "pre-existing\n"
    assert (project / ".agents" / "skills" / "strayskill.txt").exists()
    assert (project / ".claude" / "skills" / "decoy-skill").exists()
    assert (project / ".eca" / "rules" / "decoy-rule.md").exists()


def test_off_removes_empty_dirs_and_keeps_non_empty_ones(tmp: LocalPath) -> None:
    project = _project(tmp)
    _activate(project, _ambitious_home(tmp))
    (project / ".claude" / "settings.json").write("{}\n")  # decoy one level up
    assert run(project, "off") == 0
    assert sorted(p.name for p in project.list()) == [".claude"]
    assert [p.name for p in (project / ".claude").list()] == ["settings.json"]


def test_off_leaves_the_project_empty(tmp: LocalPath) -> None:
    project = _project(tmp)
    _activate(project, _ambitious_home(tmp))
    assert run(project, "off") == 0
    assert project.list() == []


def test_off_without_state_file_is_a_noop(tmp: LocalPath, capsys: pytest.CaptureFixture[str]) -> None:
    assert run(tmp, "off") == 0
    assert "no profile active" in capsys.readouterr().out
    assert not (tmp / STATE_FILE).exists()


def test_off_is_idempotent(tmp: LocalPath, capsys: pytest.CaptureFixture[str]) -> None:
    project = _project(tmp)
    _activate(project, _ambitious_home(tmp))
    assert run(project, "off") == 0
    assert run(project, "off") == 0
    assert "no profile active" in capsys.readouterr().out


def test_off_with_corrupt_state_exits_2(tmp: LocalPath, capsys: pytest.CaptureFixture[str]) -> None:
    (tmp / STATE_FILE).write("{oops")
    assert run(tmp, "off") == 2
    assert STATE_FILE in capsys.readouterr().err


def test_off_with_unknown_state_version_exits_2_and_touches_nothing(
    tmp: LocalPath, capsys: pytest.CaptureFixture[str]
) -> None:
    (tmp / ".agents" / "skills" / "alpha").mkdir()
    (tmp / STATE_FILE).write('{"version": 3, "profile": "x", "skills": ["alpha"]}')
    assert run(tmp, "off") == 2
    assert "by hand" in capsys.readouterr().err
    assert (tmp / ".agents" / "skills" / "alpha").exists()
    assert (tmp / STATE_FILE).exists()


def test_off_never_calls_the_engine(tmp: LocalPath, fake_cli_engine: FakeEngine) -> None:
    project = _project(tmp)
    _activate(project, _ambitious_home(tmp))
    fake_cli_engine.calls.clear()
    assert run(project, "off") == 0
    assert fake_cli_engine.calls == []


# --- one-command switching ------------------------------------------------


def _two_set_home(tmp: LocalPath) -> LocalPath:
    home = _ambitious_home(tmp)
    (home / "profiles" / "main.profile").write("owner/repo@beta\n")
    (home / "rules" / "main").mkdir()
    (home / "rules" / "main" / "everyday.md").write("Small steps.\n")
    return home


def test_activating_another_set_switches_in_one_command(
    tmp: LocalPath, capsys: pytest.CaptureFixture[str]
) -> None:
    project, home = _project(tmp), _two_set_home(tmp)
    assert run(project, "--home", str(home), "main") == 0
    capsys.readouterr()
    assert run(project, "--home", str(home), "ambitious") == 0
    out = capsys.readouterr().out
    assert "removed profile main" in out and "activated profile ambitious" in out
    state = load_state(project)
    assert state is not None and state.profile == "ambitious"
    assert not (project / ".agents" / "skills" / "beta").exists()
    assert not (project / ".eca" / "rules" / "everyday.md").exists()
    assert (project / ".claude" / "skills" / "alpha").exists()
    assert (project / ".eca" / "rules" / "scope.md").exists()
    assert run(project, "off") == 0
    assert project.list() == []


def test_activating_the_active_set_is_a_noop(
    tmp: LocalPath, capsys: pytest.CaptureFixture[str], fake_cli_engine: FakeEngine
) -> None:
    project, home = _project(tmp), _ambitious_home(tmp)
    _activate(project, home)
    before = (project / STATE_FILE).read()
    (project / ".eca" / "rules" / "scope.md").write("changed\n")
    fake_cli_engine.calls.clear()
    capsys.readouterr()
    assert run(project, "--home", str(home), "ambitious") == 0
    assert "already active" in capsys.readouterr().out
    assert fake_cli_engine.calls == []
    assert (project / STATE_FILE).read() == before
    assert (project / ".eca" / "rules" / "scope.md").read() == "changed\n"


def test_switching_to_an_unknown_set_keeps_the_active_one(
    tmp: LocalPath, capsys: pytest.CaptureFixture[str]
) -> None:
    project, home = _project(tmp), _ambitious_home(tmp)
    _activate(project, home)
    assert run(project, "--home", str(home), "nope") == 2
    state = load_state(project)
    assert state is not None and state.profile == "ambitious"
    assert (project / ".agents" / "skills" / "alpha").exists()


# --- failures ---------------------------------------------------------------


def test_failed_activation_leaves_a_state_file_that_off_fully_cleans(
    tmp: LocalPath, capsys: pytest.CaptureFixture[str], fake_cli_engine: FakeEngine
) -> None:
    project, home = _project(tmp), _ambitious_home(tmp)
    (home / "profiles" / "ambitious.profile").write("owner/repo@alpha\nother/repo@beta\nthird/repo@gamma\n")
    fake_cli_engine.fail_on = "other/repo@beta"
    assert run(project, "--home", str(home), "ambitious") == 2
    assert "other/repo@beta" in capsys.readouterr().err
    # stopped at the failing line: gamma never attempted, rules never copied
    assert [s for s, _ in fake_cli_engine.calls] == ["owner/repo@alpha", "other/repo@beta"]
    state = load_state(project)
    assert state is not None
    assert state.installed == (
        ".agents/skills/alpha", ".claude/skills/alpha", ".agents/skills/beta",
    )
    assert run(project, "off") == 0
    assert project.list() == []
    # and the set can be activated again afterwards
    fake_cli_engine.fail_on = None
    assert run(project, "--home", str(home), "ambitious") == 0


def test_off_delete_failure_exits_2_keeps_state_and_rerun_completes(
    tmp: LocalPath, capsys: pytest.CaptureFixture[str], monkeypatch: pytest.MonkeyPatch
) -> None:
    project = _project(tmp)
    _activate(project, _ambitious_home(tmp))

    def denied(path: object, *args: object, **kwargs: object) -> None:
        raise PermissionError(13, "Permission denied", str(path))

    with monkeypatch.context() as m:
        m.setattr(shutil, "rmtree", denied)
        capsys.readouterr()
        assert run(project, "off") == 2
    err = capsys.readouterr().err
    assert ".agents/skills/alpha" in err
    assert "Permission denied" in err
    assert "re-run `agent-profile off`" in err
    assert "Traceback" not in err
    assert (project / STATE_FILE).exists()
    assert (project / ".agents" / "skills" / "alpha").exists()

    assert run(project, "off") == 0
    assert project.list() == []


def test_off_resumes_after_partial_removal(tmp: LocalPath) -> None:
    """Some recorded paths already gone (interrupted off): the rest still go."""
    project = _project(tmp)
    _activate(project, _ambitious_home(tmp))
    shutil.rmtree(project / ".agents" / "skills" / "alpha")
    assert run(project, "off") == 0
    assert project.list() == []
