"""`agent-profile off` deletes exactly what the state file recorded.

The decoy tests are the core: anything present in .agents/skills/ or
.eca/rules/ that the profile did not create must survive untouched.
"""

import pytest
from conftest import FakeEngine
from plumbum import LocalPath

from agent_profile import main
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


def _activate(tmp: LocalPath, home: LocalPath, fake_cli_engine: FakeEngine) -> None:
    fake_cli_engine.installs = {"owner/repo@alpha": ("alpha",)}
    assert run(tmp, "--home", str(home), "ambitious") == 0
    assert load_state(tmp) is not None


def _decoys(tmp: LocalPath) -> None:
    """Files agent-profile did not create, planted after activation."""
    (tmp / ".agents" / "skills" / "decoy-skill").mkdir()
    (tmp / ".agents" / "skills" / "decoy-skill" / "SKILL.md").write("pre-existing\n")
    (tmp / ".agents" / "skills" / "strayskill.txt").write("pre-existing\n")
    (tmp / ".eca" / "rules" / "decoy-rule.md").write("pre-existing\n")


def test_off_removes_exactly_the_recorded_paths(
    tmp: LocalPath, capsys: pytest.CaptureFixture[str], fake_cli_engine: FakeEngine
) -> None:
    _activate(tmp, _ambitious_home(tmp), fake_cli_engine)
    _decoys(tmp)
    assert run(tmp, "off") == 0
    assert "removed profile ambitious" in capsys.readouterr().out

    # recorded paths are gone
    assert not (tmp / ".agents" / "skills" / "alpha").exists()
    assert not (tmp / ".eca" / "rules" / "scope.md").exists()
    assert not (tmp / STATE_FILE).exists()
    assert load_state(tmp) is None

    # decoys survive untouched
    assert (tmp / ".agents" / "skills" / "decoy-skill" / "SKILL.md").exists()
    assert (tmp / ".agents" / "skills" / "strayskill.txt").exists()
    assert (tmp / ".eca" / "rules" / "decoy-rule.md").exists()

    # dirs that still hold decoys are kept
    assert (tmp / ".agents" / "skills").exists()
    assert (tmp / ".eca" / "rules").exists()


def test_off_removes_empty_dirs_it_created(
    tmp: LocalPath, capsys: pytest.CaptureFixture[str], fake_cli_engine: FakeEngine
) -> None:
    _activate(tmp, _ambitious_home(tmp), fake_cli_engine)
    assert run(tmp, "off") == 0
    for d in (".agents", ".agents/skills", ".eca", ".eca/rules"):
        assert not (tmp / d).exists()
    assert not (tmp / STATE_FILE).exists()


def test_off_keeps_preexisting_dirs(
    tmp: LocalPath, capsys: pytest.CaptureFixture[str], fake_cli_engine: FakeEngine
) -> None:
    (tmp / ".agents").mkdir()
    (tmp / ".agents" / "skills").mkdir()
    (tmp / ".eca").mkdir()
    (tmp / ".eca" / "rules").mkdir()
    _activate(tmp, _ambitious_home(tmp), fake_cli_engine)
    state = load_state(tmp)
    assert state is not None
    assert state.created_dirs == ()
    assert run(tmp, "off") == 0
    for d in (".agents", ".agents/skills", ".eca", ".eca/rules"):
        assert (tmp / d).exists()


def test_off_without_state_file_is_a_noop(tmp: LocalPath, capsys: pytest.CaptureFixture[str]) -> None:
    assert run(tmp, "off") == 0
    assert "no profile active" in capsys.readouterr().out
    assert not (tmp / STATE_FILE).exists()


def test_off_is_idempotent(
    tmp: LocalPath, capsys: pytest.CaptureFixture[str], fake_cli_engine: FakeEngine
) -> None:
    _activate(tmp, _ambitious_home(tmp), fake_cli_engine)
    assert run(tmp, "off") == 0
    assert run(tmp, "off") == 0
    assert "no profile active" in capsys.readouterr().out


def test_off_with_corrupt_state_exits_2(tmp: LocalPath, capsys: pytest.CaptureFixture[str]) -> None:
    (tmp / STATE_FILE).write("{oops")
    assert run(tmp, "off") == 2
    assert STATE_FILE in capsys.readouterr().err


def test_off_never_calls_the_engine(tmp: LocalPath, fake_cli_engine: FakeEngine) -> None:
    _activate(tmp, _ambitious_home(tmp), fake_cli_engine)
    fake_cli_engine.calls.clear()
    assert run(tmp, "off") == 0
    assert fake_cli_engine.calls == []
