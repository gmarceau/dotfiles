import pytest
from plumbum import LocalPath, local

from agent_profile import main
from agent_profile.state import STATE_FILE, ProfileState, save_state


def run(tmp: LocalPath, *args: str) -> int:
    return main(["agent-profile", "--project", str(tmp), *args])


def test_status_without_profile(tmp: LocalPath, capsys: pytest.CaptureFixture[str]) -> None:
    assert run(tmp, "status") == 0
    out = capsys.readouterr().out
    assert "no profile active" in out


def test_status_with_active_profile(
    tmp: LocalPath, capsys: pytest.CaptureFixture[str]
) -> None:
    save_state(
        tmp,
        ProfileState(
            profile="ambitious",
            skills=("react-best-practices",),
            rules=(".eca/rules/tdd.md",),
        ),
    )
    assert run(tmp, "status") == 0
    out = capsys.readouterr().out
    assert "ambitious" in out
    assert "react-best-practices" in out
    assert ".eca/rules/tdd.md" in out


def test_status_with_corrupt_state_exits_2(
    tmp: LocalPath, capsys: pytest.CaptureFixture[str]
) -> None:
    (tmp / STATE_FILE).write("{oops")
    assert run(tmp, "status") == 2
    err = capsys.readouterr().err
    assert STATE_FILE in err


def test_status_defaults_to_cwd(
    tmp: LocalPath, capsys: pytest.CaptureFixture[str]
) -> None:
    save_state(tmp, ProfileState(profile="conservative"))
    with local.cwd(tmp):
        assert main(["agent-profile", "status"]) == 0
    assert "conservative" in capsys.readouterr().out


@pytest.mark.parametrize("args", [("off",), ("validate", "x"), ("ambitious",)])
def test_unimplemented_commands_exit_2(
    tmp: LocalPath, args: tuple[str, ...], capsys: pytest.CaptureFixture[str]
) -> None:
    assert run(tmp, *args) == 2
    assert "not implemented" in capsys.readouterr().err
