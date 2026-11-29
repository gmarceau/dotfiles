import pytest
from conftest import FakeEngine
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


def _home_with(tmp: LocalPath, name: str, text: str) -> LocalPath:
    home = tmp / "home"
    (home / "profiles").mkdir()
    (home / "profiles" / f"{name}.profile").write(text)
    return home


def test_validate_prints_parsed_entries(
    tmp: LocalPath, capsys: pytest.CaptureFixture[str]
) -> None:
    home = _home_with(tmp, "ambitious", "# skills\nowner/repo@skill\nnpm:@co/pack\n")
    assert run(tmp, "--home", str(home), "validate", "ambitious") == 0
    out = capsys.readouterr().out
    assert "ambitious" in out
    assert "owner/repo@skill" in out and "github" in out
    assert "npm:@co/pack" in out and "npm" in out


def test_validate_bad_profile_exits_2(
    tmp: LocalPath, capsys: pytest.CaptureFixture[str]
) -> None:
    home = _home_with(tmp, "broken", "owner/repo\nnot a source\n")
    assert run(tmp, "--home", str(home), "validate", "broken") == 2
    assert "line 2" in capsys.readouterr().err


def test_home_from_environment(
    tmp: LocalPath, capsys: pytest.CaptureFixture[str]
) -> None:
    home = _home_with(tmp, "envset", "owner/repo\n")
    # plumbum reads switch envnames from local.env, not os.environ
    with local.env(AGENT_PROFILE_HOME=str(home)):
        assert run(tmp, "validate", "envset") == 0
    assert "owner/repo" in capsys.readouterr().out


def test_default_home_ships_with_the_repo() -> None:
    from agent_profile.profile import default_home

    assert (default_home() / "pyproject.toml").exists()


def test_apply_set_then_status(
    tmp: LocalPath, capsys: pytest.CaptureFixture[str]
) -> None:
    home = _home_with(tmp, "ambitious", "owner/repo\n")
    (home / "rules" / "ambitious").mkdir()
    (home / "rules" / "ambitious" / "scope.md").write("Go big.\n")
    project = tmp / "project"
    project.mkdir()
    assert run(project, "--home", str(home), "ambitious") == 0
    assert ".eca/rules/scope.md" in capsys.readouterr().out
    assert run(project, "status") == 0
    out = capsys.readouterr().out
    assert "active profile: ambitious" in out
    assert ".eca/rules/scope.md" in out


def test_apply_installs_skills_through_the_engine(
    tmp: LocalPath, capsys: pytest.CaptureFixture[str], fake_cli_engine: FakeEngine
) -> None:
    home = _home_with(tmp, "demo", "owner/repo@alpha\n")
    fake_cli_engine.installs = {"owner/repo@alpha": ["alpha"]}
    assert run(tmp, "--home", str(home), "demo") == 0
    assert fake_cli_engine.calls == [("owner/repo@alpha", tmp)]
    assert "alpha" in capsys.readouterr().out


def test_apply_engine_failure_exits_2(
    tmp: LocalPath, capsys: pytest.CaptureFixture[str], fake_cli_engine: FakeEngine
) -> None:
    home = _home_with(tmp, "demo", "owner/repo\n")
    fake_cli_engine.fail_on = "owner/repo"
    assert run(tmp, "--home", str(home), "demo") == 2
    assert "owner/repo" in capsys.readouterr().err


def test_apply_unknown_set_exits_2(
    tmp: LocalPath, capsys: pytest.CaptureFixture[str]
) -> None:
    home = _home_with(tmp, "ambitious", "owner/repo\n")
    assert run(tmp, "--home", str(home), "nope") == 2
    assert "available: ambitious" in capsys.readouterr().err


def test_seeded_sets_validate_and_have_rules() -> None:
    from agent_profile.profile import default_home, load_profile

    home = default_home()
    for name in ("conservative", "ambitious"):
        assert load_profile(home, name).entries
        assert list((home / "rules" / name).glob("*.md"))


@pytest.mark.parametrize("args", [("off",)])
def test_unimplemented_commands_exit_2(
    tmp: LocalPath, args: tuple[str, ...], capsys: pytest.CaptureFixture[str]
) -> None:
    assert run(tmp, *args) == 2
    assert "not implemented" in capsys.readouterr().err
