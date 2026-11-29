import json

import pytest
from plumbum import LocalPath

from agent_profile.errors import CLIError, StateError
from agent_profile.state import STATE_FILE, ProfileState, load_state, save_state


def _write(tmp: LocalPath, payload: object) -> None:
    (tmp / STATE_FILE).write(json.dumps(payload))


VALID = {
    "profile": "ambitious",
    "created_dirs": [".agents/skills", ".eca/rules"],
    "skills": ["react-best-practices"],
    "rules": [".eca/rules/ambitious-tdd.md"],
}


def test_no_state_file_means_no_profile(tmp: LocalPath) -> None:
    assert load_state(tmp) is None


def test_loads_valid_state(tmp: LocalPath) -> None:
    _write(tmp, VALID)
    state = load_state(tmp)
    assert state == ProfileState(
        profile="ambitious",
        created_dirs=(".agents/skills", ".eca/rules"),
        skills=("react-best-practices",),
        rules=(".eca/rules/ambitious-tdd.md",),
    )


def test_save_then_load_round_trips(tmp: LocalPath) -> None:
    state = ProfileState(profile="conservative", skills=("a", "b"))
    save_state(tmp, state)
    assert load_state(tmp) == state


def test_state_is_frozen() -> None:
    state = ProfileState(profile="x")
    with pytest.raises(Exception):
        state.profile = "y"  # type: ignore[misc]


@pytest.mark.parametrize(
    "payload",
    [
        {**VALID, "unexpected": 1},  # typo'd / unknown key
        {**VALID, "profile": ""},
        {**VALID, "skills": "not-a-list"},
        {k: v for k, v in VALID.items() if k != "profile"},
        {**VALID, "rules": ["/etc/passwd"]},  # absolute path
        {**VALID, "rules": ["../outside.md"]},  # escapes the project
        {**VALID, "skills": ["nested/skill"]},  # skill names are bare dir names
        {**VALID, "version": 99},
        ["not", "an", "object"],
    ],
)
def test_rejects_malformed_state(tmp: LocalPath, payload: object) -> None:
    _write(tmp, payload)
    with pytest.raises(StateError):
        load_state(tmp)


def test_rejects_invalid_json(tmp: LocalPath) -> None:
    (tmp / STATE_FILE).write("{not json")
    with pytest.raises(StateError) as excinfo:
        load_state(tmp)
    assert STATE_FILE in str(excinfo.value)


def test_state_error_is_a_cli_error() -> None:
    assert issubclass(StateError, CLIError)
