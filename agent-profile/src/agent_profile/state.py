"""The per-project state file: a record of exactly what agent-profile installed.

`off` deletes only what is listed here, so every path is validated to stay
inside the project.
"""

import json
from pathlib import PurePosixPath
from typing import Annotated, Literal

from plumbum import LocalPath
from pydantic import AfterValidator, BaseModel, ConfigDict, Field, ValidationError

from agent_profile.errors import StateError

STATE_FILE = ".agent-profile.json"
VERSION: Literal[4] = 4


def _inside_project(value: str) -> str:
    path = PurePosixPath(value)
    if path.is_absolute() or not path.parts or ".." in path.parts:
        raise ValueError(f"must be a relative path inside the project: {value!r}")
    return value


ProjectPath = Annotated[str, AfterValidator(_inside_project)]


class ProfileState(BaseModel):
    model_config = ConfigDict(frozen=True, extra="forbid")

    version: Literal[4] = VERSION
    profile: str = Field(min_length=1)
    installed: tuple[ProjectPath, ...] = ()
    """Every skill dir copy and rule file agent-profile installed, project-relative."""


def load_state(project: LocalPath) -> ProfileState | None:
    path = project / STATE_FILE
    if not path.exists():
        return None
    cleanup = f"\n  remove what it installed by hand, then delete {path}"
    try:
        data = json.loads(path.read())
    except json.JSONDecodeError as e:
        raise StateError(f"{path}: malformed {STATE_FILE}: {e}{cleanup}") from e
    version = data.get("version") if isinstance(data, dict) else None
    if version != VERSION:
        raise StateError(
            f"{path}: unsupported {STATE_FILE} version {version!r} (expected {VERSION}){cleanup}"
        )
    try:
        return ProfileState.model_validate(data)
    except ValidationError as e:
        raise StateError(f"{path}: malformed {STATE_FILE}:\n{e}{cleanup}") from e


def save_state(project: LocalPath, state: ProfileState) -> None:
    (project / STATE_FILE).write(state.model_dump_json(indent=2) + "\n")
