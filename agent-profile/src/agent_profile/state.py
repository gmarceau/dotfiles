"""The per-project state file: a record of exactly what agent-profile created.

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


def _inside_project(value: str) -> str:
    path = PurePosixPath(value)
    if not value or path.is_absolute() or ".." in path.parts:
        raise ValueError(f"must be a relative path inside the project: {value!r}")
    return value


def _bare_name(value: str) -> str:
    if not value or "/" in value or "\\" in value or value in {".", ".."}:
        raise ValueError(f"must be a bare directory name: {value!r}")
    return value


ProjectPath = Annotated[str, AfterValidator(_inside_project)]
SkillName = Annotated[str, AfterValidator(_bare_name)]


class ProfileState(BaseModel):
    model_config = ConfigDict(frozen=True, extra="forbid")

    version: Literal[1] = 1
    profile: str = Field(min_length=1)
    created_dirs: tuple[ProjectPath, ...] = ()
    """Directories agent-profile created (removed by `off` if left empty)."""
    skills: tuple[SkillName, ...] = ()
    """Skill dir names installed under .agents/skills/."""
    rules: tuple[ProjectPath, ...] = ()
    """Rule files copied into the project, relative to the project root."""


def load_state(project: LocalPath) -> ProfileState | None:
    path = project / STATE_FILE
    if not path.exists():
        return None
    try:
        return ProfileState.model_validate(json.loads(path.read()))
    except (json.JSONDecodeError, ValidationError) as e:
        raise StateError(f"{path}: malformed {STATE_FILE}:\n{e}") from e


def save_state(project: LocalPath, state: ProfileState) -> None:
    (project / STATE_FILE).write(state.model_dump_json(indent=2) + "\n")
