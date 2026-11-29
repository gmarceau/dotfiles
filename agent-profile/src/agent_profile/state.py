"""The per-project state file: a record of exactly what agent-profile created.

`off` deletes only what is listed here, so every path is validated to stay
inside the project.
"""

import json
from collections.abc import Mapping
from pathlib import PurePosixPath
from typing import Annotated, Literal, Self

from plumbum import LocalPath
from pydantic import (
    AfterValidator,
    BaseModel,
    ConfigDict,
    Field,
    ValidationError,
    model_validator,
)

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


Sha256 = Annotated[str, Field(pattern=r"^[0-9a-f]{64}$")]


class ProfileState(BaseModel):
    """Version 2 adds content hashes. Version 1 files (no hashes) still load;
    a path with no recorded hash counts as unknown and `off` deletes it as
    before, since there is nothing to compare against."""

    model_config = ConfigDict(frozen=True, extra="forbid")

    version: Literal[1, 2] = 2
    profile: str = Field(min_length=1)
    created_dirs: tuple[ProjectPath, ...] = ()
    """Directories agent-profile created (removed by `off` if left empty)."""
    skills: tuple[SkillName, ...] = ()
    """Skill dir names installed under .agents/skills/."""
    rules: tuple[ProjectPath, ...] = ()
    """Rule files copied into the project, relative to the project root."""
    skill_hashes: Mapping[SkillName, Sha256] = Field(default_factory=dict)
    """content_hash of each skill dir as installed, keyed by skill name."""
    rule_hashes: Mapping[ProjectPath, Sha256] = Field(default_factory=dict)
    """content_hash of each rule file as copied, keyed by its path."""

    @model_validator(mode="after")
    def _hashes_name_recorded_paths(self) -> Self:
        for field, keys, owners in (
            ("skill_hashes", self.skill_hashes, self.skills),
            ("rule_hashes", self.rule_hashes, self.rules),
        ):
            stray = sorted(set(keys) - set(owners))
            if stray:
                raise ValueError(f"{field} names unrecorded paths: {stray}")
        return self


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
