"""Profile definitions: `<home>/profiles/<set>.profile`.

One `skills add` source per line. `#` starts a comment at the beginning of a
line or after whitespace; `owner/repo#dev` is a (rejected) git ref, not a
comment, so it cannot silently install the default branch.
"""

import re
from pathlib import Path
from typing import Literal

from plumbum import LocalPath, local
from pydantic import BaseModel, ConfigDict, Field

from agent_profile.errors import ConfigError

SourceKind = Literal["github", "marketplace", "npm", "git"]

_NAME = r"[\w.-]+"
SOURCE_FORMS: tuple[tuple[SourceKind, re.Pattern[str]], ...] = (
    # No `#ref`: no ref form works in agent-skills-cli v1.2.0 (live-tested).
    ("github", re.compile(rf"[A-Za-z0-9][\w.-]*/{_NAME}(@{_NAME})?")),
    ("marketplace", re.compile(rf"@{_NAME}/{_NAME}")),
    ("npm", re.compile(rf"npm:(@{_NAME}/)?{_NAME}(@[\w.^~<>=*-]+)?")),
    ("git", re.compile(r"(https://|git@[\w.-]+:)\S+")),
)
EXPECTED = (
    "owner/repo[@skill], @owner/skill, npm:[@scope/]pkg[@version], "
    "or a https:// or git@ URL (git refs like #branch are not supported)"
)
SET_NAME = re.compile(r"[A-Za-z0-9][\w-]*")
_COMMENT = re.compile(r"(^|\s)#.*$")


class ProfileEntry(BaseModel):
    model_config = ConfigDict(frozen=True, extra="forbid")

    line: int = Field(ge=1)
    source: str = Field(min_length=1)
    kind: SourceKind


class Profile(BaseModel):
    model_config = ConfigDict(frozen=True, extra="forbid")

    name: str = Field(min_length=1)
    entries: tuple[ProfileEntry, ...] = Field(min_length=1)


def default_home() -> LocalPath:
    """The agent-profile dir of the repo this package was run from."""
    return local.path(str(Path(__file__).resolve().parents[2]))


def classify(source: str) -> SourceKind | None:
    for kind, pattern in SOURCE_FORMS:
        if pattern.fullmatch(source):
            return kind
    return None


def parse_profile(name: str, text: str, origin: str | None = None) -> Profile:
    where = origin or f"profile {name!r}"
    entries = []
    for number, raw in enumerate(text.splitlines(), start=1):
        source = _COMMENT.sub("", raw).strip()
        if not source:
            continue
        kind = classify(source)
        if kind is None:
            raise ConfigError(
                f"{where}: line {number}: unrecognized source {source!r}\n"
                f"  expected {EXPECTED}"
            )
        entries.append(ProfileEntry(line=number, source=source, kind=kind))
    if not entries:
        raise ConfigError(f"{where}: no sources; a profile must list at least one")
    return Profile(name=name, entries=tuple(entries))


def available_sets(home: LocalPath) -> list[str]:
    profiles = home / "profiles"
    if not profiles.exists():
        return []
    return sorted(p.stem for p in profiles.glob("*.profile"))


def load_profile(home: LocalPath, name: str) -> Profile:
    path = home / "profiles" / f"{name}.profile"
    if not SET_NAME.fullmatch(name) or not path.is_file():
        sets = ", ".join(available_sets(home)) or "(none)"
        raise ConfigError(
            f"unknown profile {name!r} in {home / 'profiles'}\n  available: {sets}"
        )
    return parse_profile(name, Path(path).read_text(encoding="utf-8"), origin=str(path))
