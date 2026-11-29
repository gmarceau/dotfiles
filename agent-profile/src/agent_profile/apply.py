"""`agent-profile <set>`: install a profile into a project and record it.

Everything that can fail cheaply (profile parsing, rule conflicts) is checked
before the project is touched. Once work starts, the state file is written in
a `finally`, so it always lists exactly what was created, even after a partial
failure; `agent-profile off` relies on that.
"""

import shutil

from plumbum import LocalPath

from agent_profile.engine import SKILLS_DIR, SkillsEngine
from agent_profile.errors import EngineError, SyncError
from agent_profile.profile import load_profile
from agent_profile.state import ProfileState, load_state, save_state

RULES_DIR = (".eca", "rules")


def _copy_file(src: LocalPath, dst: LocalPath) -> None:
    shutil.copyfile(src, dst)


def _rel(project: LocalPath, path: LocalPath) -> str:
    return str(path.relative_to(project))


def _missing_prefixes(project: LocalPath, parts: tuple[str, ...]) -> list[str]:
    """Each leading sub-path of `parts` that does not exist yet, outermost first."""
    prefixes = ["/".join(parts[:depth]) for depth in range(1, len(parts) + 1)]
    return [p for p in prefixes if not (project / p).exists()]


def apply_profile(
    project: LocalPath, home: LocalPath, name: str, engine: SkillsEngine
) -> ProfileState:
    active = load_state(project)
    if active is not None:
        raise SyncError(
            f"profile {active.profile!r} is already active in {project}; "
            "run `agent-profile off` first"
        )
    profile = load_profile(home, name)

    rules_src = home / "rules" / name
    sources = sorted(rules_src.glob("*.md")) if rules_src.is_dir() else []
    rules_dst = project.join(*RULES_DIR)
    targets = [(src, rules_dst / src.name) for src in sources]
    conflicts = [_rel(project, dst) for _, dst in targets if dst.exists()]
    if conflicts:
        raise SyncError(
            "refusing to overwrite files agent-profile does not own:\n"
            + "\n".join(f"  {c}" for c in conflicts)
        )

    # Dirs that exist afterwards but not now were created by us (or the engine).
    candidate_dirs = _missing_prefixes(project, SKILLS_DIR)
    if targets:
        candidate_dirs += _missing_prefixes(project, RULES_DIR)
    skills: list[str] = []
    copied: list[str] = []
    try:
        for entry in profile.entries:
            try:
                skills += engine.install(entry.source, project)
            except EngineError as e:
                raise SyncError(
                    f"installing {entry.source!r} (line {entry.line}) failed: {e}"
                ) from e
        if targets:
            rules_dst.mkdir()
        for src, dst in targets:
            _copy_file(src, dst)
            copied.append(_rel(project, dst))
    finally:
        state = ProfileState(
            profile=name,
            created_dirs=tuple(d for d in candidate_dirs if (project / d).exists()),
            skills=tuple(dict.fromkeys(skills)),
            rules=tuple(copied),
        )
        save_state(project, state)
    return state
