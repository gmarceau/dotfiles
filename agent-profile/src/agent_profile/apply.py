"""`agent-profile <set>`: install a profile into a project and record it.

Everything that can fail cheaply (profile parsing, conflicts) is checked
before the project is touched. Once copying starts, the state file is
written in a `finally`, so it always lists exactly what was created.
"""

import shutil

from plumbum import LocalPath

from agent_profile.errors import SyncError
from agent_profile.profile import load_profile
from agent_profile.state import ProfileState, load_state, save_state

RULES_DIR = (".eca", "rules")


def _copy_file(src: LocalPath, dst: LocalPath) -> None:
    shutil.copyfile(src, dst)


def _rel(project: LocalPath, path: LocalPath) -> str:
    return str(path.relative_to(project))


def apply_profile(project: LocalPath, home: LocalPath, name: str) -> ProfileState:
    active = load_state(project)
    if active is not None:
        raise SyncError(
            f"profile {active.profile!r} is already active in {project}; "
            "run `agent-profile off` first"
        )
    load_profile(home, name)  # validates; skills are installed in a later slice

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

    created_dirs: list[str] = []
    copied: list[str] = []
    if not targets:
        state = ProfileState(profile=name)
        save_state(project, state)
        return state
    try:
        for depth in range(1, len(RULES_DIR) + 1):
            d = project.join(*RULES_DIR[:depth])
            if not d.exists():
                d.mkdir()
                created_dirs.append(_rel(project, d))
        for src, dst in targets:
            _copy_file(src, dst)
            copied.append(_rel(project, dst))
    finally:
        state = ProfileState(
            profile=name, created_dirs=tuple(created_dirs), rules=tuple(copied)
        )
        save_state(project, state)
    return state
