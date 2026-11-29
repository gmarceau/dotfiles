"""`agent-profile <set>` and `agent-profile off`.

Everything that can fail cheaply (profile parsing, skill and rule conflicts) is
checked before the project is touched. Once work starts, activation stops at
the first failure, and the state file is written in a `finally`, so it always
lists everything installed, even after a failure; `off` relies on that.
"""

import os
import shutil

from plumbum import LocalPath

from agent_profile.engine import SKILL_ROOTS, SkillsEngine
from agent_profile.errors import CLIError, EngineError, SyncError
from agent_profile.profile import load_profile
from agent_profile.state import STATE_FILE, ProfileState, load_state, save_state

RULES_DIR = (".eca", "rules")

CLEANUP_DIRS = sorted(
    {
        "/".join(parts[:depth])
        for parts in (*SKILL_ROOTS, RULES_DIR)
        for depth in range(1, len(parts) + 1)
    },
    key=lambda d: (-d.count("/"), d),
)
"""Dirs `off` removes when left empty, deepest first: .agents/skills, .agents, …"""


def _copy_file(src: LocalPath, dst: LocalPath) -> None:
    shutil.copyfile(src, dst)


def _rel(project: LocalPath, path: LocalPath) -> str:
    return str(path.relative_to(project))


def apply_profile(
    project: LocalPath, home: LocalPath, name: str, engine: SkillsEngine
) -> ProfileState | None:
    """Activate set `name`, first switching off any other active set.

    Returns None, touching nothing, if `name` is already active.
    """
    active = load_state(project)
    if active is not None and active.profile == name:
        return None
    profile = load_profile(home, name)  # before switching anything off
    if active is not None:
        revert_profile(project, active)

    rules_src = home / "rules" / name
    sources = sorted(rules_src.glob("*.md")) if rules_src.is_dir() else []
    rules_dst = project.join(*RULES_DIR)
    targets = [(src, rules_dst / src.name) for src in sources]
    # Refuse to clobber anything already there: agent-skills-cli v1.2.0 merges
    # into an existing skill dir without warning (live-tested).
    skill_dsts = [
        project.join(*parts, entry.skill) for entry in profile.entries for parts in SKILL_ROOTS
    ]
    conflicts = [_rel(project, dst) for dst in skill_dsts if dst.exists()]
    conflicts += [_rel(project, dst) for _, dst in targets if dst.exists()]
    if conflicts:
        raise SyncError(
            "refusing to overwrite files agent-profile does not own:\n"
            + "\n".join(f"  {c}" for c in conflicts)
        )

    installed: list[str] = []
    try:
        for entry in profile.entries:
            copies = [project.join(*parts, entry.skill) for parts in SKILL_ROOTS]
            try:
                engine.install(entry.repo, entry.skill, project)
            except EngineError as e:
                raise SyncError(
                    f"installing {entry.source!r} (line {entry.line}) failed: {e}\n"
                    "run `agent-profile off` to remove what was installed"
                ) from e
            finally:
                # The conflict check proved none of these existed, so whatever
                # is there now (even a partial copy from a failed install) is ours.
                installed += [_rel(project, c) for c in copies if c.exists()]
        if targets:
            rules_dst.mkdir()
        for src, dst in targets:
            _copy_file(src, dst)
            installed.append(_rel(project, dst))
    except OSError as e:
        raise CLIError(
            f"activation failed: {e}\nrun `agent-profile off` to remove what was installed"
        ) from e
    finally:
        state = ProfileState(profile=name, installed=tuple(installed))
        save_state(project, state)
    return state


def _remove(path: LocalPath) -> None:
    p = str(path)
    if os.path.isdir(p) and not os.path.islink(p):
        shutil.rmtree(p)
    elif os.path.lexists(p):
        os.unlink(p)


def revert_profile(project: LocalPath, state: ProfileState) -> None:
    """Delete what `state` lists, then CLEANUP_DIRS that are left empty.

    The state file goes last, so after a failure a re-run resumes.
    """
    try:
        for rel in state.installed:
            _remove(project / rel)
        for rel in CLEANUP_DIRS:
            d = project / rel
            if d.is_dir() and not d.list():
                d.delete()
        (project / STATE_FILE).delete()
    except OSError as e:
        raise CLIError(
            f"could not remove {e.filename or project}: {e.strerror or e}\n"
            f"{STATE_FILE} is kept; fix the cause and re-run `agent-profile off`"
        ) from e
