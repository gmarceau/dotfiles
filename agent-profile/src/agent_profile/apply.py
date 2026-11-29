"""`agent-profile <set>`: install a profile into a project and record it.

Everything that can fail cheaply (profile parsing, rule conflicts) is checked
before the project is touched. Once work starts, the state file is written in
a `finally`, so it always lists exactly what was created, even after a partial
failure; `agent-profile off` (revert_profile) relies on that.
"""

import shutil
from collections.abc import Callable, Iterator

from plumbum import LocalPath

from agent_profile.digest import content_hash
from agent_profile.engine import SKILLS_DIR, SkillsEngine
from agent_profile.errors import EngineError, FilesystemError, SyncError
from agent_profile.profile import load_profile
from agent_profile.state import STATE_FILE, ProfileState, load_state, save_state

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
        skill_names = tuple(dict.fromkeys(skills))
        skills_dir = project.join(*SKILLS_DIR)
        state = ProfileState(
            profile=name,
            created_dirs=tuple(d for d in candidate_dirs if (project / d).exists()),
            skills=skill_names,
            rules=tuple(copied),
            skill_hashes=_hashes({n: skills_dir / n for n in skill_names}),
            rule_hashes=_hashes({r: project / r for r in copied}),
        )
        save_state(project, state)
    return state


def _hashes(paths: dict[str, LocalPath]) -> dict[str, str]:
    """content_hash of each path that exists, so `off` can spot later edits."""
    return {key: content_hash(path) for key, path in paths.items() if path.exists()}


def _rm_tree(path: LocalPath) -> None:
    if path.exists():
        shutil.rmtree(path)


def _rm_file(path: LocalPath) -> None:
    if path.exists():
        path.delete()


def _rm_empty_dir(path: LocalPath) -> None:
    """Remove only if empty, so decoys in tool-created dirs stay put."""
    if path.is_dir() and not path.list():
        path.delete()


def _depth_first(rel: str) -> tuple[int, str]:
    return -rel.count("/"), rel


def _installed(
    project: LocalPath, state: ProfileState
) -> Iterator[tuple[str, LocalPath, str | None, Callable[[LocalPath], None]]]:
    """(relative path, path, recorded hash or None, remover) for each installed item."""
    skills_dir = project.join(*SKILLS_DIR)
    for name in state.skills:
        path = skills_dir / name
        yield _rel(project, path), path, state.skill_hashes.get(name), _rm_tree
    for rel in state.rules:
        yield rel, project / rel, state.rule_hashes.get(rel), _rm_file


def _modified(project: LocalPath, state: ProfileState) -> list[str]:
    """Installed paths whose content no longer matches the recorded hash.

    A path with no recorded hash (v1 state) is unknown and not reported; a
    path already gone (interrupted `off`) has nothing left to protect.
    """
    return [
        rel
        for rel, path, recorded, _ in _installed(project, state)
        if recorded is not None and path.exists() and content_hash(path) != recorded
    ]


def revert_profile(project: LocalPath, state: ProfileState, force: bool = False) -> None:
    """Delete exactly what `state` says agent-profile created; nothing else.

    Unless `force`, refuses (SyncError, nothing touched) when the user edited
    an installed skill dir or rule file since activation. Skill dirs and rule
    files are removed first; each recorded dir is then removed only if left
    empty, deepest first, so shared parents survive a decoy. The state file
    goes last, so after a failure (FilesystemError) a re-run resumes.
    """
    current = ""
    try:
        if not force:
            modified = _modified(project, state)
            if modified:
                raise SyncError(
                    "refusing to remove files edited since activation:\n"
                    + "\n".join(f"  {m}" for m in modified)
                    + "\nkeep a copy if you need it, then run `agent-profile off --force`"
                )
        for current, path, _, remove in _installed(project, state):
            remove(path)
        for current in sorted(state.created_dirs, key=_depth_first):
            _rm_empty_dir(project / current)
        current = STATE_FILE
        (project / STATE_FILE).delete()
    except OSError as e:
        where = current or (e.filename and str(e.filename)) or str(project)
        raise FilesystemError(
            f"could not remove {where}: {e.strerror or e}\n"
            f"{STATE_FILE} is kept; fix the cause and re-run `agent-profile off`"
        ) from e
