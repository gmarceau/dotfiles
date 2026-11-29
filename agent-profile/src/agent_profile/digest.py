"""Stable content fingerprints for installed rule files and skill dirs.

`off` compares these against what was recorded at activation to tell whether
the user edited something agent-profile installed.
"""

import hashlib
import os

from plumbum import LocalPath


def _frame(*chunks: bytes) -> bytes:
    """Length-prefix every chunk so bytes can't shift between fields or files."""
    return b"".join(len(c).to_bytes(8, "big") + c for c in chunks)


def content_hash(path: LocalPath) -> str:
    """sha256 over a file's bytes, or over a tree's sorted relative paths + contents.

    Directories are walked without following symlinks; a symlink contributes
    its target string, an empty directory its path, so any visible change to
    the tree (edit, add, delete, rename) changes the hash.
    """
    h = hashlib.sha256()
    root = str(path)
    if os.path.islink(root):
        h.update(_frame(b"L", os.readlink(root).encode()))
        return h.hexdigest()
    if not os.path.isdir(root):
        with open(root, "rb") as f:
            h.update(_frame(b"F", f.read()))
        return h.hexdigest()

    entries: list[tuple[str, bytes, bytes]] = []
    for dirpath, dirnames, filenames in os.walk(root):
        rel_dir = os.path.relpath(dirpath, root)
        for name in dirnames + filenames:
            full = os.path.join(dirpath, name)
            rel = os.path.normpath(os.path.join(rel_dir, name)).replace(os.sep, "/")
            if os.path.islink(full):
                entries.append((rel, b"L", os.readlink(full).encode()))
            elif os.path.isdir(full):
                entries.append((rel, b"D", b""))
            else:
                with open(full, "rb") as f:
                    entries.append((rel, b"F", f.read()))
    for rel, kind, data in sorted(entries):
        h.update(_frame(rel.encode(), kind, data))
    return h.hexdigest()
