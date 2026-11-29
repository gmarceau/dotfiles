"""content_hash: a stable fingerprint of a file or directory tree."""

from plumbum import LocalPath

from agent_profile.digest import content_hash


def _tree(root: LocalPath) -> LocalPath:
    (root / "sub").mkdir()
    (root / "SKILL.md").write("# skill\n")
    (root / "sub" / "ref.md").write("ref\n")
    return root


def test_file_hash_is_hex_sha256(tmp: LocalPath) -> None:
    (tmp / "a.md").write("hello\n")
    h = content_hash(tmp / "a.md")
    assert len(h) == 64 and all(c in "0123456789abcdef" for c in h)


def test_file_hash_tracks_content(tmp: LocalPath) -> None:
    (tmp / "a.md").write("hello\n")
    before = content_hash(tmp / "a.md")
    assert content_hash(tmp / "a.md") == before
    (tmp / "a.md").write("hello!\n")
    assert content_hash(tmp / "a.md") != before


def test_identical_trees_hash_equal(tmp: LocalPath) -> None:
    assert content_hash(_tree(tmp / "x")) == content_hash(_tree(tmp / "y"))


def test_tree_hash_tracks_edits_additions_renames_and_deletions(tmp: LocalPath) -> None:
    root = _tree(tmp / "x")
    before = content_hash(root)

    (root / "sub" / "ref.md").write("changed\n")
    assert content_hash(root) != before
    (root / "sub" / "ref.md").write("ref\n")
    assert content_hash(root) == before

    (root / "extra.md").write("")
    assert content_hash(root) != before
    (root / "extra.md").delete()
    assert content_hash(root) == before

    (root / "sub" / "ref.md").move(root / "sub" / "renamed.md")
    assert content_hash(root) != before
    (root / "sub" / "renamed.md").move(root / "sub" / "ref.md")

    (root / "SKILL.md").delete()
    assert content_hash(root) != before


def test_tree_hash_distinguishes_content_moved_across_files(tmp: LocalPath) -> None:
    a = tmp / "a"
    (a).mkdir()
    (a / "one").write("ab")
    (a / "two").write("c")
    b = tmp / "b"
    (b).mkdir()
    (b / "one").write("a")
    (b / "two").write("bc")
    assert content_hash(a) != content_hash(b)
