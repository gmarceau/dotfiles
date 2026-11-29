import pytest
from plumbum import LocalPath

from agent_profile.errors import CLIError, ConfigError
from agent_profile.profile import ProfileEntry, load_profile, parse_profile


def _home(tmp: LocalPath, **profiles: str) -> LocalPath:
    (tmp / "profiles").mkdir()
    for name, text in profiles.items():
        (tmp / "profiles" / f"{name}.profile").write(text)
    return tmp


def test_comments_and_blank_lines_are_ignored() -> None:
    profile = parse_profile(
        "demo",
        "# heading comment\n"
        "\n"
        "   \n"
        "owner/repo   # trailing comment\n"
        "  # indented comment\n"
        "other/repo\n",
    )
    assert profile.name == "demo"
    assert [(e.line, e.source) for e in profile.entries] == [
        (4, "owner/repo"),
        (6, "other/repo"),
    ]


def test_hash_inside_a_source_is_not_a_comment() -> None:
    # `owner/repo#dev` must not silently install the default branch of owner/repo;
    # git refs do not work in agent-skills-cli v1.2.0, so it is rejected.
    with pytest.raises(ConfigError) as excinfo:
        parse_profile("demo", "owner/repo#dev\n")
    assert "owner/repo#dev" in str(excinfo.value)


def test_entry_model() -> None:
    (entry,) = parse_profile("demo", "owner/repo@skill\n").entries
    assert entry == ProfileEntry(line=1, source="owner/repo@skill", kind="github")


@pytest.mark.parametrize(
    ("source", "kind"),
    [
        ("vercel-labs/agent-skills", "github"),
        ("vercel-labs/agent-skills@react-best-practices", "github"),
        ("my.org/repo_name", "github"),
        ("@facebook/verify", "marketplace"),
        ("@anthropics/xlsx", "marketplace"),
        ("npm:skills-pack", "npm"),
        ("npm:@company/skills", "npm"),
        ("npm:@company/skills@1.1.2", "npm"),
        ("https://gitlab.com/org/repo", "git"),
        ("git@github.com:team/private-repo.git", "git"),
    ],
)
def test_valid_source_forms(source: str, kind: str) -> None:
    (entry,) = parse_profile("demo", source + "\n").entries
    assert (entry.source, entry.kind) == (source, kind)


@pytest.mark.parametrize(
    "bad",
    [
        "just-a-name",  # bare word: neither repo nor marketplace slug
        "acme--weather",  # MCP marketplace slug: not a skill source
        "./local/dir",  # local dirs are not shareable
        "/abs/dir",
        "owner/repo/extra",
        "owner/repo@",
        "owner/repo#dev",  # git refs do not work in agent-skills-cli v1.2.0
        "owner/repo#v1.2@skill-name",
        "@scope",
        "npm:",
        "owner/repo extra-token",
        "http://insecure.example/repo",
    ],
)
def test_malformed_line_reports_line_number(bad: str) -> None:
    with pytest.raises(ConfigError) as excinfo:
        parse_profile("demo", "# ok\nowner/repo\n" + bad + "\n")
    message = str(excinfo.value)
    assert "line 3" in message
    assert bad.split()[0] in message


def test_empty_profile_is_rejected() -> None:
    with pytest.raises(ConfigError) as excinfo:
        parse_profile("demo", "# only comments\n\n")
    assert "no sources" in str(excinfo.value)


def test_load_profile_reads_from_home(tmp: LocalPath) -> None:
    home = _home(tmp, ambitious="owner/repo\n@facebook/verify\n")
    profile = load_profile(home, "ambitious")
    assert [e.source for e in profile.entries] == ["owner/repo", "@facebook/verify"]


def test_unknown_set_lists_available_sets(tmp: LocalPath) -> None:
    home = _home(tmp, conservative="a/b\n", ambitious="c/d\n")
    with pytest.raises(ConfigError) as excinfo:
        load_profile(home, "wild")
    message = str(excinfo.value)
    assert "wild" in message
    assert "ambitious, conservative" in message


def test_unknown_set_with_no_profiles_at_all(tmp: LocalPath) -> None:
    with pytest.raises(ConfigError) as excinfo:
        load_profile(tmp, "wild")
    assert "(none)" in str(excinfo.value)


@pytest.mark.parametrize("name", ["../escape", "a/b", "", ".hidden", "Has Space"])
def test_set_names_cannot_escape_profiles_dir(tmp: LocalPath, name: str) -> None:
    _home(tmp, ok="a/b\n")
    with pytest.raises(ConfigError):
        load_profile(tmp, name)


def test_config_error_is_a_cli_error() -> None:
    assert issubclass(ConfigError, CLIError)
