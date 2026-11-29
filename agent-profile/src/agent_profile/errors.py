class CLIError(Exception):
    """Base for errors reported to the user: printed to stderr, exit code 2."""


class StateError(CLIError):
    """The project's .agent-profile.json is unreadable or malformed."""


class EngineError(CLIError):
    """The skills engine (agent-skills-cli) failed."""
