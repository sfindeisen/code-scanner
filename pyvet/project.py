"""Rules for files that run by themselves, or are not what they seem."""

import re
import sys
import tomllib
from dataclasses import dataclass

from pyvet.report import Finding, Severity

GIT_LFS_POINTER = b"version https://git-lfs.github.com/spec/"
EXECUTABLE_MAGIC = (b"\x7fELF", b"MZ", b"\xcf\xfa\xed\xfe", b"\xca\xfe\xba\xbe")
MEDIA_MAGIC = (b"\x89PNG", b"\xff\xd8\xff", b"GIF8", b"RIFF", b"BM", b"\0\0\1\0", b"wOFF", b"wOF2",
               b"\0\1\0\0", b"OTTO", b"true", b"ttcf")
MEDIA_SUFFIXES = {".png", ".jpg", ".jpeg", ".gif", ".webp", ".bmp", ".ico", ".woff", ".woff2",
                  ".ttf", ".otf"}
EXECUTABLE_NAME = re.compile(
    r"^[^.]{1,255}$|\.(?:so(?:\.[0-9]{1,9}){0,4}|pyd|dll|exe|dylib|o|a|bin)$", re.IGNORECASE)
ARCHIVE_SUFFIXES = {".zip", ".whl", ".egg", ".pyz", ".tar", ".gz", ".tgz", ".bz2", ".xz", ".zst",
                    ".7z", ".rar", ".deb", ".rpm", ".jar", ".iso", ".appimage"}
PICKLE_SUFFIXES = {".pkl", ".pickle", ".joblib", ".pt", ".pth", ".ckpt"}
SCRIPT_SUFFIXES = {".py", ".pyw", ".pyx", ".sh", ".bash", ".js", ".pl", ".rb"}
TOP_LEVEL_MODULE = re.compile(r"^([^/.]{1,255})(?:/__init__)?\.py$")

GIT_HOOK = re.compile(r"(?:^|/)\.git/(?:modules/.{1,500}/)?hooks/[^/.]{1,100}$")
GIT_CONFIG = re.compile(r"(?:^|/)\.git/(?:modules/.{1,500}/)?config(?:\.worktree)?$")
GIT_CONFIG_COMMAND = re.compile(
    r"(?:^|\])[ \t]*(?:fsmonitor|hookspath|sshcommand|askpass|gitproxy|pager|editor|textconv"
    r"|clean|smudge|process|external|helper|driver)[ \t]*="
    r"|^[ \t]*\[(?:include|includeif|alias)\b", re.IGNORECASE)
GIT_HEAD = re.compile(r"^(?!(?:.{0,1000}/)?\.git/)(?:.{1,1000}/)?HEAD$")
GIT_REF = re.compile(r"^ref: refs/")

PTH = re.compile(r"\.pth$")
PTH_IMPORT = re.compile(r"^import[ \t]")
STARTUP_MODULE = re.compile(r"(?:^|/)(?:site|user)customize\.py$")
INSTALL_SCRIPT = re.compile(r"(?:^|/)(?:setup|hatch_build)\.py$")
PYTEST_CONFTEST = re.compile(r"(?:^|/)conftest\.py$")
VENV = re.compile(r"(?:^|/)pyvenv\.cfg$")

DIRENV = re.compile(r"(?:^|/)\.envrc$")
DIR_LOCALS = re.compile(r"(?:^|/)\.dir-locals(?:-2)?\.el$")
ELISP_EVAL = re.compile(r"\beval\b")
VSCODE_TASKS = re.compile(r"(?:^|/)\.vscode/tasks\.json$")
FOLDER_OPEN = re.compile(r"\bfolderOpen\b")
VSCODE_SETTINGS = re.compile(r"(?:^|/)(?:\.vscode/settings\.json|[^/]{1,250}\.code-workspace)$")
VSCODE_PROGRAM = re.compile(
    r"\b(?:defaultInterpreterPath|pythonPath|envFile|automationProfile"
    r"|terminal\.integrated\.(?:env|profiles))\b")
DEVCONTAINER = re.compile(r"(?:^|/)\.?devcontainer\.json$")
HOST_COMMAND = re.compile(r"\binitializeCommand\b")
AGENT_SETTINGS = re.compile(r"(?:^|/)\.claude/settings(?:\.local)?\.json$")
AGENT_HOOKS = re.compile(r"\bhooks\b")
AGENT_SERVERS = re.compile(r"(?:^|/)\.?mcp\.json$")
AGENT_INSTRUCTIONS = re.compile(
    r"(?:^|/)(?:AGENTS\.md|CLAUDE\.md|GEMINI\.md|\.cursorrules|copilot-instructions\.md)$")

DEPENDENCIES = re.compile(
    r"(?:^|/)(?:[^/]{0,100}(?:requirements|constraints)[^/]{0,100}\.(?:txt|in)"
    r"|requirements/[^/]{1,250}\.(?:txt|in)|pyproject\.toml|setup\.cfg|setup\.py|Pipfile"
    r"|uv\.toml|pip\.conf|environment\.ya?ml)$")
CUSTOM_INDEX = re.compile(
    r"^[ \t]*(?:-i|-f|--(?:extra-)?index-url|--find-links|--trusted-host)[ \t=]"
    r"|^[ \t]*(?:extra-)?index-url[ \t]*="
    r"|^[ \t]*\[\[tool\.(?:poetry\.source|uv\.index|pdm\.source)\]\]")
DIRECT_URL = re.compile(
    r"\bgit\+(?:https?|ssh|git|file)://|@[ \t]{0,20}(?:https?|file)://"
    r"|^[ \t]*(?:-e[ \t]{1,20})?https?://")


@dataclass(frozen=True)
class FileRule:
    name: str
    severity: Severity
    message: str
    path: re.Pattern
    content: re.Pattern | None = None   # searched line by line; None: the file's presence is enough


HIGH, MEDIUM, LOW = Severity.HIGH, Severity.MEDIUM, Severity.LOW
RULES = (
    FileRule("python-startup", HIGH, "runs at every start of Python, once in site-packages",
             PTH, PTH_IMPORT),
    FileRule("python-startup", HIGH, "runs at every start of Python that finds it",
             STARTUP_MODULE),
    FileRule("install-script", LOW, "runs when pip builds or installs the project",
             INSTALL_SCRIPT),
    FileRule("pytest", LOW, "runs when pytest starts", PYTEST_CONFTEST),
    FileRule("bundled-venv", MEDIUM, "ready-made virtualenv: delete it and create your own", VENV),
    FileRule("git-command", HIGH, "git hook: runs on git commands", GIT_HOOK),
    FileRule("git-command", HIGH, "git configuration that can run programs",
             GIT_CONFIG, GIT_CONFIG_COMMAND),
    FileRule("git-command", MEDIUM, "hidden git repository: its configuration can run programs",
             GIT_HEAD, GIT_REF),
    FileRule("editor", HIGH, "VS Code task that runs when the folder is opened",
             VSCODE_TASKS, FOLDER_OPEN),
    FileRule("editor", MEDIUM, "VS Code tasks: read them before opening the folder",
             VSCODE_TASKS),
    FileRule("editor", MEDIUM, "VS Code settings that choose programs or their environment",
             VSCODE_SETTINGS, VSCODE_PROGRAM),
    FileRule("editor", MEDIUM, "Emacs directory variables that evaluate code",
             DIR_LOCALS, ELISP_EVAL),
    FileRule("editor", MEDIUM, "dev container command that runs on the host",
             DEVCONTAINER, HOST_COMMAND),
    FileRule("shell", MEDIUM, "direnv runs it on entering the directory, once allowed", DIRENV),
    FileRule("ai-agent", MEDIUM, "AI agent hooks: commands run by the agent",
             AGENT_SETTINGS, AGENT_HOOKS),
    FileRule("ai-agent", MEDIUM, "servers that an AI agent may start", AGENT_SERVERS),
    FileRule("ai-agent", LOW, "instructions that an AI agent would follow", AGENT_INSTRUCTIONS),
    FileRule("dependency", MEDIUM, "packages may come from an index other than PyPI",
             DEPENDENCIES, CUSTOM_INDEX),
    FileRule("dependency", MEDIUM, "dependency fetched from a URL, not from PyPI",
             DEPENDENCIES, DIRECT_URL),
)


def _check_rules(file):
    # splitlines: Python splits .pth files at more characters than "\n".
    lines = file.text.splitlines() if file.is_text else []
    for rule in RULES:
        if not rule.path.search(file.path):
            continue
        if rule.content is None:
            yield Finding(rule.severity, rule.name, file.path, rule.message)
            continue
        for number, line in enumerate(lines, 1):
            if rule.content.search(line):
                yield Finding(rule.severity, rule.name, file.path, rule.message, number, line)


def _check_build_backend(file):
    if file.name != "pyproject.toml":
        return
    try:
        build = tomllib.loads(file.data.decode()).get("build-system", {})
    except (ValueError, RecursionError) as error:
        yield Finding(MEDIUM, "not-scanned", file.path, f"invalid TOML: {type(error).__name__}")
        return
    if isinstance(build, dict) and "backend-path" in build:
        yield Finding(MEDIUM, "install-script", file.path,
                      "build backend inside the project: runs when pip installs it")


def _check_bytecode(file):
    # Header: 4 bytes of magic number, then flags. 1 means that Python loads the
    # file without ever comparing it with the source.
    if file.data[4:8] == b"\1\0\0\0":
        yield Finding(HIGH, "bytecode", file.path,
                      "Python would run it even if it differs from the source")
    else:
        # One finding per __pycache__: projects can have hundreds of these files.
        head, cache, _ = file.path.rpartition("__pycache__/")
        yield Finding(MEDIUM, "bytecode", head + cache or file.path,
                      "Python may run it instead of the source: delete it")


def _check_type(file):
    """Compare what a file is with what its name says."""
    if file.suffix in {".pyc", ".pyo"}:
        yield from _check_bytecode(file)
    elif file.data.startswith(EXECUTABLE_MAGIC) and not file.is_text:
        if EXECUTABLE_NAME.search(file.name):
            yield Finding(MEDIUM, "binary-code", file.path, "machine code: not analyzed")
        else:
            yield Finding(HIGH, "disguised", file.path, "machine code under a misleading name")
    elif file.suffix in ARCHIVE_SUFFIXES:
        yield Finding(MEDIUM, "archive", file.path,
                      "not analyzed: unpack it and scan the contents")
    elif file.suffix in PICKLE_SUFFIXES and not file.is_text:
        yield Finding(MEDIUM, "pickle", file.path, "may run code when loaded: not analyzed")
    elif file.suffix in MEDIA_SUFFIXES:
        if file.data and not file.data.startswith((*MEDIA_MAGIC, GIT_LFS_POINTER)):
            yield Finding(HIGH if file.is_text else MEDIUM, "disguised", file.path,
                          "not the image or font that its name says")
    elif not file.is_text:
        if file.suffix in SCRIPT_SUFFIXES or file.data.startswith(b"#!"):
            yield Finding(HIGH, "disguised", file.path, "script with NUL bytes: not analyzed")
        elif "/.git/" not in f"/{file.path}":   # git's own files are all opaque
            yield Finding(LOW, "opaque", file.path, "binary data: not analyzed")


def _check_shadowing(file):
    match = TOP_LEVEL_MODULE.search(file.path)
    if match and match[1] in sys.stdlib_module_names:
        yield Finding(LOW, "shadowing", file.path,
                      "replaces a standard library module for scripts beside it")


def check(file):
    if file.truncated and file.is_text:
        yield Finding(MEDIUM, "not-scanned", file.path, "too large: only its start was scanned")
    yield from _check_rules(file)
    yield from _check_build_backend(file)
    yield from _check_type(file)
    yield from _check_shadowing(file)
