import pytest

from pyvet import project
from pyvet.report import Severity
from pyvet.walk import File

HIGH, MEDIUM, LOW = Severity.HIGH, Severity.MEDIUM, Severity.LOW


def _worst(path, data):
    found = [(f.severity, f.rule) for f in project.check(File(path, data))]
    return max(found, default=None)


@pytest.mark.parametrize("path, data, expected", [
    # Files that run by themselves
    ("a.pth", b"import os; os.system('x')\n", (HIGH, "python-startup")),
    ("a.pth", b"# x\x0cimport\tos\n", (HIGH, "python-startup")),
    ("a.pth", b"../src\nimportant\n", None),
    ("lib/sitecustomize.py", b"", (HIGH, "python-startup")),
    ("lib/mysitecustomize.py", b"", None),
    ("setup.py", b"", (LOW, "install-script")),
    ("presetup.py", b"", None),
    ("tests/conftest.py", b"", (LOW, "pytest")),
    ("venv/pyvenv.cfg", b"", (MEDIUM, "bundled-venv")),
    (".git/hooks/pre-commit", b"#!/bin/sh\n", (HIGH, "git-command")),
    (".git/hooks/pre-commit.sample", b"#!/bin/sh\n", None),
    (".git/config", b"[core]\n\tfsmonitor = ./x\n", (HIGH, "git-command")),
    (".git/config", b"[core] SSHCommand=./x\n", (HIGH, "git-command")),
    (".git/modules/a/b/config", b"[include]\n\tpath = x\n", (HIGH, "git-command")),
    (".git/config", b'[remote "origin"]\n\turl = https://x.example/pager\n', None),
    ("data/HEAD", b"ref: refs/heads/master\n", (MEDIUM, "git-command")),
    (".git/HEAD", b"ref: refs/heads/master\n", None),
    (".vscode/tasks.json", b'{"runOn":\n"folderOpen"}', (HIGH, "editor")),
    (".vscode/tasks.json", b"{}", (MEDIUM, "editor")),
    (".vscode/settings.json", b'{"python.defaultInterpreterPath": "./x"}', (MEDIUM, "editor")),
    (".vscode/settings.json", b'{"editor.tabSize": 4}', None),
    (".dir-locals.el", b"((nil . ((eval . (x)))))", (MEDIUM, "editor")),
    (".dir-locals.el", b"((nil . ((fill-column . 80))))", None),
    (".devcontainer/devcontainer.json", b'{"initializeCommand": "x"}', (MEDIUM, "editor")),
    (".devcontainer/devcontainer.json", b'{"postCreateCommand": "x"}', None),
    (".envrc", b"", (MEDIUM, "shell")),
    (".claude/settings.json", b'{"hooks": {}}', (MEDIUM, "ai-agent")),
    (".claude/settings.json", b'{"model": "x"}', None),
    (".mcp.json", b"{}", (MEDIUM, "ai-agent")),
    ("AGENTS.md", b"", (LOW, "ai-agent")),
    # Dependencies
    ("requirements-dev.txt", b"--extra-index-url https://x.example\n", (MEDIUM, "dependency")),
    ("requirements.txt", b"x @ git+https://x.example/x\n", (MEDIUM, "dependency")),
    ("requirements.txt", b"https://x.example/x.tar.gz\n", (MEDIUM, "dependency")),
    ("requirements.txt", b"flask==3.0  # https://x.example\n", None),
    ("pyproject.toml", b"[[tool.uv.index]]\nurl = 'x'\n", (MEDIUM, "dependency")),
    ("pyproject.toml", b"[build-system]\n'backend-path' = ['.']\n", (MEDIUM, "install-script")),
    ("pyproject.toml", b"[build-system]\nrequires = []\n", None),
    ("pyproject.toml", b"[", (MEDIUM, "not-scanned")),
    # Files that are not what they seem
    ("x.pyc", b"\0\0\r\n\1\0\0\0", (HIGH, "bytecode")),
    ("x.pyc", b"\0\0\r\n\0\0\0\0", (MEDIUM, "bytecode")),
    ("x.so.1.2", b"\x7fELF\0", (MEDIUM, "binary-code")),
    ("tool", b"\x7fELF\0", (MEDIUM, "binary-code")),
    ("data.json", b"\x7fELF\0", (HIGH, "disguised")),
    ("fa.woff2", b"require('child_process')", (HIGH, "disguised")),
    ("fa.woff2", b"wOF2\0", None),
    ("a.png", b"\x89PNG\r\n\0", None),
    ("a.png", project.GIT_LFS_POINTER + b"v1\n", None),
    ("a.png", b"", None),
    ("x.py", b"import os\0", (HIGH, "disguised")),
    ("x.whl", b"PK\3\4\0", (MEDIUM, "archive")),
    ("model.pth", b"PK\3\4\0", (MEDIUM, "pickle")),
    ("x.dat", b"\0", (LOW, "opaque")),
    (".git/objects/aa/bb", b"x\1\0", None),
    # Shadowing
    ("json.py", b"", (LOW, "shadowing")),
    ("json/__init__.py", b"", (LOW, "shadowing")),
    ("pkg/json.py", b"", None),
])
def test_rules(path, data, expected):
    assert _worst(path, data) == expected


def test_finding_names_the_line():
    finding, = project.check(File("requirements.txt", b"a\n\n  -i https://x.example\n"))
    assert (finding.line, finding.excerpt) == (3, "  -i https://x.example")


def test_bytecode_is_reported_per_cache_directory():
    paths = [f.path for name in ("a/__pycache__/x.pyc", "a/__pycache__/y.pyc", "z.pyc")
             for f in project.check(File(name, b"\0" * 16))]
    assert paths == ["a/__pycache__/", "a/__pycache__/", "z.pyc"]


def test_truncated_text_is_reported():
    assert [f.rule for f in project.check(File("a.csv", b"1", truncated=True))] == ["not-scanned"]
