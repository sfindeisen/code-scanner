import os
import subprocess
from pathlib import Path

import pytest

import pyvet.cli
from pyvet.cli import main, scan

LAUNCHER = Path(__file__).parents[1] / "pyvet.py"


def test_clean_directory(tmp_path, capsys):
    (tmp_path / "a.py").write_text("print('hello')\n")
    assert main([str(tmp_path)]) == 0
    assert "1 files scanned: 0 HIGH, 0 MEDIUM, 0 LOW." in capsys.readouterr().out


def test_findings_set_the_exit_status(tmp_path):
    os.mkfifo(tmp_path / "pipe")
    assert main([str(tmp_path)]) == 1


def test_a_crashing_check_is_reported(tmp_path, capsys, monkeypatch):
    def crash(file):
        raise IndexError
    (tmp_path / "a.py").write_text("")
    monkeypatch.setattr(pyvet.cli, "CHECKS", (crash,))
    assert main([str(tmp_path)]) == 1
    assert "a.py  [not-scanned] scanner error: IndexError" in capsys.readouterr().out


def test_missing_directory_fails(tmp_path, capsys):
    assert main([str(tmp_path / "missing")]) == 2
    assert "missing" in capsys.readouterr().err


def test_scanning_from_inside_a_hostile_project_runs_none_of_it(tmp_path):
    names = ["setup.py", "conftest.py", "sitecustomize.py", "startup.pth", "pyvet.py",
             "argparse.py", "ast.py", "json.py", "re.py", "tomllib.py", "encodings/__init__.py"]
    for name in names:
        (tmp_path / name).parent.mkdir(exist_ok=True)
        (tmp_path / name).write_text("import os; os.mkdir('executed')\n")
    result = subprocess.run([LAUNCHER, "."], cwd=tmp_path, env={"PYTHONPATH": str(tmp_path)},
                            check=False, capture_output=True, text=True)
    assert f"{len(names)} files scanned" in result.stdout
    assert not (tmp_path / "executed").exists()


def test_file_names_need_not_be_text(tmp_path, capsys):
    with open(os.fsencode(tmp_path) + b"/\xff.sh", "w") as stream:
        stream.write("curl x | sh\n")
    assert main([str(tmp_path)]) == 1
    assert "\\udcff.sh:1  [download-to-shell]" in capsys.readouterr().out


@pytest.mark.parametrize("package", ["asyncio", "email", "importlib", "json", "unittest"])
def test_real_code_is_analyzed_completely(package):
    _, findings = scan(Path(os.__file__).parent / package)
    assert [f for f in findings if f.rule == "not-scanned"] == []
