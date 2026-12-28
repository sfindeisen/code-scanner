import os
import subprocess
from pathlib import Path

import pyvet.cli
from pyvet.cli import main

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


def test_a_scan_from_inside_the_project_does_not_import_its_modules(tmp_path):
    (tmp_path / "argparse.py").write_text("open('executed', 'w')\n")
    subprocess.run([LAUNCHER, "."], cwd=tmp_path,
                   env={"PYTHONPATH": str(tmp_path)}, check=True, capture_output=True)
    assert [p.name for p in tmp_path.iterdir()] == ["argparse.py"]
