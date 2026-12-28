import os

import pyvet.walk
from pyvet.report import Finding
from pyvet.walk import File, walk


def _split(root):
    items = list(walk(root))
    return ({i.path: i for i in items if isinstance(i, File)},
            {i.path: i for i in items if isinstance(i, Finding)})


def test_reads_nested_and_hidden_files(tmp_path):
    (tmp_path / "a" / ".b").mkdir(parents=True)
    (tmp_path / "a" / ".b" / "c.py").write_text("x")
    files, findings = _split(tmp_path)
    assert files["a/.b/c.py"].data == b"x"
    assert not findings


def test_symlinks_are_not_followed_and_escapes_reported(tmp_path):
    root = tmp_path / "project"
    root.mkdir()
    (tmp_path / "secret").write_text("secret")
    (root / "loop").symlink_to(root)
    (root / "out").symlink_to(tmp_path / "secret")
    files, findings = _split(root)
    assert not files
    assert list(findings) == ["out"]


def test_fifo_is_reported_and_does_not_hang(tmp_path):
    os.mkfifo(tmp_path / "pipe")
    files, findings = _split(tmp_path)
    assert not files
    assert findings["pipe"].rule == "not-scanned"


def test_unreadable_file_is_reported(tmp_path, monkeypatch):
    def fail(root, path):
        raise PermissionError(13, "Permission denied")
    (tmp_path / "x").write_text("x")
    monkeypatch.setattr(pyvet.walk, "_read", fail)
    assert _split(tmp_path)[1]["x"].message == "Permission denied"


def test_large_file_is_truncated(tmp_path, monkeypatch):
    monkeypatch.setattr(pyvet.walk, "MAX_BYTES", 3)
    (tmp_path / "fits").write_text("abc")
    (tmp_path / "large").write_text("abcd")
    files, _ = _split(tmp_path)
    assert not files["fits"].truncated
    assert files["large"].truncated and files["large"].data == b"abc"
