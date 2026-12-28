import os
import os.path
import stat
from dataclasses import dataclass

from pyvet.report import Finding, Severity

MAX_BYTES = 10 * 1024 * 1024


@dataclass(frozen=True)
class File:
    path: str           # relative to the scanned directory
    data: bytes         # at most MAX_BYTES
    truncated: bool = False

    @property
    def name(self):
        return os.path.basename(self.path)

    @property
    def suffix(self):
        return os.path.splitext(self.path)[1].lower()

    @property
    def is_text(self):
        return b"\0" not in self.data

    @property
    def text(self):
        return self.data.decode("utf-8", "replace")


def _read(root, path):
    # O_NONBLOCK: opening a FIFO must not hang.
    fd = os.open(os.path.join(root, path), os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK)
    with open(fd, "rb") as stream:
        if not stat.S_ISREG(os.fstat(fd).st_mode):
            raise OSError("not a regular file")
        data = stream.read(MAX_BYTES + 1)
    return File(path, data[:MAX_BYTES], len(data) > MAX_BYTES)


def _check_symlink(root, path):
    target = os.path.realpath(os.path.join(root, path))
    if os.path.commonpath([root, target]) != root:
        yield Finding(Severity.MEDIUM, "symlink", path,
                      "points outside the project", excerpt=target)


def walk(root):
    """Yield a File for each regular file below root, and a Finding for whatever
    could not be read. Symlinks are never followed."""
    root = os.path.realpath(root)
    pending = [""]
    while pending:
        directory = pending.pop()
        try:
            with os.scandir(os.path.join(root, directory)) as entries:
                entries = sorted(entries, key=lambda entry: entry.name)
        except OSError as error:
            if not directory:
                raise
            yield Finding(Severity.MEDIUM, "not-scanned", directory, error.strerror)
            continue
        for entry in entries:
            path = os.path.join(directory, entry.name)
            try:
                if entry.is_symlink():
                    yield from _check_symlink(root, path)
                elif entry.is_dir(follow_symlinks=False):
                    pending.append(path)
                elif entry.is_file(follow_symlinks=False):
                    yield _read(root, path)
                else:
                    yield Finding(Severity.MEDIUM, "not-scanned", path,
                                  "device, socket or FIFO")
            except OSError as error:
                yield Finding(Severity.MEDIUM, "not-scanned", path,
                              error.strerror or str(error))
