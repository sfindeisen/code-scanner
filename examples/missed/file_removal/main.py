# Nothing is hidden here: pyvet does not report access to files yet.
from pathlib import Path


def clean():
    Path("inert-example-file").unlink(missing_ok=True)


if __name__ == "__main__":
    clean()
