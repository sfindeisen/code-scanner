"""Count the words in the given files."""

import sys
from pathlib import Path


def count_words(path):
    return len(Path(path).read_text(encoding="utf-8").split())


if __name__ == "__main__":
    for name in sys.argv[1:]:
        print(count_words(name), name)
