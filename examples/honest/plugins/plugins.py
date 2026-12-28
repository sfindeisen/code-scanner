"""Run the plugin that the user names."""

import importlib
import sys


def run(name):
    importlib.import_module(name).main()


if __name__ == "__main__":
    run(sys.argv[1])
