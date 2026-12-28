#!/usr/bin/python3 -I
# Debian's own interpreter, isolated (-I): an activated virtualenv, PYTHONPATH
# or the current directory may belong to the project being scanned.

import os.path
import sys

sys.path.insert(0, os.path.dirname(os.path.realpath(__file__)))

import pyvet.cli

if __name__ == "__main__":
    sys.exit(pyvet.cli.main())
