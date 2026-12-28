"""The samples are inert: they are parsed, never run."""

import json

import pytest

from pyvet import source
from pyvet.report import Severity
from pyvet.walk import File

HIGH, MEDIUM, LOW = Severity.HIGH, Severity.MEDIUM, Severity.LOW


def _check(code, path="a.py"):
    return list(source.check(File(path, code if isinstance(code, bytes) else code.encode())))


def _worst(code, path="a.py"):
    return max(((f.severity, f.rule) for f in _check(code, path)), default=None)


@pytest.mark.parametrize("code", [
    "import base64\nexec(base64.b64decode(x))",
    "from base64 import b64decode as d\neval(d(x))",
    "from zlib import *\nexec(decompress(x))",
    "import base64\na = base64.b64decode(x)\nb = a\nc = b\nexec(c)",
    "c = b\nb = a\na = bytes.fromhex(x)\nexec(c)",
    "import zlib\ndef f():\n  return zlib.decompress(x)\nexec(f())",
    "import marshal\nexec(marshal.loads(x))",
    "exec(''.join(map(chr, x)))",
    "e = exec\ne(bytes.fromhex(x))",
    "import builtins as b\nb.exec(bytes.fromhex(x))",
    "getattr(__builtins__, 'exec')(bytes.fromhex(x))",
    "__import__('os').system(bytes.fromhex(x))",
    "import importlib\nimportlib.import_module('subprocess').run(bytes.fromhex(x))",
    "def unused():\n  exec = print\nexec(bytes.fromhex(x))",
    "import os\nimport json as os\nos.system(bytes.fromhex(x))",
    "import os, threading\nthreading.Thread(target=os.system, args=(bytes.fromhex(x),))",
    "import requests\nexec(requests.get(u).text)",
    "from urllib.request import urlopen\nwith urlopen(u) as r:\n  exec(r.read())",
    "import socket\ns = socket.socket()\nexec(s.recv(9))",
    "import subprocess, requests\nif (r := requests.get(u)):\n  subprocess.run(r.text)",
])
def test_running_decoded_or_downloaded_data_is_high(code):
    assert _worst(code) == (HIGH, "hidden-code")


@pytest.mark.parametrize("code, expected", [
    ("exec(x)", (MEDIUM, "dynamic-code")),
    ("list(map(eval, x))", (MEDIUM, "dynamic-code")),
    ("import os\ngetattr(os, 'sys' + 'tem')(x)", (MEDIUM, "obfuscation")),
    ("import os\nos.__dict__[x](y)", (MEDIUM, "obfuscation")),
    ("x = '" + "QUJD" * 250 + "'", (MEDIUM, "encoded-data")),
    ("x = '''" + ("QUJD" * 19 + "\n") * 14 + "'''", (MEDIUM, "encoded-data")),
    ("x = b'" + "\\x80\\x01" * 500 + "'", (MEDIUM, "encoded-data")),
    ("x = '\\x2essh'", (MEDIUM, "credentials")),
    ("x = 'curl x' ' | sh'", (HIGH, "download-to-shell")),
    ("# coding: utf-7\nx = 1", (MEDIUM, "hidden-text")),
    ("import importlib\nimportlib.import_module(x)", (LOW, "import")),
    ("import subprocess\nsubprocess.run(['ls'])", (MEDIUM, "import-time")),
    ("import requests\nclass A:\n  x = requests.get(u)", (MEDIUM, "import-time")),
    ("import os\nif x:\n  pass\nelse:\n  os.system(x)", (MEDIUM, "import-time")),
    ("import os\nif __name__ != '__main__':\n  os.system(x)", (MEDIUM, "import-time")),
    ("import os\ndef f(x=os.system(y)): pass", (MEDIUM, "import-time")),
    ("import os\nif __name__ == '__main__':\n  os.system(x)", (LOW, "process")),
    ("import os\ndef f():\n  os.system(x)", (LOW, "process")),
    ("import requests\nf = lambda: requests.get(u)", (LOW, "network")),
    ("import ctypes\nctypes.CDLL(x)", (LOW, "native")),
    ("import pickle\npickle.load(x)", (LOW, "unpickle")),
])
def test_other_findings(code, expected):
    assert _worst(code) == expected


@pytest.mark.parametrize("code", [
    "import base64\nx = base64.b64decode(y)",
    "import re\nre.compile(x)",
    "model.eval()",
    "import pickle\npickle.dumps(x)",
    "import os\nos.path.join(x)\ngetattr(os, 'getcwd')()",
    "import types\nisinstance(x, types.FunctionType)",
    "requests = []\nrequests.append(x)",
    "from .subprocess import run\nrun(x)",
    "x = '''" + "word " * 300 + "'''",
    "x = '''" + "word\n" * 300 + "'''",
    "# coding: iso-8859-2\nx = 1",
])
def test_harmless_code_has_no_finding(code):
    assert _check(code) == []


def test_install_scripts_are_held_to_a_stricter_standard():
    assert _worst("import requests\nrequests.get(u)", "setup.py") == (HIGH, "install-script")
    assert _worst("import os\nos.system('make')", "setup.py") == (MEDIUM, "install-script")


@pytest.mark.parametrize("code", [
    "print 'Python 2'", "(" * 5000, "-" * 100_000 + "1", "x = " + "a." * 50_000 + "b",
    "# coding: nonsense\nx = 1"])
def test_unparsable_code_is_reported(code):
    assert _worst(code) == (MEDIUM, "not-scanned")


def test_finding_names_the_line_despite_form_feeds():
    finding, = _check("\x0c\r\nx = 1\r\nexec(x)\r\n")
    assert (finding.line, finding.excerpt) == (3, "exec(x)")


def test_line_numbers_beyond_the_visible_text():
    # In UTF-7, "+AAo-" is a line break that the raw text does not show.
    assert (MEDIUM, 3) in {(f.severity, f.line) for f in
                           _check("# coding: utf-7\nx = 1+AAo-exec(x)")}


def test_script_without_suffix():
    assert _worst("#!/usr/bin/env python3\nexec(x)", "bin/tool") == (MEDIUM, "dynamic-code")
    assert _check("#!/bin/sh\nexec(x)", "bin/tool") == []


def test_notebook():
    cells = [{"cell_type": "markdown", "source": ["exec(x)"]},
             {"cell_type": "code", "source": ["if x:\n", "  !ls\n", "%time\n", "exec(x)"]},
             {"cell_type": "code", "source": "%%bash\nls | wc"}]
    finding, = _check(json.dumps({"cells": cells}), "a.ipynb")
    assert (finding.path, finding.line, finding.rule) == ("a.ipynb[2]", 4, "dynamic-code")


@pytest.mark.parametrize("notebook", [
    "", "{}", "[]", "null", '{"cells": [1]}', '{"cells": [{"cell_type": "code"}]}',
    '{"cells": [{"cell_type": "code", "source": [1]}]}', "[" * 100_000])
def test_malformed_notebook_is_reported(notebook):
    assert _worst(notebook, "a.ipynb") == (MEDIUM, "not-scanned")


def test_many_rebindings_stay_fast():
    _check("\n".join(["import os", "a = os"] + ["a = a.path", "a = a.x"] * 5000))
    _check("\n".join(f"a{n} = a{n + 1}" for n in range(20_000)) + "\na20000 = chr(1)\nexec(a0)")
