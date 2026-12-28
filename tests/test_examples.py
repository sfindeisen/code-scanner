import json
from pathlib import Path

import pytest

from pyvet.cli import scan

EXAMPLES = Path(__file__).parents[1] / "examples"
EXPECTED = json.loads((EXAMPLES / "expected.json").read_text())


def _worst_by_rule(example):
    _, findings = scan(EXAMPLES / example)
    return {f.rule: f.severity.name for f in sorted(findings, key=lambda f: f.severity)}


def _names(*groups):
    return [name for name in EXPECTED if name.split("/")[0] in groups]


def test_every_example_is_listed():
    directories = {path.relative_to(EXAMPLES).as_posix() for path in EXAMPLES.glob("*/*/")}
    assert directories == set(EXPECTED)


@pytest.mark.parametrize("example", _names("honest", "hostile"))
def test_example(example):
    assert _worst_by_rule(example) == EXPECTED[example]


@pytest.mark.xfail(strict=True, reason="known gap: once detected, move it to hostile")
@pytest.mark.parametrize("example", _names("missed"))
def test_missed_example(example):
    assert EXPECTED[example].items() <= _worst_by_rule(example).items()
