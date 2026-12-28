from pyvet.report import Finding, Severity, render


def _finding(severity=Severity.HIGH, path="a.py", line=1, excerpt=""):
    return Finding(severity, "rule", path, "message", line, excerpt)


def test_untrusted_text_cannot_control_the_terminal():
    report = "\n".join(render([_finding(path="a\x1b[2J\n\u202e.py", excerpt="\x1b]0;x\x07'\"\x7f\r")]))
    assert report == ("HIGH    a\\x1b[2J\\n\\u202e.py:1  [rule] message\n"
                      "        > \\x1b]0;x\\x07'\"\\x7f")


def test_most_severe_comes_last():
    lines = list(render([_finding(), _finding(Severity.LOW), _finding(Severity.MEDIUM)]))
    assert [line.split()[0] for line in lines] == ["LOW", "MEDIUM", "HIGH"]


def test_repeats_share_a_line():
    assert list(render([_finding(line=n) for n in range(1, 13)])) == [
        "HIGH    a.py:1,2,3,4,5,6,7,8,9,10 (+2 more)  [rule] message"]


def test_excerpt_shows_what_spaces_push_off_screen():
    assert list(render([_finding(excerpt="  x = 1;" + " " * 500 + "evil()")]))[1] == (
        "        > x = 1; evil()")
