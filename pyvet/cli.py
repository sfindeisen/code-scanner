import argparse
import signal
import sys

from pyvet import project, source, text
from pyvet.report import Finding, Severity, render
from pyvet.walk import walk

CHECKS = (project.check, text.check, source.check)


def build_parser():
    parser = argparse.ArgumentParser(
        prog="pyvet",
        description="Look for signs of malicious code in a Python project, without running it.",
        epilog="Exit status: 0 nothing above LOW found, 1 findings to review, 2 scan failed. "
               "A clean report does not prove that the project is safe.")
    parser.add_argument("directory", help="the project to scan")
    return parser


def scan(directory):
    """Return the number of files scanned and the list of findings."""
    count, findings = 0, []
    for item in walk(directory):
        if isinstance(item, Finding):
            findings.append(item)
            continue
        count += 1
        for check in CHECKS:
            try:
                findings.extend(check(item))
            except Exception as error:  # a crafted file must not end the scan
                findings.append(Finding(Severity.MEDIUM, "not-scanned", item.path,
                                        f"scanner error: {type(error).__name__}"))
    return count, findings


def main(argv=None):
    signal.signal(signal.SIGPIPE, signal.SIG_DFL)   # end quietly under "| head"
    directory = build_parser().parse_args(argv).directory
    try:
        count, findings = scan(directory)
    except OSError as error:
        print(f"pyvet: {error}", file=sys.stderr)
        return 2

    for line in render(findings):
        print(line)
    totals = ", ".join(f"{sum(f.severity == s for f in findings)} {s.name}"
                       for s in reversed(Severity))
    print(f"{count} files scanned: {totals}. This is no proof of safety: run it in a sandbox.")
    return int(any(f.severity > Severity.LOW for f in findings))
