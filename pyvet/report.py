import enum
from dataclasses import dataclass

MAX_EXCERPT = 100
MAX_LINES_LISTED = 10


class Severity(enum.IntEnum):
    LOW = 1
    MEDIUM = 2
    HIGH = 3


@dataclass(frozen=True)
class Finding:
    severity: Severity
    rule: str
    path: str
    message: str
    line: int | None = None
    excerpt: str = ""


def printable(text):
    """Escape everything but printable ASCII.

    File names and code excerpts are untrusted: terminal escape sequences,
    line breaks and direction controls in them could forge or hide output.
    """
    return text.encode("unicode_escape").decode("ascii")


def _location(path, findings):
    lines = sorted({f.line for f in findings if f.line is not None})
    if not lines:
        return printable(path)
    listed = ",".join(map(str, lines[:MAX_LINES_LISTED]))
    more = len(lines) - MAX_LINES_LISTED
    return f"{printable(path)}:{listed}" + (f" (+{more} more)" if more > 0 else "")


def render(findings):
    """Yield the report's lines, most severe last, so that it ends up on screen.

    Repeats of one finding within a file share a line.
    """
    groups = {}
    for finding in findings:
        key = (finding.severity, finding.path, finding.rule, finding.message)
        groups.setdefault(key, []).append(finding)

    for (severity, path, rule, message), group in sorted(groups.items()):
        yield f"{severity.name:<6}  {_location(path, group)}  [{rule}] {message}"
        if severity > Severity.LOW and group[0].excerpt:
            # Collapsed, so that spaces cannot push the interesting part out.
            excerpt = " ".join(group[0].excerpt.split())
            yield f"        > {printable(excerpt[:MAX_EXCERPT])}"
