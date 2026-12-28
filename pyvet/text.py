"""Rules for the text of any file, whatever its language."""

import ipaddress
import re
from dataclasses import dataclass, replace

from pyvet.report import Finding, Severity

CONTEXT = 40            # characters quoted before a match
MAX_QUOTED = 1000      # and after its start
DOCUMENTATION = {".md", ".rst", ".txt", ".html"}

# Patterns are applied to whole texts, but no match may span lines.
DOWNLOAD_TO_SHELL = re.compile(
    r"\b(?:curl|wget)\b[^|\n]{0,500}\|[ \t]{0,20}(?:sudo[ \t]{1,20})?"
    r"(?:(?:ba|da|k|z)?sh|python3?|perl|node)\b"
    r"|\b(?:(?:ba|da|k|z)?sh|eval|source)\b[^$<`\n]{0,50}(?:[$<]\(|`)[ \t]{0,20}(?:curl|wget)\b")
REVERSE_SHELL = re.compile(
    r"(?<!\w)/dev/(?:tcp|udp)/\S|\b(?:nc|ncat|netcat)\b[^|;\n]{0,80}[ \t]-[a-z]{0,5}e\b")
ENCODED_POWERSHELL = re.compile(
    r"\bpowershell(?:\.exe)?\b.{0,200}[ \t]-e(?:nc|ncodedcommand)?[ \t]", re.IGNORECASE)
CRYPTO_MINER = re.compile(r"\bstratum\+(?:tcp|ssl)://|\bxmrig\b", re.IGNORECASE)
DROP_SITE = re.compile(
    r"\b(?:discord(?:app)?\.com/api/webhooks|api\.telegram\.org/bot|webhook\.site"
    r"|pastebin\.com/raw|transfer\.sh|file\.io|jsonkeeper\.com|api\.npoint\.io"
    r"|ngrok(?:-free)?\.(?:app|dev|io)|pipedream\.net|oast\.(?:fun|live|me|online|pro|site)"
    r"|trycloudflare\.com)\b", re.IGNORECASE)
ADDRESS = re.compile(
    r"(?:://|^)([0-9]{1,3}(?:\.[0-9]{1,3}){3})(?=[:/]|$)", re.MULTILINE)
CREDENTIALS = re.compile(
    r"(?:^|[ \t\"'/\\~])\.(?:ssh|aws|gnupg|kube|azure|netrc|pypirc|git-credentials"
    r"|docker/config\.json|config/(?:gcloud|google-chrome|chromium)|mozilla/firefox"
    r"|electrum|ethereum|bitcoin|config/solana)(?![\w-])"
    r"|(?<!\w)/etc/shadow\b|\bLogin Data\b|\bwallet\.dat\b|\bid_(?:rsa|ed25519|ecdsa)\b",
    re.MULTILINE)
PERSISTENCE = re.compile(
    r"(?:^|[ \t\"'/\\~])\.(?:bashrc|bash_profile|profile|zshrc|config/autostart"
    r"|config/systemd/user)(?![\w-])"
    r"|(?<!\w)/etc/(?:cron(?:tab|\.\w{1,10})|systemd/system|profile\.d|rc\.local"
    r"|ld\.so\.preload|sudoers)\b|\bcrontab[ \t]{1,20}-|\bauthorized_keys\b|\bLD_PRELOAD\b",
    re.MULTILINE)
# Emoji join a few of these; a payload or a hidden instruction needs a long run.
INVISIBLE_RUN = re.compile(
    r"[\u200b-\u200f\u2060-\u2064\ufe00-\ufe0f\U000e0000-\U000e01ef]{8}")
DIRECTION_CONTROL = re.compile(r"[\u202a-\u202e\u2066-\u2069]")
OFF_SCREEN = re.compile(r"(?<=\S)[ \t]{150,}(?=\S)")


def _is_public_address(match):
    try:
        return ipaddress.ip_address(match[1]).is_global
    except ValueError:
        return False


@dataclass(frozen=True)
class TextRule:
    name: str
    severity: Severity
    message: str
    pattern: re.Pattern
    accept: object = bool   # called with the match


CONTENT_RULES = (
    TextRule("download-to-shell", Severity.HIGH, "runs a download", DOWNLOAD_TO_SHELL),
    TextRule("reverse-shell", Severity.HIGH, "may open a remote shell", REVERSE_SHELL),
    TextRule("encoded-command", Severity.HIGH, "encoded PowerShell command", ENCODED_POWERSHELL),
    TextRule("crypto-miner", Severity.HIGH, "cryptocurrency mining", CRYPTO_MINER),
    TextRule("drop-site", Severity.MEDIUM,
             "service often used to deliver payloads or collect stolen data", DROP_SITE),
    TextRule("ip-address", Severity.MEDIUM, "hard-coded public IP address", ADDRESS,
             _is_public_address),
    TextRule("credentials", Severity.MEDIUM, "names a place where secrets are kept", CREDENTIALS),
    TextRule("persistence", Severity.MEDIUM, "names a place that starts programs or grants access",
             PERSISTENCE),
)
HIDDEN_RULES = (
    TextRule("hidden-text", Severity.HIGH, "long run of invisible characters", INVISIBLE_RUN),
    TextRule("hidden-text", Severity.HIGH, "direction controls disguise what the code says",
             DIRECTION_CONTROL),
    TextRule("hidden-text", Severity.HIGH, "content pushed off-screen by spaces", OFF_SCREEN),
)


def normalize_newlines(text):
    """Leave "\\n" as the only line break, as Python and editors see it."""
    return text.replace("\r\n", "\n").replace("\r", "\n")


def check_text(path, text, rules):
    text = normalize_newlines(text)
    for rule in rules:
        line, counted = 1, 0
        for match in filter(rule.accept, rule.pattern.finditer(text)):
            line += text.count("\n", counted, match.start())
            counted = match.start()
            start = max(text.rfind("\n", 0, counted) + 1, counted - CONTEXT)
            excerpt = text[start:counted + MAX_QUOTED].partition("\n")[0]
            yield Finding(rule.severity, rule.name, path, rule.message, line, excerpt)


def check(file):
    if not file.is_text:
        return
    yield from check_text(file.path, file.text, HIDDEN_RULES)
    for finding in check_text(file.path, file.text, CONTENT_RULES):
        # Documentation does not run; install instructions often pipe to a shell.
        if file.suffix in DOCUMENTATION:
            finding = replace(finding, severity=Severity.LOW)
        yield finding
