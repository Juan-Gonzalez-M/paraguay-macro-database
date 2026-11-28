#!/usr/bin/env python3
"""Check 01: text patterns that must not appear in published files.

Usage: python3 -I checks/01_text.py [file_list]
Optional: PRIVATE_PATTERNS_FILE=/path/to/patterns.txt (one regex per line,
case-insensitive, never committed). Hits are printed as file:line:rule only.
Exit 1 if any hit not covered by checks/allowlist.tsv.
"""
import os
import re
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import common  # noqa: E402

I = re.I
RULES = [
    # Absolute and machine-specific paths
    ("abs_path", re.compile(r"/Users/|/home/[A-Za-z]|/private/(tmp|var)\b|/var/folders/|/mnt/[a-z]/|/Volumes/")),
    ("abs_path", re.compile(r"(?<![A-Za-z0-9_])[A-Za-z]:(\\{1,2}[A-Za-z]{2,}|/(?!/))")),
    # UNC \\host\share as plain text, or \\\\host\\share inside an escaped string literal.
    # (A regex escape such as "\\bword\\b" has a doubled separator and is not matched.)
    ("abs_path", re.compile(r"(?<!\\)\\\\[A-Za-z][A-Za-z0-9_.$-]{2,}\\(?!\\)[A-Za-z0-9]|"
                            r"(?<!\\)\\{4}[A-Za-z][A-Za-z0-9_.$-]{2,}\\\\(?!\\)[A-Za-z0-9]")),
    ("abs_path", re.compile(r"(^|[\s\"'(=`])~/[A-Za-z.]")),                              # home-relative
    # Contact data and institutional / cloud locations
    ("email", re.compile(r"[A-Za-z0-9._%+-]+@[A-Za-z0-9-]+(\.[A-Za-z0-9-]+)*\.[A-Za-z]{2,}")),
    ("institutional_domain", re.compile(r"@bcp\.gov\.py|bcp_gov_py|bcpgovpy", I)),  # mail domain only; public web URLs are fine
    ("cloud_storage", re.compile(r"sharepoint|onedrive|one drive|icloud|mobile documents|dropbox|google ?drive|mi unidad", I)),
    # Internal-material markers (es / en)
    ("internal_marker", re.compile(r"\bintern[oa]s?\b|confidencial|confidential|borrador|"
                                   r"internal[ -]use|for internal|uso interno|no publicar|"
                                   r"do not (publish|distribute)|reservad[oa]\b", I)),
    # Secrets and tokens
    ("secret", re.compile(r"gh[pousr]_[A-Za-z0-9]{20,}|github_pat_[A-Za-z0-9_]{20,}|AKIA[0-9A-Z]{16}|"
                          r"ASIA[0-9A-Z]{16}|sk-[A-Za-z0-9_-]{20,}|xox[abprs]-[A-Za-z0-9-]{10,}|"
                          r"AIza[0-9A-Za-z_-]{30,}|-----BEGIN [A-Z ]*PRIVATE KEY-----")),
    ("secret", re.compile(r"(api[_-]?key|secret|token|passw(or)?d|auth)[A-Za-z_]*\s*[:=]+\s*"
                          r"['\"][A-Za-z0-9/+_.\-]{16,}['\"]", I)),
    ("secret", re.compile(r"\bbearer\s+[A-Za-z0-9._\-]{20,}|aws_secret_access_key", I)),
    # AI / agent traces
    ("ai_trace", re.compile(r"claude|anthropic|\bcodex\b|openai|chatgpt|\bgpt-?\d|copilot|"
                            r"\bgemini\b|\b(opus|sonnet|haiku)[ _-]?\d|AGENTS\.md|\.agents\b|"
                            r"co-authored-by|generated (with|by) (an? )?(ai|llm)|\bllm\b", I)),
    ("ai_trace", re.compile(r"proposed_by\W+\S*(model|agent|bot|\bai\b|gpt|claude|codex|llm)", I)),
    # References to unpublished research or audit folders
    ("research_ref", re.compile(r"investigaci[oó]n/|\binvestigacion\b|docs/audits", I)),
]

TIMESTAMP = re.compile(r"\dT\d\d:\d\d|(^|[^0-9:])\d\d:\d\d:\d\d")
TIMESTAMP_EXT = (".csv", ".tsv", ".yml", ".yaml")

EMAIL_ALLOWED = re.compile(r"@users\.noreply\.github\.com$|@example\.(com|org|net)$|@[A-Za-z0-9.-]+\.example$|"
                           r"@[A-Za-z0-9.-]+\.(test|invalid)$", I)


def private_patterns():
    path = os.environ.get("PRIVATE_PATTERNS_FILE")
    if not path:
        return []
    pats = []
    with open(path, encoding="utf-8") as fh:
        for ln in fh:
            ln = ln.strip()
            if ln and not ln.startswith("#"):
                pats.append(re.compile(ln, I))
    return pats


def main():
    root, files = common.main_args()
    rep = common.Reporter()
    priv = private_patterns()
    for path in files:
        for p in priv:                       # file names too
            if p.search(path):
                rep.hit(path, 0, "private_pattern")
        # checks/ defines these patterns; only private patterns apply to it.
        self_defining = path.startswith("checks/")
        text = common.read_text(root, path)
        if text is None:
            continue
        is_ts = path.lower().endswith(TIMESTAMP_EXT)
        for n, line in enumerate(text.split("\n"), 1):
            for p in priv:
                if p.search(line):
                    rep.hit(path, n, "private_pattern")
            if self_defining:
                continue
            for rule, rx in RULES:
                for m in rx.finditer(line):
                    if rule == "email" and EMAIL_ALLOWED.search(m.group(0)):
                        continue
                    rep.hit(path, n, rule, line)
                    break
            if is_ts and TIMESTAMP.search(line):
                rep.hit(path, n, "timestamp_time", line)
    return rep.finish()


if __name__ == "__main__":
    sys.exit(main())
