"""Shared helpers for the publication checks (Python standard library only).

Every check prints hits as ``file:line:rule`` (line 0 = whole file or repository
level) and never prints the matched text, so private patterns are not echoed.
"""
import os
import re
import subprocess
import sys

CHECKS_DIR = os.path.dirname(os.path.abspath(__file__))


def repo_root():
    try:
        out = subprocess.run(["git", "rev-parse", "--show-toplevel"], capture_output=True,
                             text=True, check=True, cwd=CHECKS_DIR)
        return out.stdout.strip()
    except Exception:  # noqa: BLE001
        return os.path.dirname(CHECKS_DIR)


def scanned_files(root, list_file=None):
    """Files that would be published.

    If ``list_file`` is given (run_all.sh passes one) it is read, one repo-relative
    path per line. Otherwise: tracked files plus untracked, non-ignored files
    (``git ls-files --cached --others --exclude-standard``). The private notes
    folder ``notas_fase2/`` is always skipped.
    """
    if list_file:
        with open(list_file, encoding="utf-8") as fh:
            files = [ln.rstrip("\n") for ln in fh if ln.strip()]
    else:
        out = subprocess.run(["git", "ls-files", "-z", "--cached", "--others", "--exclude-standard"],
                             capture_output=True, check=True, cwd=root)
        files = [f.decode("utf-8", "surrogateescape") for f in out.stdout.split(b"\0") if f]
    files = sorted(set(f for f in files if not f.startswith("notas_fase2/")))
    return [f for f in files if os.path.lexists(os.path.join(root, f))]


def load_allowlist():
    """Rows of checks/allowlist.tsv: (rule, path_regex, line_regex)."""
    rows = []
    path = os.path.join(CHECKS_DIR, "allowlist.tsv")
    if not os.path.exists(path):
        return rows
    with open(path, encoding="utf-8") as fh:
        for ln in fh:
            if not ln.strip() or ln.startswith("#"):
                continue
            parts = ln.rstrip("\n").split("\t")
            if len(parts) < 3:
                continue
            rows.append((parts[0], re.compile(parts[1]), re.compile(parts[2], re.I)))
    return rows


class Reporter:
    def __init__(self):
        self.allow = load_allowlist()
        self.hits = []

    def allowed(self, rule, path, text):
        for r, p, l in self.allow:
            if r == rule and p.search(path) and l.search(text or ""):
                return True
        return False

    def hit(self, path, line, rule, text=""):
        """Record a hit unless the declared allowlist covers (rule, path, text)."""
        if self.allowed(rule, path, text):
            return
        self.hits.append((path, line, rule))

    def finish(self):
        for h in sorted(set(self.hits)):
            print("%s:%d:%s" % h)
        return 1 if self.hits else 0


BINARY_EXT = (
    ".xlsx", ".xlsm", ".xlsb", ".xls", ".ods", ".docx", ".doc", ".odt", ".pptx", ".ppt",
    ".pdf", ".png", ".jpg", ".jpeg", ".gif", ".tif", ".tiff", ".bmp", ".svg", ".heic", ".webp",
    ".ico", ".zip", ".gz", ".tgz", ".bz2", ".xz", ".7z", ".rar", ".tar", ".duckdb", ".wal",
    ".parquet", ".feather", ".arrow", ".rds", ".rda", ".rdata", ".sqlite", ".db", ".pyc",
    ".pkl", ".pickle", ".dta", ".sav", ".mat", ".h5", ".msg", ".eml",
)


def read_text(root, path):
    """Return file text, or None if the file looks binary or is a symlink."""
    full = os.path.join(root, path)
    if os.path.islink(full) or not os.path.isfile(full):
        return None
    with open(full, "rb") as fh:
        data = fh.read()
    if b"\0" in data[:8192]:
        return None
    return data.decode("utf-8", "replace")


def main_args():
    root = repo_root()
    list_file = sys.argv[1] if len(sys.argv) > 1 else None
    return root, scanned_files(root, list_file)
