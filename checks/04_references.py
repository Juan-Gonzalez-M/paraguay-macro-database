#!/usr/bin/env python3
"""Check 04 (rule R8): every repository path referenced by a published file exists.

Usage: python3 -I checks/04_references.py [file_list]

Candidate references are extracted from:
  * Markdown links ``[text](target)`` (resolved against the file's folder, then the root);
  * backticked tokens that look like paths or file names;
  * string literals that end in a known extension or start with a known repo dir;
  * ``file.path(...)`` calls: the run of string-literal arguments is joined.
A reference passes if it exists in the scanned set (as a file or a directory),
lies under a runtime dir, or is covered by a ``missing_ref`` row of checks/allowlist.tsv.
Bare file names (no slash) are checked only for code/documentation extensions
and pass if any scanned file has that base name.
Rules: ``missing_ref`` (unresolved reference) and ``excluded_ref`` (a name that
was deliberately left out of the public repository; always a hit).
"""
import os
import re
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import common  # noqa: E402

REPO_DIRS = ("config/", "scripts/", "tests/", "docs/", "checks/", "renv/")
RUNTIME_DIRS = ("input/", "input_archive/", "database/", "outputs/", "logs/", "renv/", "tests/testthat/_snaps/")
CODE_EXT = (".R", ".r", ".py", ".sh", ".bat", ".md", ".yml", ".yaml", ".json", ".Rproj", ".lock", ".cff")
ALL_EXT = CODE_EXT + (".csv", ".tsv", ".txt", ".xlsx", ".xlsm", ".xls", ".duckdb", ".parquet", ".pdf",
                      ".zip", ".html", ".rds", ".log")
EXCLUDED = re.compile(
    r"docs/audits|\binvestigacion\b|(^|[^A-Za-z0-9_])\.agents\b|"
    r"(^|[^A-Za-z0-9_])\.claude\b")

MD_LINK = re.compile(r"\]\(([^)\s]+)(?:\s+\"[^\"]*\")?\)")
BACKTICK = re.compile(r"`([^`\s]+)`")
LITERAL = re.compile(r"\"([^\"\n]{1,200})\"|'([^'\n]{1,200})'")
FILEPATH = re.compile(r"file\.path\(([^()]*)")   # arguments up to the first nested call or ')'
DOMAIN = re.compile(r"(^|\.)(gov|com|org|edu|net|mil|www)\.py$", re.I)
SKIP_CHARS = re.compile(r"[*?{}<>$%\[\]|\\^()=,;]|\s|\.\.\.|…")



def norm(ref):
    ref = ref.split("#", 1)[0].split("?", 1)[0]
    while ref.startswith("./"):
        ref = ref[2:]
    return ref.rstrip("/").rstrip(".:")


def looks_like_ref(tok, from_literal=False):
    if not tok or "://" in tok or tok.startswith(("mailto:", "#", "/", "~", "-", "@")):
        return False
    if SKIP_CHARS.search(tok):
        return False
    if tok.startswith(REPO_DIRS + RUNTIME_DIRS) and len(tok) > 0:
        return True
    if "/" in tok:
        return tok.endswith(ALL_EXT)
    if DOMAIN.search(tok):
        return False  # host names under the .py country domain, not Python files
    # bare names need a stem (".R", ".yml" are extensions, not files)
    return tok.endswith(CODE_EXT) and re.match(r"^[A-Za-z0-9_][A-Za-z0-9_.-]*$", tok) is not None


def main():
    root, files = common.main_args()
    rep = common.Reporter()
    fileset = set(files)
    dirs = set()
    for f in files:
        parts = f.split("/")
        for i in range(1, len(parts)):
            dirs.add("/".join(parts[:i]))
    basenames = set(os.path.basename(f) for f in files)

    def resolves(ref, src):
        if not ref:
            return True
        if ref.startswith(RUNTIME_DIRS) or ref + "/" in RUNTIME_DIRS:
            return True
        cands = [ref]
        here = os.path.dirname(src)
        if here:
            cands.append(os.path.normpath(os.path.join(here, ref)))
        for c in cands:
            if c in fileset or c in dirs:
                return True
        if "/" not in ref:
            return ref in basenames
        return False

    for src in files:
        if src.startswith("checks/"):
            continue  # the checks define the excluded names and examples
        text = common.read_text(root, src)
        if text is None:
            continue
        is_md = src.endswith(".md")
        for n, line in enumerate(text.split("\n"), 1):
            if EXCLUDED.search(line):
                rep.hit(src, n, "excluded_ref", line)
            refs = []
            consumed = set()
            if is_md:
                refs += [(m.group(1), True) for m in MD_LINK.finditer(line)]
            refs += [(m.group(1), False) for m in BACKTICK.finditer(line)]
            for m in FILEPATH.finditer(line):
                args = [a.strip() for a in m.group(1).split(",")]
                lits = []
                for a in args:
                    lm = re.fullmatch(r"[\"']([^\"']*)[\"']", a)
                    if lm:
                        lits.append(lm.group(1))
                    elif lits:
                        break   # literal prefix followed by a runtime value
                if lits:
                    refs.append(("/".join(lits), False))
                    consumed.update(lits)
            for m in LITERAL.finditer(line):
                lit = m.group(1) or m.group(2)
                if lit not in consumed:   # already checked as part of a file.path() join
                    refs.append((lit, False))
            seen = set()
            for raw, is_link in refs:
                ref = norm(raw)
                if ref in seen:
                    continue
                seen.add(ref)
                if is_link:
                    if "://" in raw or raw.startswith(("#", "mailto:")):
                        continue
                    if not resolves(ref, src):
                        rep.hit(src, n, "missing_ref", ref)
                    continue
                if not looks_like_ref(ref):
                    continue
                if not resolves(ref, src):
                    rep.hit(src, n, "missing_ref", ref)
    return rep.finish()


if __name__ == "__main__":
    sys.exit(main())
