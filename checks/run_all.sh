#!/usr/bin/env bash
# Run all publication checks from the repository root.
# Usage: bash checks/run_all.sh            (optionally PRIVATE_PATTERNS_FILE=... bash checks/run_all.sh)
# Scans the files that a commit of the working tree would publish:
#   git ls-files --cached --others --exclude-standard   (ignored files and notas_fase2/ are skipped)
# Prints every hit as file:line:rule on stdout, a per-rule summary on stderr,
# and exits 1 if there is any hit (2 if a check could not run).
set -u
HERE="$(cd "$(dirname "$0")" && pwd)"
ROOT="$(git -C "$HERE" rev-parse --show-toplevel 2>/dev/null)" || { echo "not a git repository" >&2; exit 2; }
cd "$ROOT" || exit 2
TMP="$(mktemp -d "${TMPDIR:-/tmp}/pubchecks.XXXXXX")" && [ -d "$TMP" ] \
  || { echo "ERROR: cannot create a temporary directory" >&2; exit 2; }
trap 'rm -rf "$TMP"' EXIT

git ls-files --cached --others --exclude-standard | grep -v '^notas_fase2/' | sort -u > "$TMP/files" \
  || { echo "ERROR: cannot list the repository files" >&2; exit 2; }
[ -s "$TMP/files" ] || { echo "ERROR: no files to scan" >&2; exit 2; }
if [ -n "${PRIVATE_PATTERNS_FILE:-}" ] && [ ! -r "$PRIVATE_PATTERNS_FILE" ]; then
  echo "PRIVATE_PATTERNS_FILE is set but not readable" >&2; exit 2
fi

status=0
: > "$TMP/all"
for c in 01_text.py 02_binary_metadata.py 03_junk.sh 04_references.py; do
  case "$c" in
    *.py) python3 -I "$HERE/$c" "$TMP/files" > "$TMP/out" 2> "$TMP/err"; rc=$? ;;
    *.sh) bash "$HERE/$c" "$TMP/files" > "$TMP/out" 2> "$TMP/err"; rc=$? ;;
  esac
  if [ "$rc" -gt 1 ] || [ -s "$TMP/err" ]; then
    echo "ERROR: $c failed (exit $rc)" >&2; sed 's/^/  /' "$TMP/err" >&2; status=2
  fi
  n=$(wc -l < "$TMP/out" | tr -d ' ')
  echo "== $c: $n hit(s)" >&2
  cat "$TMP/out" >> "$TMP/all"
done

cat "$TMP/all"
echo "== hits by rule:" >&2
awk -F: '{print $NF}' "$TMP/all" | sort | uniq -c | sort -rn >&2
echo "== files scanned: $(wc -l < "$TMP/files" | tr -d ' ')" >&2
[ "$status" -eq 2 ] && exit 2
[ -s "$TMP/all" ] && exit 1
exit 0
