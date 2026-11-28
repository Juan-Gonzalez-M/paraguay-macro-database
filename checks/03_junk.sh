#!/usr/bin/env bash
# Check 03: junk files, large files, non-whitelisted paths and git history.
# Usage: bash checks/03_junk.sh [file_list]
# Hits are printed as file:line:rule (line 0 = whole file / commit level).
# Exit 1 on any hit. Uses bash, git and POSIX tools only.
set -u
HERE="$(cd "$(dirname "$0")" && pwd)"
ROOT="$(git -C "$HERE" rev-parse --show-toplevel 2>/dev/null || dirname "$HERE")"
cd "$ROOT" || exit 2
WL="$HERE/whitelist.txt"
MAX_BYTES=1048576
TMP="$(mktemp -d "${TMPDIR:-/tmp}/pubchecks.XXXXXX")" && [ -d "$TMP" ] \
  || { echo "ERROR: cannot create a temporary directory" >&2; exit 2; }
trap 'rm -rf "$TMP"' EXIT
HITS="$TMP/hits"; : > "$HITS"

if [ $# -ge 1 ] && [ -f "$1" ]; then
  grep -v '^notas_fase2/' "$1" | sort -u > "$TMP/files"
else
  git ls-files --cached --others --exclude-standard | grep -v '^notas_fase2/' | sort -u > "$TMP/files"
fi
grep -v '^#' "$WL" | grep -v '^[[:space:]]*$' > "$TMP/wl"

# 1. Junk names
grep -E '(^|/)(\.DS_Store|\._[^/]*|\.Rhistory|\.RData|\.Rapp\.history|~\$[^/]*|Thumbs\.db|desktop\.ini|[^/]*\.pyc|[^/]*\.pyo|[^/]*\.log|[^/]*\.tmp|[^/]*\.swp|[^/]*~)$|(^|/)(__pycache__|\.Rproj\.user|\.ipynb_checkpoints|\.Trash[^/]*)/' \
  "$TMP/files" | sed 's/$/:0:junk_name/' >> "$HITS"

# 2. Large files (> 1 MiB) in the scanned set
while IFS= read -r f; do
  [ -f "$f" ] || continue
  s=$(wc -c < "$f" | tr -d ' ')
  [ "$s" -gt "$MAX_BYTES" ] && echo "$f:0:large_file" >> "$HITS"
done < "$TMP/files"

# 3. Scanned files outside the whitelist
grep -Ev -f "$TMP/wl" "$TMP/files" | sed 's/$/:0:not_whitelisted/' >> "$HITS"

# 4. Git history (only if at least one commit exists)
if git rev-parse --verify -q HEAD >/dev/null; then
  git log --all --name-only --format= | grep -v '^$' | sort -u > "$TMP/hist"
  grep -Ev -f "$TMP/wl" "$TMP/hist" | sed 's/$/:0:history_path/' >> "$HITS"
  grep -E '(^|/)(\.DS_Store|\._[^/]*|[^/]*\.pyc|[^/]*\.log|\.Rhistory|\.RData|~\$[^/]*)$|(^|/)(__pycache__|\.Rproj\.user)/' \
    "$TMP/hist" | sed 's/$/:0:history_junk/' >> "$HITS"
  # Blobs larger than 1 MiB anywhere in history
  git rev-list --objects --all | git cat-file --batch-check='%(objecttype) %(objectname) %(objectsize) %(rest)' \
    | awk -v m="$MAX_BYTES" '$1=="blob" && $3>m {print $4":0:history_large_blob"}' >> "$HITS"
  # Author/committer e-mails: only GitHub noreply addresses are accepted
  # (noreply@github.com is GitHub's own committer for the merge commit it builds for a pull request)
  git log --all --format='%h author %ae%n%h committer %ce' | sort -u | while read -r h role e; do
    case "$role:$e" in
      *:*@users.noreply.github.com|committer:noreply@github.com) ;;
      *) echo "commit:$h:history_email" >> "$HITS" ;;
    esac
  done
  # AI/agent traces and private patterns in commit messages and identities
  AI='claude|anthropic|codex|openai|chatgpt|gpt-?[0-9]|copilot|co-authored-by|generated (with|by)'
  git log --all --format='%h' | while read -r h; do
    if git log -1 --format='%B' "$h" | grep -Eiq "$AI"; then echo "commit:$h:history_ai_trace" >> "$HITS"; fi
    if [ -n "${PRIVATE_PATTERNS_FILE:-}" ] && [ -f "$PRIVATE_PATTERNS_FILE" ]; then
      pf="$TMP/priv"; grep -v '^#' "$PRIVATE_PATTERNS_FILE" | grep -v '^[[:space:]]*$' > "$pf"
      if git log -1 --format='%B' "$h" | grep -Eiq -f "$pf"; then echo "commit:$h:history_private_pattern" >> "$HITS"; fi
      if git log -1 --format='%an%n%cn' "$h" | grep -Eiq -f "$pf"; then echo "commit:$h:history_identity" >> "$HITS"; fi
    fi
  done
fi

sort -u "$HITS"
[ -s "$HITS" ] && exit 1
exit 0
