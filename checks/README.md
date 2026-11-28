# Publication checks

These checks guard what is published in this repository. They run from the
repository root, need only `bash`, `git`, POSIX tools and `python3` (standard
library), and **exit non-zero on any hit**.

```sh
bash checks/run_all.sh
# with an optional, never-committed file of extra patterns (one regex per line):
PRIVATE_PATTERNS_FILE=/path/outside/the/repo/patterns.txt bash checks/run_all.sh
```

`run_all.sh` scans the files a commit of the working tree would publish:
`git ls-files --cached --others --exclude-standard` (tracked files plus untracked,
non-ignored files; ignored runtime folders are skipped). Each hit is printed as
`file:line:rule` (line `0` = whole file; history hits are `commit:<hash>:rule`
or `<path>:0:history_*`). Matched text is never printed. A per-rule summary goes
to stderr. Exit codes: `0` clean, `1` hits, `2` a check could not run.

Each check can also be run alone, e.g. `python3 -I checks/01_text.py`.

## Checks

| Script | Rules | What fails |
|---|---|---|
| `01_text.py` | `abs_path` | Absolute or machine-specific paths: `/Users/`, `/home/<x>`, `/private/tmp`, `/var/folders/`, `/Volumes/`, drive paths (`C:\…`, `C:/…`), UNC paths (`\\host\share`), home-relative `~/…`. |
| | `email` | Any e-mail address, except the accepted domains below. |
| | `institutional_domain` | The publisher's institutional mail domain (`@…`) or its encoded forms in cloud paths. Links to the publisher's public website are not flagged. |
| | `cloud_storage` | SharePoint, OneDrive, iCloud, Dropbox, Google Drive locations. |
| | `internal_marker` | Internal-material words: *interno/interna*, *confidencial*, *borrador*, *uso interno*, *no publicar*, *reservado*, "confidential", "internal use", "do not publish/distribute". |
| | `secret` | GitHub, AWS, Slack, Google and OpenAI-style tokens, private-key headers, bearer tokens, and quoted literals assigned to `api_key`/`secret`/`token`/`password`. |
| | `ai_trace` | Traces of AI coding assistants or agent tooling (assistant and vendor names, model ids, agent instruction files, `Co-Authored-By`, `proposed_by` filled with a model or agent). |
| | `research_ref` | References to unpublished research or audit folders (`investigacion`, `docs/audits`). |
| | `timestamp_time` | Clock times in `.csv`/`.tsv`/`.yml`/`.yaml` files (`<digit>Thh:mm` or `hh:mm:ss`). Dates are fine; times of day are not published. |
| | `private_pattern` | Lines or file names matching `PRIVATE_PATTERNS_FILE` (personal names, user names, host names). Only active when the variable is set; the pattern file is kept outside version control. |
| `02_binary_metadata.py` | `binary_file` | Any binary, Office, PDF, image, archive, database or serialized-data file (by extension or NUL bytes). The repository is text only. |
| | `office_metadata`, `pdf_metadata`, `image_metadata` | Embedded author/company/path/comment/hidden-sheet/external-link/VBA fields, PDF info or XMP, EXIF/GPS/text chunks in a binary that is present anyway. |
| | `xattr_junk` | AppleDouble `._*` files, `.DS_Store`, files starting with the AppleDouble/AppleSingle magic. |
| | `symlink` | Tracked symbolic links. |
| `03_junk.sh` | `junk_name` | `.DS_Store`, `._*`, `__pycache__/`, `*.pyc`, `*.log`, `*.tmp`, `.Rhistory`, `.RData`, `~$*`, `.Rproj.user/`, `.ipynb_checkpoints/`, editor backups. |
| | `large_file` | Files larger than 1 MiB. |
| | `not_whitelisted` | Scanned paths not matched by `checks/whitelist.txt`. |
| | `history_path`, `history_junk`, `history_large_blob` | Any path ever committed (all refs) outside the whitelist, junk ever committed, blobs > 1 MiB anywhere in history. |
| | `history_email` | Author or committer e-mails other than GitHub `noreply` addresses. |
| | `history_ai_trace` | AI-assistant traces in commit messages (including `Co-Authored-By` trailers). |
| | `history_private_pattern`, `history_identity` | With `PRIVATE_PATTERNS_FILE`: matches in commit messages, or in author/committer names. |
| `04_references.py` | `missing_ref` | Rule R8: a repository path or file name referenced in a published file does not exist. |
| | `excluded_ref` | Any mention of a file or folder that was deliberately left out of the public repository (developer-only scripts, handover/audit reports, research and agent folders). Always a hit. |

### How `04_references.py` finds references

* Markdown links `[text](target)` (resolved against the file's folder, then the root);
* backticked tokens;
* string literals (`"…"`, `'…'`);
* `file.path(...)`: the leading run of string-literal arguments after any
  runtime value (e.g. `file.path(root, "config", "x.csv")` → `config/x.csv`);
  when a runtime value follows the literals, the literal prefix must exist as a directory.

A token is treated as a reference if it starts with a repository directory
(`config/`, `scripts/`, `tests/`, `docs/`, `checks/`) or a runtime directory, or
contains `/` and ends in a known extension, or is a bare file name with a
code/documentation extension (`.R .py .sh .bat .md .yml .yaml .json .Rproj .lock .cff`)
with a stem (`".yml"` alone is an extension, not a file; host names such as
`www.example.gov.py` under the `.py` country domain are not Python files).
It passes if it exists in the scanned set as a file or directory, lies under a
runtime directory, or (bare names) any scanned file has that base name.

## Declared tolerances and accepted false positives

These were fixed **before** the checks were first run. Anything not listed here
is a hit.

1. **E-mail addresses** accepted: `@users.noreply.github.com` (commit author
   address and contact convention) and reserved example domains
   (`example.com/.org/.net`, `*.example`, `*.test`, `*.invalid`, RFC 2606/6761).
2. **Spanish economic labels containing *interno/interna*** (`checks/allowlist.tsv`),
   limited to `config/`, `scripts/`, `tests/`, `docs/`:
   *Producto/Ingreso/Ahorro Interno Bruto*; domestic-economy phrases such as
   *mercado interno*, *consumo interno*, *demanda interna*, *deuda interna*,
   *crédito interno*, *financiamiento interno*, *precios internos*,
   *inversión interna*, *sector interno*, *ventas internas*, *transporte interno*
   (and the other nouns listed in the allowlist, optionally with one adjective in
   between); and import labels such as *Importaciones para uso interno*. These
   are publisher labels that must be preserved verbatim; they do not mark
   internal material. A line with such a phrase is suppressed for the
   `internal_marker` rule only.
3. **The `checks/` folder** defines the patterns, so it is exempt from the
   `01_text.py` rules other than `private_pattern`, and from `04_references.py`.
   It is still subject to `02` and `03`.
4. **Runtime directories** `input/`, `input_archive/`, `database/`, `outputs/`,
   `logs/`, `renv/` and `tests/testthat/_snaps/` are created or populated at run
   time; references under them are not required to exist (only their `.gitkeep`
   is published).
5. **Not treated as references** by `04_references.py`: URLs; absolute or
   home-relative paths (checked by `01` instead); tokens containing whitespace,
   globs, format placeholders or variables (`* ? { } < > $ % [ ] ( ) | \ = , ;`,
   `...`), because they are built at run time; bare data-file names
   (`.csv`, `.xlsx`, `.duckdb`, …) without a directory, because they name source
   workbooks or outputs that live in runtime directories; unquoted cells of CSV
   files.
6. **Whitelist** (`checks/whitelist.txt`): `config/`, `scripts/`, `tests/`,
   `docs/`, `checks/`, top-level `*.R`, `*.py`, `*.sh`, `*.bat`, the `.Rproj`,
   `renv.lock`, `renv/activate.R`, `renv/settings.json`, `.Rprofile`,
   `.gitignore`, `.gitattributes`, `README.md`, `LICENSE`, `CITATION.cff`,
   `CHANGELOG.md`, `NEWS.md`, `CONTRIBUTING.md`, `.github/workflows/*.yml`, and
   the runtime `.gitkeep` files.
7. `internal_marker` does not flag the bare English word *internal* (common in
   code, e.g. internal helper functions), only "internal use" / "for internal".
   *privado* is not flagged (it is the economic term "private sector").
8. **Added after the trial run** (each row is pinned to one file in
   `checks/allowlist.tsv`; the text that triggered the other trial hits was
   reworded instead):
   * `internal_marker`: the publisher's trade-table title fragment
     *uso interno y bajo el régimen de turismo* in `scripts/09_semantics.R`;
     the regex alternative `|producto interno|` in
     `scripts/14_review_readiness.R`; *Producto interno bruto* quoted in
     `worksheet_review.R` (tolerance 2, extended to that top-level script).
   * `missing_ref`: `RESULT.json`, written at run time by the isolated test
     runner (`README.md`, `docs/OPERATIONS.md`, `probar.py`); `tests/golden`,
     optional git-ignored comparison fixtures (`tests/testthat/helper-project.R`);
     `code.R`, written by `tests/testthat/test-layout-git-root.R` in a
     temporary directory.
   * The whitelist gained `DATA_SOURCES.md`.

No tolerances are declared for `abs_path`, `institutional_domain`,
`cloud_storage`, `secret`, `ai_trace`, `research_ref`, `timestamp_time`,
`private_pattern`, `excluded_ref`, or any rule of `02` and `03`.

## Limitations

* Pattern checks reduce, but do not eliminate, the risk of publishing private
  material; a human review of the final diff is still required.
* Encoded or obfuscated content (base64, compressed text) is not decoded.
* An allowlisted phrase suppresses the whole line for that one rule.
