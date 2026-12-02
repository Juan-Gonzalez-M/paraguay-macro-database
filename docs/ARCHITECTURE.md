# Architecture

## Design principles

1. **Content determines identity.** A source vintage is `source_id + SHA-256`; execution time is operational metadata only.
2. **Archive before interpretation.** The exact workbook is stored once by hash before parsed values are committed.
3. **Fail closed on semantic change.** Curated parsers and reference tables require successful structure guards.
4. **Separate source observations from meaning.** Raw tables reproduce publications; semantic dimensions document how to interpret source codes and labels.
5. **Keep mappings visible.** Documented views add semantics without removing the source columns used for the join.
6. **Never hide discarded or unmapped content.** Parser omissions and mapping coverage are written to quality outputs, and every numeric source cell inside a parsed region must resolve to an observation or to a reviewed classification saying what else it is. A cell nobody has accounted for blocks the release.
7. **Say which layer an object belongs to.** Tables live in `raw`, `staging`, `canonical` or `audit`; reusable validation marts live in `marts`; stable public interfaces are layer-specific: `catalog` for discovery, `explore` for controlled preliminary use, and `research` for formal admission. See `docs/DATA_MODEL.md`.
8. **Derive only what the source states, and record the wording.** A measurement field is filled in only where the publisher says the answer in words, and the sentence travels with the value. `not_reviewed` is a real answer and is reported as one.
9. **A build cannot touch the database it has not been accepted to replace.** The run writes a candidate file; publication is the rename of that file. See below.

## Update sequence

```mermaid
flowchart TD
    A[Copy the published database to a build candidate] --> B[Resolve and hash inputs]
    B --> C[Archive unique source files]
    C --> D[Inspect worksheets named tables or CSV headers]
    D --> E{Structure guard passes?}
    E -- No --> F[Rollback source and flag error]
    E -- Yes --> G[Read each sheet once and load raw plus semantic layers]
    G --> H[Validate dates keys totals and mappings]
    H --> I[Commit source vintage into the candidate]
    I --> J[Rebuild release-wide derived tables in one transaction]
    J --> K{Any error-severity flag?}
    K -- Yes --> L[Retain the candidate for inspection; publish nothing]
    K -- No --> M[Record the decision and promote inside the candidate]
    M --> N[Shared governed publisher: verify incumbent, backup, atomic swap, smoke test]
    N --> O{Smoke test passes?}
    O -- Yes --> P[Record publication and retain rollback backup]
    O -- No --> Q[Restore the incumbent automatically]
```

Each source is processed inside its own transaction. A failed workbook cannot partially replace the corresponding source, and it does not prevent independent sources from loading.

### Why the candidate file exists

Three isolation mechanisms sit inside the database and none of them is sufficient on its own:

- the **per-source transaction**, which stops a half-parsed workbook landing;
- the **release-wide transaction**, which stops a half-rebuilt derived layer landing;
- the **decision and pointer**, which stop a failed build withdrawing the published product.

What they cannot stop is a failed build *changing* the published product, because every one of them operates inside the file that *is* the published product. Published views resolve vintages through the source bundle rather than the build, so all builds of one bundle expose the same rows; sources commit one at a time, hundreds of steps before the verdict exists; and the schema migrations' invalidation steps delete published facts before the run has begun. Committed work under a pointer that has not moved is still committed.

Validation has the opposite need: it must judge the candidate, yet every current view, `marts.v_research_series` and the research and catalogue interfaces read the pointer, which still names the predecessor. `validate_database()` therefore runs its checks inside `with_candidate_release_pointer()` (`scripts/01_utils.R`), which points the active release of the **candidate copy**, with a provisional decision row carrying the current attempt, at the candidate's source bundle, and puts the real pointer back afterwards (on error too), checking it equal with the provisional decision gone. There is deliberately no transaction around the window, and it refuses to open (or to be re-entered) inside a caller's; it is re-entered only by a nested call within a window this session has open on that connection, and a transaction the code inside leaves open is rolled back before the pointer is restored: the pointer is written to the copy and only to the copy, so nothing the code inside does (a commit, a rollback, a crash) can reach the published file. The cost is visibility: without a transaction the provisional pointer is committed to the copy, so another connection to the copy (in the build's own process; DuckDB's write lock keeps other processes out) sees it while the window is open. Earlier the window held it inside its own transaction, invisible to other connections, but code inside could then roll back flags already raised while the restore still checked equal; that trade is not restored. For the same reason the earlier refusal of a commit or rollback inside the window is not restored either: with no window transaction there is nothing of the window's for the code inside to commit or roll back. The pointer and decision rows are already committed to the copy before the body runs, a commit or rollback by the body acts only on a transaction the body itself opened, and the exact restore and the promotion boundary judge the result. Detecting the body's own commits would need either a window transaction again (reopening the defect above) or interception of the connection's DBI methods, a new mechanism outside this guard's scope. What protects a reader is that the copy is never read as a published database before promotion and that promotion refuses a provisional pointer or decision. That holds because the window never holds the published file: `run_manifest_pipeline()` requires an explicit target and refuses the published database before opening anything for writing, and the window itself refuses a connection whose file is the published database. Both, and the reuse preflight, also refuse a root that is not a project root (one without `config/source_registry.csv`), since only a project root configures the production path that file identity is compared with. The registry must be a regular file, and the root's production path must resolve, through any links, to a regular file, both judged by file type (`fs::file_info()`), since `file_test("-f")` accepts `/dev/null` and other special files; a directory, special file or dangling link there is refused. A root with nothing at its production path is bootstrapping its first build, and the target (or the window's connection) must then lie in that root's own `database/` directory, where `run_isolated_update()` and `rebuild_from_archive.R` write. A different, valid project root with its own production file is still not detected as the wrong root. The published file is recognised by its place in the layout and by file identity with the configured production path (real path, or device and inode), so a production path that is a link to a file of another name, or a hard link to it, is refused too. Those path guards are a secondary defence: each review found another path, link or root that reached the published file unrecognised. The guard that protects the window is by content. Before writing any provisional row, `with_candidate_release_pointer()` demands evidence read from the file its connection holds that it is this run's candidate copy: exactly one open ingestion attempt (`running`, no end), on the release being validated, with no decision of its own. `run_manifest_pipeline()` opens that attempt in the copy before validation and closes it only after the decision, while production changes only by swapping in a copy whose attempts are all closed, so a published file never carries one and the window refuses it whatever path or link reaches it. The obvious alternative, refusing a file whose active pointer names an accepted build, cannot work: during validation the candidate is a byte copy of production and its pointer still names the predecessor's accepted build (the run's own decision is recorded after the windows). It fails closed on a file with no attempt table (a legacy database), with no open attempt, or with more than one. Its limit: a legacy production left with an open attempt by a pre-isolation in-place run that was killed outright would carry the evidence, and only the path guards stand there. It also guards only the window: `run_manifest_pipeline()` writes its attempt and per-source data before validation, and before those writes a fresh copy of production cannot be told from production by content, so the pipeline's own target refusal remains by path and file identity, plus one more: a candidate or rebuild target is a file the run creates or copies, so an existing target that is a symbolic link or has more than one hard link is refused before it is opened, whatever its name or place. The reuse preflight writes only to a disposable copy and needs no such guard. The invariant lives at the promotion boundary instead: `publish_candidate_atomically()` calls `assert_candidate_promotable()`, which refuses any closed candidate whose pointer does not name the run's own build under an `accepted` decision, or that still carries a provisional pointer or decision. Because the decision row is reused by every rebuild of a build, the acceptance must also belong to the attempt that produced the copy: the copy's last ingestion attempt over every bundle must be the run's own attempt, on the pointer's bundle, finished with zero errors under the run's build. "Last" rests on timestamps, so every pair of attempts in the copy must be strictly ordered (no missing start or end, tie or overlap, including between two earlier attempts); otherwise promotion is refused. There is no persistent attempt sequence, so this check cannot detect a clock that went back entirely: an attempt whose start and end both fall before an earlier attempt's start, with no overlap, sorts as earlier although it wrote later. The candidate is built and promoted within one run, so this needs a clock regression during that run; it is a known gap, not a guarantee. A copy that a later failed attempt (of the same or another bundle) has written to is refused even though its pointer still names an accepted build. A blocked candidate, or one whose window never restored, therefore cannot be promoted. The release gate, whose mart and identifier checks read pointer-filtered views, runs inside the window, and `run_quality_screens()` opens its own window because its warnings join the candidate's status. `validate_active_data_release()`, the published-isolation check and the fresh-connection test run after the window. On the copy their object is the pointer the file will carry if this build is blocked, the predecessor's: they verify the integrity of the predecessor's pointer in the copy, its filters, and that the copy's published views execute. They do not compare the copy's content with production; that production is unchanged by a blocked build follows from the blocked candidate never being swapped in. The pointer that will be published is checked again on the closed file at promotion, and by the post-promotion smoke test.

So the run and the published database stop being the same bytes. `run_isolated_update()` in `scripts/06_pipeline.R` copies, builds in the copy, and renames it into place only on acceptance. `compact_database.R` uses the same pattern for its own swap.

An accepted candidate deliberately retained by `run_isolated_update(..., publish = FALSE)` may
later cross that same boundary through `promote_retained_candidate()`. The retained entry point is
not a second publisher: both callers use `publish_candidate_atomically()` for the incumbent hash
check, pre-swap backup, marker-protected renames, fresh read-only smoke test, rollback, sidecar,
build manifest, run log, and durable promotion record. Retained promotion additionally requires a
hash-pinned `accepted_for_review_*.duckdb` inside the governed candidate directory and verifies its
accepted decision, active pointer, attempt, source bundle, schema, artifact record, release errors,
and any supplied release-scope and population identity. It stages identical bytes for the rename,
so the reviewed candidate remains unchanged and available as evidence.

**The limit, stated rather than implied.** Facts are still not versioned per build. The guarantee is that a build you did not accept cannot have altered the one you did, provable by hashing the file. It is not that an arbitrary past product can be reconstructed from inside one database; that would need a per-build fact namespace and is not attempted.

For `semantic_table` workbooks, raw preservation and semantic extraction share one in-memory list-cell matrix per worksheet. The raw content hash is computed from the same cropped active range used previously, while semantic parsers retain A1-based row and column coordinates. Sheets are processed sequentially, so a workbook with close to a hundred worksheets, such as the economic annex, is never read twice or held in memory as a whole.

The reference workbook is processed first because bank and finance-company views depend on its dimensions. The source registry order is therefore meaningful.

## Input contracts

- `config/source_registry.csv` declares publisher, format, folder, filename pattern, ingestion mode and semantic status.
- `config/release_input_scope.csv` declares an exhaustive, content-addressed product scope when a
  release must hold its source population fixed. Every registered source receives one exact-hash
  `admit` or `defer` decision; an absent source, changed hash, or new registration fails closed.
  The scope digest is part of that product's source-bundle identity, while the global registry and
  source-vintage provenance retain their separate meanings.
- `config/direct_schema.csv` guards the complete worksheet and header sets for bank and finance-company workbooks.
- `config/reference_schema.csv` guards all fifteen semantic-reference tables by worksheet and column signature; display names are hints only.
- `config/specs/*.yml` guards the ICC, EVE and FX layouts using anchors and expected tokens.
- `config/documented_source_contracts.csv` guards semantic-table Excel sources by required sheets, minimum parsed-sheet coverage, observations, lower date bounds, reviewed future horizons and series-disappearance tolerances.
- `config/sheet_modes.csv` holds reviewed parser-mode overrides, hierarchy status and continuation groups by source and sheet. A continuation group declares that several worksheets are chronological segments of one published series, so they share a series identity while keeping their own lineage.
- `config/table_status.csv` declares the reviewed research status of every source table (`validated`, `provisional`, `needs_remodeling`, `quarantined`). Only `validated` tables reach `v_research_series`, and a source or worksheet with no declared status blocks the release.
- `config/long_csv_contracts.csv` guards typed CSV tables by row count, date range, unique key where applicable and required currencies.
- `config/concept_mappings.csv` contains only reviewed cross-source semantic relationships. Automatic source identities are generated separately and never imply equivalence.
- `config/missingness_contracts.csv` declares whether absence means a regular-calendar gap, a structurally absent event, a conditional panel row, or an observed-only curve node.
- `config/panel_resolution.csv` records reviewed canonical rows, exact duplicates, recovered measure splits, and quarantines for direct-panel natural-key collisions.
- `config/canonical_series.csv` and `config/canonical_series_members.csv` define reviewed economic series and their source members, including effective dates, precedence, and overlap policy. Unsigned proposals are inert.

## Complex workbook normalization

`scripts/03_curate_documented.R` classifies recurring worksheet layouts by the observed period axis, never by sheet position alone. Annex and payment tables use one of eight explicit orientations: horizontal year, horizontal date, horizontal year-quarter, horizontal year-month, vertical date, vertical year, vertical month/year block or vertical quarter/year block. Each observation retains the source sheet, row and column.

Year-like numeric values are not sufficient evidence of a time axis. Four-digit years may carry a narrowly defined publisher footnote suffix, but a candidate row or column must contain an ordered sequence with plausible gaps. This prevents ordinary exchange rates or monetary values in the 1900–2100 range from displacing the actual year labels.

The credit survey, exchange-house bulletin, insurance fiscal years, daily exchange quotations, row-event tables, compensatory sales, monthly CDA maturity panels and daily TCN calendar grids use source-specific parsers because their semantics are richer than orientation alone. The CDA workbook publishes one `Datos al ...` date per worksheet with maturity down rows and institution/measure columns across them; its parser retains those labels and does not infer blank-cell meaning or volume scaling. The TCN workbook publishes months across columns and day numbers down rows in separate annual Compra/Venta worksheets; its parser constructs dates from those three published axes, preserves `ND` only as raw evidence and does not assert currency, unit or cross-year continuity. Row-event identity uses published dimensions first and a value-invariant occurrence lane only when the source omits an operation identifier. Official BIC, entity and currency reference blocks are loaded before observations are joined. The per-sheet outcome is written to `documented_table_catalog`; failure to meet a source contract rolls back that source vintage.

Documented-series identity uses source, worksheet, semantic label path and frequency. Inferred unit and currency are validated attributes rather than key material. A prior-vintage continuity table detects disappeared identities even if source row counts remain unchanged. Positional collision disambiguators are explicitly marked and unresolved additive hierarchy is propagated as a query-visible warning.

Observation construction deliberately separates repeated series metadata from period values. Parsers collect values and coordinates first; unit/scale/currency inference is evaluated over distinct semantic label/title keys and joined back. Identity hashes and participant matches similarly operate over distinct keys. Explicit overrides from specialized parsers always take precedence over inferred metadata.

Long CSVs dispatch through a separate guarded path. They are read as text against an exact header signature, converted with an explicit locale and written at their natural analytical grain. They do not enter the Excel report-cell layer.

Some official exchange-house `.xlsm` worksheets declare Excel row 1,048,576 because of formatted blank cells. XML inspection records both the declared dimension and the bounds containing values, inline strings or formulas. `read_dimensioned_sheet()` reads from A1 only through the last meaningful cell, preserving exact Excel coordinates while preventing million-row allocations.

## Extension rules

A new semantic source must define:

- a stable source identifier and content-vintage policy;
- exact guards for relevant sheets, tables or structural tokens;
- period construction, frequency and publication-date inference;
- separate unit and scale fields;
- currency, index base, hierarchy and total/component behavior;
- explicit discard rules;
- key uniqueness plus at least one range, continuity or accounting check;
- a real-file smoke-test assertion.

Report-style sources use content-addressed worksheet storage. A new vintage always receives a sheet link, but physical cell rows are written only when the sheet-content hash is new. `report_cells` reconstructs the familiar full-vintage representation as a view.

Concepts from different publishers remain distinct until a documented concordance establishes equivalence. No fuzzy match may silently create an analytical mapping.

## Regression execution boundary

The standard `run_tests.R` entry point delegates to `probar.py`.

- **What it copies.** The runner copies code, contracts and tests into a disposable workspace before
  invoking testthat. It also copies source inputs and the database when they are present.
- **What it needs without data.** Without them the suite still runs, and the data-dependent tests
  skip.
- **How the copy is protected.** The isolated entry requires both an environment flag and a fixture
  marker, so tests that rewrite archive metadata operate only on the copy.
- **How the live area is checked.** The runner compares the SHA-256 of the live database and of the
  archive manifest before and after execution. A mismatch fails the run.

This test boundary is separate from candidate publication and does not authorize a release.
