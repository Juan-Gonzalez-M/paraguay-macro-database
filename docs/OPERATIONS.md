# Operations manual

## First run

1. Open `paraguay-macro-database.Rproj` in RStudio, or work from the repository root.
2. Run `renv::restore()` once to reproduce the recorded environment. `source("scripts/00_install_packages.R")` is the fallback without `renv`; it installs by name rather than by version. `run_update.R` refuses to build against an environment that differs from `renv.lock` unless `PARAGUAY_MACRO_ALLOW_ENV_DRIFT=1` is set, which is recorded as a flag on the build.
3. Run `Rscript run_tests.R` (or `python3 probar.py`) to validate the environment in an isolated copy. Python 3 is required, with about 2 GiB free without a database and about 12 GiB with one. Review `RESULT.json` and `regression.log` under `outputs/isolated_tests/<timestamp>/`; remove the disposable copy only after reviewing its result. The live DuckDB and archive manifest must retain their pre-test hashes. Data-dependent tests skip when no inputs are present.
4. Place source files as described in `DATA_SOURCES.md`, then run `./update_database.sh --scope=none` (or `Rscript run_update.R --scope=none`) to build the database.
5. Review all output files listed in the README, especially `outputs/documented_source_coverage_latest.csv` and `outputs/documented_series_continuity_latest.csv`.
6. For a changed complex workbook, inspect `outputs/documented_sheet_drift_latest.csv`; any `missing_sheet`, `observations_shrank`, or `series_shrank` result is an error requiring explanation.
7. Inspect continuity changes. A `documented_series_identity_break` or `documented_series_metadata_changed` error means the new publication is not accepted even if its total row count grew.
8. Inspect `outputs/ingestion_stage_timings_latest.csv`. A clean first build is naturally heavier; a repeated update with unchanged hashes should report `reuse_and_validation` rather than full curation.

Concept mappings are maintained separately in `config/concept_mappings.csv`. Adding a row is a semantic assertion, not routine ingestion maintenance; record the official evidence, reviewer and date before running the update.

Table statuses are maintained in `config/table_status.csv`. Every registered source needs a `*` row, which covers any worksheet without a row of its own. A newly published worksheet therefore lands on the source's wildcard status — normally `provisional` — rather than arriving unstatused: it **is** in the catalogue and queryable, and what the wildcard withholds is research validation, not the data. `validate_database()` raises `table_status_incomplete` and blocks the release only if a source has no row at all. Promoting a table to `validated` publishes it through `v_research_series` and the `v_mart_*` views, and requires a named reviewer, a review date, an evidence URI and an answer to each of the five review questions — it asserts that an economist checked the table's definitions, units, period conventions, hierarchy and methodology, which is not something the automated gates can establish. A database `CHECK` enforces the reviewer, date and evidence, so the claim cannot be made by editing the table directly either.

Each row also states a `parser_claim` — `none`, `unread_cells` or `cell_reuse` — describing what it asserts about the parser. `validate_governance_drift()` checks that claim against the reconciliation this release computed, in both directions, and blocks if a row still describes a defect that is fixed or stays silent about one that is live, so a status note cannot go on describing a parser defect after it has been repaired.

## Connecting to the database

Open it the way you would open any DuckDB file. Nothing has to be configured:

```r
con <- DBI::dbConnect(duckdb::duckdb(), "database/paraguay_macro_pilot.duckdb", read_only = TRUE)
DBI::dbGetQuery(con, "SELECT * FROM marts.v_mart_prices LIMIT 10")
```

Every stored view and macro names its dependencies in full, so a default connection resolves them. **Do not set a `search_path`.** If a query only works after you set one, that is a defect: report it, because it means an object shipped unqualified and the release gate missed it.

`scripts/05_query_helpers.R` is the supported read interface — `series_latest()`, `series_as_of()`, `series_revision_history()`, `series_by_concept()`, `concept_catalogue()` — and it opens exactly the connection above.

Tables live in several schemas, so an object that bound its tables by bare name would resolve only against the search path the pipeline sets on its own connections, and would fail from anyone else's with `Catalog Error: Table with name dim_series does not exist`. Two gates prevent that:

- **`unqualified_object_dependency`** reads the stored SQL back out of the database and rejects a bare reference to a project object.
- **`fresh_connection_object_failed`** opens a second connection with nothing configured and executes every view and every macro on it.

Both are error-severity and block the release. `compact_database.R` runs the execution check too, before it swaps anything.

## Where things live

Tables sit in storage layers, and the layer says what the object is for rather than what it is called:

| Layer | Holds | Example |
|---|---|---|
| `raw` | file, sheet and cell evidence exactly as read | `raw.report_cell_values`, `raw.source_files` |
| `staging` | typed parser output and parser diagnostics | `staging.documented_series_snapshot` |
| `canonical` | the curated economic layer | `canonical.dim_series`, `canonical.fact_series_events` |
| `marts` | the research-facing interface (views only) | `marts.v_mart_prices` |
| `audit` | governance, review status, reconciliation, release evidence | `audit.table_status`, `audit.quality_flags` |

`main` holds pipeline and diagnostic views only; no table is kept in it, and `storage_layer_unassigned` warns if one appears. The stable public interfaces are the `catalog`, `explore` and `research` schemas described in `docs/RESEARCH_DATABASE_GUIDE.md`.

The fact table is keyed on `(series_sk, period, vintage_sk)`: BIGINT surrogates, because a key over two long text columns would cost more index than table. The human `series_id` and `vintage_id` stay on every fact row and stay unique in the dimensions, so no query has to know the surrogates exist; three release-gate tests assert the two never diverge.

## Research marts and the `_all` split

Each domain mart is published twice and the names mean different things:

- `marts.v_mart_<domain>` carries only rows whose worksheet an economist validated **and** whose source cells reconcile. Use this one. It stays empty until a worksheet has been validated, and an empty mart is the honest answer in that state.
- `marts.v_mart_<domain>_all` carries everything, including provisional worksheets. Use it knowingly, for exploration, and do not report from it without saying so.

`marts.v_research_series` is the series-level equivalent: one row per series, validated only if **every** worksheet the series was assembled from is, **and** the series carries a complete research-eligibility record — unit, scale, frequency, stock/flow, nominal/real and seasonal adjustment, none of them left at `not_reviewed`.

Catalogues are published per series grain: `marts.v_catalogue_scalar_series` is the macroeconomic surface, and `v_catalogue_event`, `v_catalogue_curve_panel` and `v_catalogue_entity_panel` hold auction tenders, curve nodes and per-institution statement lines. Quote the scalar count when asked how many macroeconomic series this database holds; the others are complete and queryable but are not series about the economy.

Grain is declared in `config/source_grains.csv`, one row per source under the `*` wildcard, plus optional rows per worksheet that override it. Add a worksheet row when one workbook mixes structures — direct investment is the case in the file: the source is `scalar_series`, and its `Cuadro 5` and `Cuadro 7` are foreign direct investment stocks by country, which is an entity panel. Every registered source still needs its `*` row; a missing one stops the run.

## Defect states, and what "balanced" covers

A worksheet's reconciliation status is derived, not configured:

| Status | Meaning |
|---|---|
| `balanced` | every numeric cell inside the parsed region is an observation or a classified non-observation |
| `defects_recorded` | fully classified, but a reviewed rule says published data is not being read |
| `unexplained_cells` | a numeric cell matches no rule — **blocks the release** |
| `cell_reuse_detected` | one source cell feeding several observations — **blocks the release** |

A `defects_recorded` worksheet keeps its `table_status` at `needs_remodeling` with `parser_claim = unread_cells`, is excluded from `v_research_series` and from every validated mart, and cannot be promoted. `validate_governance_drift()` checks the claim against the measured reconciliation in both directions, and `governance_note_stale_count` checks any number written into a status note against the live metric it names.

**`balanced` speaks only for the rectangle the parser consumed.** The cells outside it are classified rather than merely counted. `source_region_classification` is built from the raw cell layer independently of what the parser emitted, over every documented worksheet, and every cell resolves to a rule in `config/source_region_rules.csv` or to `unreviewed`:

| Classification | Meaning |
|---|---|
| `period_axis` | the year or date column the sheet is indexed by; Excel stores a date as a number |
| `row_index` | a row number, ordinal or published code beside the data |
| `header_or_note` | a numeric header, footnote marker or note outside the table body |
| `report_layout_derived` | cumulative-to-date and variation columns: report layout, not a time observation |
| `out_of_scope_block` | a second table on the worksheet this parser does not claim |
| `data_not_ingested` | published data no parser region reaches — **blocks promotion to `validated`** |
| `unreviewed` | nobody has said which of the above it is — **blocks promotion to `validated`** |

Neither blocks the release: a gate nobody can pass is a gate that gets switched off, and nobody classifies tens of thousands of cells in one sitting. Both block promotion, because a worksheet whose region has not been examined has not been shown to be complete.

Work the queue from `outputs/source_region_review_worklist.csv`, add a rule with the worksheet evidence quoted, and re-run. `source_region_rule_unused` tells you a rule stopped matching — usually because a parser repair landed. Note that a rule's `source_sheet` is matched byte for byte: several published worksheets end in a space (`CUADRO 10 `, `Subastas 2015 `), and the register keeps them exactly as the publisher typed them.

### The delimited sources, where the unit is a row

The two CSV sources are accounted for in the same table under the same rule, with `source_sheet = 'data'` and a row where a worksheet has a cell:

```text
source data rows = accepted rows + rejected rows + documented exclusions
```

Source rows come from the recorded content bounds, accepted rows are the snapshot, and rejected rows are `staging.discarded_rows`. A residual is `unexplained_cells` and blocks, exactly as it does for a worksheet.

This is what stops a permissive reader from silently dropping rows that fail to parse: a lost row is either a recorded rejection with a reason or an unexplained residual that blocks.

Every recorded rejection carries a reason from `ROW_REJECTION_REASONS`, and `config/row_rejection_reasons.csv` says what each one means and whether seeing it is expected:

| Reason | `expected` |
|---|---|
| `non_data_note` | a labelled row with no numeric value: a heading, note or footnote — **expected** |
| `missing_mandatory_dimension` | a real publisher record the grain cannot place — **expected** |
| `invalid_date`, `invalid_numeric_token`, `unsupported_currency`, `out_of_range_value`, `duplicate_key`, `unrecognized_period_with_values` | **unexpected**: the publication has changed shape or the contract is wrong |

An **undeclared** reason is an error and blocks the release. An **unexpected** one is a warning: the reason is understood, and its appearance means something changed. To add a reason, add it to `ROW_REJECTION_REASONS` in `scripts/01_utils.R` *and* to the register — the reader checks the two sets match in both directions, so neither can drift.

## Accepting or blocking a release

A run decides a **product**, not a source bundle, and publishing is a pointer.

```sql
-- what is published right now, and what decided it
SELECT a.data_release_id, a.promoted_at, d.status, d.schema_version, d.error_count, d.warning_count
FROM audit.active_data_release a JOIN audit.data_releases d USING (data_release_id);

-- every decision ever recorded, none of which can be rewritten
SELECT data_release_id, source_bundle_id, status, decided_at, decided_by FROM audit.data_releases
ORDER BY decided_at DESC;
```

**A failed run does not withdraw the database it failed to replace.** A `release_id` hashes only the source files, so several builds can share one bundle. Each build therefore records its own verdict, and a blocked build never touches the pointer. The previously published build stays published while you read the flags and repeat the run.

Every published interface — `v_series_latest`, `series_as_of_date()`, the `v_latest_raw_*` direct panels, the documented family, both market views and every `marts.*` view — resolves through that pointer. Each has an unfiltered `_all` twin; use those to inspect an unpublished build, never for research output.

What each object publishes is declared in `config/public_view_contract.csv`. **Adding a view without a row there blocks the release** — deliberately, because a view nobody has classified is one nobody has decided researchers should read. Set `public_scope` (`current`, `all`, `history`, `reference`, `diagnostic`), say why in a sentence, and put your name on it. If the view carries the release boundary in its own body rather than reading something that does, set `carries_release_boundary` to `TRUE`; the release verifies that claim against the stored SQL.

### A build runs in its own file

A run does not write the published database at all. `run_isolated_update()` copies `database/paraguay_macro_pilot.duckdb` to `database/candidates/candidate_<stamp>.duckdb`, runs the whole pipeline there, and renames the candidate into place only if the build is accepted:

```text
production (untouched, still published)
        │ copy
        ▼
database/candidates/candidate_<stamp>.duckdb  ← every write the run makes
        │
   accepted? ──no──▶ database/candidates/blocked_<stamp>.duckdb
        │                (production is byte-for-byte unchanged)
       yes
        ▼
  production ─▶ database/backups/paraguay_macro_pilot_pre_swap_<stamp>.duckdb
  candidate  ─▶ production
```

The pointer alone prevents a failed build from *withdrawing* the published database, but not from *changing* it. Published views resolve vintages through the source bundle rather than the build, sources commit one at a time long before the decision exists, and the schema migrations' `invalidate_v*()` steps delete published facts before the run even begins. None of that can reach production, because the run and the published file are not the same bytes.

For a candidate that must go to independent review before publication, call the same wrapper with
`publish = FALSE`. The wrapper still copies the incumbent, runs the complete pipeline, records the
immutable decision, and verifies that the candidate's active pointer names the new accepted build.
It then retains the file as
`database/candidates/accepted_for_review_<stamp>.duckdb` and returns before the production rename,
backup, or published-artifact sidecar step. This is a handoff state, not production acceptance.

After independent acceptance, `promote_retained_candidate()` is the supported continuation of that
handoff. Call it through `scripts/load_project.R` and supply the explicit candidate path, candidate
SHA-256 and bytes, incumbent production SHA-256, build, source-bundle, attempt, and schema identity;
for a scoped release also supply its scope ID and digest. The function accepts only a governed
`accepted_for_review_*.duckdb`, opens it read-only to verify the complete accepted release state,
takes the ordinary update lock, stages a byte-identical copy, and calls the same atomic publisher as
`run_isolated_update()`. A failed rename or post-swap smoke test restores the incumbent. Success
leaves the retained candidate unchanged, the incumbent under `database/backups/`, and a compact JSON
record under `database/releases/promotions/`.

What it costs: a full copy of the database at the start of every run, and roughly twice the database size in free space while a run is in progress. What it does **not** give: facts are still not versioned per build, so an arbitrary past product cannot be reconstructed from inside one file. The guarantee is that a build you did not accept cannot have altered the one you did.

**A blocked run leaves `outputs/` describing the blocked build, not the database you have.** That is deliberate — diagnosing a block needs the blocked build's reports — and `outputs/update_report.md` says so in its first line. Query the retained candidate directly to inspect what the failed build produced.

### Release-scoped source admission

The source registry declares the project's global inputs and keeps `required=TRUE` meaningful.
When a product decision freezes a narrower population, `config/release_input_scope.csv` separately
names one exact full SHA-256 `admit` or `defer` decision for every registered source. The resolver
first discovers all current files under the ordinary registry rules and then compares that complete
population with the selected scope. It does not make a deferred source optional: missing files,
changed hashes, duplicate candidates, newly registered sources without a decision, and stale scope
rows are unresolved-scope errors. Exact deferrals are retained as release diagnostics and never
enter the admitted manifest, `audit.release_sources`, or ingestion layers.

A scope is selected with `--scope=<scope_id>` (or `PARAGUAY_MACRO_RELEASE_SCOPE`); `--scope=none`
builds the unscoped global population. Deferred inputs remain in `input/current/` and the immutable
archive for later onboarding; changing a hash requires a new scope decision rather than silently
extending the existing one. The canonical scope digest joins
the admitted content hashes in `release_id`, giving the scoped product an identity distinct from an
older unscoped bundle containing the same admitted bytes.

### One writer at a time

An update takes a lock at `database/.update.lock` before it copies anything, and releases it however the run ends.

This is not belt-and-braces on DuckDB's own lock — DuckDB's lock does nothing here. The whole point of the candidate design is that production is never *opened*; it is only copied. Two updates could therefore copy the same published database, build independently, both be accepted, and both rename over production. The last one would win, and the other release would vanish silently along with its build identity and every diagnostic it produced.

- A **live** holder refuses the second run and names the process, host and start time.
- A holder whose process is **gone** is reported and taken over. A crashed update must not block the run that fixes it.
- If you are certain a lock is dead and the takeover did not fire — a different machine, say — remove the directory by hand.

**The base is verified too**, because a lock cannot cover every case: a lock inherited from a dead holder, or an operator restoring a backup by hand mid-build, produces a state no lock sees. The production file's SHA-256 is recorded when it is copied and re-checked immediately before the swap. If it changed, the run refuses and **keeps** its candidate under `database/candidates/unpublished_<stamp>.duckdb` — it is a complete accepted build, and you will want it to diff against whatever replaced its base.

### If a swap is interrupted

Between moving the published database aside and moving the candidate in, the published pathname does not exist. A soft failure is rolled back automatically; a hard kill in that window is not.

`database/.swap_in_progress` exists only during that window. If a run finds it, it **refuses to start** and tells you to read it. The file names three paths:

```
moved_aside=database/backups/paraguay_macro_pilot_pre_swap_<stamp>.duckdb
candidate=database/candidates/candidate_<stamp>.duckdb
publication=database/paraguay_macro_pilot.duckdb
```

Move whichever you want published to `publication`, then delete the marker. The two candidates are the previous database and the new build; both are intact, and the choice is yours.

### Verifying the published file

Every accepted swap writes `database/paraguay_macro_pilot.duckdb.sha256` after the file is closed, checkpointed and renamed — the one moment its bytes are final. It is in the format the standard tool reads:

```
(cd database && shasum -a 256 -c paraguay_macro_pilot.duckdb.sha256)
```

The hash lives beside the file rather than inside it because **a file cannot contain its own hash**: writing the row changes the bytes the row describes, and a size read from a connection that is still open is short of the final file. A database therefore records the hashes of artifacts *other* than itself: `audit.distribution_artifacts` carries the real hash of the database each build replaced, and `compact_database.R` records the same link between what it consumed and what it produced.

### Overriding a decision

Nothing here is meant to be edited by hand, and **editing `audit.releases.status` does nothing**. Published views resolve through `audit.active_data_release`, and `audit.data_releases` records one immutable decision per product. A hand-edited status changes a lifecycle record and no data.

There are two supported interventions:

- **To withdraw the current build**, restore the database it replaced. Every accepted swap leaves it at `database/backups/paraguay_macro_pilot_pre_swap_<stamp>.duckdb`, and `audit.distribution_artifacts` records each artifact's size and build beside the build that produced it. Stop anything reading the database, move the current file aside, move the backup into its place, and confirm `audit.active_data_release` names the build you intended.
- **To publish a corrected build**, fix the cause and re-run. A run that is accepted publishes
  itself and one that is not cannot.
- **To publish an already retained accepted candidate**, use `promote_retained_candidate()` with
  its independently authorized identity and the exact incumbent hash. This path refuses blocked,
  incomplete, modified, moved, already-active, or stale-base candidates and uses the same publisher
  and rollback path as a build-and-publish run.

Restoring requires a pre-swap copy to exist. If backups have been pruned, the current database has
no local predecessor; rebuild from `input_archive/` with `rebuild_from_archive.R` instead.

There is no supported way to promote a build the gates blocked. That is not an oversight — both
`promote_data_release()` and retained-candidate validation refuse a product not decided `accepted`,
and the refusals are tested.

### Building from an uncommitted tree

A release built from a working tree with uncommitted tracked changes **blocks**, with
`dirty_tree_build`. A database whose code is not in the history cannot be reproduced by anybody,
including its author, so the normal procedure is to commit and re-run.

For a development build, the override is deliberate and spelled out:

```sh
PARAGUAY_MACRO_ALLOW_DIRTY_BUILD=1 Rscript run_update.R --scope=none
```

It proceeds and records `dirty_tree_build_overridden` as a warning on the build, so the resulting
database is visibly a development artifact and cannot later be mistaken for a research release. This
is the same shape as `PARAGUAY_MACRO_ALLOW_ENV_DRIFT=1`, which does the same for the environment
check, and neither can be set by accident.

The database file itself is excluded from the dirtiness test: a run writes it, so counting it would
make every build dirty by construction. A git call that fails reports `NA`, which warns rather than
passes — a check that cannot tell whether the tree is clean must not answer "clean".

### Signing off an economic review

`config/series_review.csv`, `config/canonical_series.csv` and the other judgement registers ship
empty and stay empty until a person fills them. Nothing in the pipeline writes them, and a
half-finished row blocks the release rather than half-promoting a series.

`config/unit_overrides.csv` is the narrow exception and is not a review: it corrects a unit, a
currency or an index base where a worksheet's inherited unit contradicts the published title, and it
makes no claim that anybody has reviewed the economics of the series. A row in it never admits a
series to a research mart. If a correction in it names a series that no longer exists — identity is
positional on many worksheets, so a rebuild can move it — the release blocks rather than silently
applying nothing.

## Recording where a source came from

`config/source_vintages.csv` is the acquisition record, keyed by `source_id` and the file's SHA-256. Fill `official_release_date`, `official_url`, `release_identifier`, `retrieved_at` and `retrieval_method` when you download a file; the licence field records the publisher's terms. It ships with every row `pending`.

The release warns while it is incomplete: `publication_date_inferred_from_content` lists every vintage whose availability is still being guessed from a filename or from the content. `official_release_date` outranks both, so recording it is also how you correct a date the pipeline inferred wrongly — the next run picks it up even for an unchanged file, and propagates it to every snapshot and fact of that vintage.

`available_at` is a separate field and a separate fact: when the file actually became available to you, which is not the reference period it covers and not necessarily the date printed on it. It is what `series_as_of_date()` ranks by when it is present, so a point-in-time query is only as honest as this column. It is derived rather than typed — the official release date when one is recorded, the retrieval time otherwise — so record both and let the rule choose.

`availability_quality` says how good that answer is, and is required whenever an availability timestamp exists. `official_release` is the publisher's own timestamp; `retrieval_time` is when an operator fetched the file; `inferred_upper_bound` is when the file entered the immutable archive, which bounds acquisition from above and is all that survives for a vintage ingested without an acquisition record. All three are safe in the same direction — later than true availability, so an as-of query sees less rather than more — but only the first two support a real-time claim. An undeclared value blocks the release; an inferred one warns.

[docs/ACQUISITION_RUNBOOK.md](ACQUISITION_RUNBOOK.md) is the full procedure, including what to do when a publisher re-posts identical bytes and how to confirm the as-of interface answers correctly after a revision.

### Retaining a superseded workbook

With only one vintage per source, `series_as_of_date()` returns zero rows for any cutoff before that vintage became available. That is the absence of history, not of the mechanism. Every retained vintage is a past information set; the archive is what makes it one.

Two rules:

- **Do not leave the old workbook in `input/current/<source>/`.** Selection is by the SHA-256 recorded in `config/source_vintages.csv`, so two candidate files in one folder stop the run by design. Replace the file, and let `input_archive/` keep the predecessor — it is content-addressed as `input_archive/<source_id>/<sha256>.<ext>` and is never overwritten, so the previous vintage is retained by the act of ingesting the new one.
- **Never prune `input_archive/`.** `validate_archive_integrity()` re-hashes every archived file on every release and raises `archived_vintage_unverifiable` — an error, which blocks — if a vintage the database reports cannot be re-read or no longer matches its recorded hash. A vintage without its bytes is not retained; it is a row claiming to be.

`outputs/vintage_retention_status.csv` reports, per vintage, the archive state and how many vintages that source now holds. While a source holds one, that row says so and says what it costs: no revision history and no as-of reconstruction.

To ingest a historical workbook you still have, put it in the folder on its own, record its hash in `config/source_vintages.csv`, run, then restore the current file and run again. Both vintages then exist and `series_as_of_date()` has something to rank.

Each run mints a bundle whose id is a hash of the manifest, so the two runs produce two different bundles and the pointer ends on the second. The current views filter to the bundle the pointer names, so ranking over them would make the historical vintage invisible to every cutoff.

The as-of interface therefore ranks over `main.v_series_observations_history`: every vintage belonging to **any accepted data release**, which is the population a point-in-time question is actually about. Three consequences worth stating plainly:

- **A superseded vintage stays answerable.** That is the whole point, and it is what makes retaining workbooks worth doing.
- **A build that was never accepted is never knowable**, at any cutoff. It was not published, so nobody could have read it, and admitting it would be look-ahead in the one interface that exists to prevent look-ahead.
- **Blocking a bundle today does not erase what it published yesterday.** Current views empty immediately, because the pointer moves; as-of keeps answering, because a later failed rebuild does not un-happen an earlier publication.

`series_as_of_date()` and `series_statement_as_of_date()` are declared `history` in `config/public_view_contract.csv`, not `current`. The release lint requires a `current` object to descend from the active-pointer carrier, which an as-of interface by design does not.

## Sharing a database file

`raw.source_files` records `source_path` and `archive_path`, which are absolute workstation paths:
run metadata, true of the machine that ingested the file and of nothing else. The portable lineage
is `source_uri`, `archive_uri` and `sha256`. Before sharing a database file, compact it (see below)
and check that its contents are covered by the publishers' terms in `DATA_SOURCES.md`.

## Schema migrations

**See [SCHEMA_MIGRATIONS.md](SCHEMA_MIGRATIONS.md).** It is generated from the migration registry (`SCHEMA_MIGRATIONS` in `scripts/02_extract_raw.R`, which is also what the invalidation steps read) and the `schema_version` table on every release. `validate_database()` raises `migration_runbook_stale` if the generated file falls behind. To change what it says, change the registry, not the file.

## Recording an identity migration

Any run that changes how `series_id` is built retires identifiers, and the release gate blocks until the move is recorded. After such a run:

```
Rscript build_migration_map.R database/backups/<the backup taken before the run> schema_<from> schema_<to>
```

The map is always written into the production database, whichever pair of releases is compared. To record an older hop whose "current" side is itself an archived file, pass that file as a fourth argument. Recording every hop matters because resolution is transitive: an identifier published two releases ago may have been renamed twice before reaching the live catalogue.

If `run_update.R` stops with `Release gate: the run produced error-severity quality flags`, read `outputs/quality_flags_latest.csv`. A `superseded_identifier_unresolved` flag means exactly this step is outstanding.

## Reclaiming space after a migrating release

The database file grows on every run and never shrinks on its own. A run that rewrites a table writes the replacement blocks before releasing the old ones, so the file expands to that run's high-water mark; the freed blocks are reused by later runs but are never returned to the operating system. `docs/DATABASE_STORAGE.md` explains the mechanism.

Run the compaction after any migrating release, and after any burst of repeated runs:

```
Rscript compact_database.R
```

It backs the database up to `database/backups/`, copies every object into a fresh file, and swaps that in **only** if the two are content-identical. Row counts are not enough — a defect that moves a value between two rows, swaps two columns or drops a column default leaves every count unchanged — so every table is compared as a multiset in both directions with `EXCEPT ALL`, alongside column definitions and defaults, view SQL, constraints, indexes, sequences, macros and the schema version. If anything differs it deletes the candidate and leaves the live database untouched.

A routine run claims little extra space, a migrating release that re-ingests a large workbook claims space comparable to the tables it rewrites, and a compacted file is the size of the live data. Read these as the space a run must be able to *claim*, not as permanent growth. Freed blocks go back on the file's own free list and the next run writes into them before extending the file, so a steady monthly cadence climbs to a plateau and stays there — the file stops growing well before the sum of these numbers. What compaction reclaims is the plateau itself, and only a burst of migrating runs pushes that plateau far above the live data.

Report used and free blocks after each release rather than watching the file size:

```r
DBI::dbGetQuery(con, "
  SELECT round(used_blocks * block_size / 1048576.0, 1) AS used_mib,
         round(free_blocks * block_size / 1048576.0, 1) AS free_mib,
         round(100.0 * free_blocks / total_blocks, 0)   AS pct_free
  FROM pragma_database_size()")
```

Compact before copying or distributing a database file, since every copy carries the free blocks too.

### Classifying unrecognised backups

A copy whose name matches no retention class is reported and ignored. What it is cannot be read from its name, but it can be read from inside it: every DuckDB file states the schema version it was left at.

```
Rscript prune_backups.R --classify            # read each one, propose names, rename nothing
Rscript prune_backups.R --classify --apply    # rename
```

It opens each unrecognised file read-only and names it for what it contains. **The earliest copy at each schema version is that step's migration evidence and is kept; a second or fifth copy at the same version is a working snapshot from one session and ages out.** `outputs/backup_inventory.csv` records the mapping. Nothing is deleted, and `--classify --apply` renames only; deletion is the separate `--apply` below.

### Retaining and pruning copies

Compaction reclaims free space *inside* the live file. What fills `database/` is everything beside it: every compaction writes a full pre-compaction copy, and every accepted build leaves the database it replaced. Both leftovers are worth keeping, for a while, and nothing removes them automatically.

The retention rule reads the filename:

| Prefix | Written by | Rule |
|---|---|---|
| `paraguay_macro_pilot_pre_swap_` | an accepted build, before the swap | rolling |
| `paraguay_macro_pilot_pre_compaction_` | `compact_database.R` | rolling |
| `blocked_` (in `database/candidates/`) | a build that did not pass its gates | rolling |
| `accepted_for_review_` (in `database/candidates/`) | an accepted candidate deliberately retained with `publish = FALSE` | **reported, never touched** |
| `paraguay_macro_pilot_pre_migration_schema<N>_` | a schema step that re-ingests sources | **kept** |
| `paraguay_macro_pilot_milestone_<label>` | you, deliberately | **kept** |
| anything else | — | **reported, never touched** |

```
Rscript prune_backups.R            # says what it would delete, deletes nothing
Rscript prune_backups.R --apply
Rscript prune_backups.R --keep=5 --apply
```

**It is dry-run by default and the pipeline never calls it.** A rule that deletes databases as a side effect of a build is one that will eventually delete the copy you needed, and the pre-swap backup exists precisely for the runs where something has gone wrong. Deleting a database is an operator's act.

A hand-named copy in `database/backups/` matches no class and is reported rather than deleted. Rename it to `paraguay_macro_pilot_pre_migration_schema<N>_...` or `paraguay_macro_pilot_milestone_<label>` to keep it deliberately, or remove it by hand.

## Routine replacement

1. Close the Excel workbooks.
2. In each updated source folder under `input/current/`, remove the old current workbook and place the newest official workbook.
3. Do not rename folders or edit `input_archive/`.
4. Run `./update_database.sh --scope=none` (or `--scope=<scope_id>` for a scoped release).
5. Accept the update only after reviewing status, errors, warnings, semantic coverage and documented financial mapping coverage.

Replacing only some source files is valid. Unchanged hashes reuse their existing vintages.

## Reference workbook procedure

Treat `input/current/bank_reference/Referencias_bancos_financieras.xlsx` as a governed input. When it changes:

1. confirm that the workbook is an official/reviewed version;
2. replace the current file;
3. run the test suite;
4. run the update;
5. compare named-table counts and documented mapping coverage with the previous run.

Autogenerated Excel table names may change without intervention. A failure should be investigated only when no unique worksheet-plus-column-signature match exists or when the columns themselves changed.

Never weaken `config/reference_schema.csv` merely to make a changed workbook pass. First determine whether the change is structural only or changes the statistical meaning.

## Failure interpretation

### `source_ingestion_failed`

The affected source transaction rolled back. Read the detail in `outputs/quality_flags_latest.csv`. Prior valid values remain available.

### `documented_mapping_below_threshold`

One or more new source codes/labels do not match the reference tables. Inspect the raw label and obtain an updated verified reference. Do not add fuzzy or memory-based mappings.

### Date guard failure

Confirm the actual Excel cell type and epoch. Do not expand the acceptable date range to accommodate an unexplained future date.

### Subtotal failure

Check frequency membership, signs, missing components and published adjustments. The known 2004 FX annual non-additivity is documented in `config/validation_exceptions.csv`; an unlisted year remains an error.

### Multiple candidates

Remove the stale file or deliberately configure a multi-file source. The warning states which file was selected.

### Documented-source contract failure

The workbook no longer contains the required worksheets, too few worksheets matched a supported orientation, or extracted coverage collapsed below the configured baseline. Compare `documented_source_coverage_latest.csv` with the new workbook and inspect its changed headers before modifying a parser or contract.

### `documented_units_need_review`

The data loaded, but the workbook did not state a unique unit in enough title/header paths. Filter `v_documented_series_catalogue` for `unit = 'source_units'`. Add a reviewed source-specific override only after confirming the official table note; never replace it with a guessed currency or index unit.

### `positional_series_identity`

Repeated source labels required a row/column collision suffix. The data is queryable, but inspect `identity_stability = 'positional'` when the workbook layout changes.

### `positional_lane_series_identity`

The official file contains multiple rows with the same period and semantic dimensions but no transaction identifier. Every row is retained in deterministic source order and observed values are excluded from identity. Inspect the affected source coordinates when comparing a structurally changed publication.

### `source_ingestion_failed` during discovery

The workbook could not be inventoried or registered. The source is recorded with `failed_structure_or_ingestion`, the detail is written to quality flags, and subsequent sources continue. Replace or repair the file; do not delete prior valid vintages.

### `documented_hierarchy_unresolved`

Published totals and components coexist without reviewed parent-child keys. Filter by sheet and choose either the published aggregate or its components; never sum every series blindly.

### Long-CSV contract failure

The CSV header, minimum row count, date range, transaction key or required currencies changed. Confirm delimiter/encoding and obtain the complete official file before changing `config/long_csv_contracts.csv`.

### `blocked_release_visible`

An error, and read the detail: it covers three different failures.

**"declare no public_scope"** — a view was added without a row in `config/public_view_contract.csv`. Add one saying what it is for, with your name. This is the common case and takes a minute.

**"do not descend from a filtered base relation"** — a view declared `current` neither carries the release boundary nor reads anything that does. Either point it at a filtered relation, or, if it filters in its own body, set `carries_release_boundary` to `TRUE` in the register.

**"observation(s) are visible … whose vintage belongs to no accepted release"** — the row test failed, which means data really is leaking. That build must not be released.

### `release_transaction_left_open`

An error, and a bug in the pipeline rather than in the data. A phase opened a transaction and did not close it, and the release reached the fresh-connection interface check with it still open. The check is skipped deliberately: a second connection to a DuckDB file whose writer holds a transaction **waits** rather than failing, so running it would hang the release with nothing to read. Find the phase; every transaction in the project goes through `project_begin_transaction()` / `with_project_transaction()`, so a bare `DBI::dbBegin()` is the first thing to look for.

### `projections_in_realized_view`

An error. `v_series_latest` is contracted to hold realized observations only, and an observation dated after the vintage that published it reached it. Either the filter was removed or a publication date moved. `v_publisher_statement_latest` is where a published projection belongs.

### `report_disagrees_with_database`

A generated `*_latest.csv` does not match the database beside it — almost always because a check now runs after the report is written. Move the report write later; a file that looks authoritative and is stale misleads more than no file.

### `canonical_membership_incomparable`

A declared canonical alias differs from its primary in unit, scale or frequency, or shares no period with it and has therefore never actually been tested against it. Declaring a membership asserts the members are the same economic quantity; fix the declaration or the metadata before publishing.

### `direct_panel_in_aggregate_mart`

A mart reads a bank or finance-company panel while groups of rows in those panels repeat every dimension the database models. Aggregating them double-counts by an amount nobody can bound. See `outputs/direct_panel_duplicate_keys.csv`; the missing dimension has to come from the publisher's documentation.

### `manifest_selection_unresolved`

Two or more candidate files sit in one source folder and none matches a recorded SHA-256. Remove the file you are replacing, or record the intended one's hash in `config/source_vintages.csv`. The run stops rather than guess by modification time.

### `source_token_unreviewed`

The publisher wrote something other than a number in a cell, and nobody has said what it means. Find it in `outputs/observation_missingness_latest.csv` — the `source_token` column carries the exact text — open the worksheet, and add a row to `config/source_value_tokens.csv` giving the token a status (`no_movement`, `not_available`, `suppressed`, `formula_error`), its meaning, the evidence you read it from, **your name** and the date. `layout_verified` is rejected here: what a publisher means by a token is not a claim about layout, and only a person can make it. Until it is registered the token blocks promotion to `validated` but not the release.

### `current_view_contains_projections`

Not a defect — the count of observations in `v_series_latest` that are dated after the vintage that published them. The annex publishes forecast years and FX operations publishes to year end. Act on it in the query, not in the pipeline: filter `observation_status = 'observed'`, or read `v_series_latest_observed`. Investigate only if the count moves sharply without a new forecast horizon in the source.

### `published_identity_incomplete`

The publisher gives an aggregate at some period but not every component of it, so the identity cannot be tested there. This is usually the source's own convention (a SIPAP total published before its breakdown existed) and is a warning, not an error. Compare with `published_identity_broken`, which is an error and means the components *are* all present and do not add up — that is a parser reading the wrong columns, or a source that changed shape.

### `workbook_cached_formulas_and_hidden_state` and `workbook_behaviour_changed`

The first reports state and is expected every release: how many cells hold cached formula results, how many worksheets hide rows or columns, and how many published observations sit on hidden rows. Read `outputs/workbook_behaviour_latest.csv`; no action is implied.

The second is the one to act on. A worksheet changed its formula count or its hidden ranges between vintages, which no cell-by-cell comparison shows. Open both workbooks and establish what the publisher changed before accepting the release — a block newly hidden may be a series they have stopped standing behind.

### Update remains unexpectedly slow

Sort `outputs/ingestion_stage_timings_latest.csv` by `elapsed_seconds`. `source_discovery_and_metadata` isolates workbook/XML inventory, `ingestion_and_curation` includes the single-pass sheet read plus raw/semantic persistence, and `source_validation` isolates guards. Rows with no `source_id` are the release-wide phases — reconciliation, region classification, the expected grid, missingness, semantics, canonical, marts and validation. `observation_missingness` is skipped entirely when the stored expected grid carries the same `build_id` as this run; if it runs in full, something in the code, configuration, environment or sources *did* change, which is the answer to why the run is slow rather than a problem with it. Timings are keyed by `attempt_id` and appended, so compare the current attempt against the previous ones rather than against a remembered number. If an unchanged file is fully curated, check `source_files.ingestion_status`: completed content-identical vintages should take the `reuse_and_validation` path. Do not delete the DuckDB database for routine monthly updates, because that deliberately forces a full rebuild.

## Acceptance checklist

- Run status is not `release_blocked`, and **`audit.active_data_release` names this build**. A blocked run leaves the previous build published; that is correct behaviour, and it also means "the database still works" is not evidence that this run succeeded. Check the pointer, not the views.
- `outputs/quality_flags_latest.csv` row count equals `audit.quality_flags` for this attempt. The release checks this itself, but it is the file you are about to read.
- Every required source vintage has status `completed`.
- All structure checks passed.
- All semantic dates are plausible.
- No data-bearing row was silently discarded.
- Financial entity/currency mappings are complete.
- Currency code 6200 is classified as origin FX and unit PYG.
- Financial hierarchy/activity mapping is at least 99.9%, and residuals are understood.
- Published totals reconcile or have a documented source-side exception.
- All required documented-source sheets meet their configured coverage contracts.
- No unexplained series identities disappeared and no continuing series changed unit, scale or currency.
- Positional identities and unresolved hierarchies are understood before aggregation.
- `source_units` series are not combined with known-unit series without manual review.

## Recovery and migration

Recovery from any applied schema version is the normal update (`./update_database.sh --scope=none`). `initialize_database()` walks every step the database is missing, in order. **See [SCHEMA_MIGRATIONS.md](SCHEMA_MIGRATIONS.md)** for how the steps are applied and which sources they re-ingest.

- A fresh database follows the bootstrap path and executes no historical invalidation. A non-empty database with no recognized schema version fails closed instead of guessing which migration applies.
- Archive reconstruction: run `source("rebuild_from_archive.R")`; it writes a separate database.
- Never manually edit or delete `input_archive/` content.
