# Data model

This document describes the tables, identities and invariants of the database: what each layer
holds, how series and releases are identified, and which checks keep the layers honest.

## Identity and provenance

- `sha256`: hash of the exact source-file bytes.
- `vintage_id`: deterministic `source_id:hash-prefix`.
- `release_id`: deterministic hash of all admitted source hashes in one update bundle.
- `publication_date`: official registry date, filename date or guarded content date; never the
  execution clock.
- `executed_at`: operational timestamp.
- `publisher` and `source_format`: explicit source-registry attributes retained in `source_files`.

`source_files` has one row per distinct source content. `release_sources` is the many-to-many bridge
between deterministic update bundles and source vintages. `source_sheets` records both Excel's
declared dimensions and the XML-derived first and last meaningful cells. `reference_table_loads`
records named semantic tables.

`ingestion_stage_timings` has grain `attempt × source vintage × stage`. It is operational telemetry
only: elapsed time never enters a content, vintage, release or series identity. It is appended, never
replaced.

## Storage layers

Every table lives in the layer that says what it is for:

| Layer | Holds |
|---|---|
| `raw` | Immutable file, sheet and cell evidence exactly as read, plus the reference tables |
| `staging` | Typed parser output, parser diagnostics, exclusions and curated snapshots |
| `canonical` | The curated economic layer: dimensions, facts, identity, concepts, evidence |
| `audit` | Governance, review status, reconciliation and release evidence |
| `marts` | Reusable reviewed catalogues and domain marts (views only) |
| `catalog`, `explore`, `research` | Stable researcher-facing interfaces (views and macros) |

The assignment lives in `PROJECT_TABLE_SCHEMA` (`scripts/01_utils.R`). A table without one stays in
`main`, and `validate_database()` raises `storage_layer_unassigned`.

Pipeline connections set a search path, but **every stored view and macro names its project
dependencies schema-qualified**, so it works from a fresh default connection. The release lints the
stored SQL (`unqualified_object_dependency`) and executes every object from an unconfigured
connection (`fresh_connection_object_failed`).

## Statistical series

Curated snapshot tables retain a complete publication by `vintage_id`. `fact_series_events` holds
each vintage's full statement: every series-period the vintage publishes is an event of that
vintage, and a series-period that disappears from a later full-history publication is a tombstone
(`is_deleted = TRUE`) of the later vintage. `series_revisions` records old and new values only where
a value changed or disappeared, so an unchanged restatement is not a revision. The statement is
written in full because a bundle names one vintage per source: replacing a workbook mints a bundle
without its predecessor, and an unchanged period recorded only in the superseded vintage would drop
out of every current view. Vintages ingested before this rule may still be sparse; they leave the
current views only when a later vintage of the same source replaces them, and that vintage is full.
`audit.vintage_statement_writes` has one row per vintage whose events `write_sparse_series()` wrote
as its whole statement, in the same transaction as the events; vintages stored before it existed
have no row. A stored vintage that would be reused (by the pipeline or by the writer) must show
positive evidence that it is complete (`assert_vintage_statement_complete()`): a live event for
every series-period its own snapshot records, where it has one; a known, strict ingestion order
against every other vintage with events for its source (a peer with no `source_files` row, no
`first_ingested_at` or the same one as the vintage or as another peer, or the vintage itself
without one, stops the check whatever
else it has); an event (a value or a tombstone) for every series-period still live in the latest
state of the vintages before it, so a withdrawal is never left unrecorded behind a snapshot
("before" being a strictly earlier `first_ingested_at`, or a vintage its own revisions name as their
predecessor; a latest state that a publication-date tie leaves undecided between a value and a
tombstone also stops); and then either a `vintage_statement_writes` row, a snapshot, or being the
first vintage with events for its source. A vintage after the first with neither a row nor a
snapshot fails closed: the guard does not reconstruct from events what a
legacy vintage should have held. The pipeline checks every vintage it would reuse before it stages
the release or writes anything for the bundle, including a pending schema migration step (when any
registered version is missing from `schema_version`, not only the highest, the migration and the
check first run on a disposable copy beside the target; the copy is discarded and the preflight
never replaces or writes the target, so a refusal leaves it as it was, and only after a passing
check is the target -- a candidate copy or rebuild target already refused if it is the published
file -- migrated in place by the normal path), and the writer checks before it touches
`dim_series`. Nothing is completed in place; the remedy is a rebuild from `input_archive/` with
`rebuild_from_archive.R`, which writes every vintage with the current writer. A legacy vintage that
is first by `first_ingested_at` but was written by a retry after a later-registered vintage, and has
no snapshot or write record, is refused if any of its own revisions names another vintage as its
predecessor: that proves it was not first, and which vintages it had to restate cannot then be
established from the registration order. When it changed no value there is no such revision; it
still passes, and no other stored evidence distinguishes it. That is a known gap, not a guarantee.
Conversely, a retry registered before a complete vintage but written after it can add a period that
vintage never saw, and the guard then refuses the complete vintage; the same rebuild is the remedy.

`v_series_latest` selects the newest event of a published vintage, suppresses tombstones and returns
**realized observations only**. `v_publisher_statement_latest` is the same with the publisher's
projections included. `series_as_of_date()` performs the same resolution after an availability
cutoff, with `series_statement_as_of_date()` as its projection-inclusive twin.

`dim_concept` is deliberately separate from `dim_series`. `map_series_concept` records whether a
relationship is merely the generated source identity or a reviewed mapping supported by evidence.
`v_series_concept_catalogue` exposes the trail; `v_concept_latest` never aggregates mapped series
automatically.

`documented_sheet_drift` compares the parsed observation and series counts of each complex worksheet
with its previous completed vintage. A missing or truncated sheet is visible even when the total
workbook row count increases elsewhere.

`documented_series_continuity` compares the set and metadata of series identities with the preceding
completed source vintage. It retains every new, disappeared or metadata-changing identity, including
labels and whether positional disambiguation was used.

`dim_series` keeps `unit` and `scale` separate. For example, FX values use `unit = USD` and
`scale = millions`; magnitude is never encoded inside the economic unit.

## Documented series identity

A documented `series_id` is `source_id : worksheet_slug : hash(stable_path | frequency)`, and
`identity_basis` is `worksheet | frequency | stable_path`.

The worksheet slug is produced by `documented_sheet_slug()`, which applies
`janitor::make_clean_names()` to one sheet name at a time. Applying it to a vector would uniquify
duplicates by position (`datos`, `datos_2`, …). Identity would then depend on where a series fell in
the identity table rather than on the sheet it came from, and inserting one column upstream would
silently reassign every later series in that sheet.

The worksheet that participates in identity is not always `source_sheet`. When
`config/sheet_modes.csv` declares a `continuation_group`, that value is used instead. This serves
publishers that split one continuous series across several worksheets, such as `bcp_fx_daily`, which
publishes one worksheet per year. `source_sheet`, `source_row` and `source_column` remain untouched on
every observation, so per-sheet drift, continuity and raw-cell lineage are unaffected.

When a label repeats within a sheet, the identity guard appends a structural slot drawn from the axis
that is *not* the period axis: the source row for horizontal layouts and the source column for
vertical ones. `documented_period_axis_is_horizontal()` is the single place that decides this. Using
the wrong axis would pin the period and turn each column into a one-observation series.

## Research-readiness gate

`table_status` carries one reviewed status per source table, loaded from `config/table_status.csv`:
`validated`, `provisional`, `needs_remodeling` or `quarantined`. `v_series_table_status` resolves each
series to its status. It matches an exact `(source_id, source_sheet)` row first and falls back to the
source-level `*` row.

A `validated` row requires:

- a named reviewer and a review date;
- all six evidence columns: `definitions_reviewed`, `units_reviewed`, `timing_reviewed`,
  `hierarchy_reviewed`, `methodology_reviewed`, `evidence_uri`;
- a balanced cell accounting in `table_reconciliation`.

`validate_database()` raises a release-blocking `table_status_incomplete` error if a source reaches
the catalogue without a declared status, so the research surface cannot expand silently.

A second gate sits on the series rather than the table. A series may not enter a validated mart
without `unit_code`, `scale_multiplier`, `frequency`, `stock_flow`, `nominal_real` and
`seasonal_adjustment`, and `not_reviewed` or `UNRESOLVED_SOURCE_UNITS` does not count as a value.
Without them a transformation is a guess that looks like arithmetic. Deflating a series nobody has
marked nominal, summing a stock, annualising a rate, or comparing a seasonally adjusted series with an
original one is in each case a valid query and an invalid answer.

### The series-review register

`canonical.series_review`, loaded from `config/series_review.csv`, records the answers: one row per
series, carrying the published definition and its evidence URI, source semantics, frequency and
reference-period convention, timing basis, stock/flow, unit, scale, currency, valuation, nominal/real
with base year, seasonal adjustment, transformation, hierarchy role and parent, methodology regime,
comparability, availability convention, reviewer and date. `main.v_series_review` publishes it.

It is applied **after** the derivation layer. Several derivations are unconditional `UPDATE`s that
would otherwise overwrite a reviewed value, so "reviewed wins" holds by construction. The values land
on `dim_series`. The reviewer's sentence lands in `series_semantic_evidence` with
`basis = 'reviewed'`, so `v_series_measurement` keeps distinguishing "the publisher's label says so"
from "an economist checked".

**A problem in any row applies none of the register.** A partly recorded review would fill exactly
the columns the gate reads, so a series would become promotable on a row its reviewer never
finished. `series_review_incomplete` is an error and blocks. The register ships empty, and
`marts.v_research_series` has no rows until someone records a review.

### Both reviews are required

The two reviews answer different questions:

| Register | Object | Question |
| --- | --- | --- |
| `config/table_status.csv` → `audit.table_status` | a **worksheet** | is this source table's parsing and cell accounting fit to publish? |
| `config/series_review.csv` → `canonical.series_review` | a **series** | is this series' economic meaning established: unit, scale, timing, stock/flow, nominal/real, adjustment, hierarchy? |

Neither implies the other. A series can sit on a perfectly reconciled worksheet with no established
meaning, and a reviewed series can sit on a worksheet whose cells do not add up. **Both are
required** by `marts.v_research_series` and by every `marts.v_mart_*`.

The gate reads the *basis*, not the value. Derivation from labels does populate fields: a label
reading `saldo` yields `stock_flow = 'stock'` with `basis = 'published_label'` (wording that only
describes a weighting, such as the rate tables' "Ponderación sobre saldos", is excluded first:
`SERIES_SEMANTIC_EXCLUSIONS` in `scripts/09_semantics.R`). So
`validate_research_eligibility_metadata()` raises `research_series_evidence_not_reviewed` when a
series on the research surface carries an eligibility field with no `series_semantic_evidence` row at
`basis = 'reviewed'`. A populated column is not a review.

## Cross-release identity

Parser repairs move identifiers. `series_id_migration` records, for each pair of releases, how every
identifier moved: `identical`, `renamed`, `merged`, `split`, `split_and_merged`, `dropped` or `new`,
with the evidence that established it. The primary evidence is the physical source cell (the same
file, sheet, row, column and period in both releases), because labels and identities are what a
repair changes, while the cell does not move.

`v_series_id_resolution` is the single lookup for research code. Given any identifier the project has
ever published, it returns `current`, `prior_release_alias` (with the series it became) or `retired`
(withdrawn because the series it named was a parser artefact). Resolution is transitive.
`validate_release_gate()` blocks a release in which any published identifier has no recorded outcome.

`build_migration_map.R` records a hop; `source_alias` and `continuity_map` hold the resolved aliases
and reviewed continuity decisions.

## Source-to-target reconciliation

`table_reconciliation` answers, per worksheet and vintage, whether every numeric source cell became an
observation. Two measures matter:

- `cell_reuse` is accepted observations minus distinct consumed cells, and must be zero.
- `unmapped_in_region` counts numeric cells inside the rectangle the parser consumed that became
  neither an observation nor a recorded discard. It is what silently dropped data looks like from the
  outside.

Cells outside that rectangle are recorded as `out_of_region_cells` and handled by region
classification (next section). Every unmapped in-region cell must resolve to exactly one rule in
`config/reconciliation_cell_rules.csv`. A rule maps a coordinate rectangle to a classification
(`header_or_label`, `subtotal_or_formula`, `report_layout_derived`, `out_of_scope_block`,
`parser_defect`, `observation_expected`), with the worksheet evidence quoted and a named reviewer.
`reconciliation_cell_classification` records which rule explained which cell. A cell matching no rule
blocks the release; a `parser_defect` rule keeps its worksheet out of every research view until the
parser is repaired.

The two storage layers do not share a coordinate system. `report_cell_values` stores each worksheet
cropped to its used range and numbers it from 1; the parsers record A1 coordinates on the uncropped
sheet. **Join the layers through `v_report_cells_a1`, never directly.**

The two delimited sources are in this table too, with `source_sheet = 'data'`. Their unit is the
source row rather than the source cell:

```text
source data rows = accepted rows + rejected rows + documented exclusions
```

Source rows come from the recorded content bounds, accepted rows from the snapshot and rejected rows
from `staging.discarded_rows`. Every recorded rejection carries a reason from
`ROW_REJECTION_REASONS`. `config/row_rejection_reasons.csv` says what each means and whether seeing it
is expected, and an undeclared reason blocks the release. The register covers every writer of
`discarded_rows`, not only the delimited path.

## Ingestion completeness outside the parser's region

`table_reconciliation` measures the rectangle the parser consumed, and that rectangle is derived from
what the parser emitted. It cannot say anything about a cell the parser never reached: an entire
published block could be missing and the worksheet still balance.

`source_region_classification` answers that half of the question. It is built from the raw cell layer
**independently of what the parser emitted**, over every documented worksheet, including worksheets
that produced no observations.

Every numeric cell outside every parser region resolves to one rule in
`config/source_region_rules.csv` or to `unreviewed`. The vocabulary:

- `period_axis`: the year or date column the sheet is indexed by (Excel stores a date as a number);
- `row_index`;
- `header_or_note`;
- `report_layout_derived`: cumulative-to-date and variation columns;
- `out_of_scope_block`: a second table the parser does not claim;
- `data_not_ingested`: published data no parser region reaches, meaning real loss.

Rules carry the same discipline as the in-region register: a coordinate rectangle, a reason, the
worksheet evidence quoted, a named reviewer, and a verified cell count whose drift is reported.

`unreviewed` and `data_not_ingested` block promotion to `validated`; neither blocks the release. A
gate nobody can pass gets switched off, and nobody classifies tens of thousands of cells in one
sitting. But a worksheet whose region has not been examined has not been shown to be complete.
`outputs/source_region_review_worklist.csv` is the reviewer's queue. A `data_not_ingested` rule is a
record of loss, not an explanation, and the right response to one is a parser repair.

## Release lifecycle and what is published

A source commits and is marked `completed` one at a time, before release-wide validation has run.
That keeps one broken workbook from stopping the diagnosis of the next, but it means "this vintage
loaded" does not mean "this vintage may be published". `releases` gives a release a lifecycle: it
enters `staged` when the run begins and leaves `accepted` or `blocked` when the release gate has
counted the flags.

That boundary is on **every** published interface, **in SQL**. This covers:

- the `v_latest_raw_*` direct panels;
- the documented family: `v_documented_series_latest_snapshot` and the annex, payments,
  exchange-house and credit-survey views built on it;
- both market views, `v_bond_curves_latest` and `v_securities_transactions_latest`;
- `v_series_latest` and the as-of macros;
- every `marts.*` view.

The release filter sits *inside* each ranking subquery. A view therefore returns the newest vintage
a researcher may see, rather than nothing, while a newer one is still staged.

## Source bundle, build, data release

There are three identities:

| Identity | What it hashes | What it means |
| --- | --- | --- |
| `release_id` (source bundle) | every admitted source file's SHA-256 and, for an explicitly scoped product, the governed scope identity and digest | "these authorized input files" |
| `build_id` | the release, the Git commit and dirty flag, the schema version, digests of `config/` and `scripts/`, a digest of `renv.lock`, **and the package versions that actually ran** | "this code, in this environment, on those files" |
| `data_release_id` | the two above, as a decided product | "this database" |

An unscoped `release_id` hashes the sources and nothing else. A release governed by
`config/release_input_scope.csv` also hashes the canonical scope identity and digest. Neither form
includes parser code, so one source bundle can be built many times with different results. Publishing
by bundle status alone would let a failed rebuild withdraw a database it never replaced.

Publication is therefore two separate facts:

- **`audit.data_releases`** records one decision per product, **inserted once and never rewritten**.
  Re-deciding the same product identically is a no-op. Re-deciding it differently is an error,
  because a different verdict from the same code, configuration and sources means one of them is not
  what it claims to be.
- **`audit.active_data_release`** is a single-row pointer, swapped in one transaction and **only by an
  accepted build**. A blocked build records its verdict and stops. `accepted_release_vintages_sql()`
  resolves through the pointer, so publishing is one row changing and no view is rebuilt.

The release-wide phases run inside **one transaction**, so a build that dies halfway leaves the
previous build's derived tables untouched; DuckDB rolls DDL and DML back together. Units that manage
their own atomicity call `with_project_transaction()`, which joins an outer transaction rather than
opening a second one. DuckDB has no nested transactions, and probing for one with a `BEGIN` aborts
the transaction being probed, so depth is tracked per connection instead.

**Every transaction in the project goes through that register**:
`project_begin_transaction()`, `project_commit_transaction()`, `project_rollback_transaction()`. A
bare `DBI::dbBegin()` would leave the register saying nothing is open, and the next unit to ask for
a transaction would abort the outer one.

**A build runs in its own file.** The mechanisms above all operate inside the database they protect,
so on their own they would let a failed build *change* the published database even though it could not
withdraw it. Sources commit one at a time before the verdict exists, and migration invalidation steps
delete facts by `source_id` before the run begins. `run_isolated_update()` copies the database to
`database/candidates/`, runs the whole pipeline there, and renames the candidate into place only if
the build is accepted. **A build you did not accept cannot have altered the one you did**, and that
is checkable by hashing the file.

**What this does not give you.** Facts are not versioned per build. Reconstructing an arbitrary past
product from inside one database would need a fact namespace per build, and is not attempted.
`audit.data_releases` preserves the decisions. The database that held a superseded product is retained
as `database/backups/paraguay_macro_pilot_pre_swap_<stamp>.duckdb` until the retention rule reclaims
it.

**`audit.build_environment`** records the version of every package the project loaded, one row per
package, beside the build it produced. `renv.lock` is a *declaration*. The digest of the observed
versions is part of `build_id`, so a different library is a different build. The list is kept beside
the digest, because a digest can say two builds differ and only the list can say which package moved.

Every filtered view has an unfiltered `_all` twin. Those exist for diagnostics and for the ingestion
path, which compares a new vintage against what the database already holds. **An `_all` view is not a
research interface.**

## What is published, declared rather than inferred

`config/public_view_contract.csv` gives every view and macro in `main`, `marts`, `catalog`, `explore`
and `research` a `public_scope`, with a reason and a reviewer:

| Scope | Meaning |
| --- | --- |
| `current` | Publishes observations from the active data release. Must descend restrictively from a filtered base relation. |
| `all` | The unfiltered twin of a `current` object. Sees staged and blocked builds; exists for the ingestion path and for diagnosis. **Not a research interface.** |
| `history` | All accepted vintages, deliberately. |
| `reference` | Describes series, dimensions or review status. Carries no observation and therefore no release boundary. |
| `diagnostic` | Evidence about how the database was built: cells, reconciliation, provenance, identity migration. |

**An object absent from the register blocks the release.** "Undeclared" must not quietly default to
"diagnostic".

Two questions are never inferred from names:

- **Scope is declared** in the register, not guessed from naming rules. A rule over names cannot
  decide which objects are research interfaces.
- **Filtering is decided by descent**, not by searching the SQL for a table name. An object
  qualifies if it carries the boundary in its own body (declared as `carries_release_boundary` and
  verified against the stored SQL), or if it reads something that does. An `_all` twin is never
  followed. Forgetting to declare a new filtering view makes the lint *fail*, not pass.

`blocked_release_visible` reports any violation. The row invariant is checked too, but the structural
test is the real guarantee. During a normal run the unpublishable rows do not exist yet, so a view
rewritten without the filter would pass every row test. The acceptance test is therefore adversarial:
`tests/testthat/test-release-isolation.R` builds a database that holds a vintage nobody may see, asks
every `current` object for it, and asserts that the `_all` twins *do* return it, so the test cannot
pass vacuously.

## Measurement semantics

`unit_code` and `scale_multiplier` are derived and complete. The scale vocabulary is a closed set of
four magnitudes, and the multiplier is the field that prevents a silent 1,000x error.

One derivation rule matters most: **a unit stated in the table title outranks a unit keyword read from
a row label.** If a table is titled *"En millones de dólares"*, a row label containing *operaciones*
does not turn its series into counts. The guard covers any title stating a monetary magnitude, on both
the `count` and the `days` branches.

`stock_flow`, `nominal_real`, `seasonal_adjustment`, `transformation` and `valuation` have controlled
vocabularies but stay at `not_reviewed` except where the source itself determines them
(`nominal_real = real` where `price_base_year` is published; `transformation = index` where the unit
is an index). The sources carry no seasonal-adjustment evidence, so a populated column would be
inference presented as metadata. `outputs/semantic_metadata_completeness.csv` reports the coverage.

## Period bounds, availability and as-of

`period` is never rewritten; it is part of the observation key. `v_series_observations` derives
`period_start` and `period_end` from the period and the frequency, so mixed monthly conventions (some
sources publish day 1, others month end) cannot lose observations or shift a lag on a join. See
`docs/TEMPORAL_CONTRACT.md`. The same view carries `available_at` and `observation_status`.

`available_at` is when the vintage became available. It is taken in order of authority:

1. the operator-recorded availability in `raw.source_provenance`, where one exists;
2. the vintage's publication date;
3. the timestamp of first ingestion.

**Only the first is a fact about the publisher.** The publication date can itself be derived from the
content maximum, meaning the latest reference period the workbook contains. For such a vintage,
`available_at` is effectively the reference period. `publication_date_inferred_from_content` and
`publication_date_source_contradicts_content` report both conditions at every release.

The consequences:

- **`series_as_of_date()` is snapshot-limited until history is retained.** With one vintage per
  source, a cutoff before that vintage returns zero rows. The macro answers the right question, but
  the evidence to answer it accumulates only as vintages are retained.
- **No real-time claim should be made from this database** until `official_release_date` and
  `retrieved_at` are recorded in `config/source_vintages.csv` and new vintages are retained beside
  their predecessors. That rules out forecast evaluation, nowcasting backtests and monetary-policy
  event studies that depend on what was knowable on a date. See `docs/ACQUISITION_RUNBOOK.md`.

### The population as-of ranks over

`accepted_release_vintages_sql()` resolves through `audit.active_data_release`, a one-row pointer at
the current source bundle. That is the correct filter for "what is published now" and the wrong one
for "what could have been seen then". Replacing a single workbook mints a new bundle whose
`release_sources` set omits the vintage it replaced. Ranking over the current carrier would therefore
make a superseded vintage unreachable at every cutoff, including cutoffs before its replacement
existed.

The join of `audit.release_sources` (append-only, many-to-many) with `audit.data_releases` gives every
vintage that was ever published:

| Carrier | Vintages | Question | Scope |
| --- | --- | --- | --- |
| `main.v_series_observations` | of the bundle the active pointer names | what is published now | `current` |
| `main.v_series_observations_history` | of **any** accepted data release | what could have been seen then | `history` |
| `main.v_series_observations_all` | every vintage in the database | ingestion diagnostics | `all` |

`series_as_of_date()` and `series_statement_as_of_date()` descend from the history carrier and are
declared `history` in `config/public_view_contract.csv`. The lint checks the two boundaries
separately, and a history carrier that restricts to the pointer fails. The history carrier reads the
immutable `data_releases.status`, not the per-bundle `releases.status`, so a later failed rebuild
cannot erase history that was published.

The consequences are not symmetrical:

- **A superseded vintage stays answerable.** That is what makes retaining workbooks worth doing.
- **A build that was never accepted is never knowable**, at any cutoff. It was not published, so
  nobody could have read it.
- **Blocking a bundle today does not erase what it published yesterday.** Current views change
  immediately, because the pointer moves. As-of keeps answering, because a later failed rebuild does
  not undo an earlier publication.

### Realized observations and projections

`observation_status` separates an observation dated on or before the vintage that published it
(`observed`) from one dated after it (`after_publication`), which is a published projection. The
economic annex publishes forecast years and FX operations publishes to year end.

The view names match their contents:

| View | Contains |
| --- | --- |
| `v_series_latest` | realized observations only: the research default |
| `v_publisher_statement_latest` | the publisher's full current statement, projections included |
| `marts.v_series_projections` | the projections on their own |
| `v_series_latest_observed` | deprecated alias of `v_series_latest` |
| `series_as_of_date(d)` / `series_statement_as_of_date(d)` | the same split, point-in-time |

`v_series_latest` is the obvious default and what example queries reach for, so it must not carry
forecasts into an estimation sample. A projection reaching `v_series_latest` is an **error**
(`projections_in_realized_view`).

## Canonical layer

`canonical_series` identifiers are assigned by a reviewer and must not reuse a parsed `series_id`.
The canonical name is stored separately from the publisher's `source_label` and `full_series_path`.
`map_canonical_series` holds membership, resolved through `v_series_id_resolution`, so a canonical
series keeps its members across a parser repair that renamed them. Each membership records:

- a relationship: `primary`, `replica`, `historical_segment`, `methodology_break`, `component`,
  `aggregate` or `projection`;
- effective dates, precedence and overlap policy.

`methodology_regime` records definition, base-period and classification changes with comparability.
`classification_concordance` maps between classification schemes. All reviewed registers ship empty:
the machinery and guards are delivered, and populating them is economic review.

That is a decision, not an omission. Declaring one canonical series asserts its definition, domain,
frequency, unit, currency, stock/flow and nominal/real character under a named reviewer, and no
automated screen can make those judgements. The pipeline assembles and ranks the evidence instead:

- `outputs/canonical_core_candidates.csv` ranks concepts by how much of the database they would unify.
- `outputs/duplicate_series_candidates.csv` screens for series whose values agree period for period,
  by md5 signature over the shared periods. That is what a duplicate looks like before anyone has
  decided which one is primary.

The guards run whether or not anything is declared. `validate_canonical_membership_agreement()` blocks
a release in which a declared replica disagrees with its primary over their overlapping periods.
Equal-precedence overlapping carriers block unless they are an explicitly equality-tested
primary/replica pair. A canonical relationship that stops holding is a fact about the sources, and it
should stop the release rather than be discovered by a reader.

## Researcher-facing catalogue, exploration, and research schemas

**`catalog`** adds discovery without changing formal admission. `catalog.series` has exactly one row
per `canonical.dim_series.series_id`. It combines:

- the source label and path, available dimensions and economic metadata;
- current coverage, declared-frequency gap diagnostics and normalized-key checks;
- lineage, a machine-readable validation tier and explicit warnings.

Each row is assigned exactly one conservative `primary_review_category`, with its deterministic rule
and separate issue codes, and exposes catalog, explore and research admission or exclusion status.
These fields classify usability. They do not create research assurance, merge identities or claim
human economic verification. A research-admission category names its actual assurance basis
(`rule_certified` or `human_verified`).

Exact supported overlap groups are carried into exploratory rows. Source-specific identity or label
ambiguity may withhold an otherwise mechanically valid native-grain candidate without removing it
from the catalogue. `catalog.series_warnings` normalizes those limitations, and `catalog.datasets`
covers direct panels and long-format datasets that scalar candidate rows do not fully describe.
`catalog.profile(candidate_id)` is the one-candidate lookup.

**`explore.observations`** contains current actual scalar observations only for semantic identities
with:

- at least three finite observations;
- ordered normalized period bounds and no normalized-period collision;
- no applicable error flag and no quarantined or invalid table status.

`explore.events`, `explore.panel_observations` and `explore.curve_observations` keep special
structures separate. All rows carry their validation tier, status, warning, source and vintage lineage,
and available source coordinates. These are mechanical retrieval conditions, not economic
certification.

Worksheet lineage in `explore.*` is resolved at the observation natural key
`(vintage_id, series_id, period)` from `staging.documented_series_snapshot`. `source_sheet`,
`table_title`, `source_row` and `source_column` therefore describe one source cell together. The
series identity remains separately visible as `identity_basis` and `identity_source_sheet`, while
`title_record_source_sheet` and `title_record_table_title` retain the one-row canonical title record.
`worksheet_lineage_correction_reason` explains rows where that series-level record differs from the
observation worksheet. A catalogue profile publishes `source_sheet` only when every current coordinate
belongs to one worksheet; `source_sheets`, `source_sheet_count` and `worksheet_lineage_status`
represent continuation groups honestly. An invalid locator quarantines the candidate, and the staging
natural-key constraint rejects ambiguous observation lineage.

**`research`** publishes nine stable views:

- `dataset_catalog`, `series_catalog`;
- `observations_latest_actual`, `observations_latest_statement`;
- `entity_panel`, `events`, `curves`, `transactions`;
- `quality_flags`.

The table macro `research.observations_as_of(timestamp)` is the point-in-time scalar interface. Every
data row carries its assurance level and rule. Automated certification is stored separately from
`canonical.series_review`, so it cannot be mistaken for a human signature. Unresolved series and
unsafe canonical mappings stay out of the data views, while their source-level disposition remains
queryable in `dataset_catalog`.

## Series grain

`series_grain` separates `scalar_series` from:

- `event`: auction tenders, interbank operations, securities transactions;
- `curve_panel`: yield-curve nodes;
- `entity_panel`: per-institution statement items.

It is declared in `config/source_grains.csv`, keyed `(source_id, source_sheet)` with `*` as the
source-level rule, so one workbook can mix structures. Direct investment is the case in the file: the
source is `scalar_series`, but its `Cuadro 5` and `Cuadro 7` are foreign direct investment stocks by
country, which is an entity panel.

There is a catalogue **per grain**:

- `marts.v_catalogue_scalar_series` is the macroeconomic surface;
- `v_catalogue_event`, `v_catalogue_curve_panel` and `v_catalogue_entity_panel` are complete and
  queryable, but they are not counts of series about the economy.

`v_catalogue_by_grain` reports counts by grain. A catalogue that counts an auction tender as a
macroeconomic series misrepresents economic breadth.

## Workbook behaviour: cached formulas and hidden rows

Two properties of a published workbook survive into no value the parser reads, and both change what
a number means.

**Cached formula results.** `readxl` does not calculate. A workbook shipped without recalculating
stores whatever was last computed, and nothing downstream can tell a typed value from one Excel last
evaluated elsewhere. `raw.source_sheets.formula_cells` records how many cells on each worksheet carry
a formula.

**Hidden ranges.** `hidden_rows` and `hidden_columns` record the ranges the publisher hid, packed as
`12-18;44;51-53`. The parser reads hidden rows, so some published observations come from rows the
publisher's own reader does not see. A typical case is benign: the publisher collapses the early
history of a long table so the visible sheet shows recent periods. Reading those rows is right. But a
researcher cannot discover it from the values, and a hidden block is also how a superseded series
would look, so it is recorded and reported rather than assumed.

Neither is a defect, and `workbook_cached_formulas_and_hidden_state` is a warning. What matters is the
**next** vintage. A worksheet whose formula share collapses, or that begins hiding a block it used to
show, has changed in a way no cell-by-cell comparison reveals; `workbook_behaviour_changed` fires when
it does. `outputs/workbook_behaviour_latest.csv` carries the per-worksheet state.

Both are read from the archived workbook rather than from a parsed value, so they can be recovered for
any archived vintage without re-parsing.

The same facts are queryable **per observation** through `marts.v_observation_source_behaviour`, with
`from_hidden_row`, `from_formula_cell` and `sheet_formula_cells` beside each value's coordinate. The
view derives the flags by joining rather than storing them. `raw.report_cell_formulas` keeps formula
coordinates as `(vintage_id, sheet_name, row_id, column_id)`, in the same A1 coordinates every
documented observation carries. It is a side table by design: `report_cell_values` is content-hashed
by `report_sheet_version_id()`, and putting formula data inside that hash would re-key the raw layer
for a diagnostic.

## Documented complex-report model

`documented_series_snapshot` has grain `vintage × series × period`. It normalizes semantic-table Excel
sources while retaining `source_sheet`, `source_row`, `source_column`, original period label, parser
mode and source file. `identity_basis`, `identity_stability` and `hierarchy_status` expose identity and
aggregation risk. `identity_stability = positional_lane` identifies multiple same-period source events
that have equal published dimensions and no official operation key. Deterministic occurrence order
distinguishes them, and observed values are excluded from identity. `documented_table_catalog` records
one row per worksheet, including parsed observations, series count, date coverage, units and hierarchy
status.

The principal access views are:

| View | Grain and purpose |
|---|---|
| `v_economic_annex_latest` | Latest Annex series-period observations from its statistical sheets |
| `v_payments_latest` | Latest payment series-period observations, enriched where a BIC identifies a participant |
| `v_exchange_houses_latest` | Latest verified entity-item-period balance-sheet, ratio and operating observations |
| `v_credit_survey_latest` | Latest quarterly response shares and sector/general credit indices |
| `v_documented_series_catalogue` | Current series definitions and period coverage |

The market tables retain their natural grains:

| Object | Grain |
|---|---|
| `bond_curve_snapshot` | vintage × date × currency × risk rating × maturity |
| `securities_transactions_snapshot` | vintage × deterministic transaction identity |
| `v_securities_daily_activity` | date × currency × instrument × market × operation type × venue |

`dim_payment_participant` is sourced from the official BIC sheet. `dim_exchange_item` identifies the
published exchange-house item hierarchy. Unknown unit metadata is stored as `source_units`, an explicit
non-harmonized state that must not be aggregated across series without review.

## Financial panel model

Bank and finance-company observations remain source-aligned panel tables. Their stable grain is
typically:

| Family | Grain |
|---|---|
| EEFF | vintage × date × entity × report item × currency |
| Ratios | vintage × date × entity × ratio |
| Carteras | vintage × date × entity × portfolio item × currency |
| Crédito sector | vintage × date × entity × source sector × currency |
| Crédito actividad | vintage × date × entity × detailed activity × currency |

Semantic dimensions enrich those panels (see `docs/SEMANTIC_REFERENCE.md`):

- `dim_entity`: type-safe code, legal name, short name and ownership type;
- `dim_currency`: bulletin code and label, `currency_of_origin` (the denomination of the underlying
  operation) and `unit_currency` (the unit in which the reported amount is measured).
  `economic_currency` is a deprecated compatibility alias of `unit_currency`;
- `dim_statement_item`: published EEFF hierarchy and report code;
- `map_statement_account`: one-to-many underlying account definitions and signs;
- `dim_ratio`: published ratio hierarchy;
- `dim_portfolio_item`: published portfolio hierarchy;
- `map_portfolio_account`: underlying portfolio accounts;
- `dim_credit_activity`: detailed activities and their bulletin-sector concordance;
- `dim_credit_sector`: shared bulletin sectors linking aggregate and detailed credit views.

The `v_banks_*_documented` and `v_financial_*_documented` views preserve all raw fields and append
verified semantic keys and labels. Semantic hierarchy fields use the `semantic_` prefix when a raw
column has the same name.

Each panel row records `source_row`, the physical worksheet row it was read from, and each panel
declares `(vintage_id, source_sheet, source_row)` as its natural key, enforced by a unique index. That
makes rows that repeat their dimensional key *representable* rather than ambiguous: for example,
paired entries or conflicting totals published on separate lines. The rows are kept as the publisher
wrote them and reported in `outputs/direct_panel_duplicate_keys.csv`. Guessing the missing dimension
would be inventing one.

`codigo_entidad` and `codigo_moneda` are stored as **text**. They are labels: a leading zero is part of
the identifier and a code is not a quantity.

In the bank and finance bulletins, code `6900` represents operations in PYG measured in PYG. Code
`6200` represents foreign-currency operations converted and reported in PYG. Therefore `6200` has
`currency_of_origin = FX` and `unit_currency = PYG`; it must never be interpreted or aggregated as a
USD amount.

`research.entity_panel` preserves all four currency representations needed to use this distinction:
`source_currency_code`, `currency_of_origin`, `unit_currency` and the deprecated `economic_currency`
reporting-unit alias. Its natural key uses `source_currency_code`, not `economic_currency`, because
6200 and 6900 legitimately share the reporting unit PYG. The release gate checks the target release
for duplicate source keys and checks source-to-research row conservation, so a collision blocks
publication rather than suppressing rows.

## Deduplicated report cells

- `report_sheet_versions` stores one content hash and metadata row per distinct source worksheet
  content.
- `report_cell_values` stores physical cell values once per sheet version.
- `report_sheet_vintages` links every source vintage and worksheet to its content version.
- `report_cells` is a compatibility view that expands links back to the vintage-sheet-cell grain.

A `report_cells_legacy` table, where present, holds full per-vintage cell copies written before
content deduplication; the compatibility view unions those rows with the deduplicated storage.

## Entity identity

`entity_id` combines institution type and source code, so `bank:2081` and `finance_company:2081`
cannot collide. Current names come from the verified reference workbook. `config/entity_dictionary.csv`
is a fallback scaffold for historical codes not present in the current reference; blank fallback names
are explicitly marked unavailable.

## Coverage statuses

- `curated`: guarded dates, units and statistical-series identities.
- `documented_panel`: structured panel joined to verified semantic dimensions.
- `reference_dimension`: versioned semantic-reference source.
- `documented_series`: guarded series identity derived from a documented table orientation, retaining
  source coordinates.
- `curated_long_format`: guarded typed CSV at its natural published grain.
- `source_units` is a unit review state, not a coverage status.

These statuses describe meaning, not file-read success. Ingestion status is tracked separately in
`source_files.ingestion_status`.

## Physical and public keys

`fact_series_events` is keyed on `(series_sk, period, vintage_sk)`: three fixed-width values. A key
over two long text columns plus a date would cost more index than table. The human identifiers stay on
every fact row and stay unique in their dimensions, so queries do not need the surrogates.
`series_sk` and `vintage_sk` are assigned once by `assign_surrogate_keys()` and never reassigned,
because a key that moved between runs would repoint every fact row carrying it. Release-gate tests
assert that the surrogate and the identifier never name different rows.

## Measurement evidence and economic dimensions

`series_semantic_evidence` records, per series and field, the value, its basis (`published_label`,
`published_unit`, `price_base_year`, `reviewed`) and the exact published wording relied on.
`v_series_measurement` publishes a `_basis` column beside every judgement field, so "the source says
so" and "an economist checked" are never flattened into one populated column. Nothing the pipeline
writes carries the `reviewed` basis; only `config/series_review.csv` does.

`series_dimension` holds the economic dimensions that would otherwise live in a row label or a
worksheet position (`trade_flow`, `trade_classification`, `trade_regime` and `product` for the detailed
trade worksheets) in long form, because dimensions are source-specific and per-family columns would be
null most of the time. `v_series_dimensions` pivots them for the marts.

## Portable source identity and the archive

`source_files.source_uri` and `archive_uri` are repository-relative and are the durable identity of an
ingested file. `source_path` and `archive_path` remain as run metadata: true of the machine that
ingested the file, and of nothing else.

**The archive is verified, not assumed.** `validate_archive_integrity()` re-hashes every archived file
on every release against the SHA-256 recorded for its vintage, and raises the release-blocking
`archived_vintage_unverifiable` if one is missing or has changed. The point-in-time interface rests on
the archive: a vintage whose file is gone cannot be re-read, re-parsed or re-checked. Re-hashing is
cheap relative to a run, so sampling or trusting the file size would be a false economy.

`outputs/vintage_retention_status.csv` reports per vintage the archive state and how many vintages that
source holds. While a source holds one, the row says so and says what it costs: no revision history
and no as-of reconstruction.

## Publication date, and which layer owns it

Every vintage has exactly one publication date, and it lives on `source_files`. Every other table that
carries the pair `(vintage_id, publication_date)` holds a copy that
`propagate_vintage_publication_date()` refreshes from that row. This covers the documented snapshot,
the curated snapshots, the raw panel tables and the fact table. The set of tables is discovered from
the catalogue, so a table added later cannot be forgotten. `fact_publication_date_mismatch` blocks the
release if any copy has drifted.

Where the date comes from is decided by authority, not by whichever writer ran last:

| `publication_date_source` | Authority | Meaning |
|---|---:|---|
| `official_registry` | 3 | An operator recorded the publisher's release date in `config/source_vintages.csv` |
| `filename` | 2 | The official filename carries a date |
| `content_max_period` | 1 | Last resort: the latest period the content contains |
| `pending_content_inference`, `discovery_failed` | 0 | Not yet known |

An equal or higher authority may restate the date; a lower one may not. A content-derived date can
therefore be corrected once the parser reads more of the sheet, or once an official date is recorded.

`content_max_period` is a fallback, not a publication date, and two warnings say so:

- `publication_date_inferred_from_content` lists every vintage without a registry date. It is the
  worklist for `config/source_vintages.csv`.
- `publication_date_source_contradicts_content` fires when a date *labelled* as the content maximum is
  exceeded by the content, which is a contradiction.

`config/source_vintages.csv` is the acquisition record, keyed by `source_id` and the file's SHA-256.
It holds the official URL, release identifier, retrieval timestamp, retrieval method and licence. It
is loaded into `raw.source_provenance`, and it is what `selection_rule = 'manifest'` reads when a
source folder holds more than one candidate file. That selects by the bytes, not by the moment they
reached the disk.

## Which release, and which build

`release_id` alone is insufficient: change a parser and the same `release_id` names a different set
of observations. `audit.build_identity` answers the other question. It records:

- the release;
- the Git commit and whether the working tree was dirty;
- the schema version;
- digests of `config/`, of `scripts/` and `run_update.R`, and of `renv.lock`;
- the R version.

`build_id` hashes all of them.

`git_dirty` answers one question: **was the code that built this database committed?** It deliberately
ignores `database/`, because the run itself writes the database file before the identity is
recorded. Everything outside `database/` counts, and a git call that fails records `NA`, never
`FALSE`.

`audit.ingestion_runs` holds one row per release. `audit.ingestion_run_attempts` is appended and never
rewritten. The attempt row is written when the run **starts**, with status `running`, and closed from
an `on.exit()` handler, so a run that crashes still leaves a record.

Two release facts follow:

- `stage_release()` does not delete and re-insert. A decided release is left alone while the next run
  builds, so re-running a bundle never un-publishes the database.
- `source_files.first_ingested_release_id` records the bundle a vintage *arrived in*. That is not the
  release a query is reading, which is derived through `release_sources`. `v_series_observations`
  carries both.

`audit.quality_flags` carries the `attempt_id` that raised each flag and is not deleted by
`release_id` when a run starts. A report about "this run" therefore scopes by attempt, not by
release.

`audit.ingestion_stage_timings` is keyed by `attempt_id` and appended. It times both the per-source
parsing and the release-wide phases: reconciliation, region classification, the expected grid,
missingness, semantics, canonical, marts and validation.

## Staging keys

Every staging snapshot declares a natural key. A unique index enforces it physically, and
`validate_declared_natural_keys()` asserts both the key and the table's required fields at every
release, so a violation blocks rather than being found later by a researcher.

| Table | Natural key |
|---|---|
| `staging.documented_series_snapshot` | vintage, series, period |
| `staging.bond_curve_snapshot` | vintage, period, currency, rating, maturity |
| `staging.securities_transactions_snapshot` | vintage, transaction |
| `staging.consumer_confidence_snapshot` | vintage, series, date |
| `staging.eve_expectations_snapshot` | vintage, series, date |
| `staging.fx_operations_snapshot` | vintage, series, period |
| `staging.semantic_coverage` | vintage, worksheet |

## Expected observations and missingness

`staging.expected_observation_grid` is the regular period sequence a series' own declared frequency
implies, between its first and last observed period and no further. A series that starts in 2015 was
not missing 2014. The grid is built only for monthly, quarterly and annual series, because a daily
series is not missing the weekends. It is built only where the series' own periods all sit on that
grid; a series that fails that test is not regular, whatever its frequency column says.

`staging.observation_missingness` gives every expected period with no observation a reason, decided
against the raw cell layer. The decision uses the cell's **text**, not only whether a number was
parsed, because what a publisher writes instead of a number is itself a statement:

| Reason | What the cell holds |
| --- | --- |
| `blank_in_source` | Nothing. The cell is there and empty. |
| `no_movement` | A token the publisher uses for "no transactions in this period", such as `s/m` (*sin movimiento*). On an interest-rate table that is neither a zero nor an ordinary blank: there was no rate to report. |
| `not_available` | A token for "not available" (`s.d.`, `s/d`). |
| `suppressed` | A token for a value withheld by the publisher (statistical disclosure control). |
| `formula_error` | A spreadsheet error value the publisher shipped (`#N/A`, `#DIV/0!`). |
| `source_token_unreviewed` | Some other non-numeric text nobody has adjudicated. |
| `unread_source_cell` | A number, stored as text, that no parser read. |
| `period_absent_from_axis` | The period is not on the worksheet's axis at all. |
| `axis_position_ambiguous` | A worksheet of repeated year blocks places the period at several coordinates. |
| `unreviewed` | Not yet classified. |

The tokens live in `config/source_value_tokens.csv` under the same discipline as the other registers:
a source, a worksheet, the exact token, its status, the meaning, quoted evidence, a **named** reviewer
and a date. `layout_verified` is rejected as a reviewer here, because a claim about what a publisher
*means* by a token is not a claim about layout. An unregistered token is never silently read as a
blank. It becomes `source_token_unreviewed`, which warns at release and blocks promotion.

The invariant to rely on is **grid = observed + explained**. `period_absent_from_axis`,
`axis_position_ambiguous`, `unreviewed` and `source_token_unreviewed` block promotion to `validated`.
A blank cell, and a token a reviewer has explained, are answers and do not.

Both tables carry `vintage_id` and `build_id`, so missingness can be release-filtered like any other
published fact. The `build_id` also makes the phase skippable: the work is skipped when the stored grid
was computed by **this same build identity**. That guard is stronger than "did any source change",
because `build_id` hashes the code and configuration too. Editing the missingness logic, a token
register or a frequency declaration forces a full rebuild.

## Published aggregate identities

`config/aggregate_identities.csv` carries the identities the publisher itself states, in a footnote or
a block header. They are expressed over worksheet **columns**, because a parser repair moves labels and
never moves columns.

The check asks two questions, in order:

1. **Are all the declared components present at that period?** If not, the period is reported as
   `published_identity_incomplete`, a warning. A publisher who reports a total without every component
   has not broken an identity; the identity simply cannot be tested there. Reading an absent component
   as zero would let a period pass by arithmetic accident.
2. **Does the total equal their sum?** If not, `published_identity_broken` is an error. Either the
   parser is reading the wrong columns or the source has changed shape.
