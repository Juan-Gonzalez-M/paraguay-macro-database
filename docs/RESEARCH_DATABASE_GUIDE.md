# Research database guide

Use `catalog.*` to discover the full parser-identified candidate universe, `explore.*` to retrieve
mechanically eligible preliminary observations, and `research.*` for formally admitted data. The
three schemas answer different questions. Catalogue membership means that the pipeline can identify
a source candidate; exploratory eligibility means that its current observations pass explicit key,
date, and finite-value checks; research admission requires the existing governed assurance process.

## Assurance

| Level | Meaning |
|---|---|
| `human_verified` | A named economist signed the complete semantic register. |
| `rule_certified` | A versioned deterministic rule and hashed evidence passed. It is not human review. |
| `provisional` | Retained and auditable, but not admitted to a default data view. |
| `quarantined` | A known collision or defect prevents use at the requested grain. |
| `excluded` | Intentionally outside that research product. |

The append-only record is `canonical.certification_decisions`; the current automated result is
`canonical.rule_certified_series`. Rules and their configuration hashes are in
`audit.certification_rules`.

Exploratory validation uses a separate vocabulary:

| Validation tier | Meaning |
|---|---|
| `research_ready` | The candidate is admitted to `research.*` at its stated assurance level. |
| `exploratory_structurally_valid` | Scalar observations pass the documented mechanical checks; economic review is incomplete. |
| `candidate_needs_review` | The candidate is identifiable but ordinary retrieval is withheld, commonly for positional identity or no current numeric observation. |
| `quarantined_or_invalid` | A governed invalid status or key/date/value-integrity failure prevents exploratory exposure. |
| `non_scalar_or_special_structure` | Use the event, panel, curve, transaction, or other native-grain interface. |

Validation tier is computed for access and never replaces `assurance_level`.
`usability_level` provides the product-facing summary `formal`,
`preliminary_with_warnings`, `specialized_structure`, or `blocked`; it does not create assurance.
Semantic one- and two-observation histories are permitted in `explore.observations` when all other
mechanical gates pass. Their `short_scalar_candidate` warning remains attached, and the same history
still fails the formal research gate.
`primary_review_category` is a separate census disposition. It assigns every candidate exactly one
review queue while `classification_issue_codes` preserves additional concerns. The
`catalog_admission_status`, `explore_admission_status`, `research_admission_status`, and exclusion
reason fields say what each layer currently permits; only the existing assurance ledger and formal
review contracts can admit a series to `research.*`. Research admissions are labelled
`research_admitted_rule_certified` or `research_admitted_human_verified` according to the formal
assurance record; mechanical certification is never described as human validation.

Supported exact cross-source overlaps carry both `supported_overlap_series_count` and
`supported_overlap_series_ids` in the catalogue and exploratory observation interfaces. LRM auction
events remain discoverable in `catalog.series` but are withheld from `explore.*` while annual-sheet
identity and offered-versus-assigned rate labels remain unresolved.

## Supported interfaces

```sql
-- 1. Search every candidate. Status is intentionally part of the result.
SELECT candidate_id, researcher_name, original_source_label, source_institution,
       source_id, domain, subdomain, data_structure, frequency,
       earliest_period, latest_period, observation_count, unit_code, currency,
       validation_tier, status_code, concise_warning
FROM catalog.series
WHERE source_id = 'economic_annex'
  AND frequency = 'monthly'
  AND (domain = 'prices' OR lower(researcher_name) LIKE '%precio%')
ORDER BY validation_tier, researcher_name;

-- Source datasets, including direct panels and long-format data.
SELECT * FROM catalog.datasets ORDER BY source_id;

-- Reproducible prioritization. Every effort coefficient is returned as a column;
-- estimated_total_hours is a planning estimate, not measured labour.
SELECT * FROM catalog.family_readiness
ORDER BY releasable_series_per_hour DESC NULLS LAST;

-- 2. Inspect one concise candidate profile.
SELECT * FROM catalog.profile('economic_annex:cuadro_1:example_id');

-- 3. Retrieve a preliminary scalar candidate. Only mechanically eligible
-- exploratory or research-ready candidates return rows.
SELECT *
FROM explore.series('economic_annex:cuadro_1:example_id')
ORDER BY reference_period_start;

-- 4. Retrieve a formally admitted research series.
SELECT *
FROM research.observations_latest_actual
WHERE research_series_id = 'the_selected_research_series_id'
ORDER BY reference_period_start;

-- 5. Read every warning before analysis.
SELECT s.candidate_id, s.validation_tier, s.status_code,
       w.warning_code, w.warning
FROM catalog.series s
JOIN catalog.series_warnings w USING (candidate_id)
WHERE s.candidate_id = 'economic_annex:cuadro_1:example_id'
ORDER BY w.warning_code;

-- Formally admitted catalogue, publisher statement, and as-of macro.
SELECT * FROM research.series_catalog ORDER BY research_series_id;
SELECT * FROM research.observations_latest_statement;
SELECT * FROM research.observations_as_of(TIMESTAMP '2026-09-01 00:00:00');
```

Candidate IDs in examples are placeholders: search `catalog.series` and copy the exact ID returned
by the database. `catalog.series.observation_interface` names the appropriate relation. Scalar
candidates use `explore.observations`; interval and event candidates use `explore.events`; entity
and curve candidates use `explore.panel_observations` and `explore.curve_observations`. The certified
native curve and transaction interfaces remain `research.curves` and `research.transactions`.

`explore.*` guarantees current-release membership, a catalogue link, a finite value, ordered
normalized period bounds, and uniqueness at its declared generic candidate-period grain. It does not
guarantee a reviewed unit, economic definition, seasonal-adjustment status, stock/flow status,
hierarchy, completeness, continuity across publications, cross-source comparability, or real-time
availability. Keep `validation_tier`, `status_code`, and `warning_codes` with any extract.

For source inspection, treat `explore.*.source_sheet`, `source_row`, and `source_column` as one
observation-level locator. `table_title` comes from that same source observation. Candidate profiles
use `source_sheet` only for a complete single-worksheet series and expose `source_sheets`,
`source_sheet_count`, and `worksheet_lineage_status` when a series spans several worksheets. The
separate `identity_source_sheet`/`identity_basis` and `title_record_*` fields preserve the parser
identity and series-level title record; `worksheet_lineage_correction_reason` states why an
observation-specific worksheet replaced that record in retrieval.

Use `research.entity_panel`, `research.events`, `research.curves`, and `research.transactions` for
their native grains. Do not combine these with the scalar catalogue by counting identifiers as if
they were macroeconomic time series.

The EEFF panel key is `(source_id, reference_period, entity_id, item_id,
source_currency_code, measure)`. Preserve `source_currency_code` when grouping: `6200` means
foreign-currency-origin balances converted to PYG, while `6900` means PYG-origin balances measured
in PYG. `currency_of_origin` and `unit_currency` expose those two economic dimensions separately.
`economic_currency` and `currency` are compatibility aliases of the reporting unit and are not a
complete panel key.

## Current fitness

- Suitable now: latest-snapshot work using admitted scalar series; structurally certified curve and
  transaction analysis; banking statement analysis at the source-currency-code panel grain.
- Suitable with explicit researcher review: provisional source views in `main`/`marts`, provided the
  researcher records definitions, units, transformations, and exclusions alongside the results.
- Not suitable yet: historical real-time forecasting evaluation, revision analysis, or claims about
  what was known before the retained snapshot. Forward vintage collection begins with
  `config/acquisition_contracts.csv`.
- Rights: `license_status` in `config/acquisition_contracts.csv` records what is known about each
  source's terms. Attribution is always required, and nothing here constitutes permission to
  redistribute. See `DATA_SOURCES.md`.

No automatic logs, growth rates, seasonal adjustment, deflation, interpolation, or splicing are
stored. `value_in_base_units` is only the deterministic published scale multiplication.

## Minimal R workflow

Load the project functions with `scripts/load_project.R`, then use `preliminary_search()` to search
by text, source, frequency or domain. `preliminary_observations()` requires
`accept_warnings = TRUE` for non-formal scalar candidates and supports `formal_only = TRUE` when the
caller wants the stricter surface. `preliminary_wide()` pivots only one unambiguous frequency and
fails rather than silently aggregate incompatible frequencies.

```r
source("scripts/load_project.R")
load_project_scripts(getwd(), profile = "research_tools")
con <- connect_project_database("database/paraguay_macro_pilot.duckdb", read_only = TRUE)

hits <- preliminary_search(con, text = "reserve", source_id = "imf_irfcl")
meta <- hits[1, c("candidate_id", "earliest_period", "latest_period",
                  "unit_code", "warning_codes", "usability_level")]
long <- preliminary_observations(con, meta$candidate_id, accept_warnings = TRUE)
wide <- preliminary_wide(con, hits$candidate_id[1:2], accept_warnings = TRUE)

formal <- preliminary_search(con, text = "exchange", formal_only = TRUE)
ranking <- preliminary_family_ranking(con) # pass assumptions = list(...) for scenarios
```

## Review workstream

Formal admission starts from review packets.

- `outputs/flagship_review_queue.csv` is a ranked economist queue of scalar candidates. Its decision
  fields are blank.
- `outputs/duplicate_canonical_resolution_queue.csv` combines value-signature duplicates, panel
  collisions, canonical proposals and membership proposals.

Complete these packets only after checking the cited source cells. Then promote the decisions through
the sign-off workflow (`sign_off_reviews.R`, see `config/proposals/README.md`).

The generator is `scripts/14_review_readiness.R`. It deliberately does not run on every release, so a
baseline stays frozen until an operator explicitly creates a new one.

## Citation and reproducibility

Record the database SHA-256, schema version, active `data_release_id`, query text, assurance level,
and `research_series_id` values used. A citable artifact must be rebuilt from a clean Git commit;
development builds explicitly record and warn about a dirty worktree.
