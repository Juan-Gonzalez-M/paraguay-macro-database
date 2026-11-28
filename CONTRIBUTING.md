# Contributing

This repository builds a research-grade DuckDB database from official Paraguayan macroeconomic and
financial publications. Every change must preserve source fidelity, reproducibility, provenance,
temporal integrity, semantic caution and publication safety. The guidelines below are the
engineering rules the code and its release gates already enforce; a change that needs to relax one
of them is a design discussion, not a patch.

## Engineering invariants

**Loading and execution**

- `scripts/load_project.R` is the authoritative script loader. Numeric filenames are stage labels;
  they do not define execution order.

**Source content**

- Source content is immutable and content-addressed. A vintage is identified by `source_id` plus the
  SHA-256 of its bytes. Never rewrite a vintage, never use filenames or modification times as
  identity, and never treat a code rebuild as a new statistical vintage.
- Preserve publisher values, labels, dates, codes, worksheet names, significant whitespace and
  source coordinates. Corrections and interpretations belong in explicit parser, override, mapping,
  review or migration layers.
- Never discard source content silently. Every claimed source cell or delimited row must become an
  observation or receive an explicit, governed classification or rejection reason.

**Layers and grain**

- Keep raw evidence, parser output, canonical semantics, audit evidence, marts, research interfaces
  and compatibility views separate. Do not bypass a layer to make data look research-ready.
- Preserve declared natural grains and source rows. Do not collapse duplicates or key collisions
  merely to satisfy an analytical key.

**Time and measurement**

- Keep `period` as published and use `period_start` / `period_end` for normalized alignment (see
  `docs/TEMPORAL_CONTRACT.md`).
- Keep units, scale, currency, frequency, stock/flow, valuation, adjustment and transformation
  distinct.
- Never silently pick a temporal convention. Never silently rescale, aggregate, splice,
  interpolate, deflate, seasonally adjust or compute growth rates.

**Economic meaning and review**

- Do not infer economic equivalence, canonical membership, continuity, precedence or duplicate
  disposition from labels or matching values. These need governed evidence and, where the contracts
  say so, human review.
- Never present derived metadata or `rule_certified` assurance as human verification. Worksheet
  validation and series-level economic review are independent.
- Keep observations, publisher projections, missingness states, revisions and deletion tombstones
  as distinct concepts.

**Publication and interfaces**

- Respect public-interface scope. Staged or blocked data must not leak into current or research
  views. `_all` and diagnostic interfaces are not default research interfaces.
- Build and migrate only through the candidate, transaction, release-decision and active-pointer
  mechanisms. A failed or blocked build must not alter the published database, and an accepted or
  blocked product decision is never rewritten.
- Do not weaken guards, constraints, reconciliation, provenance, review requirements, migrations or
  public-view contracts to make a build pass.
- Stored views and macros must use schema-qualified project dependencies and must work from a fresh
  default DuckDB connection.

## Working rules

**Before you change anything**

- Read the relevant executable code, configuration contracts, tests and documentation first.
- Where documentation and executable behaviour disagree, describe the current implementation from
  the code, but do not quietly adopt it as intended policy. Raise the inconsistency before changing
  semantics.

**Keep changes small and separate**

- Make the smallest change consistent with the requested outcome.
- Do not combine parser repair, semantic review, historical correction and schema migration in one
  change unless each one is required and supported by evidence.

**Governed CSV/YAML files**

- Changes to governed CSV/YAML files under `config/` are data or economic decisions, not formatting
  work.
- Preserve column order, controlled vocabularies, reviewer fields, evidence and exact source
  identifiers.

**Parsers and identifiers**

- A parser change must keep raw lineage and define its accepted region and rejection behaviour. It
  must also make any unexplained shrinkage, duplication or identity movement visible.
- If published series identifiers can move, use the migration machinery (`build_migration_map.R`,
  `scripts/07_migration.R`) and account for every prior identifier.

**Economic judgment**

- If a change needs an economic judgment that neither the source nor an authorized review record
  establishes, leave the state explicit and unresolved.

**The database file and evidence**

- Never edit a built DuckDB file by hand as a shortcut. Use the pipeline, migration, compaction or
  distribution workflow.
- Do not regenerate review baselines or sign off review decisions as part of a code change.

## Where to look before a change

| Change | Read first |
|---|---|
| Pipeline order, ingestion architecture, parser extension, publication isolation | `docs/ARCHITECTURE.md` |
| Schemas, identities, revisions, missingness, reconciliation, layer ownership | `docs/DATA_MODEL.md` |
| Period construction, frequencies, joins, temporal validation | `docs/TEMPORAL_CONTRACT.md` |
| Concepts, semantic fields, mappings, human review | `docs/CONCEPT_GOVERNANCE.md`, `docs/SEMANTIC_REFERENCE.md` |
| Research views, assurance levels, analytical use | `docs/RESEARCH_DATABASE_GUIDE.md` |
| Acquisition, availability evidence, vintages, real-time claims | `docs/ACQUISITION_RUNBOOK.md`, `DATA_SOURCES.md` |
| Database replacement, backups, compaction | `docs/DATABASE_STORAGE.md`, `docs/OPERATIONS.md` |
| Schema changes, identifier migration | `docs/SCHEMA_MIGRATIONS.md` |
| Public views and macros | `config/public_view_contract.csv` |
| Source-specific parsers | the source's row in `config/source_registry.csv` and the contracts under `config/` |

## Verification before you submit

**Tests**

- Run focused tests for every behaviour you changed.
- Run the full regression suite (`Rscript run_tests.R`, or `python3 probar.py`) for changes to
  shared infrastructure, ingestion, schemas, identifiers, publication logic or public interfaces.
  The suite runs in a disposable copy and needs no source data; data-dependent tests skip when no
  inputs are present. If you could not run it, say so in the pull request.
- Validate ingestion or schema changes on an isolated database or candidate, never on a published
  database.

**Integrity checks**

- Check natural keys, row and cell accounting, provenance, temporal bounds, semantic evidence,
  release boundaries and public-interface scope wherever they are affected.
- For parser changes, check representative real source coordinates. Confirm that accepted,
  rejected and excluded content reconciles.
- For view or macro changes, test from a fresh read-only connection with no `search_path` set.
- For identifier-affecting changes, verify migration coverage for every previously published
  identifier.
- For release-path changes, verify two things: a failure leaves the published database
  byte-for-byte unchanged, and only an accepted product can become active.

**Economic meaning and docs**

- For any change touching series meaning, units, frequency, temporal alignment, transformations or
  research eligibility, check explicitly for unintended changes in economic interpretation.
- Keep documentation and executable contracts consistent when user-visible behaviour changes.

**Final review**

- Inspect the final diff for accidental database, archive, generated-output or unrelated changes.
- Do not submit while error-severity checks fail.

## Data

Never commit source workbooks, CSV exports, archives, built databases or generated outputs. The
runtime directories `input/`, `input_archive/`, `database/`, `outputs/` and `logs/` are ignored by
Git. See `DATA_SOURCES.md` for how each source is obtained and under which terms.
