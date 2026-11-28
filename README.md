# Paraguay Macro Database

A governed, reproducible pipeline that turns official Paraguayan macroeconomic and financial
publications into a versioned DuckDB database, queried with plain SQL or from R.

The repository contains the **pipeline code, configuration contracts, documentation and data-free
regression tests**. It contains **no data**: no source workbooks, no CSV exports and no built
database. You supply the publications yourself (see [DATA_SOURCES.md](DATA_SOURCES.md)) and build
the database locally.

> This is not an official product of the Banco Central del Paraguay (BCP), and it is not endorsed by
> any of the publishers whose data it reads.

## What problem it solves

Paraguay's statistical publications come as standalone Excel and CSV files, each with its own
layout and revision cycle. None was designed to be queried together with the others. The pipeline
reads 50 registered sources (`config/source_registry.csv`):

- **Central bank (BCP):** the economic annex, the bank, finance-company and exchange-house
  bulletins, payment systems, credit and expectations surveys, FX operations, exchange rates,
  money-market and auction data, bond curves and securities trades, and the insurance annex.
- **Other publishers:** the Ministry of Economy and Finance (MEF), the national statistics institute
  (INE) and 24 IMF dataflows for Paraguay.

The pipeline loads every source into one database with a common provenance, vintage and quality
model.

What it is built to guarantee:

- **Every value is traceable.** Observations keep the source file, its SHA-256, the worksheet and,
  for most sources, the row and column the value was read from.
- **Builds are content-addressed and reproducible.** A vintage is `source_id + SHA-256`. Re-running
  unchanged inputs under unchanged code and environment reproduces the same release. The build
  records the exact package versions, platform and Git state it ran under.
- **Nothing is discarded silently.** Every numeric cell inside a parsed region, and every row of a
  delimited file, becomes an observation or receives a governed classification or rejection reason.
  Unaccounted content blocks the release.
- **Failure cannot damage what is published.** A build runs in a candidate copy and replaces the
  published database by atomic rename only if it is accepted. A blocked or crashed build leaves the
  published file byte-for-byte unchanged.
- **Meaning is never guessed.** Units, scale, currency, frequency and temporal convention are kept
  as separate fields. Cross-source equivalence and research admission require recorded review; the
  pipeline never infers them from similar labels or matching values.

## Architecture in brief

```text
input/current/<source>/   ->  hash + immutable archive (input_archive/)
                          ->  structure guards (fail closed per source)
                          ->  raw cells / rows  ->  parsed snapshots  ->  canonical semantics
                          ->  release-wide validation, reconciliation and gates
                          ->  accepted?  yes: atomic swap of the candidate into database/
                                         no:  candidate retained, published file untouched
```

The code builds and migrates databases to schema v51 (see [docs/SCHEMA_MIGRATIONS.md](docs/SCHEMA_MIGRATIONS.md)).

Storage is split into layers, each with one responsibility:

| Schema | Holds |
|---|---|
| `raw` | Source files, worksheets, report cells and direct panels exactly as published |
| `staging` | Parsed per-vintage snapshots at each source's natural grain |
| `canonical` | Series, concepts, mappings, events, revisions and assurance records |
| `audit` | Structure checks, quality flags, reconciliation, release decisions and build identity |
| `marts` | Validated analytical views |
| `catalog`, `explore`, `research` | Public interfaces: discovery, gated preliminary use, formally admitted data |

Governance is carried by version-controlled registers under `config/`. These include worksheet
review status, series-level economic review, concept mappings, canonical series, methodology
regimes, missingness contracts and public-view scope. A series reaches the research layer only when
both its worksheet and the series itself have passed review. Automated `rule_certified` assurance is
always labelled as such and never presented as human verification.

Start with [docs/ARCHITECTURE.md](docs/ARCHITECTURE.md) and [docs/DATA_MODEL.md](docs/DATA_MODEL.md).

## Building with your own files

**Requirements:** R 4.5.1, Git (clone the repository rather than downloading a ZIP, so builds
record their commit), Python 3.8 or later (for the isolated test runner), and free disk space of
about three times the database size, for the candidate copy and the backup. The test runner itself
needs 2 GiB free, or 12 GiB once a built database exists.

1. **Restore the recorded environment.** From the repository root, in R:

   ```r
   install.packages("renv")   # if renv is not installed yet
   renv::activate()
   renv::restore()
   ```

   `renv.lock` pins exact CRAN versions. Where CRAN has no binary for your platform, packages such
   as `duckdb`, `stringi` and `xml2` are compiled from source, which needs a toolchain (macOS:
   `xcode-select --install`; Windows: Rtools45; Linux: a C/C++ compiler and `libxml2-dev`) and can
   take a long time. On Linux, pointing renv at Posit Package Manager binaries avoids most of it,
   e.g. `Sys.setenv(RENV_CONFIG_REPOS_OVERRIDE = "https://packagemanager.posit.co/cran/__linux__/noble/latest")`
   before `renv::restore()` on Ubuntu 24.04.

   `run_tests.R` passes the active library paths on to the isolated copy it runs with
   `Rscript --vanilla`. `update_database.sh`, `.bat` and a direct `python3 probar.py` also use
   `--vanilla`, which skips renv activation; before calling them, set `R_LIBS` to the renv library,
   e.g. `export R_LIBS="$(Rscript -e 'cat(renv::paths$library())')"` from the repository root, or
   restore into your user library instead with `renv::restore(library = Sys.getenv("R_LIBS_USER"))`.

   `run_update.R` refuses to build against a library that differs from `renv.lock`.
   `check_environment()` names any difference. `PARAGUAY_MACRO_ALLOW_ENV_DRIFT=1` overrides this
   deliberately, and the build then records that it did.

2. **Place the publications.** Put each file in `input/current/<source_id>/`, or under the exact
   path given in [DATA_SOURCES.md](DATA_SOURCES.md) for sources with fixed names (the root-level BCP,
   MEF and INE files, and the IMF exports in `input/current/IMF_Data/`). Only `input/.gitkeep` ships,
   so create these folders yourself. Keep one file per source folder. Excel lock files (`~$…`) are
   ignored.

   49 of the 50 registered sources are marked `required=TRUE` in `config/source_registry.csv`.
   A required source with no file is an error, and an error blocks the release: nothing is
   published, and a build that reaches the release gate is kept under `database/candidates/`
   (a run with no usable input at all stops earlier, without a candidate). To build from a subset, set `required` to
   `FALSE` for the sources you do not supply (a missing optional source is only a warning) and
   commit that change in your clone, since builds need a clean working tree (step 3).

3. **Run the update** from the repository root:

   ```sh
   ./update_database.sh --scope=none        # Windows: update_database.bat --scope=none
   ```

   or `Rscript run_update.R --scope=none`. The scope is required. `none` is the explicit choice of an
   unscoped build: every registered source is resolved under the registry rules of step 2. A named
   scope in `config/release_input_scope.csv` instead pins the exact source population by hash, and
   must decide every registered source; the shipped scope is a synthetic example. A run with no
   scope stops before touching anything.

   A clean Git working tree is also required. Untracked files, `database/` and the generated
   `docs/SCHEMA_MIGRATIONS.md` do not count. A build from other uncommitted tracked changes blocks unless
   `PARAGUAY_MACRO_ALLOW_DIRTY_BUILD=1` is set, and that override is recorded.

4. **Read the outcome.** Check `outputs/update_report.md` and `outputs/quality_flags_latest.csv`.
   An accepted build is published at `database/paraguay_macro_pilot.duckdb`, with a `.sha256`
   sidecar. A blocked build is kept under `database/candidates/` for inspection.

Day-to-day operation, recovery and acceptance checks are in [docs/OPERATIONS.md](docs/OPERATIONS.md).
Disk use, backups and compaction are in [docs/DATABASE_STORAGE.md](docs/DATABASE_STORAGE.md).

## Querying

```r
source("scripts/load_project.R")
load_project_scripts(getwd(), profile = "research_tools")
con <- open_macro_database()              # read-only

series_research(con, label = "IMAEP")     # discovery; an ambiguous label is an error
sample <- series_wide(con, c("<series_id_1>", "<series_id_2>"), key = "period_start")
```

`period` is the date the publisher printed, and publishers disagree on which day of the month that
is. Always align on `period_start` or `period_end`; `series_wide()` has no default key for this
reason. See [docs/TEMPORAL_CONTRACT.md](docs/TEMPORAL_CONTRACT.md) and
[docs/RESEARCH_DATABASE_GUIDE.md](docs/RESEARCH_DATABASE_GUIDE.md).

Two limits to keep in mind:

- **`latest` is not `validated`.** Outside the research layer you get the publisher's number with
  its provenance attached, not an economically reviewed series.
- **`as-of` is not real-time** until genuine historical vintages, with recorded availability
  evidence, have been retained. See [docs/ACQUISITION_RUNBOOK.md](docs/ACQUISITION_RUNBOOK.md).

## Tests

The regression suite needs no source data. From the repository root, with the environment of
step 1:

```sh
Rscript run_tests.R
```

`run_tests.R` calls `probar.py`, which copies the code, configuration and tests into a disposable
workspace under `outputs/`, runs testthat there, and writes `RESULT.json` and `regression.log`
beside the copy. It needs 2 GiB free (12 GiB once a built database exists) and stops below that. If a database or archive is
present, it hashes them before and after the run and fails if either changed. Data-dependent tests
skip when `input/`, `input_archive/` or the database are absent. Running `python3 probar.py`
directly also works if `R_LIBS` points at the restored library (step 1).

The publication checks that CI runs scan the versioned files for data, binaries, private paths and
commit metadata ([checks/README.md](checks/README.md)):

```sh
bash checks/run_all.sh
```

## Documentation

| Document | Contents |
|---|---|
| [DATA_SOURCES.md](DATA_SOURCES.md) | Each source: publisher, page, expected file, sheets parsed, acquisition mode, terms |
| [docs/ARCHITECTURE.md](docs/ARCHITECTURE.md) | Processing sequence, candidate isolation, input contracts, extension rules |
| [docs/DATA_MODEL.md](docs/DATA_MODEL.md) | Layers, keys, vintages, releases, reconciliation, missingness, views |
| [docs/TEMPORAL_CONTRACT.md](docs/TEMPORAL_CONTRACT.md) | What a period means per frequency and which column to join on |
| [docs/RESEARCH_DATABASE_GUIDE.md](docs/RESEARCH_DATABASE_GUIDE.md) | `catalog` / `explore` / `research` interfaces and assurance levels |
| [docs/DOCUMENTED_SOURCES.md](docs/DOCUMENTED_SOURCES.md) | Workbook parsers, series identity, hierarchy and units |
| [docs/CONCEPT_GOVERNANCE.md](docs/CONCEPT_GOVERNANCE.md) | Cross-source mappings and the series review register |
| [docs/SEMANTIC_REFERENCE.md](docs/SEMANTIC_REFERENCE.md) | Reference tables for banks and finance companies |
| [docs/ACQUISITION_RUNBOOK.md](docs/ACQUISITION_RUNBOOK.md) | Retaining vintages and recording availability evidence |
| [docs/OPERATIONS.md](docs/OPERATIONS.md) | Running, accepting, recovering and troubleshooting builds |
| [docs/DATABASE_STORAGE.md](docs/DATABASE_STORAGE.md) | Disk use, candidates, backups and compaction |
| [docs/SCHEMA_MIGRATIONS.md](docs/SCHEMA_MIGRATIONS.md) | How schema versions are applied and identifiers migrated |
| [CONTRIBUTING.md](CONTRIBUTING.md) | Engineering invariants and verification expected of changes |

## Data, terms and licence

Source data remain the property of their publishers and are subject to their terms. This repository
does not redistribute them, and nothing in it grants rights to them. Verify each publisher's terms
before redistributing any data or derived output ([DATA_SOURCES.md](DATA_SOURCES.md)).

The code and documentation are released under the [MIT License](LICENSE).
