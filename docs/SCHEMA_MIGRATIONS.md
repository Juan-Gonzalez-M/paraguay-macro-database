# Schema migrations

The migration registry is `SCHEMA_MIGRATIONS` in `scripts/02_extract_raw.R`. Each entry has a version
number, the sources it sends back through the parser, and a one-line description of the change. The
`schema_version` table in the database records which versions have been applied and when.

This file is regenerated from the registry by `write_migration_runbook()` when a build runs, and the
`migration_runbook_stale` check reports a copy that no longer matches the registry. Change the
registry, not this file.

## How a database is brought up to date

`initialize_database()` runs at the start of every update. It applies every version step the database
is still missing, in order.

- **A fresh database** follows the bootstrap path. It creates the current schema directly and
  performs no historical invalidation.
- **An existing database** walks the missing steps one at a time. A step that changes how `series_id`
  is built also invalidates the affected sources. Those sources are re-parsed from the immutable raw
  layer and are not merged into identities built under the previous contract.
- **A non-empty database with no recognised schema version fails closed.** It does not guess which
  migration applies.

## Recording identifier movement

A step that re-ingests a source can move published series identifiers. After such a run, record the
identity migration against the backup taken before the run:

```sh
Rscript build_migration_map.R database/backups/<backup taken before the run> schema_<from> schema_<to>
```

The release gate raises `superseded_identifier_unresolved` and blocks until every previously
published identifier has a recorded outcome. See "Cross-release identity" in `docs/DATA_MODEL.md`.

## Recovery

- **From any applied version:** run the normal update (`Rscript run_update.R --scope=none`
  or `./update_database.sh --scope=none`, or a named scope from `config/release_input_scope.csv`). The missing steps are applied in order, inside the isolated candidate
  build described in `docs/OPERATIONS.md`, so a failed migration leaves the published database
  unchanged.
- **From the archive:** `Rscript rebuild_from_archive.R` rebuilds a database from the content-addressed
  files in `input_archive/`.
