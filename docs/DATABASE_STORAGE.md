# Database storage

This document covers how the database file uses disk, what a build needs, how backups are retained
and when to compact.

The key fact: **the file records the largest it has ever needed to be, not how much data it
currently holds.** A growing file does not mean leaking or corrupt data. The behaviour is surprising
the first time you see it, so the mechanism is explained below.

## 1. The file is a set of fixed-size blocks

DuckDB keeps the whole database in one file, divided into fixed-size blocks. Every table's data lives
in some set of those blocks. The file also carries a small directory recording which blocks are in
use and which are free.

You can see the split at any time:

```r
con <- DBI::dbConnect(duckdb::duckdb(), "database/paraguay_macro_pilot.duckdb", read_only = TRUE)
DBI::dbGetQuery(con, "SELECT * FROM pragma_database_size()")
```

This reports `used_blocks`, `free_blocks` and `total_blocks`. The file on disk is
`total_blocks × block_size`. That is the number that matters for your disk, and it is *not* the same
as the amount of live data.

## 2. DuckDB never edits a block in place

This is what explains everything else.

When a run changes a table, DuckDB does **not** overwrite the existing blocks. It writes the new
version into **new** blocks, and only once that has succeeded does it mark the old blocks as free.

The ordering is what makes the database crash-safe. If the machine dies halfway through a run, the
old blocks are intact, so the database reopens at its previous state.

It has a direct consequence, though. Between "new blocks written" and "old blocks released",
**both copies exist in the file at once**:

```
before   [ old data 100 MiB ][ free 5 MiB ]                      file = 105 MiB
during   [ old data 100 MiB ][ new data 100 MiB ]                file = 200 MiB   <- must grow
after    [ free     100 MiB ][ new data 100 MiB ]                file = 200 MiB   <- stays
```

## 3. Freed space is reused, but never given back

Freed blocks go on a free list inside the file, and the next run writes into them before extending
the file again. Growth is therefore a ratchet rather than a runaway: it climbs to a plateau and
mostly stays there.

What DuckDB does not do is shrink the file. Nothing automatically moves live blocks down and
truncates the file, so the file permanently reflects the worst moment it ever had.

## 4. Why this pipeline rewrites so much

Two patterns make step 2 happen often.

**Every run rewrites the governance tables.** `apply_table_status()`, `apply_table_domains()`,
`apply_table_reconciliation()`, `apply_series_semantics()`, `apply_series_grain()` and
`rebuild_prior_release_aliases()` all follow the same shape: delete every row, then write the current
set back.

That is the right design. It makes the configuration files the single source of truth, so a row
deleted from a CSV disappears from the database. The cost is that those tables are rewritten in full
on every run. They are small, so a routine run adds little.

**A migrating release rewrites the large curated tables.** When a schema step changes how
`series_id` is built, the affected sources are invalidated and re-ingested from the raw layer. For a
large workbook such as the economic annex, that rewrites:

- `documented_series_snapshot`;
- `report_cell_values`;
- `fact_series_events`.

Each holds hundreds of thousands of rows, and all are written into new blocks while the old ones are
still held. A migrating release can therefore add a large fraction of the file's size, and so can a
burst of repeated development runs.

## 5. Storage design choices

**Surrogate keys.** The fact grain is carried by BIGINT surrogate keys
(`series_sk, period, vintage_sk`) rather than a primary key over two long text columns and a date.
DuckDB implements a primary key as a radix tree that stores the key material. A text key would cost
more than the table it indexes. The human identifiers stay on every fact row, so queries are
unaffected.

**Report cells are deduplicated.** Worksheet content is stored by content hash. A new vintage whose
worksheet is unchanged links to the existing cells instead of writing them again (see
`docs/ARCHITECTURE.md`).

**Layers are schemas.** Tables live in `raw`, `staging`, `canonical` and `audit`; `marts` and `main`
hold views only (see `docs/OPERATIONS.md`). DuckDB has no `ALTER TABLE … SET SCHEMA`, so moving a
table between layers means recreating it from its declared DDL. A `CREATE TABLE AS SELECT` would move
the rows but drop the table's constraints.

Because objects live in several schemas, **every stored view and macro names its dependencies
schema-qualified**. Before a release is accepted, the stored SQL is linted and every object is
executed from an unconfigured connection. Bootstrap detection reads `information_schema` across
every layer instead of relying on session state.

## 6. What compaction does

`Rscript compact_database.R` copies every object into a brand-new file. The new file starts empty,
so only live data is written to it and the free list starts at zero.

It is safe by construction:

- It backs up to `database/backups/` first.
- It compacts *out of the backup*, so the live database is never opened for writing.
- It compares the **contents**, not the row counts. Every table is compared as a multiset in both
  directions with `EXCEPT ALL`. That ignores the row order a copy does not preserve, but catches a
  changed value, a duplicated or dropped row, or a value under the wrong column.
- It also compares column definitions and defaults, view SQL, constraints, indexes, sequences,
  macros and the schema version.
- It **opens the candidate on its own connection with nothing configured and executes every view
  and macro**. Comparison only shows the candidate says the same as the original, not that the
  original works.
- It flushes the candidate to disk before the atomic rename, and swaps only if everything matched.
  Otherwise it deletes the candidate and leaves the live database untouched.

## 7. When to run it

- After any migrating release, meaning a schema step that re-ingests sources.
- After a burst of repeated runs, as in a development session.
- Before distributing a database file.

It is not needed after an ordinary update.

## 8. How to check whether it is worth doing

```r
con <- DBI::dbConnect(duckdb::duckdb(), "database/paraguay_macro_pilot.duckdb", read_only = TRUE)
DBI::dbGetQuery(con, "
  SELECT round(used_blocks * block_size / 1048576.0, 1) AS used_mib,
         round(free_blocks * block_size / 1048576.0, 1) AS free_mib,
         round(100.0 * free_blocks / total_blocks, 0)   AS pct_free
  FROM pragma_database_size()")
```

If `pct_free` is above roughly 20%, compaction will pay for itself. Immediately after a compaction
it should be near zero.

## 9. What a run needs on disk

A build never writes the published database. It copies it to `database/candidates/`, builds there,
and renames the candidate into place only if it is accepted. That is why a blocked build cannot
change what is published (see `docs/OPERATIONS.md`).

The disk arithmetic that follows:

| Moment | On disk |
|---|---|
| Idle | one database |
| During a run | two: the published one, plus the candidate being built |
| Peak, mid-run | the candidate can reach its own high-water mark, so budget roughly **three times** the database size in free space |
| After an accepted run | two: the new database, plus its predecessor at `database/backups/paraguay_macro_pilot_pre_swap_<stamp>.duckdb` |
| After a blocked run | two: the unchanged database, plus the blocked build at `database/candidates/blocked_<stamp>.duckdb` |
| After an accepted review build | two: the unchanged database, plus `database/candidates/accepted_for_review_<stamp>.duckdb`. This is retained for independent acceptance and is not a published artifact. |
| During retained-candidate promotion | three: production, the immutable retained candidate, and a byte-identical short-lived promotion stage |
| After retained-candidate promotion | three: production, the unchanged retained candidate, and the governed pre-swap backup |

These leftovers are deliberate:

- The pre-swap copy is the documented rollback path.
- Blocked and failed-promotion candidates preserve failure evidence.
- An accepted review candidate stays the exact object that was authorized, even after its
  byte-identical staged copy becomes production.

They accumulate, and the pipeline does not delete them.

## 10. Backup retention

Backups are named by what produced them, and the retention rule reads the name:

| Prefix | Written by | Rule |
|---|---|---|
| `paraguay_macro_pilot_pre_swap_` | an accepted build, before the swap | rolling: keep the most recent few |
| `paraguay_macro_pilot_pre_compaction_` | `compact_database.R` | rolling: keep the most recent few |
| `paraguay_macro_pilot_pre_migration_schema<N>_` | a schema step that re-ingests sources | **kept**: one per schema version, permanently |
| `paraguay_macro_pilot_milestone_<label>` | you, deliberately | **kept** |
| anything else | n/a | **reported, never deleted** |

`database/candidates/blocked_` is treated as a rolling class of the same kind.

```bash
Rscript prune_backups.R            # says what it would delete, deletes nothing
Rscript prune_backups.R --apply    # does it
Rscript prune_backups.R --keep=5 --apply
```

**Pruning is a dry run by default, and the pipeline never calls it.** A retention policy that
deletes databases as a side effect of a build will one day delete the copy you needed, and the pre-swap
backup exists precisely for when something has gone wrong.
