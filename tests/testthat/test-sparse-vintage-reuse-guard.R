# A vintage stored before full statements must not be reused incomplete.
#
# Before commit 28fad59 a vintage recorded only the periods it changed. Such a
# vintage is still in fact_series_events, and the pipeline reuses a completed
# vintage without writing it again -- so a bundle that selects it would drop
# every period it restated unchanged from the current views, the catalogue and
# the temporal gate. The guard stops the update with a remediation instruction;
# it never completes the data. All series and values are synthetic.

sparse_fixture <- function(env = parent.frame()) {
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE), envir = env)
  initialize_database(con)
  con
}

sparse_meta <- tibble::tibble(
  series_id = "test:series", source_id = "test", label = "Test", unit = "index", scale = "units",
  frequency = "monthly", currency = NA_character_, index_base = NA_character_,
  hierarchy_level = "indicator", parent_series_id = NA_character_, is_total = FALSE,
  semantic_status = "curated", first_vintage_id = "test:v1"
)

sparse_item <- function(vintage_id) tibble::tibble(
  vintage_id = vintage_id, source_id = "test", source_file = paste0(vintage_id, ".xlsx"),
  ingest_mode = "test"
)

register_vintage <- function(con, vintage_id, publication_date, ingested_at) {
  DBI::dbWriteTable(con, "source_files", tibble::tibble(
    vintage_id = vintage_id, first_ingested_release_id = paste0("release:", vintage_id),
    source_id = "test", source_label = "test", publisher = "test", source_format = "xlsx",
    source_file = paste0(vintage_id, ".xlsx"), source_path = paste0(vintage_id, ".xlsx"),
    archive_path = NA_character_, sha256 = vintage_id, size_bytes = 1,
    publication_date = as.Date(publication_date), publication_date_source = "test",
    first_ingested_at = as.POSIXct(ingested_at, tz = "UTC"), ingestion_status = "completed"
  ), append = TRUE)
}

january_february <- tibble::tibble(
  series_id = "test:series", period = as.Date(c("2026-01-31", "2026-02-28")), value = c(42, 43)
)

# v1 is complete by construction: it was the first vintage of its source.
seed_first_vintage <- function(con) {
  register_vintage(con, "test:v1", "2026-03-15", "2026-03-16 10:00:00")
  write_sparse_series(con, january_february, sparse_meta, sparse_item("test:v1"), as.Date("2026-03-15"))
}

# v2 as the pre-28fad59 writer stored it: only the period whose value changed.
seed_legacy_sparse_vintage <- function(con) {
  register_vintage(con, "test:v2", "2026-04-15", "2026-04-16 10:00:00")
  DBI::dbWriteTable(con, "fact_series_events", attach_surrogate_keys(con, tibble::tibble(
    series_id = "test:series", period = as.Date("2026-02-28"), value = 44,
    vintage_id = "test:v2", publication_date = as.Date("2026-04-15"),
    value_hash = "legacy", is_deleted = FALSE, source_file = "test:v2.xlsx"
  )), append = TRUE)
}

testthat::test_that("reusing a legacy sparse vintage stops with a remediation instruction", {
  con <- sparse_fixture()
  seed_first_vintage(con)
  seed_legacy_sparse_vintage(con)
  testthat::expect_error(
    assert_vintage_statement_complete(con, sparse_item("test:v2")),
    "rebuild_from_archive.R"
  )
  # Nothing was completed on the way.
  testthat::expect_equal(DBI::dbGetQuery(con, paste(
    "SELECT count(*) AS n FROM canonical.fact_series_events WHERE vintage_id = 'test:v2'"
  ))$n[[1]], 1L)
})

testthat::test_that("the writer refuses to return early over a legacy sparse vintage", {
  con <- sparse_fixture()
  seed_first_vintage(con)
  seed_legacy_sparse_vintage(con)
  testthat::expect_error(
    write_sparse_series(
      con, tibble::tibble(series_id = "test:series", period = as.Date(c("2026-01-31", "2026-02-28")),
                          value = c(42, 44)),
      sparse_meta, sparse_item("test:v2"), as.Date("2026-04-15")
    ),
    "28fad59"
  )
})

testthat::test_that("a full-statement replacement and a first vintage pass the guard", {
  con <- sparse_fixture()
  seed_first_vintage(con)
  testthat::expect_silent(assert_vintage_statement_complete(con, sparse_item("test:v1")))
  register_vintage(con, "test:v2", "2026-04-15", "2026-04-16 10:00:00")
  # The current writer: February revised and January withdrawn. A withdrawn
  # period is a tombstone in the vintage's statement, not a gap.
  write_sparse_series(
    con, tibble::tibble(series_id = "test:series", period = as.Date("2026-02-28"), value = 44),
    sparse_meta, sparse_item("test:v2"), as.Date("2026-04-15")
  )
  testthat::expect_silent(assert_vintage_statement_complete(con, sparse_item("test:v2")))
  # And the writer's early return over a complete vintage is still a no-op.
  testthat::expect_equal(write_sparse_series(
    con, january_february, sparse_meta, sparse_item("test:v2"), as.Date("2026-04-15")
  ), 0L)
})

# BK-3. first_ingested_at is set when a vintage is first registered and kept on
# a retry, so it is not the order in which events were written.
record_snapshot <- function(con, vintage_id, periods, values) {
  DBI::dbWriteTable(con, "documented_series_snapshot", tibble::tibble(
    vintage_id = vintage_id, source_id = "test", series_id = "test:series",
    period = as.Date(periods), value = values
  ), append = TRUE)
}

# BW-4. A snapshot shows what a vintage published, not that it recorded what it
# withdrew: v1 published January and February, v2's snapshot and events hold
# February alone, and January has no tombstone in v2. Reusing v2 would keep
# January live from v1 although v2 withdrew it, so the guard fails closed.
testthat::test_that("BW-4: a snapshot does not stand in for an unrecorded withdrawal", {
  con <- sparse_fixture()
  seed_first_vintage(con)
  register_vintage(con, "test:v2", "2026-04-15", "2026-04-16 10:00:00")
  DBI::dbWriteTable(con, "fact_series_events", attach_surrogate_keys(con, tibble::tibble(
    series_id = "test:series", period = as.Date("2026-02-28"), value = 44,
    vintage_id = "test:v2", publication_date = as.Date("2026-04-15"),
    value_hash = "legacy", is_deleted = FALSE, source_file = "test:v2.xlsx"
  )), append = TRUE)
  record_snapshot(con, "test:v2", "2026-02-28", 44)
  testthat::expect_error(
    assert_vintage_statement_complete(con, sparse_item("test:v2")), "tombstone"
  )
  # With the withdrawal recorded, the same vintage passes.
  DBI::dbWriteTable(con, "fact_series_events", attach_surrogate_keys(con, tibble::tibble(
    series_id = "test:series", period = as.Date("2026-01-31"), value = NA_real_,
    vintage_id = "test:v2", publication_date = as.Date("2026-04-15"),
    value_hash = "deleted", is_deleted = TRUE, source_file = "test:v2.xlsx"
  )), append = TRUE)
  testthat::expect_true(assert_vintage_statement_complete(con, sparse_item("test:v2")))
})

# BW-4. A revision that names a predecessor proves the order even when the
# predecessor was registered later; the withdrawal is then reconciled against it.
testthat::test_that("BW-4: a revision's predecessor counts as before, whatever its registration", {
  con <- sparse_fixture()
  seed_first_vintage(con)
  # v2 registered before v1, but its revision says it was written after v1.
  register_vintage(con, "test:v2", "2026-04-15", "2026-03-01 10:00:00")
  DBI::dbWriteTable(con, "fact_series_events", attach_surrogate_keys(con, tibble::tibble(
    series_id = "test:series", period = as.Date("2026-02-28"), value = 44,
    vintage_id = "test:v2", publication_date = as.Date("2026-04-15"),
    value_hash = "legacy", is_deleted = FALSE, source_file = "test:v2.xlsx"
  )), append = TRUE)
  DBI::dbWriteTable(con, "series_revisions", tibble::tibble(
    revision_id = "rev", series_id = "test:series", period = as.Date("2026-02-28"),
    previous_value = 43, new_value = 44, previous_vintage_id = "test:v1",
    new_vintage_id = "test:v2", publication_date = as.Date("2026-04-15"), absolute_revision = 1
  ), append = TRUE)
  DBI::dbExecute(con, paste(
    "INSERT INTO audit.vintage_statement_writes SELECT 'test:v2', statement_contract, written_at",
    "FROM audit.vintage_statement_writes WHERE vintage_id = 'test:v1'"
  ))
  testthat::expect_error(
    assert_vintage_statement_complete(con, sparse_item("test:v2")), "tombstone"
  )
})

testthat::test_that("BK-3: a retried legacy vintage registered before its predecessor is caught", {
  con <- sparse_fixture()
  seed_first_vintage(con)
  # Registered in early March, failed, and written by the legacy writer only
  # after v1 -- so it holds February alone, although it published January too.
  register_vintage(con, "test:v2", "2026-04-15", "2026-03-10 10:00:00")
  DBI::dbWriteTable(con, "fact_series_events", attach_surrogate_keys(con, tibble::tibble(
    series_id = "test:series", period = as.Date("2026-02-28"), value = 44,
    vintage_id = "test:v2", publication_date = as.Date("2026-04-15"),
    value_hash = "legacy", is_deleted = FALSE, source_file = "test:v2.xlsx"
  )), append = TRUE)
  record_snapshot(con, "test:v2", c("2026-01-31", "2026-02-28"), c(42, 44))
  testthat::expect_error(assert_vintage_statement_complete(con, sparse_item("test:v2")), "28fad59")
})

testthat::test_that("BK-3: an unknown ingestion time does not exempt a vintage", {
  con <- sparse_fixture()
  seed_first_vintage(con)
  register_vintage(con, "test:v2", "2026-04-15", NA)
  DBI::dbWriteTable(con, "fact_series_events", attach_surrogate_keys(con, tibble::tibble(
    series_id = "test:series", period = as.Date("2026-02-28"), value = 44,
    vintage_id = "test:v2", publication_date = as.Date("2026-04-15"),
    value_hash = "legacy", is_deleted = FALSE, source_file = "test:v2.xlsx"
  )), append = TRUE)
  testthat::expect_error(assert_vintage_statement_complete(con, sparse_item("test:v2")), "28fad59")
})

testthat::test_that("BK-3: a full vintage matches its own snapshot", {
  con <- sparse_fixture()
  seed_first_vintage(con)
  record_snapshot(con, "test:v1", c("2026-01-31", "2026-02-28"), c(42, 43))
  testthat::expect_silent(assert_vintage_statement_complete(con, sparse_item("test:v1")))
})

testthat::test_that("an older vintage ingested later is not mistaken for a sparse one", {
  con <- sparse_fixture()
  seed_first_vintage(con)
  # Ingested after v1 but published before it, carrying only January. The
  # writer compares against the latest statement (v1's), so February becomes a
  # tombstone in v0 -- the ingestion-order limit recorded in BACKLOG.md -- and
  # v0's statement has an event for every period the guard asks about.
  register_vintage(con, "test:v0", "2026-02-15", "2026-04-16 10:00:00")
  write_sparse_series(
    con, tibble::tibble(series_id = "test:series", period = as.Date("2026-01-31"), value = 41),
    sparse_meta, sparse_item("test:v0"), as.Date("2026-02-15")
  )
  testthat::expect_silent(assert_vintage_statement_complete(con, sparse_item("test:v0")))
})

# The guard does not reconstruct the order in which events were written. It
# accepts a vintage the current writer marked as a whole statement, one that
# matches its own snapshot, or the first vintage of its source by a known,
# strict ingestion order. Anything else fails closed.
legacy_events <- function(con, vintage_id, periods, values, publication_date, deleted = FALSE) {
  ensure_series_dimension(con, sparse_meta)
  DBI::dbWriteTable(con, "fact_series_events", attach_surrogate_keys(con, tibble::tibble(
    series_id = "test:series", period = as.Date(periods), value = values,
    vintage_id = vintage_id, publication_date = as.Date(publication_date),
    value_hash = "legacy", is_deleted = deleted, source_file = paste0(vintage_id, ".xlsx")
  )), append = TRUE)
}

testthat::test_that("BR-3: a later tombstone in an unordered vintage does not hide a gap", {
  for (ambiguous_time in list(NA, "2026-04-16 10:00:00")) {
    con <- sparse_fixture()
    seed_first_vintage(con)
    # Ingested at an unknown time (or tied with v2), published later, and
    # withdrawing January: ranked first, its tombstone used to cover v2's gap.
    register_vintage(con, "test:vx", "2026-05-15", ambiguous_time)
    legacy_events(con, "test:vx", "2026-01-31", NA_real_, "2026-05-15", deleted = TRUE)
    seed_legacy_sparse_vintage(con)
    testthat::expect_error(
      assert_vintage_statement_complete(con, sparse_item("test:v2")), "rebuild_from_archive.R"
    )
  }
})

testthat::test_that("a legacy vintage after the first, without a snapshot, fails closed", {
  con <- sparse_fixture()
  register_vintage(con, "test:v1", "2026-03-15", "2026-03-16 10:00:00")
  legacy_events(con, "test:v1", "2026-02-28", 43, "2026-03-15")
  # Every period v1 still publishes has an event in v2, so no gap is visible;
  # but nothing shows that v2 was written as a whole statement.
  register_vintage(con, "test:v2", "2026-04-15", "2026-04-16 10:00:00")
  legacy_events(con, "test:v2", c("2026-02-28", "2026-03-31"), c(44, 45), "2026-04-15")
  testthat::expect_error(assert_vintage_statement_complete(con, sparse_item("test:v2")), "28fad59")
})

testthat::test_that("the first vintage of its source passes, even when stored by the legacy writer", {
  con <- sparse_fixture()
  register_vintage(con, "test:v1", "2026-03-15", "2026-03-16 10:00:00")
  legacy_events(con, "test:v1", c("2026-01-31", "2026-02-28"), c(42, 43), "2026-03-15")
  testthat::expect_silent(assert_vintage_statement_complete(con, sparse_item("test:v1")))
  # A later vintage does not change that, as long as the order is strict.
  register_vintage(con, "test:v2", "2026-04-15", "2026-04-16 10:00:00")
  legacy_events(con, "test:v2", "2026-02-28", 44, "2026-04-15")
  testthat::expect_silent(assert_vintage_statement_complete(con, sparse_item("test:v1")))
  # A peer at an unknown time makes "first" unknowable.
  register_vintage(con, "test:vx", "2026-05-15", NA)
  legacy_events(con, "test:vx", "2026-02-28", 46, "2026-05-15")
  testthat::expect_error(
    assert_vintage_statement_complete(con, sparse_item("test:v1")), "ingestion order .* is unknown"
  )
})

testthat::test_that("BR-5: the writer checks the vintage before touching dim_series", {
  con <- sparse_fixture()
  seed_first_vintage(con)
  seed_legacy_sparse_vintage(con)
  new_meta <- dplyr::mutate(sparse_meta, series_id = "test:other")
  testthat::expect_error(write_sparse_series(
    con, tibble::tibble(series_id = "test:other", period = as.Date("2026-02-28"), value = 1),
    new_meta, sparse_item("test:v2"), as.Date("2026-04-15")
  ), "28fad59")
  testthat::expect_equal(DBI::dbGetQuery(con,
    "SELECT count(*) AS n FROM canonical.dim_series WHERE series_id = 'test:other'"
  )$n[[1]], 0)
})

testthat::test_that("BR-5: a rejected reuse leaves no release, link or attempt behind", {
  root <- tempfile("sparse_guard_")
  dir.create(root); ensure_dirs(root)
  withr::defer(unlink(root, recursive = TRUE))
  file.copy(file.path(project_test_root, "config"), root, recursive = TRUE)
  db_path <- file.path(root, "database", "guard.duckdb")
  con <- connect_project_database(db_path)
  initialize_database(con, root)
  seed_first_vintage(con)
  seed_legacy_sparse_vintage(con)
  tables <- c("releases", "release_sources", "ingestion_run_attempts", "dim_series", "fact_series_events")
  counts <- function(con) vapply(tables, function(table) as.numeric(DBI::dbGetQuery(con, paste0(
    "SELECT count(*) AS n FROM ", project_qualified_name(table)
  ))$n[[1]]), numeric(1))
  before <- counts(con)
  DBI::dbDisconnect(con, shutdown = TRUE)
  manifest <- tibble::tibble(
    source_id = "test", source_label = "test", publisher = "test", source_format = "xlsx",
    ingest_mode = "test", semantic_status = "curated", path = file.path(root, "test-v2.xlsx"),
    source_file = "test:v2.xlsx", sha256 = "test:v2", vintage_id = "test:v2"
  )
  testthat::expect_error(
    run_manifest_pipeline(root, tibble::tibble(), manifest, db_path = db_path),
    "rebuild_from_archive.R"
  )
  con <- connect_project_database(db_path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  testthat::expect_equal(counts(con), before)
})

# BW-5. On a database a schema step behind, opening it migrates it, and step 51
# deletes and commits the dim_series rows of the source it re-ingests. The
# reuse refusal must come before that write: the target keeps its rows and its
# schema, and the migration runs only once the check has passed.
bw5_case <- function(missing_versions) {
  root <- tempfile("sparse_guard_")
  dir.create(root); ensure_dirs(root)
  withr::defer(unlink(root, recursive = TRUE))
  file.copy(file.path(project_test_root, "config"), root, recursive = TRUE)
  db_path <- file.path(root, "database", "guard.duckdb")
  con <- connect_project_database(db_path)
  initialize_database(con, root)
  seed_first_vintage(con)
  seed_legacy_sparse_vintage(con)
  # Back to schema 50 (or with step 51 alone missing), holding a stored EPHC
  # vintage that step 51 re-ingests.
  DBI::dbExecute(con, paste(
    "DELETE FROM audit.schema_version WHERE version IN (", paste(missing_versions, collapse = ", "), ")"
  ))
  DBI::dbExecute(con, paste(
    "INSERT INTO source_files (vintage_id, source_id, ingestion_status) VALUES",
    "('ine_ephc:v1', 'ine_ephc', 'completed')"
  ))
  DBI::dbExecute(con, paste(
    "INSERT INTO canonical.dim_series (series_id, source_id, label, first_vintage_id, series_sk)",
    "VALUES ('ine_ephc:lane', 'ine_ephc', 'EPHC lane', 'ine_ephc:v1', 999)"
  ))
  state <- function(con) list(
    versions = sort(DBI::dbGetQuery(con, "SELECT version FROM audit.schema_version")$version),
    ephc_series = DBI::dbGetQuery(con,
      "SELECT count(*) AS n FROM canonical.dim_series WHERE source_id = 'ine_ephc'")$n[[1]],
    ephc_status = DBI::dbGetQuery(con,
      "SELECT ingestion_status FROM source_files WHERE vintage_id = 'ine_ephc:v1'")$ingestion_status
  )
  before <- state(con)
  DBI::dbDisconnect(con, shutdown = TRUE)
  testthat::expect_equal(before$ephc_series, 1)
  manifest <- tibble::tibble(
    source_id = "test", source_label = "test", publisher = "test", source_format = "xlsx",
    ingest_mode = "test", semantic_status = "curated", path = file.path(root, "test-v2.xlsx"),
    source_file = "test:v2.xlsx", sha256 = "test:v2", vintage_id = "test:v2"
  )
  testthat::expect_error(
    run_manifest_pipeline(root, tibble::tibble(), manifest, db_path = db_path),
    "rebuild_from_archive.R"
  )
  con <- connect_project_database(db_path, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  testthat::expect_equal(state(con), before)
}

testthat::test_that("BW-5: a rejected reuse leaves a pending migration unapplied", {
  bw5_case(c(51L, 52L))
})

# BX-4. The preflight ran only when max(version) was behind, but a step applies
# whenever its own version is missing: with 52 recorded and 51 missing, step 51
# ran on the target before the refusal.
testthat::test_that("BX-4: a missing step below the highest version still gets the preflight", {
  bw5_case(51L)
})

# BX-4. A migration failing on the copy leaves the target exactly as it was.
testthat::test_that("BX-4: a migration failing on the preflight copy leaves the target", {
  root <- tempfile("sparse_guard_")
  dir.create(root); ensure_dirs(root)
  withr::defer(unlink(root, recursive = TRUE))
  file.copy(file.path(project_test_root, "config"), root, recursive = TRUE)
  db_path <- file.path(root, "database", "guard.duckdb")
  con <- connect_project_database(db_path)
  initialize_database(con, root)
  seed_first_vintage(con)
  DBI::dbExecute(con, "DELETE FROM audit.schema_version WHERE version = 51")
  DBI::dbDisconnect(con, shutdown = TRUE)
  testthat::expect_true(database_schema_behind(db_path))
  manifest <- tibble::tibble(source_id = "test", vintage_id = "test:v1")
  # A migration that fails on the copy leaves the target exactly as it was.
  before <- digest::digest(file = db_path, algo = "sha256")
  preflight <- preflight_reused_vintages_on_copy
  environment(preflight) <- list2env(list(initialize_database = function(con, root = NULL) {
    DBI::dbExecute(con, "DELETE FROM audit.schema_version WHERE version = 50")
    stop("migration failed between steps")
  }), parent = environment(preflight_reused_vintages_on_copy))
  testthat::expect_error(preflight(root, db_path, manifest), "between steps")
  testthat::expect_identical(digest::digest(file = db_path, algo = "sha256"), before)
  testthat::expect_true(database_schema_behind(db_path))
  testthat::expect_length(list.files(dirname(db_path), pattern = "preflight", all.files = TRUE), 0L)
})

# BY-1. The preflight only checks. A passing check leaves the target exactly as
# it was -- the migration then runs on the target by the normal path, which has
# already refused production -- so the preflight never replaces or writes it.
testthat::test_that("BY-1: a passing preflight leaves the target unchanged", {
  root <- tempfile("sparse_guard_")
  dir.create(root); ensure_dirs(root)
  withr::defer(unlink(root, recursive = TRUE))
  file.copy(file.path(project_test_root, "config"), root, recursive = TRUE)
  db_path <- file.path(root, "database", "guard.duckdb")
  con <- connect_project_database(db_path)
  initialize_database(con, root)
  seed_first_vintage(con)
  DBI::dbExecute(con, "DELETE FROM audit.schema_version WHERE version = 51")
  DBI::dbDisconnect(con, shutdown = TRUE)
  before <- digest::digest(file = db_path, algo = "sha256")
  preflight_reused_vintages_on_copy(root, db_path, tibble::tibble(source_id = "test", vintage_id = "test:v1"))
  testthat::expect_identical(digest::digest(file = db_path, algo = "sha256"), before)
  testthat::expect_true(database_schema_behind(db_path))
  testthat::expect_length(list.files(dirname(db_path), pattern = "preflight", all.files = TRUE), 0L)
  # The normal path migrates the target in place.
  con <- connect_project_database(db_path)
  initialize_database(con, root)
  DBI::dbDisconnect(con, shutdown = TRUE)
  testthat::expect_false(database_schema_behind(db_path))
  # A freshly initialised database is not behind.
  fresh <- file.path(root, "database", "fresh.duckdb")
  con <- connect_project_database(fresh)
  initialize_database(con, root)
  DBI::dbDisconnect(con, shutdown = TRUE)
  testthat::expect_false(database_schema_behind(fresh))
})

# BY-1. Called directly, the preflight refuses the published file -- by its
# place in the layout and, through a production link, by file identity -- and a
# root that is not a project root, before it copies or writes anything.
testthat::test_that("BY-1: a direct preflight call refuses production and a wrong root", {
  root <- tempfile("sparse_guard_")
  dir.create(root); ensure_dirs(root)
  withr::defer(unlink(root, recursive = TRUE))
  file.copy(file.path(project_test_root, "config"), root, recursive = TRUE)
  store <- file.path(root, "store")
  dir.create(store)
  real <- file.path(store, "real_publication.duckdb")
  con <- connect_project_database(real)
  initialize_database(con, root)
  seed_first_vintage(con)
  DBI::dbExecute(con, "DELETE FROM audit.schema_version WHERE version = 51")
  DBI::dbDisconnect(con, shutdown = TRUE)
  manifest <- tibble::tibble(source_id = "test", vintage_id = "test:v1")
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  laid_out <- file.path(tempfile("layout_"), "database", "paraguay_macro_pilot.duckdb")
  dir.create(dirname(laid_out), recursive = TRUE)
  withr::defer(unlink(dirname(dirname(laid_out)), recursive = TRUE))
  file.copy(real, laid_out)
  before <- digest::digest(file = real, algo = "sha256")
  testthat::expect_error(preflight_reused_vintages_on_copy(root, laid_out, manifest),
                         "refuses to write to the published database")
  testthat::expect_identical(digest::digest(file = laid_out, algo = "sha256"), before)
  testthat::skip_if_not(file.symlink(real, production))
  testthat::expect_error(preflight_reused_vintages_on_copy(root, real, manifest),
                         "refuses to write to the published database")
  testthat::expect_identical(digest::digest(file = real, algo = "sha256"), before)
  wrong <- withr::local_tempdir()
  testthat::expect_error(preflight_reused_vintages_on_copy(wrong, real, manifest),
                         "requires the project root")
  testthat::expect_identical(digest::digest(file = real, algo = "sha256"), before)
  testthat::expect_true(database_schema_behind(real))
  testthat::expect_length(list.files(store, pattern = "preflight", all.files = TRUE), 0L)
})

# BY-2. The preflight used to remove the target's write-ahead log before
# installing its copy, so an interruption there lost committed changes. It now
# never writes the target: the target and its log are left exactly as they were.
testthat::test_that("BY-2: the preflight leaves the target's write-ahead log in place", {
  root <- tempfile("sparse_guard_")
  dir.create(root); ensure_dirs(root)
  withr::defer(unlink(root, recursive = TRUE))
  file.copy(file.path(project_test_root, "config"), root, recursive = TRUE)
  live <- file.path(root, "database", "live.duckdb")
  con <- connect_project_database(live)
  initialize_database(con, root)
  seed_first_vintage(con)
  DBI::dbExecute(con, "CHECKPOINT")
  DBI::dbExecute(con, "SET wal_autocheckpoint = '1GB'")
  DBI::dbExecute(con, "DELETE FROM audit.schema_version WHERE version = 51")
  # A target with committed changes still in its log: the files as they stand
  # while the writer is open.
  db_path <- file.path(root, "database", "guard.duckdb")
  testthat::skip_if_not(file.exists(paste0(live, ".wal")))
  file.copy(live, db_path)
  file.copy(paste0(live, ".wal"), paste0(db_path, ".wal"))
  DBI::dbDisconnect(con, shutdown = TRUE)
  before <- digest::digest(file = db_path, algo = "sha256")
  wal_before <- digest::digest(file = paste0(db_path, ".wal"), algo = "sha256")
  preflight_reused_vintages_on_copy(root, db_path, tibble::tibble(source_id = "test", vintage_id = "test:v1"))
  testthat::expect_true(file.exists(paste0(db_path, ".wal")))
  testthat::expect_identical(digest::digest(file = paste0(db_path, ".wal"), algo = "sha256"), wal_before)
  testthat::expect_identical(digest::digest(file = db_path, algo = "sha256"), before)
})

# The whole-statement write record is a table change, so it is a schema step:
# a fresh database starts at 52 with the table, and a schema-51 database with
# vintages already stored gains the table and the step, keeps its vintages, and
# invalidates nothing (the step re-ingests no source).
testthat::test_that("v52 records the vintage statement write table as a schema step", {
  testthat::expect_identical(schema_migration_sources(52L), character())
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  initialize_database(con)
  versions <- function() DBI::dbGetQuery(con, "SELECT version FROM audit.schema_version")$version
  writes_exists <- function() DBI::dbGetQuery(con, paste(
    "SELECT count(*) AS n FROM duckdb_tables()",
    "WHERE schema_name = 'audit' AND table_name = 'vintage_statement_writes'"
  ))$n[[1]] == 1
  testthat::expect_equal(max(versions()), 52L)
  testthat::expect_true(writes_exists())
  # Back to a schema-51 database holding a stored vintage and no write record.
  DBI::dbExecute(con, "DROP TABLE audit.vintage_statement_writes")
  DBI::dbExecute(con, "DELETE FROM audit.schema_version WHERE version = 52")
  DBI::dbExecute(con, paste(
    "INSERT INTO source_files (vintage_id, source_id, ingestion_status) VALUES",
    "('fixture:v51', 'fixture', 'completed')"
  ))
  initialize_database(con)
  testthat::expect_equal(max(versions()), 52L)
  testthat::expect_true(writes_exists())
  testthat::expect_equal(DBI::dbGetQuery(con, "SELECT count(*) AS n FROM audit.vintage_statement_writes")$n, 0)
  testthat::expect_identical(
    DBI::dbGetQuery(con, "SELECT ingestion_status FROM source_files")$ingestion_status, "completed"
  )
})

# BX-3. The withdrawal check ranked the earlier vintages' events with an inner
# join on source_files and counted an unknown or tied ingestion time as
# "before". So a tombstone from a vintage of uncertain order could hide a period
# v2 had to carry, and a vintage missing from source_files was skipped. Any
# peer whose order relative to the vintage is unknown or tied now stops the
# check, whatever else the vintage has.
bx3_marked_v2 <- function(con) {
  register_vintage(con, "test:v2", "2026-04-15", "2026-04-16 10:00:00")
  legacy_events(con, "test:v2", "2026-01-31", 50, "2026-04-15")
  DBI::dbExecute(con, paste(
    "INSERT INTO audit.vintage_statement_writes VALUES",
    "('test:v2', 'whole_statement_28fad59', current_timestamp)"
  ))
}

testthat::test_that("BX-3: a tombstone of unknown or tied order cannot hide a withdrawal", {
  for (ambiguous_time in list(NA, "2026-04-16 10:00:00")) {
    con <- sparse_fixture()
    seed_first_vintage(con)
    # vx withdraws February at a later publication date; v2, marked as a whole
    # statement, has no event for February at all.
    register_vintage(con, "test:vx", "2026-05-15", ambiguous_time)
    legacy_events(con, "test:vx", "2026-02-28", NA_real_, "2026-05-15", deleted = TRUE)
    bx3_marked_v2(con)
    testthat::expect_error(
      assert_vintage_statement_complete(con, sparse_item("test:v2")), "unknown or tied"
    )
  }
})

# BY-3. Two peers tied with each other, both before the vintage judged, leave
# their order -- and so which one's state is the latest -- unknown. The check
# stops on any tie among the vintages with events for the source, not only on a
# tie with the vintage judged.
testthat::test_that("BY-3: two peers ingested at the same time stop the check", {
  con <- sparse_fixture()
  seed_first_vintage(con)
  # vx shares v1's ingestion time and withdraws February; v2, marked as a whole
  # statement, has no event for February.
  register_vintage(con, "test:vx", "2026-03-20", "2026-03-16 10:00:00")
  legacy_events(con, "test:vx", "2026-02-28", NA_real_, "2026-03-20", deleted = TRUE)
  bx3_marked_v2(con)
  testthat::expect_error(
    assert_vintage_statement_complete(con, sparse_item("test:v2")), "unknown or tied"
  )
})

testthat::test_that("BX-3: a vintage with events but no source_files row stops the check", {
  con <- sparse_fixture()
  seed_first_vintage(con)
  # vy never reached source_files, yet publishes March live; v2 lacks March.
  # (Registered to obtain its surrogate key, then its row is removed.)
  register_vintage(con, "test:vy", "2026-03-20", "2026-03-21 10:00:00")
  legacy_events(con, "test:vy", "2026-03-31", 47, "2026-03-20")
  DBI::dbExecute(con, "DELETE FROM raw.source_files WHERE vintage_id = 'test:vy'")
  bx3_marked_v2(con)
  # v2 also lacks February, which v1 publishes: give it a tombstone so that only
  # the unregistered peer is in question.
  legacy_events(con, "test:v2", "2026-02-28", NA_real_, "2026-04-15", deleted = TRUE)
  testthat::expect_error(
    assert_vintage_statement_complete(con, sparse_item("test:v2")), "unknown or tied"
  )
})

testthat::test_that("BX-3: a publication-date tie between a value and a tombstone stops the check", {
  con <- sparse_fixture()
  seed_first_vintage(con)
  # v1b shares v1's publication date and withdraws February; the vintage ID used
  # to break the tie in favour of the tombstone.
  register_vintage(con, "test:v1b", "2026-03-15", "2026-03-17 10:00:00")
  legacy_events(con, "test:v1b", "2026-02-28", NA_real_, "2026-03-15", deleted = TRUE)
  bx3_marked_v2(con)
  testthat::expect_error(
    assert_vintage_statement_complete(con, sparse_item("test:v2")), "latest state undecided"
  )
})

# BZ-2. v1 was registered first but written, by the legacy writer, after v2 and
# v3. Its January revision names v3 as predecessor; February, restated
# unchanged, lives only in v2. The retirement check took in v3 through the
# revision and left v2 out by its registration, and v1 passed as the first
# vintage of its source. A revision proves a predecessor, so a legacy vintage
# with one cannot pass as the first: without a write record or a snapshot it
# fails closed.
testthat::test_that("BZ-2: a revision contradicting a legacy vintage's first place stops the check", {
  con <- sparse_fixture()
  register_vintage(con, "test:v1", "2026-03-15", "2026-03-16 10:00:00")
  register_vintage(con, "test:v2", "2026-04-15", "2026-04-16 10:00:00")
  register_vintage(con, "test:v3", "2026-05-15", "2026-05-16 10:00:00")
  legacy_events(con, "test:v2", c("2026-01-31", "2026-02-28"), c(42, 43), "2026-04-15")
  legacy_events(con, "test:v3", "2026-01-31", 44, "2026-05-15")
  legacy_events(con, "test:v1", "2026-01-31", 45, "2026-03-15")
  DBI::dbWriteTable(con, "series_revisions", tibble::tibble(
    revision_id = "rev", series_id = "test:series", period = as.Date("2026-01-31"),
    previous_value = 44, new_value = 45, previous_vintage_id = "test:v3",
    new_vintage_id = "test:v1", publication_date = as.Date("2026-03-15"), absolute_revision = 1
  ), append = TRUE)
  testthat::expect_error(
    assert_vintage_statement_complete(con, sparse_item("test:v1")), "revision"
  )
})
