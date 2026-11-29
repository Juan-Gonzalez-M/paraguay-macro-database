# Replacing a workbook must not empty the current views of unrevised periods.
#
# A bundle is a hash of the manifest, and the manifest holds one vintage per
# source, so replacing a workbook mints a bundle that names only the new vintage.
# The current carriers filter events to the bundle the pointer names. If the new
# vintage recorded only the periods it changed, a period it restated unchanged
# had its only event in the superseded vintage and dropped out of
# v_series_latest, v_series_observations and the catalogue -- while the snapshot
# and the as-of history still held it. All series and values are synthetic.

replacement_fixture <- function(env = parent.frame()) {
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE), envir = env)
  initialize_database(con)
  con
}

replacement_meta <- tibble::tibble(
  series_id = "test:series", source_id = "test", label = "Test", unit = "index", scale = "units",
  frequency = "monthly", currency = NA_character_, index_base = NA_character_,
  hierarchy_level = "indicator", parent_series_id = NA_character_, is_total = FALSE,
  semantic_status = "curated", first_vintage_id = "test:v1"
)

ingest_replacement_vintage <- function(con, vintage_id, release_id, observations, publication_date) {
  item <- tibble::tibble(vintage_id = vintage_id, source_id = "test", source_file = paste0(vintage_id, ".xlsx"))
  DBI::dbWriteTable(con, "source_files", tibble::tibble(
    vintage_id = vintage_id, first_ingested_release_id = release_id, source_id = "test",
    source_label = "test", publisher = "test", source_format = "xlsx",
    source_file = item$source_file, source_path = item$source_file,
    archive_path = NA_character_, sha256 = vintage_id, size_bytes = 1,
    publication_date = as.Date(publication_date), publication_date_source = "test",
    first_ingested_at = Sys.time(), ingestion_status = "completed"
  ), append = TRUE)
  # One vintage per bundle, as the manifest produces.
  DBI::dbWriteTable(con, "release_sources", tibble::tibble(
    release_id = release_id, source_id = "test", vintage_id = vintage_id
  ), append = TRUE)
  stage_release(con, release_id, 1L)
  write_sparse_series(con, observations, replacement_meta, item, as.Date(publication_date))
}

testthat::test_that("an unrevised period stays current after its vintage is replaced", {
  con <- replacement_fixture()
  ingest_replacement_vintage(con, "test:v1", "release:one", tibble::tibble(
    series_id = "test:series", period = as.Date("2026-01-31"), value = 42
  ), "2026-02-15")
  publish_test_release(con, "release:one", "accepted")
  # The replacement restates January unchanged and adds February.
  ingest_replacement_vintage(con, "test:v2", "release:two", tibble::tibble(
    series_id = "test:series", period = as.Date(c("2026-01-31", "2026-02-28")), value = c(42, 43)
  ), "2026-03-15")
  publish_test_release(con, "release:two", "accepted")
  create_semantic_views(con)

  latest <- DBI::dbGetQuery(con, "SELECT period, value, vintage_id FROM main.v_series_latest ORDER BY period")
  testthat::expect_equal(latest$period, as.Date(c("2026-01-31", "2026-02-28")))
  testthat::expect_equal(latest$value, c(42, 43))
  testthat::expect_equal(unique(latest$vintage_id), "test:v2")
  observations <- DBI::dbGetQuery(con, paste(
    "SELECT period, value FROM main.v_series_observations WHERE NOT is_deleted ORDER BY period"
  ))
  testthat::expect_equal(observations$value, c(42, 43))
  catalogue <- DBI::dbGetQuery(con, "SELECT first_period, observations FROM main.v_series_catalogue")
  testthat::expect_equal(catalogue$first_period, as.Date("2026-01-31"))
  testthat::expect_equal(catalogue$observations, 2)

  # An unchanged restatement is not a revision.
  revisions <- DBI::dbGetQuery(con, "SELECT count(*) AS n FROM canonical.series_revisions")$n
  testthat::expect_equal(revisions, 0)
})

testthat::test_that("revisions and removals are still recorded against the previous vintage", {
  con <- replacement_fixture()
  ingest_replacement_vintage(con, "test:v1", "release:one", tibble::tibble(
    series_id = "test:series", period = as.Date(c("2026-01-31", "2026-02-28", "2026-03-31")),
    value = c(1, 2, 3)
  ), "2026-04-15")
  publish_test_release(con, "release:one", "accepted")
  # January unchanged, February revised, March withdrawn.
  ingest_replacement_vintage(con, "test:v2", "release:two", tibble::tibble(
    series_id = "test:series", period = as.Date(c("2026-01-31", "2026-02-28")), value = c(1, 5)
  ), "2026-05-15")
  publish_test_release(con, "release:two", "accepted")
  create_semantic_views(con)

  latest <- DBI::dbGetQuery(con, "SELECT period, value FROM main.v_series_latest ORDER BY period")
  testthat::expect_equal(latest$value, c(1, 5))
  revisions <- DBI::dbGetQuery(con, paste(
    "SELECT period, previous_value, new_value FROM canonical.series_revisions ORDER BY period"
  ))
  testthat::expect_equal(revisions$period, as.Date(c("2026-02-28", "2026-03-31")))
  testthat::expect_equal(revisions$previous_value, c(2, 3))
  testthat::expect_equal(revisions$new_value, c(5, NA))
  tombstones <- DBI::dbGetQuery(con, paste(
    "SELECT period FROM canonical.fact_series_events WHERE vintage_id = 'test:v2' AND is_deleted"
  ))
  testthat::expect_equal(tombstones$period, as.Date("2026-03-31"))

  # The as-of history still answers for the superseded vintage.
  history <- DBI::dbGetQuery(con, paste(
    "SELECT count(DISTINCT vintage_id) AS n FROM main.v_series_observations_history"
  ))$n
  testthat::expect_equal(history, 2)
})
