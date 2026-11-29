# Counting and signing resolve one statement per series-period.
#
# Every vintage now records its full statement, so a source refreshed twice has
# two events per period. The duplicate screen, the canonical comparison and the
# observation counts must not read that as a longer, different series. All
# series and values are synthetic.

statement_fixture <- function(env = parent.frame()) {
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE), envir = env)
  initialize_database(con)
  con
}

statement_meta <- function(series_id, source_id) tibble::tibble(
  series_id = series_id, source_id = source_id, label = series_id, unit = "index", scale = "units",
  frequency = "monthly", currency = NA_character_, index_base = NA_character_,
  hierarchy_level = "indicator", parent_series_id = NA_character_, is_total = FALSE,
  semantic_status = "curated", first_vintage_id = paste0(source_id, ":v1")
)

write_statement <- function(con, series_id, source_id, vintage_id, values, publication_date) {
  item <- tibble::tibble(vintage_id = vintage_id, source_id = source_id, source_file = paste0(vintage_id, ".xlsx"))
  DBI::dbWriteTable(con, "source_files", tibble::tibble(
    vintage_id = vintage_id, first_ingested_release_id = "release:test", source_id = source_id,
    source_label = source_id, publisher = "test", source_format = "xlsx",
    source_file = item$source_file, source_path = item$source_file,
    archive_path = NA_character_, sha256 = vintage_id, size_bytes = 1,
    publication_date = as.Date(publication_date), publication_date_source = "test",
    first_ingested_at = Sys.time(), ingestion_status = "completed"
  ), append = TRUE)
  observations <- tibble::tibble(
    series_id = series_id,
    period = seq(as.Date("2025-02-01"), by = "month", length.out = length(values)) - 1,
    value = values
  )
  write_sparse_series(con, observations, statement_meta(series_id, source_id), item, as.Date(publication_date))
}

testthat::test_that("a refreshed source still signs like the identical series it duplicates", {
  con <- statement_fixture()
  values <- c(10, 11, 12, 13, 14, 15)
  write_statement(con, "a:series", "a", "a:v1", values, "2025-08-15")
  write_statement(con, "a:series", "a", "a:v2", values, "2025-09-15")
  write_statement(con, "b:series", "b", "b:v1", values, "2025-08-20")
  testthat::expect_equal(DBI::dbGetQuery(con, paste(
    "SELECT count(*) AS n FROM canonical.fact_series_events WHERE series_id = 'a:series'"
  ))$n, 12)

  root <- withr::local_tempdir()
  dir.create(file.path(root, "outputs"))
  candidates <- write_duplicate_series_candidates(con, root)
  testthat::expect_equal(nrow(candidates), 1L)
  testthat::expect_equal(candidates$periods, 6)
  testthat::expect_equal(candidates$series_in_group, 2)
})

testthat::test_that("the latest statement keeps the newest value and the withdrawal of a period", {
  con <- statement_fixture()
  write_statement(con, "a:series", "a", "a:v1", c(1, 2, 3), "2025-05-15")
  write_statement(con, "a:series", "a", "a:v2", c(1, 5), "2025-06-15")
  latest <- DBI::dbGetQuery(con, paste(
    "SELECT period, value, is_deleted, vintage_id FROM (", latest_series_statement_sql(), ")",
    "ORDER BY period"
  ))
  testthat::expect_equal(nrow(latest), 3L)
  testthat::expect_equal(latest$vintage_id, rep("a:v2", 3))
  testthat::expect_equal(latest$value[1:2], c(1, 5))
  testthat::expect_equal(latest$is_deleted, c(FALSE, FALSE, TRUE))
})
