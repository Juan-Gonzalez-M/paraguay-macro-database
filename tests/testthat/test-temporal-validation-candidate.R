# The temporal gate must judge the release being built, not the one published.
#
# Validation runs inside the candidate before the pointer moves, so a check that
# reads main.v_series_observations reads the previously accepted product: a
# defect introduced by the candidate passed, and a first build -- no pointer at
# all -- checked nothing. All series and values are synthetic.

candidate_fixture <- function(env = parent.frame()) {
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE), envir = env)
  initialize_database(con)
  con
}

candidate_meta <- tibble::tibble(
  series_id = "test:series", source_id = "test", label = "Test", unit = "index", scale = "units",
  frequency = "monthly", currency = NA_character_, index_base = NA_character_,
  hierarchy_level = "indicator", parent_series_id = NA_character_, is_total = FALSE,
  semantic_status = "curated", first_vintage_id = "test:v1"
)

stage_candidate_vintage <- function(con, vintage_id, release_id, observations, publication_date) {
  item <- tibble::tibble(vintage_id = vintage_id, source_id = "test", source_file = paste0(vintage_id, ".xlsx"))
  DBI::dbWriteTable(con, "source_files", tibble::tibble(
    vintage_id = vintage_id, first_ingested_release_id = release_id, source_id = "test",
    source_label = "test", publisher = "test", source_format = "xlsx",
    source_file = item$source_file, source_path = item$source_file,
    archive_path = NA_character_, sha256 = vintage_id, size_bytes = 1,
    publication_date = as.Date(publication_date), publication_date_source = "test",
    first_ingested_at = Sys.time(), ingestion_status = "completed"
  ), append = TRUE)
  DBI::dbWriteTable(con, "release_sources", tibble::tibble(
    release_id = release_id, source_id = "test", vintage_id = vintage_id
  ), append = TRUE)
  stage_release(con, release_id, 1L)
  write_sparse_series(con, observations, candidate_meta, item, as.Date(publication_date))
}

# Month-start and month-end dates of one month normalise to the same canonical
# period, which is the duplicated-key defect the gate exists to block.
colliding_month <- tibble::tibble(
  series_id = "test:series", period = as.Date(c("2026-01-01", "2026-01-31")), value = c(1, 2)
)

temporal_flags <- function(con, release_id) DBI::dbGetQuery(con, paste0(
  "SELECT check_name FROM ", project_qualified_name("quality_flags"),
  " WHERE release_id = ", sql_string(release_id), " AND severity = 'error'",
  " AND check_name LIKE 'temporal_%'"
))$check_name

testthat::test_that("a defect introduced by the candidate is caught while another release is published", {
  con <- candidate_fixture()
  stage_candidate_vintage(con, "test:v1", "release:one", tibble::tibble(
    series_id = "test:series", period = as.Date("2025-12-31"), value = 1
  ), "2026-01-15")
  publish_test_release(con, "release:one", "accepted")
  stage_candidate_vintage(con, "test:v2", "release:two", colliding_month, "2026-02-15")
  create_semantic_views(con)

  validate_temporal_contract(con, "release:two")
  testthat::expect_true("temporal_canonical_key_duplicated" %in% temporal_flags(con, "release:two"))
})

testthat::test_that("a first build is checked although nothing is published yet", {
  con <- candidate_fixture()
  stage_candidate_vintage(con, "test:v1", "release:one", colliding_month, "2026-02-15")
  create_semantic_views(con)

  validate_temporal_contract(con, "release:one")
  testthat::expect_true("temporal_canonical_key_duplicated" %in% temporal_flags(con, "release:one"))
})

testthat::test_that("a clean candidate is not blamed for the published release", {
  con <- candidate_fixture()
  stage_candidate_vintage(con, "test:v1", "release:one", colliding_month, "2026-01-15")
  publish_test_release(con, "release:one", "accepted")
  stage_candidate_vintage(con, "test:v2", "release:two", tibble::tibble(
    series_id = "test:series", period = as.Date(c("2026-01-31", "2026-02-28")), value = c(2, 3)
  ), "2026-03-15")
  create_semantic_views(con)

  validate_temporal_contract(con, "release:two")
  testthat::expect_length(temporal_flags(con, "release:two"), 0)
})
