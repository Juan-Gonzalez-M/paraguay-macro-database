# A publisher identity is checked on the candidate's own statement.
#
# validate_published_identities() grouped documented_series_snapshot by period
# across every stored vintage and took the maximum per column, so a total the
# candidate revised down while its components still summed to the old total was
# masked by the superseded vintage's total. All values are synthetic.

identity_fixture <- function(env = parent.frame()) {
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE), envir = env)
  initialize_database(con, project_test_root)
  for (v in list(c("fixture:v0", "release:published"), c("fixture:v1", "release:candidate"))) {
    DBI::dbWriteTable(con, "release_sources", tibble::tibble(
      release_id = v[[2]], source_id = "fixture", vintage_id = v[[1]]
    ), append = TRUE)
  }
  stage_release(con, "release:published", 1L)
  stage_release(con, "release:candidate", 1L)
  con
}

identity_root <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(root, "config"))
  readr::write_csv(tibble::tibble(
    source_id = "fixture", source_sheet = "Hoja", identity_label = "Total = A + B",
    total_column = "3", component_columns = "1|2", tolerance = "0.5", basis = "published_footnote",
    evidence = "Synthetic footnote: Total = A + B.", reviewed_by = "fixture economist",
    reviewed_at = "2026-01-01"
  ), file.path(root, "config", "aggregate_identities.csv"))
  root
}

identity_snapshot <- function(con, vintage_id, total, a, b) {
  DBI::dbWriteTable(con, "documented_series_snapshot", tibble::tibble(
    vintage_id = vintage_id, source_id = "fixture", source_sheet = "Hoja",
    series_id = paste0("fixture:", c("a", "b", "total")), period = as.Date("2026-01-31"),
    source_column = c(1, 2, 3), value = c(a, b, total)
  ), append = TRUE)
}

identity_errors <- function(con, release_id) DBI::dbGetQuery(con, paste0(
  "SELECT check_name FROM audit.quality_flags WHERE severity = 'error' AND release_id = ",
  sql_string(release_id)
))$check_name

testthat::test_that("a total the candidate breaks is not masked by the superseded vintage", {
  con <- identity_fixture()
  identity_snapshot(con, "fixture:v0", total = 100, a = 60, b = 40)
  identity_snapshot(con, "fixture:v1", total = 90, a = 60, b = 40)
  validate_published_identities(con, "release:candidate", identity_root())
  testthat::expect_true("published_identity_broken" %in% identity_errors(con, "release:candidate"))
})

testthat::test_that("a superseded vintage's breach is not charged to the candidate", {
  con <- identity_fixture()
  identity_snapshot(con, "fixture:v0", total = 90, a = 60, b = 40)
  identity_snapshot(con, "fixture:v1", total = 100, a = 60, b = 40)
  validate_published_identities(con, "release:candidate", identity_root())
  testthat::expect_false("published_identity_broken" %in% identity_errors(con, "release:candidate"))
})
