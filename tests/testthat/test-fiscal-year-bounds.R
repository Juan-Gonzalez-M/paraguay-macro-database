# The insurance annex publishes fiscal years, not calendar years.
#
# Each row is headed "Ejercicio 2023-2024" and the parser dates it to the close of
# that exercise, 30 June 2024, with frequency `annual`. The frequency rule alone
# then reads the observation as 1 January to 31 December 2024: an interval that
# shares only half a year with the exercise it describes, and one that a join on
# period_start or period_end lines up with the wrong calendar year. The published
# label names both years, so the opening date is stored beside the observation
# exactly as the irregular intervals of CUADRO 11 are, and the closing date
# follows from it. All rows below are synthetic.

fiscal_fixture_database <- function(labels, periods, env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".duckdb", .local_envir = env)
  con <- DBI::dbConnect(duckdb::duckdb(), path)
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE), envir = env)
  initialize_database(con, project_test_root)
  n <- length(labels)
  DBI::dbWriteTable(con, "documented_series_snapshot", tibble::tibble(
    vintage_id = "ins:v1", release_id = "ins:r1", publication_date = as.Date("2026-01-31"),
    source_id = "insurance_annex", source_file = "ins.xlsx", source_sheet = "Cuadro 1",
    table_title = "Synthetic insurance table", parser_mode = "insurance_fiscal_year",
    series_id = "insurance_annex:cuadro_1:synthetic", identity_basis = "semantic",
    identity_stability = "semantic", hierarchy_status = "unresolved",
    period = as.Date(periods), source_period_label = labels, frequency = "annual",
    series_label = "Primas", series_path = "Primas", unit = "PYG", scale = "units",
    currency = "PYG", value = seq_len(n) * 10, is_total = FALSE,
    source_row = seq_len(n), source_column = 2L
  ), append = TRUE)
  con
}

testthat::test_that("a fiscal-year observation is bounded by its exercise, not by the calendar year", {
  con <- fiscal_fixture_database(c("2022-2023", "2023-2024"), c("2023-06-30", "2024-06-30"))
  testthat::expect_equal(apply_series_period_bounds(con), 2L)
  stored <- DBI::dbGetQuery(con, paste(
    "SELECT period, period_start FROM canonical.series_period_bounds ORDER BY period"
  ))
  testthat::expect_equal(as.Date(stored$period_start), as.Date(c("2022-07-01", "2023-07-01")))

  # The bounds every published carrier computes, through the one shared rule.
  bounds <- DBI::dbGetQuery(con, paste(
    "SELECT f.period,", series_period_bounds_sql(),
    "FROM (SELECT series_id, period FROM", project_qualified_name("documented_series_snapshot"), ") f",
    "JOIN (SELECT 'insurance_annex:cuadro_1:synthetic' AS series_id, 'annual' AS frequency) d",
    "  USING (series_id)",
    "LEFT JOIN canonical.series_period_bounds b ON b.series_id = f.series_id AND b.period = f.period",
    "ORDER BY f.period"
  ))
  testthat::expect_equal(as.Date(bounds$period_start), as.Date(c("2022-07-01", "2023-07-01")))
  testthat::expect_equal(as.Date(bounds$period_end), as.Date(c("2023-06-30", "2024-06-30")))
  # The interval contains the date the publisher's exercise closes on.
  testthat::expect_true(all(bounds$period >= bounds$period_start & bounds$period <= bounds$period_end))
})

testthat::test_that("a calendar-year series without a stored bound keeps 1 January to 31 December", {
  con <- DBI::dbConnect(duckdb::duckdb())
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE))
  bounds <- DBI::dbGetQuery(con, paste(
    "SELECT", series_period_bounds_sql(),
    "FROM (SELECT DATE '2024-12-31' AS period) f,",
    "(SELECT 'annual' AS frequency) d,",
    "(SELECT CAST(NULL AS DATE) AS period_start) b"
  ))
  testthat::expect_equal(as.Date(bounds$period_start), as.Date("2024-01-01"))
  testthat::expect_equal(as.Date(bounds$period_end), as.Date("2024-12-31"))
})

testthat::test_that("a fiscal-year label that disagrees with the period axis stops the release", {
  # "2022-2024" is not one exercise, and "2023-2024" dated 30 June 2025 puts the
  # label and the axis a year apart. Either is a parse the bounds must not paper over.
  con <- fiscal_fixture_database("2022-2024", "2024-06-30")
  testthat::expect_error(apply_series_period_bounds(con), "fiscal-year")
  con <- fiscal_fixture_database("2023-2024", "2025-06-30")
  testthat::expect_error(apply_series_period_bounds(con), "fiscal-year")
})
