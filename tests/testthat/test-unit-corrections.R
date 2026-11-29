# Exchange-rate units and currency semantics.
#
# Two defects, both caused by the same mechanism -- a worksheet's unit is
# inherited by every column on it, so one heterogeneous table mislabels all of
# it: index numbers on a worksheet titled with an index base tagged as a price
# of US dollars, and a euro column declaring a dollar denominator. The fixtures
# below are synthetic; the shipped config/unit_overrides.csv is a template.
#
# The tests that matter here are the ones that fail if the correction is
# reverted AND the ones that fail if the check that found it stops working. A
# validation rule that cannot be shown to fire is not evidence of anything.

# A synthetic catalogue reproducing both defects: a worksheet titled as an index
# whose columns inherited a dollar unit, and a euro column on a quotation sheet
# that inherited the same dollar denominator. Shared by the tests below.
unit_fixture_database <- function(env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".duckdb", .local_envir = env)
  con <- DBI::dbConnect(duckdb::duckdb(), path)
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE), envir = env)
  initialize_database(con, project_test_root)
  DBI::dbWriteTable(con, "dim_series", tibble::tibble(
    series_id = c("fx:euro", "fx:usd", "fx:index"),
    source_id = "fx", label = c("Euro", "USD 1/", "TCR USA"),
    unit = "PYG_per_USD", scale = "units", frequency = "monthly",
    currency = "PYG/USD", first_vintage_id = "fx:v1", series_grain = "scalar_series",
    unit_code = "PYG_PER_USD", scale_multiplier = 1, series_sk = 1:3
  ), append = TRUE)
  DBI::dbWriteTable(con, "documented_series_snapshot", tibble::tibble(
    vintage_id = "fx:v1", release_id = "fx:r1", publication_date = as.Date("2026-01-31"),
    source_id = "fx", source_file = "fx.xlsx",
    # The quotation sheet and the index sheet, titled as the publisher titles them.
    source_sheet = c("CUADRO 60a", "CUADRO 60a", "CUADRO 60c"),
    table_title = c(
      "Cuadro N\u00ba 60a \u2014 Tipo de cambio nominal del guaran\u00ed",
      "Cuadro N\u00ba 60a \u2014 Tipo de cambio nominal del guaran\u00ed",
      "Cuadro N\u00ba 60c \u2014 Tipo de cambio real bilateral \u2014 (enero 1995 = 100)"
    ),
    parser_mode = "documented",
    series_id = c("fx:euro", "fx:usd", "fx:index"),
    identity_basis = "semantic", identity_stability = "semantic",
    hierarchy_status = "unresolved", period = as.Date("2026-01-31"),
    source_period_label = "ene-26", frequency = "monthly",
    series_label = c("Euro", "USD 1/", "TCR USA"),
    series_path = c("Euro", "USD 1/", "TCR USA"),
    unit = "PYG_per_USD", scale = "units", currency = "PYG/USD",
    value = c(8000, 7000, 120), is_total = FALSE, source_row = 1:3, source_column = 2L
  ), append = TRUE)
  con
}

# A synthetic register correcting both defects in the fixture above. The shipped
# config/unit_overrides.csv is a template; these rows are test data only.
synthetic_unit_register <- function() {
  tibble::tibble(
    series_id = c("fx:index", "fx:euro"), source_id = "fx",
    source_sheet = c("CUADRO 60c", "CUADRO 60a"),
    unit = c("index", "PYG_per_EUR"), unit_code = c("INDEX", "PYG_PER_EUR"),
    scale = "units", currency = c(NA, "PYG/EUR"), index_base = c("enero 1995 = 100", NA),
    evidence = "Synthetic test fixture.", reviewed_by = "maintainer", reviewed_at = "2026-01-01"
  )[UNIT_OVERRIDE_COLUMNS]
}

synthetic_unit_root <- function(register, env = parent.frame()) {
  root <- withr::local_tempdir("unit_overrides_", .local_envir = env)
  dir.create(file.path(root, "config"))
  readr::write_csv(register, file.path(root, "config", "unit_overrides.csv"), na = "")
  root
}

testthat::test_that("a reviewed unit override turns an inherited price into an index with its base", {
  con <- unit_fixture_database()
  root <- synthetic_unit_root(synthetic_unit_register())
  testthat::expect_equal(apply_unit_overrides(con, root), 2L)
  apply_series_semantics(con)
  rows <- DBI::dbGetQuery(con, paste(
    "SELECT series_id, unit_code, currency, index_base FROM canonical.dim_series ORDER BY series_id"
  ))
  index <- rows[rows$series_id == "fx:index", ]
  testthat::expect_equal(index$unit_code, "INDEX")
  # An index has a base, not a denominator. Both halves are asserted, because
  # clearing the currency without recording the base would replace a wrong
  # answer with a missing one.
  testthat::expect_true(is.na(index$currency))
  testthat::expect_match(index$index_base, "1995")
  euro <- rows[rows$series_id == "fx:euro", ]
  testthat::expect_equal(euro$unit_code, "PYG_PER_EUR")
  testthat::expect_equal(euro$currency, "PYG/EUR")
  # The column that was right is left alone.
  usd <- rows[rows$series_id == "fx:usd", ]
  testthat::expect_equal(usd$unit_code, "PYG_PER_USD")
  testthat::expect_equal(usd$currency, "PYG/USD")
  # Filtering by the dollar unit now returns only quotations of the dollar.
  testthat::expect_setequal(rows$series_id[rows$unit_code == "PYG_PER_USD"], "fx:usd")
})

testthat::test_that("a register with a problem in it applies nothing", {
  con <- unit_fixture_database()
  register <- synthetic_unit_register()
  register$series_id[[2]] <- "fx:no-such-series"
  root <- synthetic_unit_root(register)
  testthat::expect_equal(apply_unit_overrides(con, root), 0L)
  rows <- DBI::dbGetQuery(con, "SELECT unit FROM canonical.dim_series")
  testthat::expect_true(all(rows$unit == "PYG_per_USD"))
})

testthat::test_that("the unit-family check fires on the defect it was written for", {
  # A validation rule that has only ever been run against corrected data has not
  # been shown to work. This reconstructs both defects in a fixture and asserts
  # the check reports them, then corrects them and asserts it goes quiet.
  # Two worksheets, because the two defects live on two worksheets and the
  # index-wording rule reads the *table title*, which is a property of the sheet.
  con <- unit_fixture_database()

  DBI::dbExecute(con, "DELETE FROM audit.quality_flags")
  validate_unit_family_plausibility(con, "fixture")
  flags <- DBI::dbGetQuery(con, paste(
    "SELECT check_name, severity, detail FROM audit.quality_flags WHERE release_id = 'fixture'"
  ))
  # The euro column names a currency its declared denominator is not...
  testthat::expect_true("unit_currency_contradicts_label" %in% flags$check_name)
  testthat::expect_match(
    flags$detail[flags$check_name == "unit_currency_contradicts_label"], "EUR"
  )
  # ...and the whole worksheet is titled as an index while declaring a price.
  testthat::expect_true("unit_family_contradicts_index_wording" %in% flags$check_name)
  # Warnings, not errors: this reads free text, and a check that reads prose and
  # stops the release is a check somebody deletes. The gate that fails closed is
  # research eligibility, not this.
  testthat::expect_true(all(flags$severity == "warning"))

  # `USD 1/` is correct and must not be reported. A check that flags everything
  # is as useless as one that flags nothing.
  testthat::expect_false(any(grepl("USD 1/", flags$detail, fixed = TRUE)))

  # Corrected, the check goes quiet.
  DBI::dbExecute(con, paste(
    "UPDATE canonical.dim_series SET unit = 'PYG_per_EUR', unit_code = 'PYG_PER_EUR',",
    "currency = 'PYG/EUR' WHERE series_id = 'fx:euro'"
  ))
  DBI::dbExecute(con, paste(
    "UPDATE canonical.dim_series SET unit = 'index', unit_code = 'INDEX', currency = NULL",
    "WHERE series_id = 'fx:index'"
  ))
  DBI::dbExecute(con, "DELETE FROM audit.quality_flags")
  validate_unit_family_plausibility(con, "fixture")
  testthat::expect_equal(DBI::dbGetQuery(con, paste(
    "SELECT count(*) AS n FROM audit.quality_flags WHERE release_id = 'fixture'"
  ))$n[[1]], 0L)
})

testthat::test_that("a unit override that would apply to nothing blocks instead of doing nothing", {
  con <- unit_fixture_database()
  register <- synthetic_unit_register()
  placement <- unit_override_series_placement(con)
  testthat::expect_equal(nrow(unit_override_problems(register, placement)), 0L)

  # A correction aimed at a series that does not exist is not inert. Identity is
  # positional on many worksheets, so a rebuild can move it, and the reviewer
  # would go on believing the defect was fixed.
  moved <- register
  moved$series_id[[1]] <- "fx:no-such-series"
  problems <- unit_override_problems(moved, placement)
  testthat::expect_gt(nrow(problems), 0L)
  testthat::expect_match(paste(problems$problem, collapse = " "), "silently apply to nothing")

  # And unit_code that is not the normalisation of unit would leave the two
  # disagreeing after the build recomputes one from the other.
  inconsistent <- register
  inconsistent$unit_code[[1]] <- "SOMETHING_ELSE"
  testthat::expect_match(
    paste(unit_override_problems(inconsistent, placement)$problem, collapse = " "),
    "not the normalisation"
  )
})

testthat::test_that("the shipped unit override register is well formed", {
  register <- read_unit_override_register(project_test_root)
  testthat::expect_identical(names(register), UNIT_OVERRIDE_COLUMNS)
  # Without a catalogue only the register's own consistency can be checked.
  testthat::expect_equal(nrow(unit_override_problems(register)), 0L)
})

testthat::test_that("the shipped register carries the reviewed CUADRO 60a and 60c corrections", {
  # Without them a build from the published economic annex tags the five
  # real-exchange-rate indices of CUADRO 60c, and the euro, Argentine-peso and
  # Brazilian-real columns of CUADRO 60a, as prices of US dollars.
  register <- read_unit_override_register(project_test_root)
  index <- register[register$source_sheet == "CUADRO 60c", ]
  testthat::expect_equal(nrow(index), 5L)
  testthat::expect_true(all(index$source_id == "economic_annex"))
  testthat::expect_true(all(index$unit_code == "INDEX" & is.na(index$currency)))
  testthat::expect_true(all(index$index_base == "enero 1995 = 100"))
  quotes <- register[register$source_sheet == "CUADRO 60a", ]
  testthat::expect_setequal(quotes$unit_code, c("PYG_PER_EUR", "PYG_PER_ARS", "PYG_PER_BRL"))
  testthat::expect_setequal(quotes$currency, c("PYG/EUR", "PYG/ARS", "PYG/BRL"))
  testthat::expect_true(all(grepl("^economic_annex:cuadro_60[ac]:[0-9a-f]{24}$", register$series_id)))
  # No synthetic placeholder survives in the operative register.
  testthat::expect_false(any(grepl("SYNTHETIC|example", c(register$evidence, register$source_id))))
})

testthat::test_that("a correction for a source the build did not load does not block it", {
  # A build of the reproducible subset (IMF, INE, MEF) loads documented series,
  # but not the economic annex. The CUADRO 60 corrections then have nothing to
  # apply to and nothing to miss; blocking the release over them would make that
  # build impossible. A correction for a source that *is* loaded and whose
  # series is absent still blocks -- that is the identity-movement guard.
  register <- read_unit_override_register(project_test_root)
  other_source <- tibble::tibble(
    series_id = "ine_ephc:cuadro_1:synthetic", source_id = "ine_ephc", source_sheet = "Cuadro 1"
  )
  testthat::expect_equal(nrow(unit_override_problems(register, other_source)), 0L)
  annex_moved <- tibble::tibble(
    series_id = "economic_annex:cuadro_60c:moved", source_id = "economic_annex",
    source_sheet = "CUADRO 60c"
  )
  problems <- unit_override_problems(register, annex_moved)
  testthat::expect_equal(nrow(problems), nrow(register))
  testthat::expect_match(paste(problems$problem, collapse = " "), "silently apply to nothing")
})

testthat::test_that("filtering by PYG_PER_USD returns only quotations of the dollar", {
  # The acceptance criterion for the correction, stated as the query a
  # researcher would actually run against a built catalogue: no real-exchange-
  # rate index may enter this result. Skips where no database is present.
  path <- skip_without_production_database()
  con <- connect_project_database(path, read_only = TRUE)
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE))
  offenders <- DBI::dbGetQuery(con, paste(
    "SELECT d.series_id, d.label, t.table_title",
    "FROM canonical.dim_series d",
    "LEFT JOIN canonical.series_titles t USING (series_id)",
    "WHERE d.unit_code = 'PYG_PER_USD'",
    "  AND lower(coalesce(t.table_title, '')) LIKE '%tipo de cambio real%'"
  ))
  testthat::expect_equal(nrow(offenders), 0L)
  # And every series still carrying the unit is denominated in dollars.
  remaining <- DBI::dbGetQuery(con, paste(
    "SELECT series_id, label, currency FROM canonical.dim_series WHERE unit_code = 'PYG_PER_USD'"
  ))
  testthat::expect_gt(nrow(remaining), 0L)
  testthat::expect_true(all(remaining$currency %in% "PYG/USD"))
})
