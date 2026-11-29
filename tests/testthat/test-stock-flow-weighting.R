# An interest rate weighted by balances is not a balance.
#
# The financial-indicator rate tables end their title with "Ponderación sobre
# saldos". The stock/flow rule read `saldo` and called 102 rate series stock.
# The balance tables (Cuadros 4 and 7, "Saldos desglosados por plazo y cartera")
# publish balances and must stay stock. Titles are the published wording; series
# and values are synthetic.

weighting_fixture <- function(env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".duckdb", .local_envir = env)
  con <- DBI::dbConnect(duckdb::duckdb(), path)
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE), envir = env)
  initialize_database(con, project_test_root)
  ids <- c("fi:rate_nominal", "fi:rate_dash", "fi:balance")
  DBI::dbWriteTable(con, "dim_series", tibble::tibble(
    series_id = ids, source_id = "financial_indicators",
    label = c("MN — Tasa Activa — Total", "ME — Tasa Pasiva — Total", "MN — Tasa Activa — Total"),
    unit = c("percent", "percent", "PYG"), scale = "units", frequency = "monthly",
    first_vintage_id = "fi:v1", series_grain = "scalar_series", unit_code = NA_character_,
    scale_multiplier = 1, stock_flow = "not_reviewed", nominal_real = "not_reviewed",
    seasonal_adjustment = "not_reviewed", transformation = "not_reviewed",
    valuation = "not_reviewed", series_sk = 1:3
  ), append = TRUE)
  DBI::dbWriteTable(con, "documented_series_snapshot", tibble::tibble(
    vintage_id = "fi:v1", series_id = ids, period = as.Date("2024-01-31"),
    source_id = "financial_indicators", source_sheet = c("1.1", "5", "4"), value = 1,
    series_label = c("MN — Tasa Activa — Total", "ME — Tasa Pasiva — Total", "MN — Tasa Activa — Total"),
    table_title = c(
      "Cuadro Nº 1.1 — Tasas de interés nominales - Bancos — Promedio mensuales en porcentajes anuales Ponderación sobre saldos",
      "Cuadro Nº 5 — Tasas de interés efectivas - Financieras — Promedio mensuales en porcentajes anuales - Ponderación sobre saldos",
      "Cuadro Nº 4 — Saldos desglosados por plazo y cartera - Bancos"
    )
  ), append = TRUE)
  con
}

stock_flow_of <- function(con) {
  DBI::dbGetQuery(con, paste(
    "SELECT series_id, stock_flow FROM canonical.dim_series ORDER BY series_id"
  ))
}

testthat::test_that("rates weighted by balances are not classified as stocks", {
  con <- weighting_fixture()
  derive_series_semantics_from_text(con)
  result <- stock_flow_of(con)
  testthat::expect_equal(
    result$stock_flow[result$series_id %in% c("fi:rate_nominal", "fi:rate_dash")],
    c("not_reviewed", "not_reviewed")
  )
  testthat::expect_equal(result$stock_flow[result$series_id == "fi:balance"], "stock")
  evidence <- DBI::dbGetQuery(con, paste(
    "SELECT series_id FROM canonical.series_semantic_evidence WHERE field = 'stock_flow'"
  ))
  testthat::expect_equal(evidence$series_id, "fi:balance")
})

testthat::test_that("a stock value an earlier derivation wrote is withdrawn on rebuild", {
  # dim_series persists between builds. The rate series below carry what the old
  # rule wrote -- stock, with its derived evidence row -- and the rebuild has to
  # take it back rather than leave it because the column is no longer
  # not_reviewed.
  con <- weighting_fixture()
  DBI::dbExecute(con, "UPDATE canonical.dim_series SET stock_flow = 'stock'")
  DBI::dbWriteTable(con, "series_semantic_evidence", tibble::tibble(
    series_id = c("fi:rate_nominal", "fi:rate_dash", "fi:balance"), field = "stock_flow",
    value = "stock", basis = "published_label", evidence = "... ponderacion sobre saldos ...",
    derived_at = Sys.time()
  ), append = TRUE)
  derive_series_semantics_from_text(con)
  result <- stock_flow_of(con)
  testthat::expect_equal(
    result$stock_flow,
    c("stock", "not_reviewed", "not_reviewed")  # fi:balance, fi:rate_dash, fi:rate_nominal
  )
})

testthat::test_that("a value set outside the derivation is not withdrawn", {
  # Only values that match a derived evidence row are taken back; a column that
  # disagrees with its derived row was written by something else.
  con <- weighting_fixture()
  DBI::dbExecute(con, "UPDATE canonical.dim_series SET stock_flow = 'flow' WHERE series_id = 'fi:rate_nominal'")
  DBI::dbWriteTable(con, "series_semantic_evidence", tibble::tibble(
    series_id = "fi:rate_nominal", field = "stock_flow", value = "stock",
    basis = "published_label", evidence = "...", derived_at = Sys.time()
  ), append = TRUE)
  derive_series_semantics_from_text(con)
  result <- stock_flow_of(con)
  testthat::expect_equal(result$stock_flow[result$series_id == "fi:rate_nominal"], "flow")
})

testthat::test_that("spellings of the weighting phrase are excluded and genuine balances are not", {
  strip <- function(text) stringr::str_replace_all(
    normalize_semantic_label(text), SERIES_SEMANTIC_EXCLUSIONS$stock_flow, " "
  )
  weighting <- c(
    "Ponderación sobre saldos", "Ponderación sobre el saldo", "Ponderación de saldos",
    "ponderada por el saldo", "Tasas ponderadas por saldos", "Ponderaciones según saldos"
  )
  for (text in weighting) testthat::expect_false(
    stringr::str_detect(strip(text), "saldo"), info = text
  )
  balances <- c(
    "Saldos desglosados por plazo y cartera", "Saldo a fin de periodo",
    "Saldos de depósitos por moneda"
  )
  for (text in balances) testthat::expect_true(
    stringr::str_detect(strip(text), "saldo"), info = text
  )
})
