cda_workbook <- function() {
  skip_without_input("Curva_CDA.xlsx")
  input_current_path("Curva_CDA.xlsx")
}

# The published number at an Excel coordinate, read independently of the parser,
# so the assertions hold for whichever vintage of the workbook is present.
cda_raw_number <- function(raw, row, column) documented_number_matrix(raw)[row, column]

read_cda_sheet <- function(sheet) {
  path <- cda_workbook()
  dimensions <- xlsx_sheet_dimensions(path) %>% dplyr::filter(.data$sheet_name == .env$sheet)
  testthat::expect_equal(nrow(dimensions), 1L)
  read_dimensioned_sheet(path, dimensions)
}

testthat::test_that("CDA rate curves retain published period coordinates and maturity lanes", {
  raw <- read_cda_sheet("CDA_ME_072026")
  result <- documented_parse_cda_curve_sheet(raw, "CDA_ME_072026")
  observations <- result$observations

  testthat::expect_identical(result$mode, "cda_monthly_curve")
  testthat::expect_true(all(observations$period == as.Date("2026-07-31")))
  testthat::expect_true(all(observations$source_period_label == "Datos al 31/07/2026"))
  h10 <- observations %>% dplyr::filter(.data$source_row == 10L, .data$source_column == 8L)
  testthat::expect_equal(nrow(h10), 1L)
  testthat::expect_identical(h10$value, cda_raw_number(raw, 10L, 8L))
  testthat::expect_match(h10$series_label, "30 DÍAS", fixed = TRUE)
  testthat::expect_identical(h10$unit, "percent_per_annum")
  testthat::expect_identical(h10$currency, "USD")

  long_nodes <- observations %>%
    dplyr::filter(.data$source_row %in% c(36L, 37L), .data$source_column == 8L)
  testthat::expect_setequal(
    stringr::str_extract(long_nodes$series_label, "3600 DÍAS[+]?") ,
    c("3600 DÍAS", "3600 DÍAS+")
  )
})

testthat::test_that("CDA curve families survive worksheet lineage without becoming sheet identities", {
  item <- tibble::tibble(
    source_id = "cda_curve", vintage_id = "cda_curve:test",
    source_file = "Curva_CDA.xlsx"
  )
  first <- documented_parse_cda_curve_sheet(
    read_cda_sheet("CDA_ME_062026"), "CDA_ME_062026"
  )$observations
  second <- documented_parse_cda_curve_sheet(
    read_cda_sheet("CDA_ME_072026"), "CDA_ME_072026"
  )$observations
  observations <- dplyr::bind_rows(first, second) %>%
    dplyr::mutate(hierarchy_status = "unresolved")
  finalized <- documented_finalize_observations(
    observations, item, "release:test", as.Date("2026-07-31")
  )
  node <- finalized %>%
    dplyr::filter(.data$series_label == "MONEDA EXTRANJERA — TASA PONDERADA — BANCOS — 30 DÍAS — 1 MES")
  testthat::expect_equal(nrow(node), 2L)
  testthat::expect_equal(dplyr::n_distinct(node$series_id), 1L)
  testthat::expect_true(all(startsWith(node$identity_basis, "CDA_RATE_CURVE|")))
  testthat::expect_false(any(grepl("CDA_ME_0[67]2026", node$identity_basis)))
})

testthat::test_that("CDA activity curves preserve counts volumes and currency-origin wording", {
  raw <- read_cda_sheet("OPERACIONES_VOLUMEN_ME_072026")
  result <- documented_parse_cda_curve_sheet(raw, "OPERACIONES_VOLUMEN_ME_072026")
  observations <- result$observations
  count <- observations %>% dplyr::filter(.data$source_row == 12L, .data$source_column == 5L)
  volume <- observations %>% dplyr::filter(.data$source_row == 12L, .data$source_column == 7L)

  testthat::expect_equal(nrow(count), 1L)
  testthat::expect_identical(count$value, cda_raw_number(raw, 12L, 5L))
  # A count is a whole number, whatever the vintage.
  testthat::expect_equal(count$value, round(count$value))
  testthat::expect_identical(count$unit, "count")
  testthat::expect_equal(nrow(volume), 1L)
  testthat::expect_identical(volume$value, cda_raw_number(raw, 12L, 7L))
  testthat::expect_identical(volume$unit, "USD")
  testthat::expect_identical(volume$scale, "units")
  testthat::expect_identical(volume$currency, "USD")
  testthat::expect_match(volume$series_path, "MONEDA EXTRANJERA", fixed = TRUE)
  testthat::expect_equal(
    nrow(observations),
    nrow(dplyr::distinct(observations, .data$source_row, .data$source_column))
  )
})

testthat::test_that("CDA parsing uses cell evidence rather than historical sheet suffixes", {
  cases <- c(
    "CDA_ML_0621" = "2021-06-30",
    "OPERACIONES_VOLUMEN_ME_0622" = "2022-06-30",
    "OPERACIONES_VOLUMEN_ML_1220201" = "2021-12-31"
  )
  for (sheet in names(cases)) {
    result <- documented_parse_cda_curve_sheet(read_cda_sheet(sheet), sheet)
    testthat::expect_true(all(result$observations$period == as.Date(cases[[sheet]])), info = sheet)
  }
})

testthat::test_that("CDA missing institution headers use the reviewed stable layout", {
  result <- documented_parse_cda_curve_sheet(read_cda_sheet("CDA_ML_102021"), "CDA_ML_102021")
  testthat::expect_setequal(unique(result$observations$measure), "TASA PONDERADA")
  testthat::expect_true(any(stringr::str_detect(result$observations$series_label, "BANCOS")))
  testthat::expect_true(any(stringr::str_detect(result$observations$series_label, "FINANCIERAS")))
  testthat::expect_false(any(stringr::str_detect(result$observations$series_label, "UNLABELED")))
  testthat::expect_true(all(
    result$observations$parser_mode == "cda_monthly_curve_reviewed_header_mapping"
  ))
  testthat::expect_identical(result$hierarchy_status, "unresolved")
})

testthat::test_that("CDA publisher-error cells remain raw evidence but emit no observations", {
  extra <- documented_parse_cda_curve_sheet(
    read_cda_sheet("OPERACIONES_VOLUMEN_ML_072025"), "OPERACIONES_VOLUMEN_ML_072025"
  )$observations
  testthat::expect_false(any(extra$source_column == 15L))

  unlabeled <- documented_parse_cda_curve_sheet(
    read_cda_sheet("OPERACIONES_VOLUMEN_ML_062025"), "OPERACIONES_VOLUMEN_ML_062025"
  )$observations
  testthat::expect_false(any(unlabeled$source_row == 40L & unlabeled$source_column == 7L))
  testthat::expect_true(all(unlabeled$currency == "PYG"))
})
