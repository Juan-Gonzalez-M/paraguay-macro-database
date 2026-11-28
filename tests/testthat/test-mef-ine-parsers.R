testthat::test_that("MEF central-government parser preserves monthly flows and excludes formulas", {
  skip_without_input("*MEFP*.xlsx")
  path <- Sys.glob(input_current_path("*MEFP*.xlsx"))
  testthat::expect_length(path, 1L)
  dimensions <- xlsx_sheet_dimensions(path)
  result <- documented_parse_mef_central_government(
    read_dimensioned_sheet(path, dimensions[1, ]), "Serie"
  )
  formulas <- xlsx_formula_cell_coordinates(dimensions)
  formula_key <- paste(formulas$row_id, formulas$column_id, sep = ":")
  observations <- result$observations[
    !paste(result$observations$source_row, result$observations$source_column, sep = ":") %in% formula_key,
  ]
  testthat::expect_equal(nrow(observations), 23108L)
  testthat::expect_equal(min(observations$period), as.Date("2003-01-01"))
  testthat::expect_equal(max(observations$period), as.Date("2026-08-01"))
  testthat::expect_setequal(unique(observations$unit), "PYG")
  testthat::expect_setequal(unique(observations$scale), "billions")
  testthat::expect_false(any(paste(observations$source_row, observations$source_column, sep = ":") %in% formula_key))
  testthat::expect_true(any(observations$source_row == 11L & observations$source_column == 3L))
})

testthat::test_that("INE EPHC parser retains calendar quarters and all non-formula values", {
  path <- skip_without_input("Anexo_EPHC_2017-2026.xlsx")
  dimensions <- xlsx_sheet_dimensions(path)
  formulas <- xlsx_formula_cell_coordinates(dimensions)
  collected <- list()
  for (i in seq_len(nrow(dimensions))) {
    sheet <- dimensions$sheet_name[[i]]
    result <- documented_parse_ine_ephc_sheet(read_dimensioned_sheet(path, dimensions[i, ]), sheet)
    observations <- result$observations
    sheet_formulas <- formulas[formulas$sheet_name == sheet, , drop = FALSE]
    if (nrow(observations) && nrow(sheet_formulas)) {
      observations <- observations[
        !paste(observations$source_row, observations$source_column, sep = ":") %in%
          paste(sheet_formulas$row_id, sheet_formulas$column_id, sep = ":"),
      ]
    }
    collected[[sheet]] <- observations
  }
  observations <- dplyr::bind_rows(collected)
  testthat::expect_equal(nrow(observations), 27017L)
  testthat::expect_equal(min(observations$period), as.Date("2017-01-01"))
  testthat::expect_equal(max(observations$period), as.Date("2026-04-01"))
  testthat::expect_true(all(format(observations$period, "%m-%d") %in% c("01-01", "04-01", "07-01", "10-01")))
  testthat::expect_equal(nrow(collected$Hoja2), 0L)
  testthat::expect_false(any(
    paste(observations$source_sheet, observations$source_row, observations$source_column, sep = ":") %in%
      paste(formulas$sheet_name, formulas$row_id, formulas$column_id, sep = ":")
  ))
  testthat::expect_true(any(observations$source_sheet == "Tasas" & observations$source_row == 6L & observations$source_column == 3L))
})

testthat::test_that("INE EPHC quarter headers accept both ordinal signs and never inherit a quarter", {
  header <- function(quarters) {
    x <- matrix(NA_character_, nrow = 6, ncol = max(8L, 2L + length(quarters)))
    x[4, 3] <- "Año 2017"; x[4, 7] <- "Año 2018"
    x[5, seq_along(quarters) + 2L] <- quarters
    x
  }
  layout <- documented_ephc_layout(header(c(
    "1er Trimestre3/", "2º Trimestre3/", "3er Trimestre 3/", "4º Trimestre 3/",
    "1er Trimestre", "2° Trimestre3/(Preliminar)"
  )))
  testthat::expect_equal(unname(layout$quarters[layout$columns]), c(1L, 2L, 3L, 4L, 1L, 2L))
  testthat::expect_equal(layout$periods, as.Date(c(
    "2017-01-01", "2017-04-01", "2017-07-01", "2017-10-01", "2018-01-01", "2018-04-01"
  )))
  testthat::expect_error(
    documented_ephc_layout(header(c("1er Trimestre", "2do Trim", "Segundo semestre", "4to Trimestre"))),
    "unrecognized quarter header"
  )
})

testthat::test_that("INE EPHC workbook assigns one calendar quarter per published column", {
  path <- skip_without_input("Anexo_EPHC_2017-2026.xlsx")
  x <- as.matrix(readxl::read_excel(
    path, sheet = "INGRESOS_CATE", range = "A1:DL28", col_names = FALSE, col_types = "text", .name_repair = "minimal"
  ))
  layout <- documented_ephc_layout(x)
  # F5 "2º Trimestre3/", L5 "4º Trimestre3/" and DJ5 "2° Trimestre3/(Preliminar)".
  testthat::expect_equal(unname(layout$quarters[c(6L, 12L, 114L)]), c(2L, 4L, 2L))
  column_period <- stats::setNames(layout$periods, layout$columns)
  testthat::expect_true(all(table(column_period) == 3L))
})

testthat::test_that("v51 migration re-ingests only the INE EPHC", {
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  initialize_database(con)
  testthat::expect_identical(schema_migration_sources(51L), "ine_ephc")
  DBI::dbExecute(con, "DELETE FROM schema_version WHERE version = 51")
  DBI::dbExecute(con, paste0(
    "INSERT INTO source_files (vintage_id, source_id, ingestion_status) VALUES ",
    "('ephc:v50', 'ine_ephc', 'completed'), ('mef:v50', 'mef_central_government', 'completed')"
  ))
  DBI::dbExecute(con, paste0(
    "INSERT INTO dim_series (series_id, source_id, semantic_status) VALUES ",
    "('ephc:lane_1', 'ine_ephc', 'documented_series'), ('mef:series', 'mef_central_government', 'documented_series')"
  ))
  testthat::expect_true(invalidate_v51_ephc_quarter_headers(con))
  statuses <- DBI::dbGetQuery(con, "SELECT source_id, ingestion_status FROM source_files ORDER BY source_id")
  testthat::expect_identical(statuses$ingestion_status, c("needs_v51_reingestion", "completed"))
  testthat::expect_identical(DBI::dbGetQuery(con, "SELECT series_id FROM dim_series")$series_id, "mef:series")
  DBI::dbExecute(con, "INSERT INTO schema_version VALUES (51, current_timestamp, 'test')")
  testthat::expect_false(invalidate_v51_ephc_quarter_headers(con))
})
