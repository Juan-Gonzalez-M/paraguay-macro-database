lrm_workbook <- function() {
  skip_without_input("lrm_auctions", "Subasta de LRM_WEB.xlsx")
  input_current_path("lrm_auctions", "Subasta de LRM_WEB.xlsx")
}

# The governed consolidation of two published component rows, recomputed from
# the component cells: amounts and bid counts add up, average rates are weighted
# by the amount they average over, and the extreme rates take the extremes.
lrm_expected_consolidation <- function(source, rows) {
  # A structurally blank component cell contributes nothing, so only the
  # published cells of each measure enter its consolidation.
  cells <- function(measure) {
    source[source$source_row %in% rows & source$measure == measure, c("source_row", "value")]
  }
  value <- function(measure) cells(measure)$value
  weighted <- function(rate, weight) {
    rates <- cells(rate)
    weights <- cells(weight)$value[match(rates$source_row, cells(weight)$source_row)]
    sum(rates$value * weights) / sum(weights)
  }
  c(
    announced_amount = sum(value("announced_amount")),
    offered_amount = sum(value("offered_amount")),
    assigned_amount = sum(value("assigned_amount")),
    offered_bid_count = sum(value("offered_bid_count")),
    assigned_bid_count = sum(value("assigned_bid_count")),
    offered_average_rate = weighted("offered_average_rate", "offered_amount"),
    offered_minimum_rate = min(value("offered_minimum_rate")),
    offered_maximum_rate = max(value("offered_maximum_rate")),
    assigned_average_rate = weighted("assigned_average_rate", "assigned_amount"),
    assigned_minimum_rate = min(value("assigned_minimum_rate")),
    assigned_maximum_rate = max(value("assigned_maximum_rate"))
  )
}

testthat::test_that("LRM parser preserves both header levels and reconciles real cells", {
  path <- lrm_workbook()
  dimensions <- xlsx_sheet_dimensions(path)
  expected_sheets <- paste0("Subastas ", 2013:2026)
  expected_sheets[expected_sheets == "Subastas 2015"] <- "Subastas 2015 "
  testthat::expect_setequal(dimensions$sheet_name, expected_sheets)
  all <- lapply(seq_len(nrow(dimensions)), function(i) {
    raw <- read_dimensioned_sheet(path, dimensions[i, ])
    result <- documented_parse_lrm_auction_sheet(raw, dimensions$sheet_name[[i]], project_test_root)
    parsed <- result$observations
    source <- result$component_observations
    numbers <- documented_number_matrix(raw)
    data_rows <- unique(source$source_row)
    testthat::expect_equal(nrow(source), sum(!is.na(numbers[data_rows, 6:16, drop = FALSE])))
    testthat::expect_equal(sum(duplicated(source[c("source_row", "source_column")])), 0L)
    parsed$identity_sheet <- "lrm_auction_events"
    parsed$hierarchy_status <- "flat"
    parsed
  })
  observations <- dplyr::bind_rows(all)
  testthat::expect_equal(nrow(observations), 10334L)
  testthat::expect_setequal(unique(observations$measure), c(
    "announced_amount", "offered_amount", "assigned_amount", "offered_bid_count",
    "assigned_bid_count", "offered_average_rate", "offered_minimum_rate",
    "offered_maximum_rate", "assigned_average_rate", "assigned_minimum_rate",
    "assigned_maximum_rate"
  ))
  testthat::expect_false(any(observations$series_label %in% c("Promedio", "Minima", "Maxima")))
  testthat::expect_true(all(observations$unit[grepl("_rate$", observations$measure)] == "percent_per_annum"))
  testthat::expect_true(all(observations$unit[grepl("_amount$", observations$measure)] == "PYG"))
  testthat::expect_true(all(observations$scale[grepl("_amount$", observations$measure)] == "millions"))

  finalized <- documented_finalize_observations(
    observations,
    list(source_id = "lrm_auctions", vintage_id = "test:vintage", source_file = basename(path)),
    "release:test", as.Date("2026-07-30")
  )
  testthat::expect_equal(dplyr::n_distinct(finalized$series_id), 940L)
  testthat::expect_equal(dplyr::n_distinct(
    finalized$series_id[finalized$identity_stability == "positional_lane"]
  ), 0L)
  testthat::expect_equal(sum(duplicated(finalized[c("series_id", "period")])), 0L)
  testthat::expect_false(any(grepl("Subastas 20", finalized$identity_basis)))

  repeated <- documented_finalize_observations(
    observations,
    list(source_id = "lrm_auctions", vintage_id = "test:vintage", source_file = basename(path)),
    "release:test", as.Date("2026-07-30")
  )
  testthat::expect_identical(finalized$series_id, repeated$series_id)
})

testthat::test_that("LRM early, middle and recent sheets keep offered and assigned rates separate", {
  path <- lrm_workbook()
  dimensions <- xlsx_sheet_dimensions(path)
  for (sheet in c("Subastas 2013", "Subastas 2020", "Subastas 2026")) {
    raw <- read_dimensioned_sheet(path, dimensions[dimensions$sheet_name == sheet, ])
    observations <- documented_parse_lrm_auction_sheet(raw, sheet)$observations
    row <- min(observations$source_row)
    offered <- observations[observations$source_row == row & observations$measure == "offered_average_rate", ]
    assigned <- observations[observations$source_row == row & observations$measure == "assigned_average_rate", ]
    testthat::expect_equal(offered$source_column, 11L)
    testthat::expect_equal(assigned$source_column, 14L)
    testthat::expect_match(offered$series_label, "ofertada")
    testthat::expect_match(assigned$series_label, "asignada")
  }
})

testthat::test_that("LRM human-confirmed units and 2013 consolidations preserve values and lineage", {
  path <- lrm_workbook()
  dimensions <- xlsx_sheet_dimensions(path)
  raw <- read_dimensioned_sheet(path, dimensions[dimensions$sheet_name == "Subastas 2013", ])
  result <- documented_parse_lrm_auction_sheet(raw, "Subastas 2013", project_test_root)
  derived <- result$observations[result$observations$parser_mode ==
    "lrm_auction_event_governed_consolidation", ]
  source <- result$component_observations

  testthat::expect_true(all(result$observations$unit[grepl("_rate$", result$observations$measure)] ==
    "percent_per_annum"))
  testthat::expect_identical(
    source$value[source$source_row == 15L & source$source_column == 11L],
    documented_number_matrix(raw)[15L, 11L]
  )
  expected <- lrm_expected_consolidation(source, c(15L, 21L))
  first <- derived[derived$category ==
    "standardized_tenor_days: 91 — residual_tenor_days: 79", ]
  testthat::expect_equal(stats::setNames(first$value, first$measure)[names(expected)], expected)
  expected_second <- lrm_expected_consolidation(source, c(17L, 22L))
  second <- derived[derived$category ==
    "standardized_tenor_days: 182 — residual_tenor_days: 261", ]
  testthat::expect_equal(stats::setNames(second$value, second$measure)[names(expected_second)], expected_second)
  testthat::expect_false(any(second$source_row %in% c(17L, 22L), na.rm = TRUE))
  assigned_average_lineage <- result$consolidation_lineage[
    result$consolidation_lineage$category == second$category[[1]] &
      result$consolidation_lineage$measure == "assigned_average_rate", ]
  testthat::expect_setequal(assigned_average_lineage$source_row, c(17L, 22L))
  testthat::expect_setequal(assigned_average_lineage$source_column, c(8L, 14L))
  testthat::expect_equal(nrow(source[source$source_row %in% c(15L,17L,21L,22L), ]), 39L)
  testthat::expect_equal(nrow(derived), 22L)
  testthat::expect_true(all(is.na(derived$source_row) & is.na(derived$source_column)))

  # The recomputation above checks the consolidation rule; the values recorded
  # when the consolidation was reviewed check the cells it reads, kept as local
  # golden values (skips when they are absent).
  golden <- function(key) golden_value("lrm-auction-parser", key)
  testthat::expect_equal(
    source$value[source$source_row == 15L & source$source_column == 11L],
    golden("component_r15_c11")
  )
  for (measure in names(expected)) {
    testthat::expect_equal(
      first$value[first$measure == measure], golden(paste0("consolidation_91_79_", measure)),
      info = measure
    )
    testthat::expect_equal(
      second$value[second$measure == measure], golden(paste0("consolidation_182_261_", measure)),
      info = measure
    )
  }
})
