# IMF SDMX-CSV parser and the targeted downloader. Every file here is a
# synthetic string; no publisher response is stored in the repository.

sdmx_header <- paste0(
  "DATAFLOW,COUNTRY,INDICATOR,FREQUENCY,TIME_PERIOD,OBS_VALUE,",
  "PRECISION,DERIVATION_TYPE,STATUS,SOURCE,UNIT,FULL_DESCRIPTION,LICENSE"
)
sdmx_flow <- "IMF.STA:EER(6.0.0)"
sdmx_description <- '"First line of a description, with a comma\r\nsecond line with ""quotes"""'

sdmx_record <- function(indicator = "REER_X", frequency = "M", period = "2026-M01", value = "101.5",
                        derivation = "O", unit = "IX", description = sdmx_description,
                        country = "PRY", flow = sdmx_flow) {
  paste(flow, country, indicator, frequency, period, value, "", derivation, "", "",
        unit, description, "CC-BY-4.0", sep = ",")
}

write_sdmx <- function(records, header = sdmx_header, eol = "\r\n") {
  path <- tempfile(fileext = ".sdmx.csv")
  writeBin(charToRaw(enc2utf8(paste0(paste(c(header, records), collapse = eol), eol))), path)
  path
}

sdmx_prepare <- function(path, source_id = "imf_eer") {
  imf_sdmx_normalize(
    imf_read_sdmx_csv(path), imf_sdmx_contract(project_test_root, source_id),
    read_imf_sdmx_frequency_codes(project_test_root), source_id
  )
}

testthat::test_that("SDMX-CSV happy path keeps multi-line records, observations and padding", {
  path <- write_sdmx(c(
    sdmx_record(period = "2026-M01", value = "101.5"),
    sdmx_record(period = "2026-M02", value = "-1.25e2"),
    sdmx_record(period = "2026-M03", value = "", derivation = "", description = '""'),
    sdmx_record(indicator = "NEER_X", frequency = "Q", period = "2025-Q4", value = "99")
  ))
  testthat::expect_identical(imf_export_format(path), "sdmx_csv")
  parsed <- imf_read_sdmx_csv(path)
  testthat::expect_equal(nrow(parsed), 4L)
  testthat::expect_equal(parsed$source_record, 2:5)
  testthat::expect_equal(parsed$physical_start[[1]], 2L)
  testthat::expect_equal(parsed$physical_end[[1]], 3L)
  testthat::expect_identical(
    parsed$FULL_DESCRIPTION[[1]],
    'First line of a description, with a comma\r\nsecond line with "quotes"'
  )
  testthat::expect_true(grepl("\r\nsecond line", parsed$raw_payload[[1]], fixed = TRUE))
  testthat::expect_false(grepl("\r$", parsed$raw_payload[[1]]))

  prepared <- sdmx_prepare(path)
  testthat::expect_equal(prepared$accounting$records, 4L)
  testthat::expect_equal(prepared$accounting$observations, 3L)
  testthat::expect_equal(prepared$accounting$blank_value_records, 1L)
  testthat::expect_equal(prepared$accounting$blank_key_records, 0L)
  testthat::expect_equal(prepared$accounting$series, 2L)
  obs <- prepared$observations
  testthat::expect_identical(obs$raw_value, c("101.5", "-1.25e2", "99"))
  testthat::expect_equal(obs$value, c(101.5, -125, 99))
  testthat::expect_identical(obs$SERIES_CODE[[1]], "PRY.REER_X.M")
  testthat::expect_identical(obs$DATASET[[1]], sdmx_flow)
  testthat::expect_equal(obs$period_start[[3]], as.Date("2025-10-01"))
  testthat::expect_equal(obs$period_end[[3]], as.Date("2025-12-31"))
  testthat::expect_equal(obs$source_column, rep(6L, 3L))
  # DERIVATION_TYPE is observation-level; the padding record has none.
  testthat::expect_equal(sum(prepared$metadata$metadata_measure == "DERIVATION_TYPE"), 3L)
  testthat::expect_setequal(prepared$series$imf_frequency, c("monthly", "quarterly"))
  # Series-level attributes are kept as published, including the multi-line text.
  description <- prepared$dimension_values
  description <- description$value[description$dimension == "FULL_DESCRIPTION" &
                                     description$SERIES_CODE == "PRY.REER_X.M"]
  testthat::expect_identical(description, parsed$FULL_DESCRIPTION[[1]])
  testthat::expect_identical(prepared$series$unit[[1]], "IX")
})

testthat::test_that("a portal wide export is not mistaken for SDMX-CSV", {
  path <- tempfile(fileext = ".csv")
  writeLines('"DATASET,""SERIES_CODE"",""OBS_MEASURE"",""2026-M01""";', path)
  testthat::expect_identical(imf_export_format(path), "portal_wide")
  bom <- tempfile(fileext = ".csv")
  writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)), charToRaw(paste0(sdmx_header, "\n"))), bom)
  testthat::expect_identical(imf_export_format(bom), "sdmx_csv")
})

testthat::test_that("blank-key records are counted, and a blank key with a value stops", {
  path <- write_sdmx(c(
    sdmx_record(value = "1"),
    sdmx_record(indicator = "", frequency = "", period = "2026-M01", value = "", derivation = "")
  ))
  prepared <- sdmx_prepare(path)
  testthat::expect_equal(prepared$accounting$blank_key_records, 1L)
  testthat::expect_equal(prepared$accounting$observations, 1L)
  testthat::expect_equal(prepared$accounting$records, 2L)
  testthat::expect_true(prepared$parsed$imf_blank_key[[2]])
  testthat::expect_identical(prepared$parsed$SERIES_CODE[[2]], "PRY..")
  testthat::expect_equal(prepared$accounting$series, 1L)

  bad <- write_sdmx(c(sdmx_record(indicator = "", value = "3")))
  testthat::expect_error(sdmx_prepare(bad), "blank dimension code and a non-blank OBS_VALUE")
})

testthat::test_that("a non-numeric observation token stops the parser", {
  for (token in c("n/a", "NaN", "Inf", " 1", '"1,5"', "NA", "1.2.3")) {
    path <- write_sdmx(c(sdmx_record(value = token)))
    testthat::expect_error(sdmx_prepare(path), "non-numeric token", info = token)
  }
})

testthat::test_that("a dataflow version other than the contract's stops the parser", {
  path <- write_sdmx(c(sdmx_record(flow = "IMF.STA:EER(5.0.0)")))
  testthat::expect_error(sdmx_prepare(path), "dataflow guard failed")
})

testthat::test_that("a header that does not follow the contract dimensions stops the parser", {
  swapped <- sub("COUNTRY,INDICATOR", "INDICATOR,COUNTRY", sdmx_header, fixed = TRUE)
  testthat::expect_error(sdmx_prepare(write_sdmx(c(sdmx_record()), header = swapped)), "header guard failed")
  no_status <- sub("STATUS,", "", sdmx_header, fixed = TRUE)
  record <- paste(sdmx_flow, "PRY", "REER_X", "M", "2026-M01", "1", "", "O", "", "IX", '""', "L", sep = ",")
  testthat::expect_error(sdmx_prepare(write_sdmx(record, header = no_status)), "STATUS")
  wide <- write_sdmx(c(paste0(sdmx_record(), ",extra")))
  testthat::expect_error(imf_read_sdmx_csv(wide), "width or quoting mismatch")
  testthat::expect_error(sdmx_prepare(write_sdmx(c(sdmx_record(country = "ARG")))), "contract key fixes 'PRY'")
})

testthat::test_that("a series attribute that varies within a series stops the parser", {
  path <- write_sdmx(c(
    sdmx_record(period = "2026-M01", unit = "IX"),
    sdmx_record(period = "2026-M02", unit = "PT")
  ))
  testthat::expect_error(sdmx_prepare(path), "UNIT takes more than one value within series PRY.REER_X.M")
})

testthat::test_that("frequency codes map to the pipeline vocabulary and unknown codes stop", {
  path <- write_sdmx(c(
    sdmx_record(indicator = "A1", frequency = "A", period = "2025"),
    sdmx_record(indicator = "S1", frequency = "S", period = "2025-S2"),
    sdmx_record(indicator = "Q1", frequency = "Q", period = "2025-Q3"),
    sdmx_record(indicator = "M1", frequency = "M", period = "2025-M12")
  ))
  prepared <- sdmx_prepare(path)
  testthat::expect_identical(
    prepared$series$imf_frequency[match(c("A1", "S1", "Q1", "M1"), prepared$series$INDICATOR)],
    c("annual", "semiannual", "quarterly", "monthly")
  )
  testthat::expect_equal(prepared$observations$period_end, as.Date(c(
    "2025-12-31", "2025-12-31", "2025-09-30", "2025-12-31"
  )))
  codes <- read_imf_sdmx_frequency_codes(project_test_root)
  testthat::expect_true(all(codes$frequency %in% c(
    "daily", "irregular_daily", "monthly_survey", "monthly", "quarterly", "semiannual", "annual"
  )))
  testthat::expect_error(sdmx_prepare(write_sdmx(c(sdmx_record(frequency = "W", period = "2026-W01")))),
                         "frequency code\\(s\\) not in config/imf_sdmx_frequency_codes.csv.*W")
  testthat::expect_error(sdmx_prepare(write_sdmx(c(sdmx_record(frequency = "Q", period = "2026-M01")))),
                         "period guard failed")
  testthat::expect_error(sdmx_prepare(write_sdmx(c(sdmx_record(), sdmx_record()))), "grain guard failed")
})

testthat::test_that("an SDMX series gets the series_id the portal wide export gives it", {
  wide <- tempfile(fileext = ".csv")
  writeLines(c(
    '"DATASET,""SERIES_CODE"",""OBS_MEASURE"",""COUNTRY"",""FREQUENCY"",""2026-M01""";',
    '"IMF.STA:EER(6.0.0),""PRY.REER_X.M"",""OBS_VALUE"",""Paraguay"",""Monthly"",""101.5""";'
  ), wide, useBytes = TRUE)
  wide_rows <- imf_normalize_wide_export(imf_read_wide_export(wide))
  sdmx <- sdmx_prepare(write_sdmx(c(sdmx_record())))
  testthat::expect_identical(
    imf_series_id("imf_eer", sdmx$series$DATASET, sdmx$series$SERIES_CODE, "OBS_VALUE"),
    unname(imf_series_id("imf_eer", wide_rows$DATASET, wide_rows$SERIES_CODE, wide_rows$OBS_MEASURE))
  )
  testthat::expect_equal(sdmx$observations$period_start, wide_rows$period_start)
  testthat::expect_equal(sdmx$observations$period_end, wide_rows$period_end)
})

testthat::test_that("contracts name the seven registry sources, and only WPFXI is not downloadable", {
  contracts <- read_imf_sdmx_contracts(project_test_root)
  testthat::expect_setequal(contracts$source_id, c(
    "imf_cpi", "imf_er", "imf_eer", "imf_ctot", "imf_bop", "imf_mfs_ir", "imf_wpfxi"
  ))
  for (id in contracts$source_id) {
    contract <- imf_sdmx_contract(project_test_root, id)
    testthat::expect_identical(contract$key[[1]], "PRY", info = id)
    testthat::expect_true(all(!nzchar(contract$key[-1])), info = id)
  }
  testthat::expect_identical(contracts$source_id[contracts$download_enabled == "FALSE"], "imf_wpfxi")
  registry <- readr::read_csv(file.path(project_test_root, "config", "source_registry.csv"),
                              col_types = readr::cols(.default = "c"), show_col_types = FALSE)
  sdmx_rows <- registry$source_id[grepl("(\\.sdmx)?\\.csv$", registry$file_pattern, fixed = TRUE)]
  testthat::expect_setequal(sdmx_rows, contracts$source_id)
})

testthat::test_that("source_dimension rebuilds keep SDMX-published dimensions", {
  body <- paste(deparse(derive_series_dimensions), collapse = "\n")
  testthat::expect_true(grepl("'published_imf_sdmx'", body, fixed = TRUE))
})

testthat::test_that("a portal export and an SDMX file side by side fail closed under manifest selection", {
  root <- tempfile("sdmx_root_")
  dir.create(file.path(root, "config"), recursive = TRUE)
  folder <- file.path(root, "input", "current", "IMF_Data")
  dir.create(folder, recursive = TRUE)
  file.copy(file.path(project_test_root, "config", "source_vintages.csv"), file.path(root, "config"))
  writeLines("portal", file.path(folder, "Effective Exchange Rate (EER).csv"))
  writeLines(sdmx_header, file.path(folder, "Effective Exchange Rate (EER).sdmx.csv"))
  registry <- readr::read_csv(file.path(project_test_root, "config", "source_registry.csv"),
                              col_types = readr::cols(.default = "c"), show_col_types = FALSE)
  row <- as.list(registry[registry$source_id == "imf_eer", ])
  row$allow_multiple <- FALSE
  row$required <- TRUE
  resolved <- resolve_current_files(row, root)
  testthat::expect_length(resolved$files, 0L)
  testthat::expect_identical(resolved$issues$check_name, "manifest_selection_unresolved")
  testthat::expect_identical(resolved$issues$severity, "error")
  testthat::expect_match(resolved$issues$detail, "matched 0 of 2")
})

testthat::test_that("imf_sdmx_parser stores every population, guards it and is idempotent", {
  path <- withr::local_tempfile(fileext = ".sdmx.csv")
  writeBin(readBin(write_sdmx(c(
    sdmx_record(period = "2026-M01", value = "101.5"),
    sdmx_record(period = "2026-M02", value = "102"),
    sdmx_record(period = "2026-M03", value = "", derivation = "", description = '""'),
    sdmx_record(indicator = "NEER_X", frequency = "Q", period = "2025-Q4", value = "99"),
    sdmx_record(indicator = "", frequency = "", period = "2026-M01", value = "", derivation = "",
                unit = "", description = '""')
  )), "raw", 1e5), path)
  db <- withr::local_tempfile(fileext = ".duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), db)
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE))
  initialize_database(con, project_test_root)
  item <- list(
    vintage_id = "imf_eer:sdmx-fixture", source_id = "imf_eer",
    source_file = "Effective Exchange Rate (EER).sdmx.csv", path = path,
    sha256 = digest::digest(file = path, algo = "sha256"), ingest_mode = "imf_wide"
  )
  # The vintage registration the pipeline makes before parsing (as in the
  # as-of fixtures); the surrogate key is assigned by the pipeline's own code.
  DBI::dbWriteTable(con, "source_files", tibble::tibble(
    vintage_id = item$vintage_id, first_ingested_release_id = "release:sdmx-fixture",
    source_id = item$source_id, source_label = "IMF Effective Exchange Rates",
    publisher = "International Monetary Fund", source_format = "csv",
    source_file = item$source_file, source_path = NA_character_, archive_path = NA_character_,
    sha256 = item$sha256, size_bytes = file.info(path)$size,
    publication_date = as.Date("2026-11-27"), publication_date_source = "retrieval_time",
    first_ingested_at = Sys.time(), ingestion_status = "completed"
  ), append = TRUE)
  run <- function() imf_wide_parser(con, item, NULL, "release:sdmx-fixture", project_test_root, "2026-11-27")
  count <- function(table, where = "") DBI::dbGetQuery(con, paste0(
    "SELECT count(*) n FROM ", table, " WHERE vintage_id = 'imf_eer:sdmx-fixture'", where
  ))$n[[1]]
  dimension_count <- function() DBI::dbGetQuery(
    con, "SELECT count(*) n FROM series_dimension WHERE basis = 'published_imf_sdmx'"
  )$n[[1]]
  snapshot <- function() list(
    raw = count("imf_raw_records"), series = count("imf_series_snapshot"),
    observations = count("imf_observation_snapshot"), metadata = count("imf_metadata_snapshot"),
    dimensions = dimension_count(), events = count("fact_series_events"),
    dim_series = DBI::dbGetQuery(con, "SELECT count(*) n FROM dim_series WHERE source_id = 'imf_eer'")$n[[1]]
  )

  result <- run()
  testthat::expect_identical(result$format, "sdmx_csv")
  first <- snapshot()
  # 5 records: 3 observations, 1 keyed blank value, 1 blank key.
  testthat::expect_equal(first$raw, 5)
  # 2 OBS_VALUE series and their 2 DERIVATION_TYPE metadata series.
  testthat::expect_equal(first$series, 4)
  testthat::expect_equal(count("imf_series_snapshot", " AND obs_measure = 'OBS_VALUE'"), 2)
  testthat::expect_equal(first$observations, 3)
  testthat::expect_equal(first$metadata, 3)
  # 3 dimensions + UNIT, FULL_DESCRIPTION, LICENSE, per series.
  testthat::expect_equal(first$dimensions, 12)
  testthat::expect_equal(first$events, 3)
  testthat::expect_equal(first$dim_series, 2)

  stored <- DBI::dbGetQuery(con, paste(
    "SELECT DISTINCT s.series_id, s.series_code, r.dataset FROM imf_series_snapshot s",
    "JOIN imf_raw_records r ON r.vintage_id = s.vintage_id AND r.series_code = s.series_code",
    "WHERE s.obs_measure = 'OBS_VALUE' ORDER BY s.series_code"
  ))
  testthat::expect_identical(stored$dataset, rep(sdmx_flow, 2L))
  testthat::expect_identical(stored$series_code, c("PRY.NEER_X.Q", "PRY.REER_X.M"))
  testthat::expect_identical(
    stored$series_id, unname(imf_series_id("imf_eer", stored$dataset, stored$series_code, "OBS_VALUE"))
  )
  testthat::expect_equal(DBI::dbGetQuery(con, paste(
    "SELECT count(*) n FROM imf_observation_snapshot o LEFT JOIN dim_series d USING (series_id)",
    "WHERE d.series_id IS NULL"
  ))$n[[1]], 0)

  testthat::expect_no_error(validate_imf_sdmx_stored_population(con, item, project_test_root))

  result_again <- run()
  testthat::expect_identical(snapshot(), first)
  testthat::expect_equal(result_again$observations, result$observations)
  testthat::expect_no_error(validate_imf_sdmx_stored_population(con, item, project_test_root))

  DBI::dbExecute(con, paste(
    "DELETE FROM imf_observation_snapshot WHERE vintage_id = 'imf_eer:sdmx-fixture'",
    "AND published_period = '2026-M02'"
  ))
  testthat::expect_error(
    validate_imf_sdmx_stored_population(con, item, project_test_root),
    "stored-population guard failed for imf_eer \\(SDMX\\).*2/3"
  )
  run()
  DBI::dbExecute(con, paste(
    "DELETE FROM imf_metadata_snapshot WHERE vintage_id = 'imf_eer:sdmx-fixture'",
    "AND published_period = '2025-Q4'"
  ))
  testthat::expect_error(validate_imf_sdmx_stored_population(con, item, project_test_root), "guard failed")
})

# --- Downloader -------------------------------------------------------------

sdmx_downloader <- function() {
  env <- new.env(parent = globalenv())
  sys.source(file.path(project_test_root, "acquire_imf_sdmx.R"), envir = env)
  env
}

sdmx_body <- function() charToRaw(paste0(sdmx_header, "\r\n", sdmx_record(), "\r\n"))

sdmx_mock <- function(status = 200L, content_type = "application/vnd.sdmx.data+csv; version=1.0.0",
                      body = sdmx_body()) {
  calls <- list()
  list(
    fetch = function(url, accept) {
      calls[[length(calls) + 1L]] <<- list(url = url, accept = accept)
      list(status = status, content_type = content_type, body = body)
    },
    calls = function() calls
  )
}

testthat::test_that("the downloader refuses WPFXI and unknown sources before any request", {
  d <- sdmx_downloader()
  mock <- sdmx_mock()
  dest <- tempfile("sdmx_dest_")
  testthat::expect_error(
    d$imf_sdmx_acquire(project_test_root, "imf_wpfxi", dest, fetch = mock$fetch, sleep = function(s) NULL),
    "disabled for: imf_wpfxi.*no override"
  )
  testthat::expect_error(
    d$imf_sdmx_acquire(project_test_root, c("imf_eer", "imf_wpfxi"), dest, fetch = mock$fetch,
                       sleep = function(s) NULL),
    "disabled"
  )
  testthat::expect_error(
    d$imf_sdmx_acquire(project_test_root, "imf_qnea", dest, fetch = mock$fetch, sleep = function(s) NULL),
    "No IMF SDMX contract"
  )
  testthat::expect_length(mock$calls(), 0L)
  default_plan <- d$imf_sdmx_plan(project_test_root, NULL, dest)
  testthat::expect_false("imf_wpfxi" %in% vapply(default_plan, `[[`, "", "source_id"))
  testthat::expect_length(default_plan, 6L)
})

testthat::test_that("the downloader sends one request per dataflow with the SDMX-CSV Accept header and pauses", {
  d <- sdmx_downloader()
  mock <- sdmx_mock()
  pauses <- numeric()
  dest <- tempfile("sdmx_dest_")
  results <- d$imf_sdmx_acquire(
    project_test_root, c("imf_eer", "imf_cpi", "imf_bop"), dest, pause = 3,
    fetch = mock$fetch, sleep = function(s) pauses <<- c(pauses, s), today = "2026-11-27"
  )
  calls <- mock$calls()
  testthat::expect_length(calls, 3L)
  testthat::expect_identical(vapply(calls, `[[`, "", "url"), c(
    "https://api.imf.org/external/sdmx/2.1/data/IMF.STA,EER,6.0.0/PRY..",
    "https://api.imf.org/external/sdmx/2.1/data/IMF.STA,CPI,5.0.0/PRY....",
    "https://api.imf.org/external/sdmx/2.1/data/IMF.STA,BOP,21.0.0/PRY...."
  ))
  testthat::expect_true(all(vapply(calls, `[[`, "", "accept") == "application/vnd.sdmx.data+csv;version=1.0.0"))
  testthat::expect_identical(pauses, c(3, 3))
  testthat::expect_identical(
    basename(results[[1]]$file), "Effective Exchange Rate (EER).sdmx.csv"
  )
  # The staged file is the response, byte for byte, and the registry selects it.
  testthat::expect_identical(readBin(results[[1]]$file, "raw", 1e5), sdmx_body())
  registry <- readr::read_csv(file.path(project_test_root, "config", "source_registry.csv"),
                              col_types = readr::cols(.default = "c"), show_col_types = FALSE)
  for (r in results) {
    pattern <- registry$file_pattern[registry$source_id == r$source_id]
    testthat::expect_true(grepl(pattern, basename(r$file), perl = TRUE), info = r$source_id)
  }
  testthat::expect_error(d$imf_sdmx_acquire(project_test_root, "imf_eer", tempfile(), pause = 1,
                                            fetch = mock$fetch, sleep = function(s) NULL), "at least 2")
})

testthat::test_that("the sidecar carries the source_vintages columns with a date-only retrieved_at", {
  d <- sdmx_downloader()
  dest <- tempfile("sdmx_dest_")
  result <- d$imf_sdmx_acquire(project_test_root, "imf_eer", dest, fetch = sdmx_mock()$fetch,
                               sleep = function(s) NULL)[[1]]
  sidecar <- readr::read_csv(result$sidecar, col_types = readr::cols(.default = "c"),
                             na = character(), show_col_types = FALSE)
  testthat::expect_identical(names(sidecar), SOURCE_VINTAGE_REGISTRY_COLUMNS)
  testthat::expect_equal(nrow(sidecar), 1L)
  testthat::expect_match(sidecar$retrieved_at, "^[0-9]{4}-[0-9]{2}-[0-9]{2}$")
  testthat::expect_identical(sidecar$sha256, digest::digest(file = result$file, algo = "sha256"))
  testthat::expect_identical(sidecar$official_url, "https://api.imf.org/external/sdmx/2.1/data/IMF.STA,EER,6.0.0/PRY..")
  testthat::expect_identical(sidecar$retrieval_method, "imf_sdmx_api")
  testthat::expect_true(sidecar$availability_quality %in% AVAILABILITY_QUALITY_VALUES)
  testthat::expect_identical(sidecar$license, "CC-BY-4.0")
  testthat::expect_identical(sidecar$official_release_date, "")
  testthat::expect_match(sidecar$evidence, "HTTP 200")
  testthat::expect_match(sidecar$evidence, "Accept: application/vnd.sdmx.data+csv;version=1.0.0", fixed = TRUE)
  testthat::expect_error(d$imf_sdmx_acquire(project_test_root, "imf_eer", tempfile(),
                                            fetch = sdmx_mock()$fetch, sleep = function(s) NULL,
                                            today = "2026-11-27T10:00:00Z"), "date")
})

testthat::test_that("the downloader never overwrites and never writes into input/current or config", {
  d <- sdmx_downloader()
  dest <- tempfile("sdmx_dest_")
  first <- d$imf_sdmx_acquire(project_test_root, "imf_eer", dest, fetch = sdmx_mock()$fetch,
                              sleep = function(s) NULL)[[1]]
  before <- readBin(first$file, "raw", 1e5)
  mock <- sdmx_mock(body = charToRaw(paste0(sdmx_header, "\n")))
  testthat::expect_error(
    d$imf_sdmx_acquire(project_test_root, "imf_eer", dest, fetch = mock$fetch, sleep = function(s) NULL),
    "Refusing to overwrite"
  )
  testthat::expect_length(mock$calls(), 0L)
  testthat::expect_identical(readBin(first$file, "raw", 1e5), before)
  root <- tempfile("sdmx_root_")
  dir.create(file.path(root, "config"), recursive = TRUE)
  file.copy(file.path(project_test_root, "config", c("imf_sdmx_contracts.csv", "source_registry.csv")),
            file.path(root, "config"))
  for (forbidden in c("input/current", "input/current/IMF_Data", "config")) {
    testthat::expect_error(
      d$imf_sdmx_acquire(root, "imf_eer", forbidden, fetch = mock$fetch, sleep = function(s) NULL),
      "staging folder", info = forbidden
    )
  }
  testthat::expect_length(mock$calls(), 0L)
  # The refusal happens before any folder is created.
  testthat::expect_false(dir.exists(file.path(root, "input")))
})

testthat::test_that("the downloader fails on a bad status, content type or body and writes nothing", {
  d <- sdmx_downloader()
  cases <- list(
    list(mock = sdmx_mock(status = 404L), error = "HTTP status 404"),
    list(mock = sdmx_mock(content_type = "application/xml"), error = "not SDMX-CSV"),
    list(mock = sdmx_mock(body = raw()), error = "empty body"),
    list(mock = sdmx_mock(body = charToRaw("<html>error</html>")), error = "SDMX-CSV header"),
    list(mock = sdmx_mock(status = NA_integer_, content_type = NA_character_,
                          body = charToRaw("Not found")), error = "SDMX-CSV header")
  )
  for (case in cases) {
    dest <- tempfile("sdmx_dest_")
    testthat::expect_error(
      d$imf_sdmx_acquire(project_test_root, "imf_eer", dest, fetch = case$mock$fetch,
                         sleep = function(s) NULL),
      case$error
    )
    testthat::expect_length(list.files(dest), 0L)
  }
  unknown <- d$imf_sdmx_acquire(
    project_test_root, "imf_eer", tempfile("sdmx_dest_"),
    fetch = sdmx_mock(status = NA_integer_, content_type = NA_character_)$fetch, sleep = function(s) NULL
  )[[1]]
  evidence <- readr::read_csv(unknown$sidecar, col_types = readr::cols(.default = "c"),
                              show_col_types = FALSE)$evidence
  testthat::expect_match(evidence, "status code not exposed")
  testthat::expect_match(evidence, "Content-Type not exposed")
})

testthat::test_that("command-line arguments parse and reject stray input", {
  d <- sdmx_downloader()
  parsed <- d$imf_sdmx_parse_args(c("--source", "imf_cpi,imf_eer", "--pause=7"))
  testthat::expect_identical(parsed$sources, c("imf_cpi", "imf_eer"))
  testthat::expect_identical(parsed$pause, "7")
  testthat::expect_identical(parsed$dest, file.path("input", "acquisition_candidates", "imf_sdmx"))
  testthat::expect_null(d$imf_sdmx_parse_args(character())$sources)
  testthat::expect_error(d$imf_sdmx_parse_args(c("--force")), "Unknown argument")
  testthat::expect_error(d$imf_sdmx_parse_args(c("--source")), "needs a value")
})

testthat::test_that("live: one EER request returns a parseable SDMX-CSV response", {
  testthat::skip_if_not(identical(Sys.getenv("PARAGUAY_MACRO_LIVE_IMF"), "1"),
                        "set PARAGUAY_MACRO_LIVE_IMF=1 to make one live IMF request")
  testthat::skip_on_ci()
  d <- sdmx_downloader()
  result <- d$imf_sdmx_acquire(project_test_root, "imf_eer", tempfile("sdmx_live_"))[[1]]
  prepared <- sdmx_prepare(result$file)
  testthat::expect_gt(prepared$accounting$observations, 0L)
})
