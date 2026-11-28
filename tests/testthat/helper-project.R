project_test_root <- normalizePath(file.path(getwd()), winslash = "/", mustWork = TRUE)
if (!file.exists(file.path(project_test_root, "config", "source_registry.csv"))) {
  project_test_root <- normalizePath(file.path(getwd(), "..", ".."), winslash = "/", mustWork = TRUE)
}
source(file.path(project_test_root, "scripts", "load_project.R"))
load_project_scripts(project_test_root, profile = "pipeline")

project_test_database <- function() {
  override <- Sys.getenv("PARAGUAY_MACRO_TEST_DATABASE", unset = "")
  if (nzchar(override)) normalizePath(override, winslash = "/", mustWork = TRUE)
  else file.path(project_test_root, "database", "paraguay_macro_pilot.duckdb")
}

# Publisher workbooks and the built database are not distributed with this
# repository. A test that needs them skips with an explicit reason when they are
# absent; the assertions it makes when they are present are unchanged.
input_current_path <- function(...) file.path(project_test_root, "input", "current", ...)

skip_without_input <- function(...) {
  path <- input_current_path(...)
  present <- if (dir.exists(path)) {
    length(list.files(path, recursive = TRUE)) > 0L
  } else {
    length(Sys.glob(path)) > 0L
  }
  testthat::skip_if_not(present, paste0(
    "publisher input not present: input/current/", paste(c(...), collapse = "/")
  ))
  invisible(path)
}

input_current_file <- function(folder, regexp) {
  skip_without_input(folder)
  files <- fs::dir_ls(input_current_path(folder), regexp = regexp)
  testthat::skip_if_not(length(files) > 0L, paste0(
    "no publisher file matching ", regexp, " in input/current/", folder
  ))
  files[[1]]
}

skip_without_production_database <- function() {
  path <- project_test_database()
  testthat::skip_if_not(
    file.exists(path), "built database not present: database/paraguay_macro_pilot.duckdb"
  )
  invisible(path)
}

# Golden fixtures computed from a real build hold publisher values or digests of
# them, so they are kept outside version control. Point
# PARAGUAY_MACRO_GOLDEN_FIXTURES at a local directory holding them (default:
# tests/golden/, which is ignored by Git). The files under
# tests/testthat/fixtures/ are synthetic and only exercise the comparison logic.
golden_fixture_path <- function(name) {
  folder <- Sys.getenv(
    "PARAGUAY_MACRO_GOLDEN_FIXTURES", unset = file.path(project_test_root, "tests", "golden")
  )
  path <- file.path(folder, name)
  testthat::skip_if_not(file.exists(path), paste0("local golden fixture not present: ", name))
  path
}

# Exact values measured on a real build (counts, published cells, end dates)
# are golden values too. Format: one CSV per test file, named after it without
# the "test-" prefix (tests/golden/<name>.csv), with exactly two text columns,
#   key,value
#   fx_total_2015_01,84
# Keys are unique within a file. golden_value() returns the value converted to
# `type` ("number", "integer", "date" as YYYY-MM-DD, or "text") and skips, with
# the file and key named, when the file or the key is absent. A test asserts the
# value-independent property first and the golden comparison after it, so the
# structural check still runs where no golden values are kept.
golden_value <- function(name, key, type = c("number", "integer", "date", "text")) {
  type <- match.arg(type)
  file <- paste0(name, ".csv")
  values <- utils::read.csv(
    golden_fixture_path(file), colClasses = "character", strip.white = FALSE,
    na.strings = character(), encoding = "UTF-8"
  )
  if (!identical(names(values), c("key", "value"))) {
    stop("Golden file ", file, " must have exactly the columns key,value.", call. = FALSE)
  }
  if (anyDuplicated(values$key)) {
    stop("Golden file ", file, " repeats a key.", call. = FALSE)
  }
  hit <- values$value[values$key == key]
  testthat::skip_if(length(hit) == 0L, paste0("golden value not present: ", file, " key ", key))
  switch(type,
    number = as.numeric(hit),
    integer = as.integer(hit),
    date = as.Date(hit),
    text = hit
  )
}

synthetic_fixture_path <- function(name) {
  file.path(project_test_root, "tests", "testthat", "fixtures", name)
}

# The synthetic parser output behind tests/testthat/fixtures/*.csv. It is
# generated, not read, so the fixtures and this function must agree; the fixture
# generator mirrors it exactly. Values are invented, three-digit integers.
SYNTHETIC_CONTRACT_SOURCES <- c("synthetic_monthly_table", "synthetic_daily_grid")

synthetic_contract_observations <- function(source_id) {
  if (identical(source_id, "synthetic_monthly_table")) {
    grid <- expand.grid(source_row = 5:7, source_column = 2:5)
    observations <- tibble::tibble(
      source_id = source_id, source_sheet = "TABLE 1",
      source_row = as.integer(grid$source_row), source_column = as.integer(grid$source_column),
      series_label = c("Series A", "Series B", "Series C")[grid$source_row - 4L],
      frequency = "monthly",
      period = as.Date(c("2020-01-31", "2020-02-29", "2020-03-31", "2020-04-30"))[
        grid$source_column - 1L
      ],
      value = 100 + 10 * (grid$source_row - 5) + (grid$source_column - 2)
    )
  } else if (identical(source_id, "synthetic_daily_grid")) {
    # The trailing space is deliberate: publisher worksheet names are keys and
    # some of them end in a space.
    grid <- expand.grid(source_row = 3:7, source_column = 2:3)
    observations <- tibble::tibble(
      source_id = source_id, source_sheet = "GRID 2021 ",
      source_row = as.integer(grid$source_row), source_column = as.integer(grid$source_column),
      series_label = c("Buy", "Sell")[grid$source_column - 1L],
      frequency = "daily",
      period = as.Date("2021-03-01") + (grid$source_row - 3L),
      value = 500 + 10 * (grid$source_column - 2) + (grid$source_row - 3)
    )
  } else {
    stop("Unknown synthetic source: ", source_id, call. = FALSE)
  }
  dplyr::arrange(
    observations, .data$source_sheet, .data$source_row, .data$source_column, .data$period
  )
}

# A disposable project root holding three synthetic sources and a governed
# release-input scope over them, for the scope tests. `scopes` maps a scope_id
# to the disposition of each source; the hashes are those of the synthetic
# bytes written here, so no publisher vintage is named.
SYNTHETIC_SCOPE_SOURCES <- c("alpha_source", "beta_source", "gamma_source")

synthetic_scope_root <- function(scopes, schema_version = 7L, env = parent.frame()) {
  root <- withr::local_tempdir("scope_fixture_", .local_envir = env)
  dir.create(file.path(root, "config"))
  sha <- character()
  for (source_id in SYNTHETIC_SCOPE_SOURCES) {
    folder <- file.path(root, "input", "current", source_id)
    dir.create(folder, recursive = TRUE)
    path <- file.path(folder, paste0(source_id, ".csv"))
    # The source_id is part of the body so that every source has distinct bytes
    # and therefore a distinct SHA-256; equal hashes would let a test confuse
    # one source's scope decision with another's.
    writeLines(c("source_id,period,value", paste0(source_id, ",2020-01-31,", nchar(source_id))), path)
    sha[[source_id]] <- file_sha256(path)
  }
  stopifnot(!anyDuplicated(sha))
  registry <- tibble::tibble(
    source_id = SYNTHETIC_SCOPE_SOURCES,
    source_label = paste("Synthetic", SYNTHETIC_SCOPE_SOURCES),
    publisher = "Synthetic publisher", source_format = "csv",
    input_folder = file.path("input", "current", SYNTHETIC_SCOPE_SOURCES),
    file_pattern = "\\.csv$", allow_multiple = FALSE, selection_rule = "newest_mtime",
    ingest_mode = "documented", semantic_status = "documented", required = TRUE
  )
  readr::write_csv(registry, file.path(root, "config", "source_registry.csv"))
  scope <- dplyr::bind_rows(lapply(names(scopes), function(scope_id) {
    disposition <- scopes[[scope_id]]
    tibble::tibble(
      scope_id = scope_id, schema_version = as.character(schema_version),
      source_id = names(disposition), sha256 = unname(sha[names(disposition)]),
      disposition = unname(disposition), reason = "Synthetic scope decision.",
      decided_by = "maintainer", decided_at = "2026-01-01",
      evidence = "Synthetic test fixture."
    )
  }))
  readr::write_csv(scope[RELEASE_INPUT_SCOPE_COLUMNS],
                   file.path(root, "config", "release_input_scope.csv"))
  list(root = root, registry = registry, sha = sha, schema_version = schema_version)
}

# The digest the golden parser contracts are expressed in: every
# (sheet, row, column, label, frequency, period, value) tuple, in coordinate order.
observation_signature <- function(observations) {
  digest::digest(paste(paste(
    observations$source_sheet, observations$source_row, observations$source_column,
    observations$series_label, observations$frequency, format(observations$period),
    format(observations$value, digits = 15), sep = "|"
  ), collapse = "\n"), algo = "sha256", serialize = FALSE)
}

# Publishing a release in a fixture, since schema 30 made that two steps.
#
# decide_release() records the source bundle's lifecycle and no longer publishes
# anything: publication is a pointer at an immutable per-product decision, so a
# fixture that wants its data visible has to promote a product the way the
# pipeline does. `blocked` clears the pointer when it names this bundle, which is
# how a fixture models "this was never published".
publish_test_release <- function(con, release_id, status = "accepted",
                                 build_id = paste0("build:", substr(digest::digest(
                                   paste(release_id, status), algo = "sha256", serialize = FALSE
                                 ), 1, 24)),
                                 errors = 0L, warnings = 0L) {
  decide_release(con, release_id, status, errors, warnings)
  record_data_release_decision(
    con, release_id, build_id, NA_character_, 30L, status, errors, warnings, "fixture"
  )
  if (identical(status, "accepted")) {
    promote_data_release(con, build_id, release_id, "fixture")
  } else {
    DBI::dbExecute(con, paste0(
      "DELETE FROM ", project_qualified_name("active_data_release"),
      " WHERE source_bundle_id = ", sql_string(release_id)
    ))
  }
  invisible(build_id)
}
