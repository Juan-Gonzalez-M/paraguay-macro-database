# Validation judges the candidate through a provisional pointer.
#
# Validation runs in the candidate file before its decision, and every current
# view, marts.v_research_series and the research and catalogue interfaces filter
# through audit.active_data_release -- which still names the previously accepted
# product. So the eligibility half of the temporal gate, the research-eligibility
# metadata gate, the projection exposure check and the platform contracts judged
# the published population: a series entering the research surface for the first
# time in the candidate escaped them. validate_database() now points the active
# release of the candidate copy at the candidate and restores the real pointer
# afterwards; production is protected by the promotion boundary, which refuses a
# file that does not publish an accepted decision (test-build-isolation.R).
# All series and values are synthetic.

# BZ-1. The window refuses a root whose production path is not a regular file
# unless its target lies in that root's database/ directory. These fixtures
# keep their candidates in temporary files, so the root they name carries a
# placeholder production file: a regular file the candidates are not.
with_production_placeholder <- function(root) {
  dir.create(file.path(root, "config"), recursive = TRUE, showWarnings = FALSE)
  if (!file.exists(file.path(root, "config", "source_registry.csv"))) file.copy(
    file.path(project_test_root, "config", "source_registry.csv"), file.path(root, "config")
  )
  dir.create(file.path(root, "database"), showWarnings = FALSE)
  file.create(production_database_path(root))
  root
}
window_root <- with_production_placeholder(tempfile("window_root_"))

pointer_fixture <- function(env = parent.frame(), reviewed = TRUE,
                            periods = as.Date("2024-01-31"), path = NULL) {
  if (is.null(path)) path <- withr::local_tempfile(fileext = ".duckdb", .local_envir = env)
  con <- DBI::dbConnect(duckdb::duckdb(), path)
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE), envir = env)
  initialize_database(con, project_test_root)
  vintage <- function(vintage_id, release_id, publication_date, vintage_sk) {
    DBI::dbWriteTable(con, "source_files", tibble::tibble(
      vintage_id = vintage_id, first_ingested_release_id = release_id, source_id = "fixture",
      source_label = "Fixture", publisher = "Fixture", source_format = "xlsx",
      source_file = paste0(vintage_id, ".xlsx"), source_path = NA_character_,
      archive_path = NA_character_, sha256 = vintage_id, size_bytes = 1,
      publication_date = as.Date(publication_date), publication_date_source = "filename",
      first_ingested_at = Sys.time(), ingestion_status = "completed", vintage_sk = vintage_sk
    ), append = TRUE)
    DBI::dbWriteTable(con, "release_sources", tibble::tibble(
      release_id = release_id, source_id = "fixture", vintage_id = vintage_id
    ), append = TRUE)
  }
  # The published product holds an earlier vintage that does not carry the
  # series at all; the candidate is the first release in which it appears.
  vintage("fixture:v0", "release:published", "2025-12-15", 1L)
  vintage("fixture:v1", "release:candidate", "2026-02-15", 2L)
  stage_release(con, "release:published", 1L)
  publish_test_release(con, "release:published", "accepted")
  stage_release(con, "release:candidate", 1L)
  # CA-1. The window opens only on a file that carries this run's open
  # ingestion attempt, as run_manifest_pipeline() leaves it before validation.
  open_ingestion_attempt(con, "attempt:fixture-candidate", "release:candidate", Sys.time(), 1L)

  DBI::dbWriteTable(con, "dim_series", tibble::tibble(
    series_id = "fixture:series", source_id = "fixture",
    label = "Saldo a fin de periodo - Serie Original", unit = "index", scale = "units",
    frequency = "monthly", first_vintage_id = "fixture:v1", series_grain = "scalar_series",
    unit_code = "INDEX", scale_multiplier = 1, price_base_year = "2020",
    stock_flow = "stock", nominal_real = "real", seasonal_adjustment = "not_adjusted",
    transformation = "index", valuation = "not_applicable",
    semantic_status = "documented_series", series_sk = 1L
  ), append = TRUE)
  # Derived, not reviewed: what the gate has to refuse on the research surface.
  DBI::dbWriteTable(con, "series_semantic_evidence", tibble::tibble(
    series_id = "fixture:series",
    field = c("unit_code", "scale_multiplier", "stock_flow", "nominal_real",
              "seasonal_adjustment", "transformation", "valuation"),
    value = c("INDEX", "1", "stock", "real", "not_adjusted", "index", "not_applicable"),
    basis = "published_label",
    evidence = "The published label reads 'Saldo a fin de periodo - Serie Original'.",
    derived_at = Sys.time()
  ), append = TRUE)
  DBI::dbWriteTable(con, "fact_series_events", tibble::tibble(
    series_id = "fixture:series", period = periods, value = seq_along(periods),
    vintage_id = "fixture:v1", publication_date = as.Date("2026-02-15"), is_deleted = FALSE,
    source_file = "fixture:v1.xlsx", series_sk = 1L, vintage_sk = 2L
  ), append = TRUE)
  DBI::dbWriteTable(con, "documented_series_snapshot", tibble::tibble(
    vintage_id = "fixture:v1", series_id = "fixture:series", period = periods,
    source_id = "fixture", source_sheet = "Hoja", value = seq_along(periods)
  ), append = TRUE)
  DBI::dbWriteTable(con, "table_status", tibble::tibble(
    source_id = "fixture", source_sheet = "Hoja", status = "validated",
    reviewed_by = "fixture economist", reviewed_at = as.Date("2026-01-01"),
    evidence_uri = "https://example.invalid/evidence", note = "fixture"
  ), append = TRUE)
  if (reviewed) DBI::dbWriteTable(con, "series_review", tibble::tibble(
    series_id = "fixture:series",
    definition = "Indice de precios al consumidor, nivel general, base diciembre 2020 = 100.",
    definition_evidence_uri = "https://example.invalid/anexo",
    source_semantics = "Hoja, fila 'Nivel general'", frequency = "monthly",
    reference_period_convention = "calendar month, dated at month end",
    timing_basis = "end_of_period", stock_flow = "stock", unit_code = "INDEX",
    scale_multiplier = 1, currency = "PYG", valuation = "not_applicable",
    nominal_real = "real", price_base_year = "2020", seasonal_adjustment = "not_adjusted",
    transformation = "index", hierarchy_role = "total", parent_series_id = NA_character_,
    methodology_regime_id = NA_character_, comparability = "comparable",
    availability_convention = "published within 10 days of month end",
    reviewed_by = "fixture economist", reviewed_at = as.Date("2026-01-01")
  ), append = TRUE)
  create_series_views(con)
  create_semantic_views(con)
  create_domain_views(con)
  create_table_status_views(con)
  create_mart_views(con)
  con
}

pointer_snapshot <- function(con) DBI::dbGetQuery(con, paste(
  "SELECT data_release_id, source_bundle_id, CAST(promoted_at AS VARCHAR) AS promoted_at,",
  "promoted_by FROM audit.active_data_release"
))

candidate_flags <- function(con, severity = c("error", "warning")) DBI::dbGetQuery(con, paste0(
  "SELECT check_name FROM audit.quality_flags WHERE release_id = 'release:candidate'",
  " AND severity IN (", paste(vapply(severity, sql_string, character(1)), collapse = ","), ")"
))$check_name

testthat::test_that("the fixture's series is visible only through the candidate", {
  con <- pointer_fixture()
  testthat::expect_equal(
    DBI::dbGetQuery(con, "SELECT count(*) AS n FROM marts.v_research_series")$n[[1]], 0L
  )
  seen <- with_candidate_release_pointer(con, "release:candidate", DBI::dbGetQuery(
    con, "SELECT count(*) AS n FROM marts.v_research_series"
  )$n[[1]], root = window_root)
  testthat::expect_equal(seen, 1L)
})

testthat::test_that("RZ-4: a series entering in the candidate without reviewed evidence blocks", {
  con <- pointer_fixture()
  with_candidate_release_pointer(
    con, "release:candidate", validate_research_eligibility_metadata(con, "release:candidate"), root = window_root
  )
  testthat::expect_true("research_series_evidence_not_reviewed" %in% candidate_flags(con, "error"))
})

testthat::test_that("RZ-3: mixed conventions on a series first eligible in the candidate block", {
  con <- pointer_fixture(periods = as.Date(c("2024-01-31", "2024-02-01", "2024-03-31")))
  with_candidate_release_pointer(
    con, "release:candidate", validate_temporal_contract(con, "release:candidate"), root = window_root
  )
  testthat::expect_true(
    "temporal_convention_mixed_on_research_series" %in% candidate_flags(con, "error")
  )
})

testthat::test_that("RZ-5: a projection carried only by the candidate is attributed to it", {
  con <- pointer_fixture(periods = as.Date(c("2024-01-31", "2026-06-30")))
  with_candidate_release_pointer(
    con, "release:candidate", validate_observation_status_exposure(con, "release:candidate"), root = window_root
  )
  testthat::expect_true(
    "publisher_statement_contains_projections" %in% candidate_flags(con, "warning")
  )
})

testthat::test_that("RZ-5: a projection leaking into the realized view only in the candidate blocks", {
  con <- pointer_fixture(periods = as.Date(c("2024-01-31", "2026-06-30")))
  # A defective realized view: the contract says it filters projections out.
  DBI::dbExecute(con, paste(
    "CREATE OR REPLACE VIEW main.v_series_latest AS",
    "SELECT * FROM main.v_publisher_statement_latest"
  ))
  with_candidate_release_pointer(
    con, "release:candidate", validate_observation_status_exposure(con, "release:candidate"), root = window_root
  )
  testthat::expect_true("projections_in_realized_view" %in% candidate_flags(con, "error"))
})

# RZ-6, one representative per family of validate_platform_contracts. The panel
# inputs are synthetic stand-ins with the published-view filter, so the family
# is exercised without a publisher workbook.
platform_fixture <- function(con) {
  apply_source_provenance(con, project_test_root)
  apply_platform_contracts(con, project_test_root, "build:pointer-fixture")
  create_canonical_views(con)
  create_mart_views(con)
  DBI::dbWriteTable(con, "fixture_eeff", tibble::tibble(
    vintage_id = c("fixture:v0", "fixture:v1", "fixture:v1"), source_id = "banks_eeff",
    source_sheet = "Hoja", source_file = "fixture.xlsx",
    fecha = as.POSIXct("2024-01-31", tz = "UTC"), entity_id = "bank:1", short_name = "Bank",
    statement_item_id = "item:1", semantic_classification = NA_character_,
    semantic_rubro = NA_character_, semantic_sub_rubro = NA_character_,
    codigo_moneda = "6900", currency_of_origin = "PYG", unit_currency = "PYG",
    economic_currency = "PYG", importe = c(1, 2, 3), source_row = c(1, 1, 2)
  ))
  for (view in c("v_banks_eeff_documented", "v_financial_eeff_documented")) DBI::dbExecute(
    con, paste0(
      "CREATE OR REPLACE VIEW main.", view, " AS SELECT * FROM main.fixture_eeff WHERE ",
      if (identical(view, "v_banks_eeff_documented")) "TRUE" else "FALSE",
      " AND vintage_id IN (SELECT rs.vintage_id FROM audit.release_sources rs",
      " JOIN audit.active_data_release a ON a.source_bundle_id = rs.release_id)"
    )
  )
  create_research_views(con)
}

testthat::test_that("RZ-6: EEFF row conservation is judged on the candidate's panel", {
  con <- pointer_fixture()
  platform_fixture(con)
  with_candidate_release_pointer(
    con, "release:candidate", validate_platform_contracts(con, "release:candidate", project_test_root), root = window_root
  )
  testthat::expect_true("research_entity_panel_row_loss" %in% candidate_flags(con, "error"))
})

testthat::test_that("RZ-6: the catalogue and exploration controls see the candidate population", {
  con <- pointer_fixture()
  platform_fixture(con)
  # A catalogue with one profile that is not the candidate's series. Under the
  # published pointer it reconciles -- one dimension row, one profile, no current
  # observation -- and under the candidate the new observation is an orphan.
  DBI::dbExecute(con, "CREATE SCHEMA IF NOT EXISTS catalog")
  DBI::dbExecute(con, "CREATE SCHEMA IF NOT EXISTS explore")
  DBI::dbExecute(con, paste(
    "CREATE OR REPLACE VIEW catalog.series AS SELECT 'fixture:other' AS candidate_id,",
    "'fixture' AS source_id, 'exploratory_structurally_valid' AS validation_tier,",
    "'ok' AS status_code, '' AS concise_warning, '' AS warning_codes,",
    "'profile' AS profile_interface, 'discovery_only' AS primary_review_category,",
    "'rule' AS classification_basis, 'rule' AS classification_rule_id,",
    "'admitted' AS catalog_admission_status, 'eligible_scalar' AS explore_admission_status,",
    "'not_admitted' AS research_admission_status, 'pending' AS semantic_review_status,",
    "'pending' AS provenance_review_status, 'reconciled' AS parser_reconciliation_status,",
    "'current' AS current_observation_availability, 'scalar_series' AS data_structure,",
    "'monthly' AS frequency, 'semantic' AS identity_stability, 0 AS observation_count,",
    "0 AS non_missing_observation_count, 0 AS warning_count, 0 AS invalid_lineage_rows,",
    "0 AS ambiguous_lineage_rows, 'none' AS coordinate_lineage_status,",
    "0 AS coordinate_lineage_rows, 1 AS source_sheet_count, NULL::VARCHAR AS source_sheet"
  ))
  for (sql in c(
    "CREATE OR REPLACE VIEW catalog.datasets AS SELECT * FROM canonical.dataset_catalog",
    paste("CREATE OR REPLACE VIEW catalog.series_warnings AS SELECT NULL::VARCHAR AS",
          "warning_code, NULL::VARCHAR AS warning WHERE FALSE"),
    paste("CREATE OR REPLACE VIEW explore.observations AS SELECT NULL::VARCHAR candidate_id,",
          "NULL::DATE reference_period_start, NULL::DATE reference_period_end, NULL::DOUBLE AS value,",
          "NULL::VARCHAR observation_status, NULL::VARCHAR validation_tier, NULL::VARCHAR status_code,",
          "NULL::VARCHAR concise_warning, NULL::VARCHAR warning_codes, NULL::VARCHAR vintage_id,",
          "NULL::VARCHAR source_id, NULL::VARCHAR worksheet_lineage_correction_reason WHERE FALSE"),
    "CREATE OR REPLACE VIEW explore.events AS SELECT 1 AS x WHERE FALSE",
    "CREATE OR REPLACE VIEW explore.panel_observations AS SELECT 1 AS x WHERE FALSE",
    "CREATE OR REPLACE VIEW explore.curve_observations AS SELECT 1 AS x WHERE FALSE"
  )) DBI::dbExecute(con, sql)
  validate_platform_contracts(con, "release:published", project_test_root)
  published <- DBI::dbGetQuery(con, paste(
    "SELECT check_name FROM audit.quality_flags WHERE release_id = 'release:published'",
    "AND check_name = 'candidate_catalogue_not_reconciled'"
  ))$check_name
  testthat::expect_length(published, 0L)
  with_candidate_release_pointer(
    con, "release:candidate", validate_platform_contracts(con, "release:candidate", project_test_root), root = window_root
  )
  testthat::expect_true("candidate_catalogue_not_reconciled" %in% candidate_flags(con, "error"))
})

# The invariants of the provisional pointer itself.
testthat::test_that("the real pointer is restored exactly and the provisional decision vanishes", {
  con <- pointer_fixture()
  before <- pointer_snapshot(con)
  decisions <- DBI::dbGetQuery(con, "SELECT * FROM audit.data_releases ORDER BY 1")
  inside <- with_candidate_release_pointer(con, "release:candidate", pointer_snapshot(con), root = window_root)
  testthat::expect_equal(inside$source_bundle_id, "release:candidate")
  testthat::expect_identical(pointer_snapshot(con), before)
  testthat::expect_identical(DBI::dbGetQuery(con, "SELECT * FROM audit.data_releases ORDER BY 1"), decisions)
  testthat::expect_false(project_transaction_open(con))
})

testthat::test_that("an error inside the window rolls the pointer back and propagates", {
  con <- pointer_fixture()
  before <- pointer_snapshot(con)
  testthat::expect_error(
    with_candidate_release_pointer(con, "release:candidate", stop("validation crashed"), root = window_root),
    "validation crashed"
  )
  testthat::expect_identical(pointer_snapshot(con), before)
  testthat::expect_false(project_transaction_open(con))
  testthat::expect_equal(DBI::dbGetQuery(con, paste(
    "SELECT count(*) AS n FROM audit.data_releases WHERE status NOT IN ('accepted','blocked')"
  ))$n[[1]], 0L)
})

testthat::test_that("the provisional pointer lives in the candidate copy only", {
  published <- withr::local_tempfile(fileext = ".duckdb")
  candidate <- withr::local_tempfile(fileext = ".duckdb")
  build <- function() {
    pointer_fixture(path = published)
    invisible(NULL)
  }
  build()
  before <- digest::digest(file = published, algo = "sha256")
  file.copy(published, candidate)
  writer <- DBI::dbConnect(duckdb::duckdb(), candidate)
  withr::defer(DBI::dbDisconnect(writer, shutdown = TRUE))
  seen <- with_candidate_release_pointer(writer, "release:candidate", {
    reader <- DBI::dbConnect(duckdb::duckdb(), published, read_only = TRUE)
    seen_now <- list(
      writer = pointer_snapshot(writer)$source_bundle_id,
      reader = pointer_snapshot(reader)$source_bundle_id,
      reader_research = DBI::dbGetQuery(
        reader, "SELECT count(*) AS n FROM marts.v_research_series"
      )$n[[1]]
    )
    DBI::dbDisconnect(reader, shutdown = TRUE)
    seen_now
  }, root = window_root)
  testthat::expect_equal(seen$writer, "release:candidate")
  testthat::expect_equal(seen$reader, "release:published")
  testthat::expect_equal(seen$reader_research, 0L)
  testthat::expect_identical(digest::digest(file = published, algo = "sha256"), before)
})

testthat::test_that("a blocked candidate leaves the previously accepted product active", {
  con <- pointer_fixture(reviewed = TRUE)
  platform_fixture(con)
  before <- pointer_snapshot(con)
  root <- withr::local_tempdir()
  dir.create(file.path(root, "outputs"))
  file.copy(file.path(project_test_root, "config"), root, recursive = TRUE)
  file.copy(file.path(project_test_root, "docs"), root, recursive = TRUE)
  with_production_placeholder(root)
  manifest <- tibble::tibble(vintage_id = "fixture:v1", source_id = "fixture")
  validate_database(con, manifest, "release:candidate", root, db_path = NULL)
  errors <- candidate_flags(con, "error")
  # The candidate-only series reached validation through the provisional
  # pointer and was refused there, so the build is blocked by it...
  testthat::expect_true("research_series_evidence_not_reviewed" %in% errors)
  record_data_release_decision(
    con, "release:candidate", "build:candidate", NA_character_, 1L, "blocked",
    length(errors), 0L
  )
  # ...and the pointer is the one that was there before validation began.
  testthat::expect_identical(pointer_snapshot(con), before)
  testthat::expect_false(project_transaction_open(con))
  testthat::expect_error(promote_data_release(con, "build:candidate", "release:candidate"),
                         "must not be promoted")
  testthat::expect_identical(pointer_snapshot(con), before)
})

# BK-1. The release gate's mart checks and the statistical screens read views
# filtered by the pointer, so they too have to judge the candidate.
candidate_root <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(root, "outputs"))
  file.copy(file.path(project_test_root, "config"), root, recursive = TRUE)
  file.copy(file.path(project_test_root, "docs"), root, recursive = TRUE)
  with_production_placeholder(root)
}

testthat::test_that("BK-1: the release gate judges the candidate's marts", {
  con <- pointer_fixture(reviewed = TRUE)
  platform_fixture(con)
  # A defective research mart: it follows the pointer but no longer filters on
  # worksheet review, so it exposes rows only once the candidate is current.
  DBI::dbExecute(con, paste(
    "CREATE OR REPLACE VIEW main.v_mart_fixture_leak AS SELECT series_id, period, vintage_id,",
    "'provisional' AS review_status, 'balanced' AS reconciliation_status",
    "FROM canonical.fact_series_events WHERE vintage_id IN (", accepted_release_vintages_sql(), ")"
  ))
  validate_database(con, tibble::tibble(vintage_id = "fixture:v1", source_id = "fixture"),
                    "release:candidate", candidate_root(), db_path = NULL)
  testthat::expect_true("mart_exposes_unvalidated_rows" %in% candidate_flags(con, "error"))
})

# BK-2. Whatever transaction surrounds the window or is closed inside it, the
# pointer the window found is the one it leaves. (That a provisional pointer
# that does reach disk cannot reach production is tested at the promotion
# boundary, in test-build-isolation.R.)
# BV-3. Inside a caller's transaction, a rollback by code in the window would
# discard the flags already raised and send later queries back to the
# predecessor, and the exact restore would still pass. So the window refuses
# to open inside one -- project-registered or bare -- and writes nothing.
testthat::test_that("BV-3: the window refuses to open inside a caller's transaction", {
  con <- pointer_fixture()
  before <- pointer_snapshot(con)
  decisions <- DBI::dbGetQuery(con, "SELECT * FROM audit.data_releases ORDER BY 1")
  opens <- list(
    project = list(begin = project_begin_transaction, end = project_rollback_transaction),
    bare = list(begin = DBI::dbBegin, end = DBI::dbRollback)
  )
  for (open in opens) {
    open$begin(con)
    ran <- FALSE
    testthat::expect_error(
      with_candidate_release_pointer(con, "release:candidate", ran <- TRUE, root = window_root),
      "transaction is already open"
    )
    testthat::expect_false(ran)
    open$end(con)
    testthat::expect_identical(pointer_snapshot(con), before)
    testthat::expect_identical(DBI::dbGetQuery(con, "SELECT * FROM audit.data_releases ORDER BY 1"), decisions)
  }
  # Outside a transaction the window still opens on the same connection.
  testthat::expect_equal(with_candidate_release_pointer(
    con, "release:candidate", pointer_snapshot(con)$source_bundle_id, root = window_root
  ), "release:candidate")
})

# BV-4. A decision row that merely shares the provisional ID is someone else's:
# the window refuses before inserting, and its cleanup never deletes it.
testthat::test_that("BV-4: a colliding decision ID is refused and left in place", {
  con <- pointer_fixture()
  record_data_release_decision(
    con, "release:candidate", "provisional:release:candidate", NA_character_, 30L,
    "blocked", 1L, 0L, "fixture"
  )
  before <- pointer_snapshot(con)
  decisions <- DBI::dbGetQuery(con, "SELECT * FROM audit.data_releases ORDER BY 1")
  ran <- FALSE
  testthat::expect_error(
    with_candidate_release_pointer(con, "release:candidate", ran <- TRUE, root = window_root),
    "already carries a decision"
  )
  testthat::expect_false(ran)
  testthat::expect_identical(pointer_snapshot(con), before)
  testthat::expect_identical(DBI::dbGetQuery(con, "SELECT * FROM audit.data_releases ORDER BY 1"), decisions)
})

testthat::test_that("BK-2: a commit inside the window cannot leave the provisional pointer", {
  con <- pointer_fixture()
  before <- pointer_snapshot(con)
  decisions <- DBI::dbGetQuery(con, "SELECT * FROM audit.data_releases ORDER BY 1")
  testthat::expect_error(with_candidate_release_pointer(con, "release:candidate", {
    project_begin_transaction(con)
    project_commit_transaction(con)
    DBI::dbBegin(con)
    DBI::dbCommit(con)
    stop("validation crashed after committing")
  }, root = window_root), "after committing")
  testthat::expect_identical(pointer_snapshot(con), before)
  testthat::expect_identical(DBI::dbGetQuery(con, "SELECT * FROM audit.data_releases ORDER BY 1"), decisions)
  testthat::expect_false(project_transaction_open(con))
  # And the connection is usable afterwards: the window left no state behind.
  testthat::expect_equal(with_candidate_release_pointer(
    con, "release:candidate", pointer_snapshot(con)$source_bundle_id, root = window_root
  ), "release:candidate")
})

testthat::test_that("BK-2: the window leaves no table behind and none is reported unassigned", {
  con <- pointer_fixture(reviewed = TRUE)
  platform_fixture(con)
  tables <- function() DBI::dbGetQuery(con, "SELECT schema_name, table_name FROM duckdb_tables() ORDER BY 1, 2")
  outside <- tables()
  testthat::expect_identical(with_candidate_release_pointer(con, "release:candidate", tables(), root = window_root), outside)
  validate_database(con, tibble::tibble(vintage_id = "fixture:v1", source_id = "fixture"),
                    "release:candidate", candidate_root(), db_path = NULL)
  detail <- DBI::dbGetQuery(con, paste(
    "SELECT detail FROM audit.quality_flags WHERE release_id = 'release:candidate'",
    "AND check_name = 'storage_layer_unassigned'"
  ))$detail
  testthat::expect_false(any(grepl("candidate_pointer_saved", detail, fixed = TRUE)))
})

testthat::test_that("BK-1: the statistical screens judge the candidate", {
  con <- pointer_fixture(periods = as.Date(c("2024-01-31", "2024-03-31")))
  before <- pointer_snapshot(con)
  run_quality_screens(con, "release:candidate", candidate_root())
  testthat::expect_true("regular_period_gaps" %in% candidate_flags(con, "warning"))
  testthat::expect_identical(pointer_snapshot(con), before)
})

# BW-3. A provisional pointer found on disk re-entered the window without the
# transaction check, so the body ran inside a caller's transaction; and a body
# that opened a transaction and failed left the restore inside it, for a later
# rollback to undo.
testthat::test_that("BW-3: re-entry is checked for a transaction and must own the window", {
  con <- pointer_fixture()
  before <- pointer_snapshot(con)
  ran <- FALSE
  testthat::expect_error(with_candidate_release_pointer(con, "release:candidate", {
    DBI::dbBegin(con)
    tryCatch(
      with_candidate_release_pointer(con, "release:candidate", ran <- TRUE, root = window_root),
      finally = DBI::dbRollback(con)
    )
  }, root = window_root), "outside any transaction")
  testthat::expect_false(ran)
  testthat::expect_identical(pointer_snapshot(con), before)
  # A provisional pointer that no open window owns -- left by a window that
  # never restored -- is refused rather than re-entered.
  DBI::dbExecute(con, paste(
    "INSERT INTO audit.data_releases (data_release_id, source_bundle_id, build_id, status,",
    "decided_at, decided_by) VALUES ('provisional:release:candidate', 'release:candidate',",
    "'provisional:release:candidate', 'provisional', current_timestamp,",
    "'provisional_candidate_validation')"
  ))
  DBI::dbExecute(con, "DELETE FROM audit.active_data_release")
  DBI::dbExecute(con, paste(
    "INSERT INTO audit.active_data_release VALUES (TRUE, 'provisional:release:candidate',",
    "'release:candidate', current_timestamp, 'provisional_candidate_validation')"
  ))
  testthat::expect_error(
    with_candidate_release_pointer(con, "release:candidate", ran <- TRUE, root = window_root),
    "no open validation window"
  )
  testthat::expect_false(ran)
})

testthat::test_that("BW-3: a transaction the body leaves open is rolled back before the restore", {
  con <- pointer_fixture()
  before <- pointer_snapshot(con)
  decisions <- DBI::dbGetQuery(con, "SELECT * FROM audit.data_releases ORDER BY 1")
  testthat::expect_error(with_candidate_release_pointer(con, "release:candidate", {
    DBI::dbBegin(con)
    stop("validation failed inside its own transaction")
  }, root = window_root), "inside its own transaction")
  # Whatever the caller does with the connection next, the restore holds.
  try(DBI::dbExecute(con, "ROLLBACK"), silent = TRUE)
  testthat::expect_identical(pointer_snapshot(con), before)
  testthat::expect_identical(DBI::dbGetQuery(con, "SELECT * FROM audit.data_releases ORDER BY 1"), decisions)
  # On success with a transaction left open, the same, and the run is stopped.
  testthat::expect_error(with_candidate_release_pointer(con, "release:candidate", {
    DBI::dbBegin(con)
    TRUE
  }, root = window_root), "left a transaction open")
  try(DBI::dbExecute(con, "ROLLBACK"), silent = TRUE)
  testthat::expect_identical(pointer_snapshot(con), before)
  testthat::expect_identical(DBI::dbGetQuery(con, "SELECT * FROM audit.data_releases ORDER BY 1"), decisions)
})
