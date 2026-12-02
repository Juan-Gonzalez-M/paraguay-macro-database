# Build isolation: a failed build must not mutate the published rows.
#
# The earlier isolation test asserts that a blocked build cannot move
# the pointer, and that the release-wide transaction rolls back. Both pass. The
# point is that neither is the question:
#
#   "the difference between 'the pointer did not move' and 'the rows exposed by
#    the pointer did not mutate.'"
#
# Nothing was testing the second, because nothing could: the run and the
# published database were the same file, and per-source work commits long before
# the decision exists. So the test that settles it is the one written out
# here, steps 1 to 6 -- publish a value, start a second build against the same
# bundle, have it replace that value, fail it after the source commit, and assert
# the published value is untouched while the failed build remains inspectable.
#
# The pipeline is injected rather than run for real. That is deliberate: the
# adversarial half of this test is "a build that mutates the same vintage and
# then dies", which no real 22-source run performs on request, and a stub can do
# it in milliseconds and deterministically. test-full-pipeline-smoke.R covers
# that the real pipeline runs; this covers that a failed one cannot reach the
# published bytes.

# A published database holding one series whose current value is 1.
published_fixture_database <- function(path, value = 1) {
  con <- DBI::dbConnect(duckdb::duckdb(), path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  initialize_database(con, project_test_root)
  release <- "release:bundle-x"
  DBI::dbExecute(con, "DELETE FROM audit.releases")
  DBI::dbExecute(con, "DELETE FROM audit.release_sources")
  DBI::dbExecute(con, "DELETE FROM audit.data_releases")
  DBI::dbExecute(con, "DELETE FROM audit.active_data_release")
  DBI::dbWriteTable(con, "release_sources", tibble::tibble(
    release_id = release, source_id = "fixture", vintage_id = "fixture:v1"
  ), append = TRUE)
  DBI::dbWriteTable(con, "source_files", tibble::tibble(
    vintage_id = "fixture:v1", first_ingested_release_id = release, source_id = "fixture",
    source_label = "Fixture", publisher = "Fixture", source_format = "xlsx",
    source_file = "fixture.xlsx", source_path = NA_character_, archive_path = NA_character_,
    sha256 = "aa", size_bytes = 1, publication_date = as.Date("2024-02-15"),
    publication_date_source = "filename", first_ingested_at = Sys.time(),
    ingestion_status = "completed", vintage_sk = 1L
  ), append = TRUE)
  DBI::dbWriteTable(con, "dim_series", tibble::tibble(
    series_id = "fixture:series", source_id = "fixture", label = "Fixture series",
    unit = "index", scale = "units", frequency = "monthly",
    first_vintage_id = "fixture:v1", series_grain = "scalar_series",
    unit_code = "INDEX", scale_multiplier = 1, series_sk = 1L
  ), append = TRUE)
  DBI::dbWriteTable(con, "fact_series_events", tibble::tibble(
    series_id = "fixture:series", period = as.Date("2024-01-31"), value = value,
    vintage_id = "fixture:v1", publication_date = as.Date("2024-02-15"),
    is_deleted = FALSE, source_file = "fixture.xlsx", series_sk = 1L, vintage_sk = 1L
  ), append = TRUE)
  build_id <- publish_test_release(con, release, "accepted")
  create_series_views(con)
  list(release_id = release, build_id = build_id)
}

published_value <- function(path) {
  con <- DBI::dbConnect(duckdb::duckdb(), path, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbGetQuery(con, "SELECT value FROM main.v_series_latest")$value
}

# Build B: it replaces the value of the very vintage build A published -- the
# same DELETE-and-rewrite the real per-source path performs at
# scripts/03_curate_expanded.R:508 -- and commits it, exactly as
# run_manifest_pipeline() commits each source before the product decision exists.
mutating_pipeline <- function(decision, new_value = 999) {
  force(decision); force(new_value)
  function(root, registry, manifest, resolution_issues = tibble::tibble(),
           db_path = NULL, artifact_path = db_path, ...) {
    # The project search path, or an unqualified write lands in main and the
    # decision the promotion reads for is never recorded -- which is how this
    # stub failed the first time it ran.
    con <- connect_project_database(db_path)
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    DBI::dbExecute(con, paste0(
      "UPDATE canonical.fact_series_events SET value = ", new_value,
      " WHERE vintage_id = 'fixture:v1'"
    ))
    build_id <- "build:rebuild-of-bundle-x"
    record_data_release_decision(
      con, "release:bundle-x", build_id, "attempt:test", 33L, decision,
      if (identical(decision, "blocked")) 1L else 0L, 0L, "fixture"
    )
    DBI::dbExecute(con, "DELETE FROM audit.ingestion_run_attempts WHERE attempt_id='attempt:test'")
    DBI::dbWriteTable(con, "ingestion_run_attempts", tibble::tibble(
      attempt_id = "attempt:test", release_id = "release:bundle-x",
      started_at = Sys.time(), finished_at = Sys.time(), status = "completed",
      source_count = 1L,
      error_count = if (identical(decision, "blocked")) 1L else 0L,
      warning_count = 0L, build_id = build_id
    ), append = TRUE)
    if (identical(decision, "accepted")) {
      promote_data_release(con, build_id, "release:bundle-x", "fixture")
    }
    record_distribution_artifact(
      con, db_path, build_id, build_id, 33L, artifact_path = artifact_path
    )
    list(
      release_id = "release:bundle-x", database = db_path, build_id = build_id,
      data_release_id = build_id, decision = decision, attempt_id = "attempt:test",
      status = if (identical(decision, "blocked")) "release_blocked" else "completed"
    )
  }
}

isolation_root <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  ensure_dirs(root)
  # A project root carries the source registry; the guards check for it.
  dir.create(file.path(root, "config"))
  file.copy(file.path(project_test_root, "config", "source_registry.csv"), file.path(root, "config"))
  root
}

testthat::test_that("a blocked same-bundle rebuild cannot change one published byte", {
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  published_fixture_database(production, value = 1)

  # Steps 1 and 2 of the regression: build A is published with value 1.
  testthat::expect_equal(published_value(production), 1)
  before <- digest::digest(file = production, algo = "sha256")

  # Steps 3 and 4: build B replaces that value with 999 and then fails.
  result <- run_isolated_update(
    root, tibble::tibble(), tibble::tibble(),
    pipeline = mutating_pipeline("blocked", 999)
  )

  # Step 5. Not "the pointer did not move" and not "the row count is the same":
  # the value, and then the bytes of the whole file.
  testthat::expect_false(result$published)
  testthat::expect_equal(published_value(production), 1)
  testthat::expect_identical(digest::digest(file = production, algo = "sha256"), before)

  # Step 6, and the reason this test cannot pass vacuously: build B really did
  # write 999, and it is still there to be inspected. A wrapper that silently
  # skipped the build would satisfy step 5 and fail here.
  #
  # Note *which* interface returns it. `v_series_latest` is the release-filtered
  # one, and inside the candidate it returns 999 -- because the mutated row
  # belongs to a vintage of the bundle the candidate's own pointer names, which
  # is precisely the defect being guarded against. The two files answer the same
  # query differently, and that is the whole of the repair: the boundary that
  # could not be drawn inside one database is the file.
  testthat::expect_true(file.exists(result$candidate))
  testthat::expect_equal(published_value(result$candidate), 999)
  testthat::expect_equal(published_value(production), 1)
})

testthat::test_that("an accepted rebuild is swapped in and the build it replaced is retained", {
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  published_fixture_database(production, value = 1)
  before <- digest::digest(file = production, algo = "sha256")

  result <- run_isolated_update(
    root, tibble::tibble(), tibble::tibble(),
    pipeline = mutating_pipeline("accepted", 999)
  )

  testthat::expect_true(result$published)
  testthat::expect_equal(published_value(production), 999)
  # The previous database is not discarded by the swap; it is the rollback path
  # the operations manual now documents.
  testthat::expect_true(file.exists(result$swapped_from))
  testthat::expect_identical(
    digest::digest(file = result$swapped_from, algo = "sha256"), before
  )
  testthat::expect_equal(published_value(result$swapped_from), 1)
  # And no candidate is left behind for the next run to trip over.
  testthat::expect_equal(
    length(list.files(file.path(root, "database", "candidates"), pattern = "^candidate_")), 0L
  )
})

testthat::test_that("an accepted review candidate is retained without publishing", {
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  published_fixture_database(production, value = 1)
  before <- digest::digest(file = production, algo = "sha256")

  result <- run_isolated_update(
    root, tibble::tibble(), tibble::tibble(),
    pipeline = mutating_pipeline("accepted", 999), publish = FALSE
  )

  testthat::expect_false(result$published)
  testthat::expect_true(file.exists(result$candidate))
  testthat::expect_match(basename(result$candidate), "^accepted_for_review_")
  testthat::expect_identical(digest::digest(file = production, algo = "sha256"), before)
  testthat::expect_equal(published_value(production), 1)
  testthat::expect_equal(published_value(result$candidate), 999)
  con <- connect_project_database(result$candidate, read_only = TRUE)
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE))
  testthat::expect_equal(
    DBI::dbGetQuery(con, "SELECT data_release_id FROM audit.active_data_release")$data_release_id,
    result$build_id
  )
  artifact <- DBI::dbGetQuery(con, paste0(
    "SELECT artifact_path FROM audit.distribution_artifacts WHERE build_id = ",
    sql_string(result$build_id)
  ))
  testthat::expect_equal(nrow(artifact), 1L)
  testthat::expect_match(
    artifact$artifact_path,
    paste0("^candidates/", basename(result$candidate), "$"),
    perl = TRUE
  )
  testthat::expect_false(any(grepl("paraguay_macro_pilot", artifact$artifact_path)))
})

retained_fixture <- function(root) {
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  published_fixture_database(production, value = 1)
  incumbent_sha256 <- file_sha256(production)
  retained <- run_isolated_update(
    root, tibble::tibble(), tibble::tibble(),
    pipeline = mutating_pipeline("accepted", 999), publish = FALSE
  )
  list(
    production = production, candidate = retained$candidate,
    candidate_sha256 = file_sha256(retained$candidate),
    candidate_bytes = unname(file.info(retained$candidate)$size),
    incumbent_sha256 = incumbent_sha256, build_id = retained$build_id
  )
}

promote_retained_fixture <- function(root, fixture, ...) {
  promote_retained_candidate(
    root = root, candidate = fixture$candidate,
    expected_sha256 = fixture$candidate_sha256,
    expected_bytes = fixture$candidate_bytes,
    expected_production_sha256 = fixture$incumbent_sha256,
    expected_build_id = fixture$build_id,
    expected_source_bundle_id = "release:bundle-x",
    expected_attempt_id = "attempt:test", expected_schema_version = 33L,
    expected_canonical_facts = 1L, expected_canonical_series = 1L, ...
  )
}

testthat::test_that("a retained accepted candidate uses the governed atomic publisher", {
  root <- isolation_root()
  fixture <- retained_fixture(root)
  source_before <- file_sha256(fixture$candidate)

  result <- promote_retained_fixture(root, fixture)

  testthat::expect_true(result$published)
  testthat::expect_equal(published_value(fixture$production), 999)
  testthat::expect_identical(file_sha256(fixture$production), fixture$candidate_sha256)
  testthat::expect_true(file.exists(fixture$candidate))
  testthat::expect_identical(file_sha256(fixture$candidate), source_before)
  testthat::expect_true(file.exists(result$swapped_from))
  testthat::expect_identical(file_sha256(result$swapped_from), fixture$incumbent_sha256)
  testthat::expect_true(file.exists(result$promotion_record))
})

testthat::test_that("retained promotion rejects wrong candidate and incumbent hashes before swap", {
  root <- isolation_root()
  fixture <- retained_fixture(root)
  before <- file_sha256(fixture$production)

  wrong_candidate <- fixture
  wrong_candidate$candidate_sha256 <- paste0(strrep("0", 63), "1")
  testthat::expect_error(
    promote_retained_fixture(root, wrong_candidate), "candidate SHA-256 mismatch"
  )
  testthat::expect_identical(file_sha256(fixture$production), before)

  wrong_incumbent <- fixture
  wrong_incumbent$incumbent_sha256 <- paste0(strrep("f", 63), "e")
  testthat::expect_error(
    promote_retained_fixture(root, wrong_incumbent), "published database SHA-256 changed"
  )
  testthat::expect_identical(file_sha256(fixture$production), before)
})

testthat::test_that("retained promotion rejects an incomplete DuckDB candidate", {
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  published_fixture_database(production, value = 1)
  invalid <- file.path(root, "database", "candidates", "accepted_for_review_invalid.duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), invalid)
  DBI::dbExecute(con, "CREATE TABLE incomplete(x INTEGER)")
  DBI::dbDisconnect(con, shutdown = TRUE)
  before <- file_sha256(production)

  testthat::expect_error(promote_retained_candidate(
    root, invalid, file_sha256(invalid), unname(file.info(invalid)$size), before,
    "build:x", "release:x", "attempt:x", 43L
  ), "required audit table")
  testthat::expect_identical(file_sha256(production), before)
})

testthat::test_that("a failed post-promotion smoke test restores the incumbent", {
  root <- isolation_root()
  fixture <- retained_fixture(root)
  source_before <- file_sha256(fixture$candidate)

  testthat::expect_error(promote_retained_fixture(
    root, fixture, smoke_test = function(...) stop("simulated smoke failure")
  ), "incumbent was restored")
  testthat::expect_identical(file_sha256(fixture$production), fixture$incumbent_sha256)
  testthat::expect_true(file.exists(fixture$candidate))
  testthat::expect_identical(file_sha256(fixture$candidate), source_before)
  testthat::expect_false(file.exists(file.path(root, "database", ".swap_in_progress")))
})

testthat::test_that("repeating retained promotion refuses an already active candidate", {
  root <- isolation_root()
  fixture <- retained_fixture(root)
  promote_retained_fixture(root, fixture)
  active_sha256 <- file_sha256(fixture$production)

  testthat::expect_error(promote_retained_fixture(root, fixture), "already active")
  testthat::expect_identical(file_sha256(fixture$production), active_sha256)
})

testthat::test_that("an accepted candidate that publishes a different build is refused", {
  # The swap's own precondition. Renaming a file whose pointer names some other
  # build into place would publish exactly the mixture of two builds this
  # procedure exists to prevent, so it is checked rather than assumed.
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  published_fixture_database(production, value = 1)
  before <- digest::digest(file = production, algo = "sha256")

  lying_pipeline <- function(root, registry, manifest, resolution_issues = tibble::tibble(),
                             db_path = NULL, artifact_path = db_path, ...) {
    list(
      release_id = "release:bundle-x", database = db_path,
      build_id = "build:never-decided", data_release_id = "build:never-decided",
      decision = "accepted", status = "completed"
    )
  }
  testthat::expect_error(
    run_isolated_update(root, tibble::tibble(), tibble::tibble(), pipeline = lying_pipeline),
    "publishes .* but this run built"
  )
  testthat::expect_identical(digest::digest(file = production, algo = "sha256"), before)
})

testthat::test_that("a write-ahead log stops the run before anything is copied", {
  # A .wal beside the production file means the last writer did not check point,
  # so the bytes on disk are not the database. compact_database.R has refused to
  # copy in that state since schema 22; the update path now refuses too.
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  published_fixture_database(production, value = 1)
  writeLines("", paste0(production, ".wal"))
  ran <- FALSE
  testthat::expect_error(
    run_isolated_update(
      root, tibble::tibble(), tibble::tibble(),
      pipeline = function(...) { ran <<- TRUE; list(status = "completed") }
    ),
    "write-ahead log"
  )
  testthat::expect_false(ran)
  testthat::expect_equal(
    length(list.files(file.path(root, "database", "candidates"))), 0L
  )
})

testthat::test_that("a build that dies mid-pipeline leaves no candidate and no change", {
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  published_fixture_database(production, value = 1)
  before <- digest::digest(file = production, algo = "sha256")
  testthat::expect_error(
    run_isolated_update(
      root, tibble::tibble(), tibble::tibble(),
      pipeline = function(root, registry, manifest, resolution_issues = tibble::tibble(),
                          db_path = NULL, artifact_path = db_path, ...) {
        stop("the parser died", call. = FALSE)
      }
    ),
    "the parser died"
  )
  testthat::expect_identical(digest::digest(file = production, algo = "sha256"), before)
  testthat::expect_equal(
    length(list.files(file.path(root, "database", "candidates"))), 0L
  )
})

testthat::test_that("the update entry point publishes through the isolation wrapper", {
  # The same shape as the query-helper check in test-release-isolation.R,
  # and for the same reason: the guarantee is a property of how the entry point
  # calls the pipeline, and nothing in the database can observe that. A future
  # edit that points run_update.R back at the production path would restore the
  # defect while every other test in this file still passed.
  source_text <- paste(readLines(
    file.path(project_test_root, "run_update.R"), warn = FALSE
  ), collapse = "\n")
  testthat::expect_match(source_text, "run_isolated_update(", fixed = TRUE)
  testthat::expect_false(grepl("run_manifest_pipeline(", source_text, fixed = TRUE))
  pipeline_text <- paste(readLines(
    file.path(project_test_root, "scripts", "06_pipeline.R"), warn = FALSE
  ), collapse = "\n")
  testthat::expect_match(
    pipeline_text,
    "published <- publish_candidate_atomically(", fixed = TRUE
  )
})

# The candidate pointer window writes to the candidate copy without a
# transaction, so the invariant that production changes only by promoting an
# accepted decision lives at the promotion boundary.
promotion_candidate <- function(root, production) {
  candidate <- file.path(root, "database", "candidates", "candidate_under_test.duckdb")
  file.copy(production, candidate)
  candidate
}

testthat::test_that("a blocked candidate cannot be promoted through the atomic publisher", {
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  published_fixture_database(production, value = 1)
  before <- digest::digest(file = production, algo = "sha256")
  candidate <- promotion_candidate(root, production)
  # BZ-3. With the project's search path, as the pipeline opens it, so the
  # unqualified write in record_data_release_decision() lands in audit.
  con <- connect_project_database(candidate)
  record_data_release_decision(
    con, "release:bundle-x", "build:blocked", NA_character_, 30L, "blocked", 1L, 0L, "fixture"
  )
  # BZ-3. The decision must be in audit.data_releases, where the promotion
  # guard reads it; otherwise the refusal could come from a missing decision.
  testthat::expect_identical(DBI::dbGetQuery(con, paste(
    "SELECT status FROM audit.data_releases WHERE data_release_id = 'build:blocked'"
  ))$status, "blocked")
  # BY-4. The pointer names the blocked build itself, so the blocked decision is
  # the only condition the candidate fails.
  DBI::dbExecute(con, paste(
    "UPDATE audit.active_data_release SET data_release_id = 'build:blocked',",
    "source_bundle_id = 'release:bundle-x'"
  ))
  # BX-5. With a valid attempt for the blocked build, so that the refusal comes
  # from the decision and not from the missing attempt.
  DBI::dbWriteTable(con, DBI::Id(schema = "audit", table = "ingestion_run_attempts"), tibble::tibble(
    attempt_id = "attempt:blocked", release_id = "release:bundle-x", started_at = Sys.time(),
    finished_at = Sys.time(), status = "completed", source_count = 1L, error_count = 0L,
    warning_count = 0L, build_id = "build:blocked"
  ), append = TRUE)
  DBI::dbDisconnect(con, shutdown = TRUE)
  testthat::expect_error(publish_candidate_atomically(
    root, candidate, production, before,
    list(build_id = "build:blocked", attempt_id = "attempt:blocked",
         expected_sha256 = digest::digest(file = candidate, algo = "sha256"))
  ), "is not build:blocked under an accepted decision")
  testthat::expect_identical(digest::digest(file = production, algo = "sha256"), before)
})

testthat::test_that("a direct DBI commit during validation cannot affect production", {
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  published <- published_fixture_database(production, value = 1)
  before <- digest::digest(file = production, algo = "sha256")
  candidate <- promotion_candidate(root, production)
  crashed <- file.path(root, "database", "candidates", "crashed_mid_validation.duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), candidate)
  # CA-1. The run's open attempt, as run_manifest_pipeline() leaves it before
  # validation; the window opens only on a file that carries it.
  DBI::dbWriteTable(con, DBI::Id(schema = "audit", table = "ingestion_run_attempts"), tibble::tibble(
    attempt_id = "attempt:mid-validation", release_id = published$release_id, started_at = Sys.time(),
    finished_at = as.POSIXct(NA), status = "running", source_count = 1L, error_count = NA_integer_,
    warning_count = NA_integer_, build_id = NA_character_
  ), append = TRUE)
  pointer_before <- DBI::dbGetQuery(con, "SELECT * FROM audit.active_data_release")
  testthat::expect_error(with_candidate_release_pointer(con, published$release_id, {
    # Code inside the window closes a transaction behind the project's back,
    # then the process dies with the provisional pointer on disk.
    DBI::dbBegin(con)
    DBI::dbExecute(con, "UPDATE canonical.fact_series_events SET value = 999")
    DBI::dbCommit(con)
    DBI::dbExecute(con, "CHECKPOINT")
    file.copy(candidate, crashed)
    stop("validation crashed after a bare commit")
  }, root = root), "bare commit")
  # The window still put the candidate's real pointer back...
  testthat::expect_identical(DBI::dbGetQuery(con, "SELECT * FROM audit.active_data_release"), pointer_before)
  DBI::dbDisconnect(con, shutdown = TRUE)
  # ...and the copy that died mid-window, provisional pointer and all, is refused
  # whatever build it is claimed to be.
  # BX-5. With a clean last attempt for the build, so that the refusal is the
  # provisional pointer and not a missing attempt.
  check <- DBI::dbConnect(duckdb::duckdb(), crashed)
  # CB-1. The copy kept the attempt that was open when it was taken; closing that
  # very attempt, rather than adding another, leaves the provisional pointer as
  # the only condition the copy fails.
  DBI::dbExecute(check, paste(
    "UPDATE audit.ingestion_run_attempts SET status = 'completed', finished_at = current_timestamp,",
    "error_count = 0, warning_count = 0, build_id =", DBI::dbQuoteString(check, published$build_id),
    "WHERE attempt_id = 'attempt:mid-validation'"
  ))
  DBI::dbDisconnect(check, shutdown = TRUE)
  crashed_attempt <- "attempt:mid-validation"
  for (build in c(published$build_id, paste0("provisional:", published$release_id))) {
    testthat::expect_error(publish_candidate_atomically(
      root, crashed, production, before,
      list(build_id = build, attempt_id = crashed_attempt,
           expected_sha256 = digest::digest(file = crashed, algo = "sha256"))
    ), "still carries a provisional pointer")
  }
  testthat::expect_identical(digest::digest(file = production, algo = "sha256"), before)
  testthat::expect_equal(published_value(production), 1)
})

# BV-2. The decision row is reused by every rebuild of the same build, so a
# rebuild that died after restoring the pointer leaves the earlier acceptance in
# the copy. A direct call to the publisher with that build and the copy's hash
# must still be refused: the copy's last attempt for the bundle failed.
testthat::test_that("an inherited acceptance after a failed rebuild cannot be promoted", {
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  published <- published_fixture_database(production, value = 1)
  before <- digest::digest(file = production, algo = "sha256")
  candidate <- promotion_candidate(root, production)
  con <- DBI::dbConnect(duckdb::duckdb(), candidate)
  DBI::dbExecute(con, "DELETE FROM audit.ingestion_run_attempts")
  DBI::dbWriteTable(con, DBI::Id(schema = "audit", table = "ingestion_run_attempts"), tibble::tibble(
    attempt_id = c("attempt:accepted", "attempt:rebuild"), release_id = published$release_id,
    started_at = Sys.time() - c(3600, 60), finished_at = Sys.time() - c(3500, 30),
    status = c("completed", "failed"), source_count = 1L, error_count = c(0L, NA_integer_),
    warning_count = 0L, build_id = c(published$build_id, NA_character_)
  ), append = TRUE)
  DBI::dbDisconnect(con, shutdown = TRUE)
  sha <- digest::digest(file = candidate, algo = "sha256")
  testthat::expect_error(publish_candidate_atomically(
    root, candidate, production, before,
    list(build_id = published$build_id, attempt_id = "attempt:accepted", expected_sha256 = sha)
  ), "last ingestion attempt")
  testthat::expect_error(publish_candidate_atomically(
    root, candidate, production, before,
    list(build_id = NULL, attempt_id = "attempt:accepted", expected_sha256 = sha)
  ), "needs the run's own build ID")
  testthat::expect_identical(digest::digest(file = production, algo = "sha256"), before)
  testthat::expect_equal(published_value(production), 1)
})

# BW-2. A failed attempt on another bundle commits its per-source writes to the
# same copy and dies, leaving the pointer on the earlier accepted build. Checking
# only the last attempt of the pointer's own bundle let that copy through; the
# copy's last attempt over every bundle must be the run's own, closed clean.
testthat::test_that("a copy altered by a failed attempt on another bundle cannot be promoted", {
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  published <- published_fixture_database(production, value = 1)
  before <- digest::digest(file = production, algo = "sha256")
  candidate <- promotion_candidate(root, production)
  con <- DBI::dbConnect(duckdb::duckdb(), candidate)
  DBI::dbExecute(con, "DELETE FROM audit.ingestion_run_attempts")
  DBI::dbWriteTable(con, DBI::Id(schema = "audit", table = "ingestion_run_attempts"), tibble::tibble(
    attempt_id = c("attempt:accepted", "attempt:other-bundle"),
    release_id = c(published$release_id, "release:bundle-y"),
    started_at = Sys.time() - c(3600, 60), finished_at = Sys.time() - c(3500, 30),
    status = c("completed", "failed"), source_count = 1L, error_count = c(0L, 1L),
    warning_count = 0L, build_id = c(published$build_id, NA_character_)
  ), append = TRUE)
  # What the failed attempt committed before it died.
  DBI::dbExecute(con, "UPDATE canonical.fact_series_events SET value = 999")
  DBI::dbDisconnect(con, shutdown = TRUE)
  sha <- digest::digest(file = candidate, algo = "sha256")
  testthat::expect_error(publish_candidate_atomically(
    root, candidate, production, before,
    list(build_id = published$build_id, attempt_id = "attempt:accepted", expected_sha256 = sha)
  ), "must not be promoted")
  # Nor can the attempt be left out, or named after a different one.
  testthat::expect_error(publish_candidate_atomically(
    root, candidate, production, before, list(build_id = published$build_id, expected_sha256 = sha)
  ), "must not be promoted")
  testthat::expect_error(publish_candidate_atomically(
    root, candidate, production, before,
    list(build_id = published$build_id, attempt_id = "attempt:other-bundle", expected_sha256 = sha)
  ), "must not be promoted")
  testthat::expect_identical(digest::digest(file = production, algo = "sha256"), before)
  testthat::expect_equal(published_value(production), 1)
})

# BV-1. The provisional window writes its pointer and decision to whatever file
# it is given; only the promotion boundary keeps a candidate out of production.
# So the direct entry point must never be handed the published file -- not by
# default, not by name, not through a link -- and the window itself refuses a
# connection to it before writing anything.
testthat::test_that("the pipeline refuses the published database before opening it for writing", {
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  published_fixture_database(production, value = 1)
  before <- digest::digest(file = production, algo = "sha256")
  manifest <- tibble::tibble(source_id = "fixture", vintage_id = "fixture:v2")
  testthat::expect_error(
    run_manifest_pipeline(root, tibble::tibble(), manifest),
    "explicit db_path"
  )
  testthat::expect_error(
    run_manifest_pipeline(root, tibble::tibble(), manifest, db_path = production),
    "refuses to write to the published database"
  )
  link <- file.path(root, "database", "candidates", "looks_like_a_candidate.duckdb")
  testthat::skip_if_not(file.symlink(production, link))
  testthat::expect_error(
    run_manifest_pipeline(root, tibble::tibble(), manifest, db_path = link),
    "refuses to write to the published database"
  )
  testthat::expect_identical(digest::digest(file = production, algo = "sha256"), before)
  testthat::expect_false(file.exists(paste0(production, ".wal")))
})

testthat::test_that("the provisional window refuses a connection to the published database", {
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  published <- published_fixture_database(production, value = 1)
  con <- DBI::dbConnect(duckdb::duckdb(), production)
  pointer_before <- DBI::dbGetQuery(con, "SELECT * FROM audit.active_data_release")
  decisions_before <- DBI::dbGetQuery(con, "SELECT * FROM audit.data_releases ORDER BY data_release_id")
  ran <- FALSE
  testthat::expect_error(
    with_candidate_release_pointer(con, published$release_id, ran <- TRUE, root = root),
    "opened on the published database"
  )
  testthat::expect_false(ran)
  testthat::expect_identical(DBI::dbGetQuery(con, "SELECT * FROM audit.active_data_release"), pointer_before)
  testthat::expect_identical(
    DBI::dbGetQuery(con, "SELECT * FROM audit.data_releases ORDER BY data_release_id"), decisions_before
  )
  DBI::dbDisconnect(con, shutdown = TRUE)
})

# BW-1. The layout test compares a name and a directory. When the published
# path is itself a link to a file of another name elsewhere, or the target is a
# hard link to it, that file is production all the same: the guards compare
# file identity with the configured production path.
testthat::test_that("the published file is refused by identity, not by name and place", {
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  store <- file.path(root, "store")
  dir.create(store)
  real <- file.path(store, "real_publication.duckdb")
  published <- published_fixture_database(real, value = 1)
  testthat::skip_if_not(file.symlink(real, production))
  before <- digest::digest(file = real, algo = "sha256")
  manifest <- tibble::tibble(source_id = "fixture", vintage_id = "fixture:v2")
  testthat::expect_error(
    run_manifest_pipeline(root, tibble::tibble(), manifest, db_path = real),
    "refuses to write to the published database"
  )
  testthat::expect_identical(digest::digest(file = real, algo = "sha256"), before)
  hard <- file.path(root, "database", "candidates", "hard_linked.duckdb")
  if (file.link(real, hard)) testthat::expect_error(
    run_manifest_pipeline(root, tibble::tibble(), manifest, db_path = hard),
    "refuses to write to the published database"
  )
  testthat::expect_identical(digest::digest(file = real, algo = "sha256"), before)
  con <- DBI::dbConnect(duckdb::duckdb(), real)
  ran <- FALSE
  testthat::expect_error(
    with_candidate_release_pointer(con, published$release_id, ran <- TRUE, root = root),
    "opened on the published database"
  )
  testthat::expect_false(ran)
  DBI::dbDisconnect(con, shutdown = TRUE)
  testthat::expect_identical(digest::digest(file = real, algo = "sha256"), before)
})

# BX-1. Without a root the window had nothing to compare file identity with, so
# a direct call on a connection to the published file, reached under another
# name through the production symlink, wrote the provisional pointer and
# decision into production. The root is now required.
testthat::test_that("the provisional window cannot be opened without the project root", {
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  store <- file.path(root, "store")
  dir.create(store)
  real <- file.path(store, "real_publication.duckdb")
  published <- published_fixture_database(real, value = 1)
  testthat::skip_if_not(file.symlink(real, production))
  before <- digest::digest(file = real, algo = "sha256")
  con <- DBI::dbConnect(duckdb::duckdb(), real)
  ran <- FALSE
  testthat::expect_error(
    with_candidate_release_pointer(con, published$release_id, ran <- TRUE),
    "requires the project root"
  )
  testthat::expect_false(ran)
  testthat::expect_equal(DBI::dbGetQuery(con, paste(
    "SELECT count(*) AS n FROM audit.data_releases WHERE status = 'provisional'"
  ))$n, 0)
  DBI::dbDisconnect(con, shutdown = TRUE)
  testthat::expect_identical(digest::digest(file = real, algo = "sha256"), before)
})

# BY-1. A root that exists but is not a project root names no configured
# production file, so a production link outside the layout passed the identity
# test. The window and the pipeline now refuse such a root before writing.
testthat::test_that("the guards refuse a root that is not a project root", {
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  store <- file.path(root, "store")
  dir.create(store)
  real <- file.path(store, "real_publication.duckdb")
  published <- published_fixture_database(real, value = 1)
  testthat::skip_if_not(file.symlink(real, production))
  before <- digest::digest(file = real, algo = "sha256")
  wrong <- withr::local_tempdir()
  ensure_dirs(wrong)
  con <- DBI::dbConnect(duckdb::duckdb(), real)
  ran <- FALSE
  testthat::expect_error(
    with_candidate_release_pointer(con, published$release_id, ran <- TRUE, root = wrong),
    "requires the project root"
  )
  testthat::expect_false(ran)
  testthat::expect_equal(DBI::dbGetQuery(con, paste(
    "SELECT count(*) AS n FROM audit.data_releases WHERE status = 'provisional'"
  ))$n, 0)
  DBI::dbDisconnect(con, shutdown = TRUE)
  manifest <- tibble::tibble(source_id = "fixture", vintage_id = "fixture:v2")
  testthat::expect_error(
    run_manifest_pipeline(wrong, tibble::tibble(), manifest, db_path = real),
    "requires the project root"
  )
  testthat::expect_identical(digest::digest(file = real, algo = "sha256"), before)
})

# BZ-1. file.exists() is TRUE for a directory, so a root whose
# config/source_registry.csv was a directory passed as a project root, and with
# no production file in it the identity test compared the target with nothing.
# The registry must be a regular file, and a root whose production path is not
# a regular file confines the target to that root's database/ directory.
testthat::test_that("the guards refuse a registry directory and a target outside a root without production", {
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  store <- file.path(root, "store")
  dir.create(store)
  real <- file.path(store, "real_publication.duckdb")
  published <- published_fixture_database(real, value = 1)
  testthat::skip_if_not(file.symlink(real, production))
  before <- digest::digest(file = real, algo = "sha256")
  manifest <- tibble::tibble(source_id = "fixture", vintage_id = "fixture:v2")
  # A root whose registry is a directory.
  fake <- withr::local_tempdir()
  ensure_dirs(fake)
  dir.create(file.path(fake, "config", "source_registry.csv"), recursive = TRUE)
  # A root with a regular registry but no production file of its own.
  bare <- withr::local_tempdir()
  ensure_dirs(bare)
  dir.create(file.path(bare, "config"))
  file.copy(file.path(project_test_root, "config", "source_registry.csv"), file.path(bare, "config"))
  # A root whose production path is a directory.
  hollow <- withr::local_tempdir()
  ensure_dirs(hollow)
  dir.create(file.path(hollow, "config"))
  file.copy(file.path(project_test_root, "config", "source_registry.csv"), file.path(hollow, "config"))
  dir.create(file.path(hollow, "database", "paraguay_macro_pilot.duckdb"), recursive = TRUE)
  con <- DBI::dbConnect(duckdb::duckdb(), real)
  ran <- 0L
  for (wrong in c(fake, bare, hollow)) {
    testthat::expect_error(
      with_candidate_release_pointer(con, published$release_id, ran <- ran + 1L, root = wrong),
      "requires the project root"
    )
  }
  testthat::expect_identical(ran, 0L)
  testthat::expect_equal(DBI::dbGetQuery(con, paste(
    "SELECT count(*) AS n FROM audit.data_releases WHERE status = 'provisional'"
  ))$n, 0)
  DBI::dbDisconnect(con, shutdown = TRUE)
  for (wrong in c(fake, bare, hollow)) testthat::expect_error(
    run_manifest_pipeline(wrong, tibble::tibble(), manifest, db_path = real),
    "requires the project root"
  )
  testthat::expect_identical(digest::digest(file = real, algo = "sha256"), before)
})

# CA-2. file_test("-f") is TRUE for /dev/null and other special files, so a
# registry linked to a device passed as a project root, and a production path
# linked to one skipped the bootstrap confinement. Both must now resolve to a
# regular file by file type.
testthat::test_that("the guards refuse a registry or production path that is a special file", {
  testthat::skip_if_not(file.exists("/dev/null"))
  root <- isolation_root()
  store <- file.path(root, "store")
  dir.create(store)
  real <- file.path(store, "real_publication.duckdb")
  published <- published_fixture_database(real, value = 1)
  before <- digest::digest(file = real, algo = "sha256")
  manifest <- tibble::tibble(source_id = "fixture", vintage_id = "fixture:v2")
  # A root whose registry is a link to /dev/null, with a regular production file.
  device_registry <- withr::local_tempdir()
  ensure_dirs(device_registry)
  dir.create(file.path(device_registry, "config"))
  testthat::skip_if_not(file.symlink("/dev/null", file.path(device_registry, "config", "source_registry.csv")))
  file.create(production_database_path(device_registry))
  # A root with a regular registry whose production path links to /dev/null.
  device_production <- withr::local_tempdir()
  ensure_dirs(device_production)
  dir.create(file.path(device_production, "config"))
  file.copy(file.path(project_test_root, "config", "source_registry.csv"), file.path(device_production, "config"))
  testthat::skip_if_not(file.symlink("/dev/null", production_database_path(device_production)))
  con <- DBI::dbConnect(duckdb::duckdb(), real)
  ran <- 0L
  for (wrong in c(device_registry, device_production)) {
    testthat::expect_error(
      with_candidate_release_pointer(con, published$release_id, ran <- ran + 1L, root = wrong),
      "requires the project root"
    )
  }
  testthat::expect_identical(ran, 0L)
  DBI::dbDisconnect(con, shutdown = TRUE)
  for (wrong in c(device_registry, device_production)) testthat::expect_error(
    run_manifest_pipeline(wrong, tibble::tibble(), manifest, db_path = real),
    "requires the project root"
  )
  testthat::expect_identical(digest::digest(file = real, algo = "sha256"), before)
})

# CA-1. Path identity is a guard the layout can always outwit: a root with a
# valid registry and no production of its own can hold, inside its database/
# directory, a hard link to the file another root publishes, under a name the
# layout test does not know. The window now also demands positive evidence read
# from the file it holds that it is this run's candidate copy: exactly one open
# ingestion attempt, on the release being validated, with no decision of its
# own. A published file never carries an open attempt, so the window refuses it
# whatever path or link reaches it.
testthat::test_that("the provisional window refuses a hard link to another root's publication by content", {
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  store <- file.path(root, "store")
  dir.create(store)
  real <- file.path(store, "real_publication.duckdb")
  published <- published_fixture_database(real, value = 1)
  testthat::skip_if_not(file.symlink(real, production))
  before <- digest::digest(file = real, algo = "sha256")
  bare <- withr::local_tempdir()
  ensure_dirs(bare)
  dir.create(file.path(bare, "config"))
  file.copy(file.path(project_test_root, "config", "source_registry.csv"), file.path(bare, "config"))
  hard <- file.path(bare, "database", "work_copy.duckdb")
  testthat::skip_if_not(file.link(real, hard))
  con <- DBI::dbConnect(duckdb::duckdb(), hard)
  pointer_before <- DBI::dbGetQuery(con, "SELECT * FROM audit.active_data_release")
  decisions_before <- DBI::dbGetQuery(con, "SELECT * FROM audit.data_releases ORDER BY data_release_id")
  ran <- FALSE
  testthat::expect_error(
    with_candidate_release_pointer(con, published$release_id, ran <- TRUE, root = bare),
    "no evidence that it is this run's candidate copy"
  )
  testthat::expect_false(ran)
  testthat::expect_identical(DBI::dbGetQuery(con, "SELECT * FROM audit.active_data_release"), pointer_before)
  testthat::expect_identical(
    DBI::dbGetQuery(con, "SELECT * FROM audit.data_releases ORDER BY data_release_id"), decisions_before
  )
  DBI::dbDisconnect(con, shutdown = TRUE)
  testthat::expect_identical(digest::digest(file = real, algo = "sha256"), before)
})

# The normal flow: run_manifest_pipeline() opens its attempt in the candidate
# copy before validation, and the window accepts that copy and restores it.
testthat::test_that("the provisional window accepts this run's candidate copy and restores it", {
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  published <- published_fixture_database(production, value = 1)
  before <- digest::digest(file = production, algo = "sha256")
  candidate <- promotion_candidate(root, production)
  con <- connect_project_database(candidate)
  open_ingestion_attempt(con, "attempt:this-run", published$release_id, Sys.time(), 1L)
  pointer_before <- DBI::dbGetQuery(con, "SELECT * FROM audit.active_data_release")
  inside <- with_candidate_release_pointer(con, published$release_id, DBI::dbGetQuery(con, paste(
    "SELECT promoted_by FROM audit.active_data_release"
  ))$promoted_by, root = root)
  testthat::expect_identical(inside, PROVISIONAL_POINTER_MARK)
  testthat::expect_identical(DBI::dbGetQuery(con, "SELECT * FROM audit.active_data_release"), pointer_before)
  # Once the attempt has a decision of its own it is no longer mid-validation.
  # CB-2. The attempt stays open, so the refusal can only come from the decision.
  record_data_release_decision(
    con, published$release_id, "build:decided", "attempt:this-run", 30L, "blocked", 1L, 0L, "fixture"
  )
  testthat::expect_error(
    with_candidate_release_pointer(con, published$release_id, NULL, root = root),
    "already has a decision"
  )
  DBI::dbDisconnect(con, shutdown = TRUE)
  testthat::expect_identical(digest::digest(file = production, algo = "sha256"), before)
})

# CA-1, the pipeline's side. The window's content guard comes too late for
# run_manifest_pipeline(), which writes its attempt and per-source data first,
# and before those writes a fresh copy of production cannot be told from
# production by content. A candidate or rebuild target is a file this run
# creates or copies, so an existing target that is a symbolic link or has more
# than one hard link is refused before anything opens it.
testthat::test_that("the pipeline refuses an existing target that is a link, whatever its name", {
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  store <- file.path(root, "store")
  dir.create(store)
  real <- file.path(store, "real_publication.duckdb")
  published <- published_fixture_database(real, value = 1)
  testthat::skip_if_not(file.symlink(real, production))
  before <- digest::digest(file = real, algo = "sha256")
  manifest <- tibble::tibble(source_id = "fixture", vintage_id = "fixture:v2")
  bare <- withr::local_tempdir()
  ensure_dirs(bare)
  dir.create(file.path(bare, "config"))
  file.copy(file.path(project_test_root, "config", "source_registry.csv"), file.path(bare, "config"))
  hard <- file.path(bare, "database", "work_copy.duckdb")
  testthat::skip_if_not(file.link(real, hard))
  soft <- file.path(bare, "database", "soft_copy.duckdb")
  testthat::skip_if_not(file.symlink(real, soft))
  for (target in c(hard, soft)) testthat::expect_error(
    run_manifest_pipeline(bare, tibble::tibble(), manifest, db_path = target),
    "is a link"
  )
  testthat::expect_identical(digest::digest(file = real, algo = "sha256"), before)
  testthat::expect_false(file.exists(paste0(real, ".wal")))
})

# BX-2. "Last attempt" rests on timestamps, and there is no persistent attempt
# sequence. A tie used to be broken by the hash-derived attempt ID, and a failed
# attempt whose clock went back sorted before the run's own; the decision's own
# bundle was not compared with the pointer's. Each now refuses.
testthat::test_that("an attempt order the timestamps cannot establish is refused", {
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  published <- published_fixture_database(production, value = 1)
  before <- digest::digest(file = production, algo = "sha256")
  t0 <- as.POSIXct("2026-11-01 10:00:00", tz = "UTC")
  promote_with <- function(other_started, other_finished, label) {
    candidate <- file.path(root, "database", "candidates", paste0(label, ".duckdb"))
    file.copy(production, candidate, overwrite = TRUE)
    con <- DBI::dbConnect(duckdb::duckdb(), candidate)
    DBI::dbExecute(con, "DELETE FROM audit.ingestion_run_attempts")
    DBI::dbWriteTable(con, DBI::Id(schema = "audit", table = "ingestion_run_attempts"), tibble::tibble(
      attempt_id = c("attempt:zzz-accepted", "attempt:aaa-failed"),
      release_id = c(published$release_id, "release:bundle-y"),
      started_at = c(t0, other_started), finished_at = c(t0 + 60, other_finished),
      status = c("completed", "failed"), source_count = 1L, error_count = c(0L, 1L),
      warning_count = 0L, build_id = c(published$build_id, NA_character_)
    ), append = TRUE)
    DBI::dbDisconnect(con, shutdown = TRUE)
    publish_candidate_atomically(
      root, candidate, production, before,
      list(build_id = published$build_id, attempt_id = "attempt:zzz-accepted",
           expected_sha256 = digest::digest(file = candidate, algo = "sha256"))
    )
  }
  # A tie: the failed attempt may have written last.
  testthat::expect_error(promote_with(t0, t0 + 120, "tie"), "cannot be established")
  # A clock that went back: the failed attempt "started" earlier but ended
  # after the run's own started, or ended before it started.
  testthat::expect_error(promote_with(t0 - 60, t0 + 30, "overlap"), "cannot be established")
  testthat::expect_error(promote_with(t0 - 60, t0 - 120, "backwards"), "cannot be established")
  # An attempt that never closed.
  testthat::expect_error(promote_with(t0 - 600, as.POSIXct(NA), "unclosed"), "cannot be established")
  # An attempt with no start time.
  testthat::expect_error(promote_with(as.POSIXct(NA), t0 - 600, "unstarted"), "cannot be established")
  testthat::expect_identical(digest::digest(file = production, algo = "sha256"), before)
  testthat::expect_equal(published_value(production), 1)
})

# BY-3. Two earlier attempts that tie or overlap with each other leave which of
# them wrote the copy before the run unknown, even when both end before the
# run's own starts. Every pair of attempts must be strictly ordered.
testthat::test_that("earlier attempts that tie or overlap with each other are refused", {
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  published <- published_fixture_database(production, value = 1)
  before <- digest::digest(file = production, algo = "sha256")
  t0 <- as.POSIXct("2026-11-01 10:00:00", tz = "UTC")
  promote_with <- function(starts, ends, label) {
    candidate <- file.path(root, "database", "candidates", paste0(label, ".duckdb"))
    file.copy(production, candidate, overwrite = TRUE)
    con <- DBI::dbConnect(duckdb::duckdb(), candidate)
    DBI::dbExecute(con, "DELETE FROM audit.ingestion_run_attempts")
    DBI::dbWriteTable(con, DBI::Id(schema = "audit", table = "ingestion_run_attempts"), tibble::tibble(
      attempt_id = c("attempt:run", "attempt:early-a", "attempt:early-b"),
      release_id = c(published$release_id, "release:bundle-y", "release:bundle-z"),
      started_at = c(t0, starts), finished_at = c(t0 + 60, ends),
      status = c("completed", "failed", "failed"), source_count = 1L,
      error_count = c(0L, 1L, 1L), warning_count = 0L,
      build_id = c(published$build_id, NA_character_, NA_character_)
    ), append = TRUE)
    DBI::dbDisconnect(con, shutdown = TRUE)
    publish_candidate_atomically(
      root, candidate, production, before,
      list(build_id = published$build_id, attempt_id = "attempt:run",
           expected_sha256 = digest::digest(file = candidate, algo = "sha256"))
    )
  }
  testthat::expect_error(
    promote_with(c(t0 - 600, t0 - 600), c(t0 - 500, t0 - 400), "earlier_tie"), "cannot be established"
  )
  testthat::expect_error(
    promote_with(c(t0 - 600, t0 - 400), c(t0 - 300, t0 - 100), "earlier_overlap"), "cannot be established"
  )
  testthat::expect_identical(digest::digest(file = production, algo = "sha256"), before)
  testthat::expect_equal(published_value(production), 1)
})

testthat::test_that("the decision, the pointer and the attempt must name one bundle", {
  root <- isolation_root()
  production <- file.path(root, "database", "paraguay_macro_pilot.duckdb")
  published <- published_fixture_database(production, value = 1)
  before <- digest::digest(file = production, algo = "sha256")
  candidate <- promotion_candidate(root, production)
  con <- DBI::dbConnect(duckdb::duckdb(), candidate)
  # The pointer is moved to another bundle while the accepted decision still
  # names bundle-x, and the run's attempt is on the pointer's bundle.
  DBI::dbExecute(con, "UPDATE audit.active_data_release SET source_bundle_id = 'release:bundle-y'")
  DBI::dbExecute(con, "DELETE FROM audit.ingestion_run_attempts")
  DBI::dbWriteTable(con, DBI::Id(schema = "audit", table = "ingestion_run_attempts"), tibble::tibble(
    attempt_id = "attempt:run", release_id = "release:bundle-y", started_at = Sys.time() - 60,
    finished_at = Sys.time(), status = "completed", source_count = 1L, error_count = 0L,
    warning_count = 0L, build_id = published$build_id
  ), append = TRUE)
  DBI::dbDisconnect(con, shutdown = TRUE)
  testthat::expect_error(publish_candidate_atomically(
    root, candidate, production, before,
    list(build_id = published$build_id, attempt_id = "attempt:run",
         expected_sha256 = digest::digest(file = candidate, algo = "sha256"))
  ), "is for bundle release:bundle-x but its active pointer names release:bundle-y")
  testthat::expect_identical(digest::digest(file = production, algo = "sha256"), before)
})
