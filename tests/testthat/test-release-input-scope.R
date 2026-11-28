# A product release may admit a narrower population than the source registry.
# These tests exercise the governed scope on a disposable synthetic project
# (synthetic_scope_root() in helper-project.R), so they name no publisher vintage.

SCOPE_ID <- "synthetic_lineage_only"
SCOPE_DECISIONS <- c(alpha_source = "admit", beta_source = "admit", gamma_source = "defer")

scope_fixture <- function(env = parent.frame()) {
  fixture <- synthetic_scope_root(list(synthetic_lineage_only = SCOPE_DECISIONS), env = env)
  fixture$discovered <- build_current_manifest(fixture$registry, fixture$root)
  fixture
}

testthat::test_that("a scope explicitly admits its vintages and defers exact hashes", {
  fixture <- scope_fixture()
  deferred_ids <- names(SCOPE_DECISIONS)[SCOPE_DECISIONS == "defer"]
  scoped <- apply_release_input_scope(
    fixture$registry, fixture$discovered, fixture$root, SCOPE_ID,
    expected_schema_version = fixture$schema_version
  )

  testthat::expect_equal(nrow(scoped$scope), nrow(fixture$registry))
  testthat::expect_equal(sum(scoped$scope$disposition == "admit"), 2L)
  testthat::expect_equal(sum(scoped$scope$disposition == "defer"), 1L)
  deferred <- scoped$scope[scoped$scope$disposition == "defer", ]
  testthat::expect_identical(
    stats::setNames(deferred$sha256, deferred$source_id), fixture$sha[deferred_ids]
  )
  testthat::expect_equal(nrow(scoped$manifest), 2L)
  testthat::expect_false(any(scoped$manifest$source_id %in% deferred_ids))
  testthat::expect_setequal(
    scoped$manifest$source_id, setdiff(fixture$registry$source_id, deferred_ids)
  )
  diagnostics <- scoped$issues[
    scoped$issues$check_name == "release_input_deferred", , drop = FALSE
  ]
  testthat::expect_equal(nrow(diagnostics), length(deferred_ids))
  testthat::expect_setequal(diagnostics$source_id, deferred_ids)
  # The deferral names the full SHA-256, not a truncated vintage id.
  for (source_id in deferred_ids) {
    testthat::expect_match(
      diagnostics$detail[diagnostics$source_id == source_id], fixture$sha[[source_id]],
      fixed = TRUE
    )
  }
  testthat::expect_false(any(scoped$issues$severity == "error"))
})

testthat::test_that("admitted and deferred decisions fail closed on hash drift", {
  fixture <- scope_fixture()
  for (source_id in names(SCOPE_DECISIONS)) {
    drifted <- fixture$discovered
    hit <- drifted$manifest$source_id == source_id
    drifted$manifest$sha256[hit] <- paste(rep("a", 64), collapse = "")
    drifted$manifest$vintage_id[hit] <- make_vintage_id(
      source_id, drifted$manifest$sha256[hit]
    )
    scoped <- apply_release_input_scope(
      fixture$registry, drifted, fixture$root, SCOPE_ID,
      expected_schema_version = fixture$schema_version
    )
    unresolved <- scoped$issues[
      scoped$issues$source_id == source_id &
        scoped$issues$check_name == "release_input_scope_unresolved", , drop = FALSE
    ]
    testthat::expect_equal(nrow(unresolved), 1L, info = source_id)
    testthat::expect_equal(unresolved$severity, "error", info = source_id)
    testthat::expect_match(unresolved$detail, drifted$manifest$sha256[hit], fixed = TRUE)
    testthat::expect_false(source_id %in% scoped$manifest$source_id)
  }
})

testthat::test_that("a newly registered or otherwise unexpected source is unresolved, not hidden", {
  fixture <- scope_fixture()
  unexpected_registry <- dplyr::bind_rows(
    fixture$registry,
    dplyr::mutate(
      fixture$registry[1, ], source_id = "unexpected_source",
      source_label = "Unexpected source"
    )
  )
  unexpected_manifest <- dplyr::bind_rows(
    fixture$discovered$manifest,
    dplyr::mutate(
      fixture$discovered$manifest[1, ], source_id = "unexpected_source",
      sha256 = paste(rep("c", 64), collapse = ""),
      vintage_id = make_vintage_id("unexpected_source", paste(rep("c", 64), collapse = ""))
    )
  )
  scoped <- apply_release_input_scope(
    unexpected_registry,
    list(manifest = unexpected_manifest, issues = fixture$discovered$issues),
    fixture$root, SCOPE_ID, expected_schema_version = fixture$schema_version
  )
  unresolved <- scoped$issues[
    scoped$issues$source_id == "unexpected_source" &
      scoped$issues$check_name == "release_input_scope_unresolved", , drop = FALSE
  ]
  testthat::expect_gte(nrow(unresolved), 1L)
  testthat::expect_true(all(unresolved$severity == "error"))
  testthat::expect_false("unexpected_source" %in% scoped$manifest$source_id)
})

testthat::test_that("a decided source missing from the registry is unresolved", {
  fixture <- scope_fixture()
  registry <- fixture$registry[fixture$registry$source_id != "beta_source", ]
  manifest <- fixture$discovered$manifest[fixture$discovered$manifest$source_id != "beta_source", ]
  scoped <- apply_release_input_scope(
    registry, list(manifest = manifest, issues = fixture$discovered$issues),
    fixture$root, SCOPE_ID, expected_schema_version = fixture$schema_version
  )
  stale <- scoped$issues[
    scoped$issues$source_id == "beta_source" &
      scoped$issues$check_name == "release_input_scope_unresolved", , drop = FALSE
  ]
  testthat::expect_gte(nrow(stale), 1L)
  testthat::expect_true(all(stale$severity == "error"))
})

testthat::test_that("scope identity is deterministic and distinguishes the scoped product", {
  fixture <- scope_fixture()
  scoped <- apply_release_input_scope(
    fixture$registry, fixture$discovered, fixture$root, SCOPE_ID,
    expected_schema_version = fixture$schema_version
  )
  reordered <- scoped$manifest[nrow(scoped$manifest):1, ]
  testthat::expect_identical(make_release_id(scoped$manifest), make_release_id(reordered))
  testthat::expect_match(make_release_id(scoped$manifest), "^release:[0-9a-f]{24}$")
  unscoped <- scoped$manifest[, setdiff(
    names(scoped$manifest), c("release_scope_id", "release_scope_digest")
  )]
  testthat::expect_false(identical(make_release_id(scoped$manifest), make_release_id(unscoped)))
  # Only one of the two scope columns is a malformed scoped manifest.
  half <- scoped$manifest[, setdiff(names(scoped$manifest), "release_scope_digest")]
  testthat::expect_error(make_release_id(half), "release_scope_id and release_scope_digest")
  # Any change to a governed field of the scope changes its digest.
  changed <- scoped$scope
  changed$reason[[1]] <- "A different recorded reason."
  testthat::expect_false(identical(
    release_input_scope_digest(scoped$scope), release_input_scope_digest(changed)
  ))
  testthat::expect_identical(
    release_input_scope_digest(scoped$scope),
    release_input_scope_digest(scoped$scope[nrow(scoped$scope):1, ])
  )
})

testthat::test_that("the scope reader rejects malformed governed tables", {
  fixture <- scope_fixture()
  path <- file.path(fixture$root, "config", "release_input_scope.csv")
  good <- readr::read_csv(path, col_types = readr::cols(.default = readr::col_character()))
  rewrite <- function(table) {
    readr::write_csv(table, path, na = "")
    # The reader caches by size and mtime; a same-second rewrite of equal size
    # would otherwise be served from cache.
    Sys.setFileTime(path, Sys.time() + stats::runif(1, 10, 1000))
  }
  testthat::expect_error(read_release_input_scope(fixture$root, "no_such_scope"),
                         "Unknown release-input scope")
  rewrite(good[, rev(names(good))])
  testthat::expect_error(read_release_input_scope(fixture$root, SCOPE_ID), "exactly these columns")
  bad <- good; bad$decided_by[[1]] <- ""
  rewrite(bad)
  testthat::expect_error(read_release_input_scope(fixture$root, SCOPE_ID), "blank governed fields")
  bad <- good; bad$source_id[[2]] <- bad$source_id[[1]]
  rewrite(bad)
  testthat::expect_error(read_release_input_scope(fixture$root, SCOPE_ID), "exactly once")
  bad <- good; bad$sha256[[1]] <- substr(bad$sha256[[1]], 1, 24)
  rewrite(bad)
  testthat::expect_error(read_release_input_scope(fixture$root, SCOPE_ID), "invalid SHA-256")
  bad <- good; bad$disposition[[1]] <- "maybe"
  rewrite(bad)
  testthat::expect_error(read_release_input_scope(fixture$root, SCOPE_ID), "unsupported disposition")
  bad <- good; bad$schema_version[[1]] <- "8"
  rewrite(bad)
  testthat::expect_error(read_release_input_scope(fixture$root, SCOPE_ID), "integer schema_version")
  rewrite(good)
  testthat::expect_error(
    apply_release_input_scope(fixture$registry, fixture$discovered, fixture$root, SCOPE_ID,
                              expected_schema_version = fixture$schema_version + 1L),
    "is for schema"
  )
  unlink(path)
  testthat::expect_error(read_release_input_scope(fixture$root, SCOPE_ID), "must fail closed")
})

testthat::test_that("the shipped scope table is a well-formed governed template", {
  path <- file.path(project_test_root, "config", "release_input_scope.csv")
  testthat::skip_if_not(file.exists(path), "config/release_input_scope.csv not present")
  scopes <- readr::read_csv(path, col_types = readr::cols(.default = readr::col_character()))
  testthat::expect_identical(names(scopes), RELEASE_INPUT_SCOPE_COLUMNS)
  for (scope_id in unique(scopes$scope_id)) {
    testthat::expect_no_error(read_release_input_scope(project_test_root, scope_id))
  }
})

testthat::test_that("the parsers and contracts a deferral relies on remain registered", {
  contracts <- readr::read_csv(
    file.path(project_test_root, "config", "documented_source_contracts.csv"),
    show_col_types = FALSE
  )
  registry <- readr::read_csv(
    file.path(project_test_root, "config", "source_registry.csv"), show_col_types = FALSE
  )
  for (source_id in c("cda_curve", "tcn_referential_daily")) {
    testthat::expect_true(source_id %in% contracts$source_id, info = source_id)
    testthat::expect_true(source_id %in% registry$source_id, info = source_id)
    # A deferral withholds a required source from one release; it does not make
    # the source optional.
    testthat::expect_true(
      isTRUE(registry$required[registry$source_id == source_id]), info = source_id
    )
  }
  testthat::expect_true(exists("documented_parse_cda_curve_sheet", mode = "function"))
  testthat::expect_true(exists("documented_validate_daily_calendar_grid_workbook", mode = "function"))
  testthat::expect_true(exists("documented_parse_daily_calendar_grid", mode = "function"))
})
