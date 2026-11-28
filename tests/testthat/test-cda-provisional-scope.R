# Bounded provisional scopes: one admits a newly parsed source while keeping
# another deferred, a later one admits both. Exercised end to end through the
# current-file resolver on a disposable synthetic project
# (synthetic_scope_root() in helper-project.R).

PROVISIONAL_SCOPE_ID <- "synthetic_provisional"
COMBINED_SCOPE_ID <- "synthetic_combined"

provisional_fixture <- function(env = parent.frame()) {
  synthetic_scope_root(list(
    synthetic_provisional = c(alpha_source = "admit", beta_source = "admit", gamma_source = "defer"),
    synthetic_combined = c(alpha_source = "admit", beta_source = "admit", gamma_source = "admit")
  ), env = env)
}

testthat::test_that("a bounded scope admits only the authorized hash and keeps a source deferred", {
  fixture <- provisional_fixture()
  scoped <- build_scoped_current_manifest(
    fixture$registry, fixture$root, PROVISIONAL_SCOPE_ID,
    expected_schema_version = fixture$schema_version
  )
  testthat::expect_equal(nrow(scoped$scope), nrow(fixture$registry))
  testthat::expect_equal(sum(scoped$scope$disposition == "admit"), 2L)
  testthat::expect_equal(sum(scoped$scope$disposition == "defer"), 1L)
  testthat::expect_identical(
    scoped$scope$sha256[scoped$scope$source_id == "beta_source"], fixture$sha[["beta_source"]]
  )
  testthat::expect_identical(
    scoped$scope$disposition[scoped$scope$source_id == "beta_source"], "admit"
  )
  testthat::expect_identical(
    scoped$scope$sha256[scoped$scope$source_id == "gamma_source"], fixture$sha[["gamma_source"]]
  )
  testthat::expect_identical(
    scoped$scope$disposition[scoped$scope$source_id == "gamma_source"], "defer"
  )
  testthat::expect_false("gamma_source" %in% scoped$manifest$source_id)
  testthat::expect_true("beta_source" %in% scoped$manifest$source_id)
  testthat::expect_true(all(scoped$manifest$release_scope_id == PROVISIONAL_SCOPE_ID))
  testthat::expect_true(
    nrow(scoped$issues) == 0L || !any(scoped$issues$severity == "error")
  )
})

testthat::test_that("a combined bounded scope admits every exact hash", {
  fixture <- provisional_fixture()
  scoped <- build_scoped_current_manifest(
    fixture$registry, fixture$root, COMBINED_SCOPE_ID,
    expected_schema_version = fixture$schema_version
  )
  testthat::expect_equal(nrow(scoped$scope), nrow(fixture$registry))
  testthat::expect_true(all(scoped$scope$disposition == "admit"))
  testthat::expect_setequal(
    scoped$manifest$source_id, fixture$registry$source_id[fixture$registry$required]
  )
  testthat::expect_identical(
    stats::setNames(scoped$manifest$sha256, scoped$manifest$source_id)[names(fixture$sha)],
    fixture$sha
  )
  testthat::expect_true(
    nrow(scoped$issues) == 0L || !any(scoped$issues$severity == "error")
  )
  # The two scopes are different products even where their admitted bytes overlap.
  provisional <- build_scoped_current_manifest(
    fixture$registry, fixture$root, PROVISIONAL_SCOPE_ID,
    expected_schema_version = fixture$schema_version
  )
  testthat::expect_false(identical(scoped$scope_digest, provisional$scope_digest))
})

testthat::test_that("a bounded scope fails closed when the admitted bytes drift", {
  fixture <- provisional_fixture()
  # Change the bytes on disk, not only the manifest: the resolver must see it.
  path <- file.path(fixture$root, "input", "current", "beta_source", "beta_source.csv")
  write("2020-02-29,1", path, append = TRUE)
  drift_sha <- file_sha256(path)
  testthat::expect_false(identical(drift_sha, fixture$sha[["beta_source"]]))
  scoped <- build_scoped_current_manifest(
    fixture$registry, fixture$root, PROVISIONAL_SCOPE_ID,
    expected_schema_version = fixture$schema_version
  )
  issue <- scoped$issues[
    scoped$issues$source_id == "beta_source" &
      scoped$issues$check_name == "release_input_scope_unresolved", , drop = FALSE
  ]
  testthat::expect_equal(nrow(issue), 1L)
  testthat::expect_identical(issue$severity, "error")
  testthat::expect_match(issue$detail, drift_sha, fixed = TRUE)
  testthat::expect_false("beta_source" %in% scoped$manifest$source_id)
})
