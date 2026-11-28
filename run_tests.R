# Run the regression suite.
#
# This does not install anything. Sourcing scripts/00_install_packages.R first
# would let running the tests change the environment being tested -- and an
# `install.packages()` inside a test entry point makes the suite unsafe to run in
# CI or during an audit.
#
# No source data is required. When input/, input_archive/ or the published
# database are absent (the default in a fresh clone), probar.py says so and the
# data-dependent tests skip inside testthat.
#
# Preparing the environment is a separate, deliberate act:
#
#   renv::restore()                      # match the recorded environment
#   source("scripts/00_install_packages.R")  # or, without renv, install by name
#
# check_environment() reports drift against renv.lock and does not fix it.
# The root passed to several regression helpers can write archive metadata.
# Run the suite in the disposable copy prepared by probar.py, never the live area.
run_regression_suite <- function() {
  if (!identical(Sys.getenv("PARAGUAY_MACRO_TEST_ISOLATED"), "1")) {
    # probar.py runs the copy with `Rscript --vanilla`, which skips .Rprofile
    # (and so renv activation). Pass on the library paths this session uses.
    Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
    status <- system2("python3", "probar.py")
    if (!identical(status, 0L)) stop("The isolated regression run failed; see outputs/isolated_tests/.")
    return(invisible(status))
  }
  if (!file.exists(".isolated-test-root"))
    stop("Isolated-copy marker is missing; run run_tests.R without the environment override.")
  source("scripts/01_utils.R")
  check_environment(getwd())
  testthat::test_dir("tests/testthat", reporter = "summary")
  invisible(TRUE)
}
run_regression_suite()
