# Run from the project root: source("run_update.R")
root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
if (!file.exists(file.path(root, "config", "source_registry.csv"))) {
  stop("Open paraguay-macro-database.Rproj first, then run source('run_update.R').", call. = FALSE)
}
source(file.path(root, "scripts", "load_project.R"))
load_project_scripts(root, profile = "pipeline")

# The update used to not enforce the environment it records. A
# build carries an environment_digest of renv.lock, so a database built against a
# library that drifted from the lockfile claims a reproducibility it does not
# have -- and claims it under a build_id that cannot tell the two apart.
#
# check_environment() existed for a long time and nothing called it
# strictly. It does now. The override is deliberate, explicit and recorded: a
# build that took it says so in its own quality flags, rather than being
# indistinguishable from one that did not.
environment_issues <- tibble::tibble(
  severity = character(), check_name = character(),
  source_id = character(), detail = character()
)
if (identical(Sys.getenv("PARAGUAY_MACRO_ALLOW_ENV_DRIFT"), "1")) {
  drift <- withCallingHandlers(
    check_environment(root, strict = FALSE),
    warning = function(w) invokeRestart("muffleWarning")
  )
  if (!isTRUE(drift)) {
    message(
      "PARAGUAY_MACRO_ALLOW_ENV_DRIFT=1: building against an environment that differs from ",
      "renv.lock. The difference is recorded as a quality flag on this build."
    )
    environment_issues <- tibble::tibble(
      severity = "warning", check_name = "environment_drift_overridden",
      source_id = NA_character_,
      detail = paste(
        "The running package versions differ from renv.lock and the build was allowed to",
        "proceed by PARAGUAY_MACRO_ALLOW_ENV_DRIFT=1. Run check_environment() for the",
        "difference and renv::restore() to remove it."
      )
    )
  }
} else {
  check_environment(root, strict = TRUE)
}

ensure_dirs(root)
registry <- readr::read_csv(file.path(root, "config", "source_registry.csv"), show_col_types = FALSE)
# Release-input scope. A governed scope in config/release_input_scope.csv names
# every registered source and its exact full hash, including exact deferrals,
# so a changed or newly registered input blocks instead of silently changing the
# product population. The scope is chosen explicitly by the operator -- it is
# never guessed:
#
#   Rscript run_update.R --scope=<scope_id> [--expected-schema=<integer>]
#   PARAGUAY_MACRO_RELEASE_SCOPE=<scope_id> Rscript run_update.R
#
# --expected-schema (or PARAGUAY_MACRO_RELEASE_SCHEMA) additionally asserts the
# schema_version the scope must declare. A scope id of "none" is the explicit,
# recorded opt-in to an unscoped build of every registered source currently in
# input/. Without either choice the update stops before touching anything.
release_cli_value <- function(flag) {
  args <- commandArgs(trailingOnly = TRUE)
  hit <- args[startsWith(args, paste0("--", flag, "="))]
  if (length(hit) > 1L) stop("run_update.R: --", flag, " was given more than once.", call. = FALSE)
  if (length(hit)) return(sub(paste0("^--", flag, "="), "", hit))
  NA_character_
}
release_setting <- function(flag, env_var) {
  value <- release_cli_value(flag)
  if (is.na(value)) {
    value <- Sys.getenv(env_var, unset = NA_character_)
  } else if (nzchar(Sys.getenv(env_var)) && !identical(Sys.getenv(env_var), value)) {
    stop("run_update.R: --", flag, "=", value, " conflicts with ", env_var, "=",
         Sys.getenv(env_var), ".", call. = FALSE)
  }
  if (!is.na(value)) value <- trimws(value)
  if (!is.na(value) && !nzchar(value)) value <- NA_character_
  value
}
release_scope_id <- release_setting("scope", "PARAGUAY_MACRO_RELEASE_SCOPE")
release_schema <- release_setting("expected-schema", "PARAGUAY_MACRO_RELEASE_SCHEMA")
if (is.na(release_scope_id)) {
  scope_path <- file.path(root, "config", "release_input_scope.csv")
  known_scopes <- if (file.exists(scope_path)) unique(readr::read_csv(
    scope_path, show_col_types = FALSE,
    col_types = readr::cols(.default = readr::col_character())
  )$scope_id) else character()
  stop(
    "run_update.R: no release-input scope was chosen. Pass --scope=<scope_id> or set ",
    "PARAGUAY_MACRO_RELEASE_SCOPE. Scopes declared in config/release_input_scope.csv: ",
    if (length(known_scopes)) paste(known_scopes, collapse = ", ") else "(none)",
    ". Use --scope=none for an explicit unscoped build of every registered source.",
    call. = FALSE
  )
}
if (!is.na(release_schema) && !grepl("^[0-9]+$", release_schema)) stop(
  "run_update.R: --expected-schema must be a non-negative integer, not '", release_schema, "'.",
  call. = FALSE
)
if (identical(release_scope_id, "none")) {
  if (!is.na(release_schema)) stop(
    "run_update.R: --expected-schema applies to a governed scope and cannot be combined ",
    "with --scope=none.", call. = FALSE
  )
  message("Release-input scope: none (explicit unscoped build of every registered source).")
  resolved <- build_current_manifest(registry, root)
  resolved$issues <- dplyr::bind_rows(resolved$issues, tibble::tibble(
    severity = "warning", check_name = "release_input_scope_not_applied",
    source_id = NA_character_,
    detail = paste(
      "The build was run with --scope=none: no governed release-input scope fixed the",
      "admitted source population or exact source hashes."
    )
  ))
} else {
  message("Release-input scope: ", release_scope_id)
  resolved <- build_scoped_current_manifest(
    registry, root, release_scope_id,
    expected_schema_version = if (is.na(release_schema)) NULL else as.integer(release_schema)
  )
}

# The pipeline builds into a candidate file beside the
# published database and the candidate is renamed into place only if it is
# accepted, so a blocked or crashed build cannot alter what is published --
# by any mechanism, including the schema migrations that delete published facts
# before a run begins. See run_isolated_update() in scripts/06_pipeline.R.
result <- run_isolated_update(
  root, registry, resolved$manifest,
  dplyr::bind_rows(resolved$issues, environment_issues)
)
message("Database: ", result$publication)
message("Deterministic release: ", result$release_id)
message("Build: ", result$build_id)
message("Run status: ", result$status)
message("Published: ", if (isTRUE(result$published)) "yes" else "no")
message("Review outputs/update_report.md before using new observations.")
# A release needs a gate that actually stops a defective release rather
# than recording its defects and continuing. An error-severity flag now fails
# the run, so a caller in a script or scheduler sees it.
if (identical(result$status, "release_blocked")) {
  stop(
    "Release gate: the run produced error-severity quality flags and is blocked. ",
    "The published database is unchanged. See outputs/quality_flags_latest.csv, and ",
    "inspect the blocked build at ", result$candidate, call. = FALSE
  )
}
