# Run from the project root. The first argument is the candidate database, the
# optional second argument is the output directory, and the optional third
# argument is the full SHA-256 of a baseline database the candidate is compared
# against (also read from PARAGUAY_MACRO_BASELINE_SHA256). Without a baseline,
# the package records baseline_sha256 as blank rather than inventing one.
root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
source(file.path(root, "scripts", "load_project.R"))
load_project_scripts(root, profile = "research_tools", quiet = TRUE)
args <- commandArgs(trailingOnly = TRUE)
database_path <- if (length(args)) args[[1]] else file.path(
  root, "database", "paraguay_macro_pilot.duckdb"
)
output_dir <- if (length(args) >= 2L) args[[2]] else file.path(
  root, "outputs", "series_quality"
)
baseline_sha256 <- if (length(args) >= 3L) args[[3]] else Sys.getenv(
  "PARAGUAY_MACRO_BASELINE_SHA256", unset = NA_character_
)
if (!is.na(baseline_sha256) && !nzchar(baseline_sha256)) baseline_sha256 <- NA_character_
if (!is.na(baseline_sha256) && !grepl("^[0-9a-f]{64}$", baseline_sha256)) stop(
  "The baseline must be a full lowercase SHA-256 (64 hexadecimal characters).", call. = FALSE
)
con <- DBI::dbConnect(duckdb::duckdb(), database_path, read_only = TRUE)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
quality_temp <- tempfile("paraguay_macro_series_quality_")
dir.create(quality_temp, recursive = TRUE, showWarnings = FALSE)
on.exit(unlink(quality_temp, recursive = TRUE), add = TRUE)
DBI::dbExecute(con, paste0("SET temp_directory=", sql_string(quality_temp)))
write_series_quality_package(
  con, output_dir, database_path = database_path,
  baseline_sha256 = baseline_sha256
)
