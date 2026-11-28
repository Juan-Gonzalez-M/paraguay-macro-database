# Targeted IMF SDMX acquisition into a staging folder.
#
#   Rscript acquire_imf_sdmx.R                          # every source with download_enabled TRUE
#   Rscript acquire_imf_sdmx.R --source imf_cpi,imf_eer
#   Rscript acquire_imf_sdmx.R --source=imf_cpi --dest=<folder> --pause=10
#
# One GET per dataflow, for Paraguay only (the key in config/imf_sdmx_contracts.csv),
# with at least two seconds between requests (default five). The IMF terms do not
# allow bulk download by automated means without permission, so this tool is
# user-initiated and targeted: it is never scheduled, never run by the pipeline
# and never run in CI.
#
# It writes only into the staging folder (default input/acquisition_candidates/imf_sdmx/)
# and refuses input/current/ and config/. For each source it writes the response
# bytes unmodified as "<registry base name>.sdmx.csv" and a sidecar
# "<file>.acquisition.csv" carrying the config/source_vintages.csv columns. It
# never overwrites a file. Recording the acquisition and placing the file are
# the operator's steps 3 and 4 of docs/ACQUISITION_RUNBOOK.md.
#
# A source whose download_enabled is FALSE (imf_wpfxi: product rights pending)
# is refused. There is no override.

IMF_SDMX_BASE_URL <- "https://api.imf.org/external/sdmx/2.1"
IMF_SDMX_ACCEPT <- "application/vnd.sdmx.data+csv;version=1.0.0"
IMF_SDMX_DEFAULT_DEST <- file.path("input", "acquisition_candidates", "imf_sdmx")
IMF_SDMX_MINIMUM_PAUSE <- 2
IMF_SDMX_VINTAGE_COLUMNS <- c(
  "source_id", "sha256", "original_filename", "official_release_date", "official_url",
  "release_identifier", "retrieved_at", "retrieval_method", "availability_quality",
  "license", "evidence"
)

imf_sdmx_read_config <- function(root, name) {
  utils::read.csv(
    file.path(root, "config", name), colClasses = "character", na.strings = character(),
    check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8"
  )
}

imf_sdmx_request_url <- function(contract, base_url = IMF_SDMX_BASE_URL) {
  paste0(
    base_url, "/data/", contract$agency, ",", contract$dataflow, ",", contract$version,
    "/", contract$key
  )
}

# The staged file name is the registry's own base name plus ".sdmx.csv", and it
# must match the registry pattern, so a staged file can be placed without renaming.
imf_sdmx_file_name <- function(registry_row) {
  pattern <- registry_row$file_pattern[[1]]
  base <- sub("^\\^", "", pattern)
  base <- sub("\\(\\\\\\.sdmx\\)\\?\\\\\\.csv\\$$", "", base)
  base <- gsub("\\\\([().])", "\\1", base)
  name <- paste0(base, ".sdmx.csv")
  if (!grepl(pattern, name, perl = TRUE)) stop(
    "Cannot derive an SDMX file name for ", registry_row$source_id[[1]],
    " that matches its registry file_pattern ", pattern, call. = FALSE
  )
  name
}

# The default fetcher: base R libcurl, one GET with the SDMX-CSV Accept header.
# download.file() raises on an HTTP error status. Base R does not expose the
# response status code or Content-Type of a successful transfer, so both are
# returned as NA and the caller verifies the body instead.
imf_sdmx_default_fetch <- function(url, accept) {
  target <- tempfile(fileext = ".sdmx.csv")
  on.exit(unlink(target), add = TRUE)
  status <- utils::download.file(
    url, target, method = "libcurl", quiet = TRUE, mode = "wb",
    headers = c(Accept = accept)
  )
  if (!identical(as.integer(status), 0L)) stop("download.file returned ", status, call. = FALSE)
  size <- file.info(target)$size
  list(
    status = NA_integer_, content_type = NA_character_,
    body = if (is.na(size) || size == 0) raw() else readBin(target, "raw", n = size),
    transport = "base R utils::download.file(method = 'libcurl'); success implies a 2xx status"
  )
}

imf_sdmx_check_response <- function(response, source_id) {
  if (!is.na(response$status) && !identical(as.integer(response$status), 200L)) stop(
    "IMF SDMX request for ", source_id, " returned HTTP status ", response$status, call. = FALSE
  )
  if (!is.na(response$content_type) && !grepl(
    "^(application/vnd\\.sdmx\\.data\\+csv|text/csv)", response$content_type, ignore.case = TRUE
  )) stop(
    "IMF SDMX request for ", source_id, " returned content type ", response$content_type,
    ", not SDMX-CSV.", call. = FALSE
  )
  if (!length(response$body)) stop("IMF SDMX request for ", source_id, " returned an empty body.", call. = FALSE)
  body <- response$body
  if (length(body) >= 3L && identical(as.integer(body[1:3]), c(239L, 187L, 191L))) body <- body[-(1:3)]
  head <- body[seq_len(min(length(body), 9L))]
  if (any(head == as.raw(0L)) || !identical(rawToChar(head), "DATAFLOW,")) stop(
    "IMF SDMX response for ", source_id, " does not begin with an SDMX-CSV header (DATAFLOW,).",
    call. = FALSE
  )
  invisible(TRUE)
}

# The LICENSE attribute when the response states one value throughout.
imf_sdmx_license <- function(body) {
  if (length(body) >= 3L && identical(as.integer(body[1:3]), c(239L, 187L, 191L))) body <- body[-(1:3)]
  text <- rawToChar(body)
  Encoding(text) <- "UTF-8"
  parsed <- tryCatch(readr::read_csv(
    I(text), col_types = readr::cols(.default = readr::col_character()), na = character(),
    trim_ws = FALSE, show_col_types = FALSE, progress = FALSE, lazy = FALSE
  ), error = function(e) NULL)
  if (is.null(parsed) || !"LICENSE" %in% names(parsed)) return("see IMF terms")
  values <- unique(parsed$LICENSE)
  values <- values[!is.na(values) & nzchar(values)]
  if (length(values) == 1L && all(parsed$LICENSE == values)) values else "see IMF terms"
}

imf_sdmx_inside <- function(path, folder) {
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  folder <- normalizePath(folder, winslash = "/", mustWork = FALSE)
  identical(path, folder) || startsWith(path, paste0(folder, "/"))
}

imf_sdmx_resolve_dest <- function(root, dest) {
  if (!grepl("^(/|[A-Za-z]:)", dest)) dest <- file.path(root, dest)
  forbidden <- c(file.path(root, "input", "current"), file.path(root, "config"))
  refuse_forbidden <- function(path) {
    for (folder in forbidden) {
      if (imf_sdmx_inside(path, folder)) stop(
        "--dest must be a staging folder, not inside ", folder,
        ". Place the file in input/current/ yourself after recording the acquisition.",
        call. = FALSE
      )
    }
  }
  # Refuse before creating anything, then again on the resolved path (symlinks).
  refuse_forbidden(dest)
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(dest)) stop("Cannot create the staging folder ", dest, call. = FALSE)
  dest <- normalizePath(dest, winslash = "/", mustWork = TRUE)
  refuse_forbidden(dest)
  dest
}

# Validates every requested source before any request is made: a refused or
# unknown source, or a file already staged, stops the whole run with nothing
# fetched.
imf_sdmx_plan <- function(root, sources = NULL, dest = IMF_SDMX_DEFAULT_DEST) {
  contracts <- imf_sdmx_read_config(root, "imf_sdmx_contracts.csv")
  registry <- imf_sdmx_read_config(root, "source_registry.csv")
  if (anyDuplicated(contracts$source_id)) stop("config/imf_sdmx_contracts.csv repeats a source_id.", call. = FALSE)
  if (!all(contracts$download_enabled %in% c("TRUE", "FALSE"))) stop(
    "config/imf_sdmx_contracts.csv: download_enabled must be TRUE or FALSE.", call. = FALSE
  )
  if (is.null(sources)) {
    sources <- contracts$source_id[contracts$download_enabled == "TRUE"]
  }
  unknown <- setdiff(sources, contracts$source_id)
  if (length(unknown)) stop(
    "No IMF SDMX contract for: ", paste(unknown, collapse = ", "), call. = FALSE
  )
  disabled <- sources[contracts$download_enabled[match(sources, contracts$source_id)] != "TRUE"]
  if (length(disabled)) stop(
    "IMF SDMX download is disabled for: ", paste(disabled, collapse = ", "),
    " (download_enabled = FALSE in config/imf_sdmx_contracts.csv). There is no override.",
    call. = FALSE
  )
  if (anyDuplicated(sources)) stop("A source is requested twice.", call. = FALSE)
  dest <- imf_sdmx_resolve_dest(root, dest)
  lapply(sources, function(source_id) {
    contract <- as.list(contracts[contracts$source_id == source_id, , drop = FALSE])
    registry_row <- registry[registry$source_id == source_id, , drop = FALSE]
    if (nrow(registry_row) != 1L) stop(
      "Expected one config/source_registry.csv row for ", source_id, call. = FALSE
    )
    file <- file.path(dest, imf_sdmx_file_name(registry_row))
    sidecar <- paste0(file, ".acquisition.csv")
    existing <- c(file, sidecar)[file.exists(c(file, sidecar))]
    if (length(existing)) stop(
      "Refusing to overwrite ", paste(existing, collapse = " and "), call. = FALSE
    )
    list(
      source_id = source_id, contract = contract, url = imf_sdmx_request_url(contract),
      file = file, sidecar = sidecar
    )
  })
}

imf_sdmx_acquire_one <- function(step, fetch, today) {
  response <- fetch(step$url, IMF_SDMX_ACCEPT)
  imf_sdmx_check_response(response, step$source_id)
  if (file.exists(step$file) || file.exists(step$sidecar)) stop(
    "Refusing to overwrite ", step$file, call. = FALSE
  )
  writeBin(response$body, step$file)
  sha256 <- digest::digest(file = step$file, algo = "sha256")
  if (!identical(sha256, digest::digest(response$body, algo = "sha256", serialize = FALSE))) stop(
    "Staged bytes for ", step$source_id, " differ from the response body.", call. = FALSE
  )
  status <- if (is.na(response$status)) "HTTP 2xx (status code not exposed by the transport)" else
    paste("HTTP", response$status)
  content_type <- if (is.na(response$content_type)) {
    "Content-Type not exposed by the transport; body verified to begin with the SDMX-CSV header DATAFLOW"
  } else paste("Content-Type:", response$content_type)
  record <- data.frame(
    source_id = step$source_id, sha256 = sha256, original_filename = basename(step$file),
    official_release_date = "", official_url = step$url, release_identifier = "",
    retrieved_at = today, retrieval_method = "imf_sdmx_api",
    availability_quality = "retrieval_time", license = imf_sdmx_license(response$body),
    evidence = paste0(
      status, "; ", content_type, "; Accept: ", IMF_SDMX_ACCEPT, "; one GET for dataflow ",
      step$contract$agency, ":", step$contract$dataflow, "(", step$contract$version, ") key ",
      step$contract$key, "; ", length(response$body), " bytes",
      if (!is.null(response$transport)) paste0("; ", response$transport) else ""
    ),
    stringsAsFactors = FALSE
  )[IMF_SDMX_VINTAGE_COLUMNS]
  utils::write.csv(record, step$sidecar, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  list(source_id = step$source_id, file = step$file, sidecar = step$sidecar, sha256 = sha256)
}

# fetch(url, accept) must return list(status, content_type, body = raw()); sleep
# is injectable so tests can observe the pauses without waiting.
imf_sdmx_acquire <- function(root, sources = NULL, dest = IMF_SDMX_DEFAULT_DEST, pause = 5,
                             fetch = imf_sdmx_default_fetch, sleep = Sys.sleep,
                             today = format(Sys.time(), "%Y-%m-%d", tz = "UTC")) {
  pause <- suppressWarnings(as.numeric(pause))
  if (length(pause) != 1L || is.na(pause) || pause < IMF_SDMX_MINIMUM_PAUSE) stop(
    "--pause must be at least ", IMF_SDMX_MINIMUM_PAUSE, " seconds.", call. = FALSE
  )
  if (!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", today)) stop("retrieved_at must be a date (YYYY-MM-DD).", call. = FALSE)
  plan <- imf_sdmx_plan(root, sources, dest)
  results <- vector("list", length(plan))
  for (i in seq_along(plan)) {
    if (i > 1L) sleep(pause)
    results[[i]] <- imf_sdmx_acquire_one(plan[[i]], fetch, today)
    message("Staged ", plan[[i]]$source_id, ": ", results[[i]]$file, " (sha256 ", results[[i]]$sha256, ")")
  }
  invisible(results)
}

imf_sdmx_parse_args <- function(args) {
  value_of <- function(flag) {
    hit <- which(args == flag | startsWith(args, paste0(flag, "=")))
    if (!length(hit)) return(NULL)
    if (length(hit) > 1L) stop(flag, " given more than once.", call. = FALSE)
    if (args[[hit]] == flag) {
      if (hit == length(args)) stop(flag, " needs a value.", call. = FALSE)
      args[[hit + 1L]]
    } else sub(paste0("^", flag, "="), "", args[[hit]])
  }
  known <- grepl("^--(source|dest|pause)(=|$)", args)
  values <- which(known & !grepl("=", args)) + 1L
  stray <- setdiff(which(!known), values)
  if (length(stray)) stop(
    "Unknown argument(s): ", paste(args[stray], collapse = " "),
    ". Usage: Rscript acquire_imf_sdmx.R [--source id,...] [--dest folder] [--pause seconds]",
    call. = FALSE
  )
  source <- value_of("--source")
  list(
    sources = if (is.null(source)) NULL else trimws(strsplit(source, ",", fixed = TRUE)[[1]]),
    dest = if (is.null(value_of("--dest"))) IMF_SDMX_DEFAULT_DEST else value_of("--dest"),
    pause = if (is.null(value_of("--pause"))) 5 else value_of("--pause")
  )
}

main <- function() {
  root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  if (!file.exists(file.path(root, "config", "imf_sdmx_contracts.csv"))) {
    stop("Run from the project root: Rscript acquire_imf_sdmx.R", call. = FALSE)
  }
  options <- imf_sdmx_parse_args(commandArgs(trailingOnly = TRUE))
  imf_sdmx_acquire(root, options$sources, options$dest, options$pause)
}

if (!interactive() && identical(environment(), globalenv())) main()
