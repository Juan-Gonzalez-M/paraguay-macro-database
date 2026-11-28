# IMF Data portal wide-export reader.
#
# The received files are not ordinary CSV. Each physical record is an outer
# semicolon-delimited envelope whose payload is a comma-delimited CSV record.
# Semicolons inside inner text split the envelope and metadata-rich exports may
# place a physical newline between adjacent inner fields. This reader restores
# that representation without rewriting the source bytes.

IMF_PERIOD_PATTERN <- "^(?:[0-9]{4}|[0-9]{4}-Q[1-4]|[0-9]{4}-M(?:0[1-9]|1[0-2])|[0-9]{4}-S[12])$"
IMF_DATASET_PATTERN <- "^([^:]+):([^()]+)\\(([^()]+)\\)$"

imf_detect_encoding <- function(path) {
  bytes <- readBin(path, "raw", n = min(file.info(path)$size, 3L))
  if (length(bytes) >= 3L && identical(as.integer(bytes[1:3]), c(239L, 187L, 191L))) {
    return("UTF-8-BOM")
  }
  probe <- readBin(path, "raw", n = min(file.info(path)$size, 100000L))
  converted <- suppressWarnings(iconv(rawToChar(probe), from = "UTF-8", to = "UTF-8"))
  if (!is.na(converted)) "UTF-8" else "windows-1252"
}

imf_read_lines <- function(path, encoding = imf_detect_encoding(path)) {
  from <- if (encoding == "UTF-8-BOM") "UTF-8" else encoding
  lines <- readLines(path, encoding = from, warn = FALSE, skipNul = FALSE)
  lines <- iconv(lines, from = from, to = "UTF-8", sub = NA_character_)
  if (anyNA(lines)) stop(
    "IMF export contains bytes that cannot be converted from ", encoding,
    " to UTF-8: ", basename(path), call. = FALSE
  )
  if (length(lines)) lines[[1]] <- sub("^\\ufeff", "", lines[[1]])
  lines
}

imf_parse_delimited_record <- function(text, separator) {
  connection <- textConnection(text, encoding = "UTF-8")
  on.exit(close(connection), add = TRUE)
  result <- utils::read.table(
    connection, header = FALSE, sep = separator, quote = "\\\"",
    comment.char = "", fill = TRUE, stringsAsFactors = FALSE,
    colClasses = "character", check.names = FALSE,
    allowEscapes = FALSE, blank.lines.skip = FALSE
  )
  if (!nrow(result)) character() else unname(as.character(result[1, , drop = TRUE]))
}

imf_outer_payload <- function(line) {
  fields <- imf_parse_delimited_record(line, ";")
  sub(";+$", "", paste(fields, collapse = ";"))
}

imf_parse_period <- function(period, frequency) {
  if (grepl("^[0-9]{4}-M[0-9]{2}$", period)) {
    return(as.Date(paste0(substr(period, 1L, 4L), "-", substr(period, 7L, 8L), "-01")))
  }
  if (grepl("^[0-9]{4}-Q[1-4]$", period)) {
    month <- (as.integer(substr(period, 7L, 7L)) - 1L) * 3L + 1L
    return(as.Date(sprintf("%s-%02d-01", substr(period, 1L, 4L), month)))
  }
  if (grepl("^[0-9]{4}-S[12]$", period)) {
    month <- if (substr(period, 7L, 7L) == "1") 1L else 7L
    return(as.Date(sprintf("%s-%02d-01", substr(period, 1L, 4L), month)))
  }
  if (grepl("^[0-9]{4}$", period)) return(as.Date(paste0(period, "-01-01")))
  stop("Unsupported IMF published period: ", period, " (frequency ", frequency, ")", call. = FALSE)
}

imf_period_end <- function(start, published_period) {
  if (grepl("-M", published_period)) return(seq(start, by = "1 month", length.out = 2L)[[2]] - 1)
  if (grepl("-Q", published_period)) return(seq(start, by = "3 months", length.out = 2L)[[2]] - 1)
  if (grepl("-S", published_period)) return(seq(start, by = "6 months", length.out = 2L)[[2]] - 1)
  as.Date(paste0(format(start, "%Y"), "-12-31"))
}

imf_read_wide_export <- function(path) {
  encoding <- imf_detect_encoding(path)
  lines <- imf_read_lines(path, encoding)
  if (!length(lines)) stop("IMF export is empty: ", path, call. = FALSE)
  payloads <- lapply(seq_along(lines), function(i) list(
    physical_start = i, physical_end = i, text = imf_outer_payload(lines[[i]])
  ))
  header <- imf_parse_delimited_record(payloads[[1]]$text, ",")
  if (!length(header) || header[[1]] != "DATASET") stop(
    "IMF export header does not begin with DATASET: ", basename(path), call. = FALSE
  )
  expected <- length(header)
  records <- vector("list", 0L)
  i <- 2L
  while (i <= length(payloads)) {
    current <- payloads[[i]]
    consumed <- 1L
    row <- tryCatch(imf_parse_delimited_record(current$text, ","), error = function(e) NULL)
    while ((is.null(row) || length(row) < expected) && i + consumed <= length(payloads)) {
      next_payload <- payloads[[i + consumed]]
      if (startsWith(next_payload$text, "IMF.")) break
      current$text <- paste0(current$text, ",", next_payload$text)
      current$physical_end <- next_payload$physical_end
      consumed <- consumed + 1L
      row <- tryCatch(imf_parse_delimited_record(current$text, ","), error = function(e) NULL)
    }
    if (is.null(row) || length(row) != expected) stop(
      "IMF inner CSV width mismatch in ", basename(path), " at physical line ",
      current$physical_start, ": expected ", expected, ", got ",
      if (is.null(row)) "unparseable" else length(row), call. = FALSE
    )
    records[[length(records) + 1L]] <- list(
      physical_start = current$physical_start, physical_end = current$physical_end, values = row
    )
    i <- i + consumed
  }
  matrix_values <- if (length(records)) do.call(rbind, lapply(records, `[[`, "values")) else
    matrix(character(), nrow = 0L, ncol = expected)
  data <- as.data.frame(matrix_values, stringsAsFactors = FALSE, check.names = FALSE)
  names(data) <- header
  data$source_record <- seq_len(nrow(data)) + 1L
  data$physical_start <- vapply(records, `[[`, integer(1), "physical_start")
  data$physical_end <- vapply(records, `[[`, integer(1), "physical_end")
  data$raw_payload <- vapply(records, function(record) {
    paste(payloads[record$physical_start:record$physical_end] |>
      vapply(`[[`, character(1), "text"), collapse = "\n")
  }, character(1))
  attr(data, "imf_encoding") <- encoding
  attr(data, "imf_header") <- header
  data
}

imf_normalize_wide_export <- function(data) {
  header <- attr(data, "imf_header")
  if (is.null(header)) header <- setdiff(names(data), c(
    "source_record", "physical_start", "physical_end", "raw_payload"
  ))
  period_columns <- header[grepl(IMF_PERIOD_PATTERN, header, perl = TRUE)]
  dimension_columns <- setdiff(header, period_columns)
  if (!length(period_columns)) stop("IMF export contains no recognized period columns.", call. = FALSE)
  frequency_column <- if ("FREQUENCY" %in% names(data)) "FREQUENCY" else if ("FREQ" %in% names(data)) "FREQ" else NA_character_
  rows <- vector("list", length(period_columns))
  for (j in seq_along(period_columns)) {
    period <- period_columns[[j]]
    keep <- !is.na(data[[period]]) & nzchar(data[[period]])
    if (!any(keep)) next
    part <- data[keep, c(
      dimension_columns, "source_record", "physical_start", "physical_end", "raw_payload"
    ), drop = FALSE]
    part$published_period <- period
    part$source_column <- match(period, header)
    part$raw_value <- data[[period]][keep]
    numeric_value <- suppressWarnings(as.numeric(part$raw_value))
    is_statistical <- !"OBS_MEASURE" %in% names(part) | part$OBS_MEASURE == "OBS_VALUE"
    if (any(is_statistical & is.na(numeric_value))) stop(
      "IMF numeric observation contains a non-numeric token at period ", period, call. = FALSE
    )
    part$value <- numeric_value
    frequency <- if (is.na(frequency_column)) "" else part[[frequency_column]]
    part$period_start <- as.Date(vapply(seq_len(nrow(part)), function(i) as.character(
      imf_parse_period(period, frequency[[i]])
    ), character(1)))
    part$period_end <- as.Date(vapply(seq_len(nrow(part)), function(i) as.character(
      imf_period_end(part$period_start[[i]], period)
    ), character(1)))
    rows[[j]] <- part
  }
  dplyr::bind_rows(rows)
}

imf_dataset_identity <- function(dataset) {
  match <- regexec(IMF_DATASET_PATTERN, dataset, perl = TRUE)
  values <- regmatches(dataset, match)[[1]]
  if (length(values) != 4L) stop("Invalid IMF DATASET identity: ", dataset, call. = FALSE)
  list(dataset = values[[1]], agency = values[[2]], dataflow = values[[3]], version = values[[4]])
}

imf_series_id <- function(source_id, dataset, series_code, obs_measure) {
  key <- paste(source_id, dataset, series_code, obs_measure, sep = "|")
  paste0(source_id, ":", substr(vapply(
    key, digest::digest, character(1), algo = "sha256", serialize = FALSE
  ), 1L, 24L))
}

read_imf_wide_contracts <- function(root) {
  readr::read_csv(
    file.path(root, "config", "imf_wide_contracts.csv"),
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE, progress = FALSE
  )
}

validate_imf_wide_contract <- function(item, parsed, normalized, root) {
  contracts <- read_imf_wide_contracts(root)
  contract <- contracts[contracts$source_id == item$source_id, , drop = FALSE]
  if (nrow(contract) != 1L) stop(
    "IMF contract guard: expected exactly one contract for ", item$source_id, call. = FALSE
  )
  datasets <- unique(parsed$DATASET)
  statistical <- !"OBS_MEASURE" %in% names(normalized) |
    normalized$OBS_MEASURE == "OBS_VALUE"
  # A blank contract sha256 means the contract is not pinned to one vintage: the
  # file's SHA-256 is still computed and recorded by the manifest (item$sha256)
  # for provenance. A present value remains an exact, fail-closed match.
  pinned_sha256 <- contract$sha256[[1]]
  sha256_pinned <- !is.na(pinned_sha256) && nzchar(trimws(pinned_sha256))
  checks <- c(
    sha256 = if (sha256_pinned) identical(item$sha256, pinned_sha256) else
      isTRUE(grepl("^[0-9a-f]{64}$", item$sha256)),
    dataset = identical(datasets, contract$dataset[[1]]),
    records = nrow(parsed) == as.integer(contract$data_records[[1]]),
    series = length(unique(parsed$SERIES_CODE)) == as.integer(contract$series_count[[1]]),
    observations = sum(statistical) == as.numeric(contract$observation_count[[1]]),
    metadata_values = sum(!statistical) == as.numeric(contract$metadata_value_count[[1]]),
    encoding = identical(attr(parsed, "imf_encoding"), contract$encoding[[1]])
  )
  if (!all(checks)) stop(
    "IMF contract guard failed for ", item$source_id, ": ",
    paste(names(checks)[!checks], collapse = ", "), call. = FALSE
  )
  invisible(contract)
}

imf_wide_parser <- function(con, item, dimensions, release_id, root, publication_date) {
  # The same seven sources can arrive as an SDMX-CSV response instead of a
  # portal export. The header's first field decides; the portal path below is
  # unchanged.
  if (identical(imf_export_format(item$path), "sdmx_csv")) {
    return(imf_sdmx_parser(con, item, dimensions, release_id, root, publication_date))
  }
  parsed <- imf_read_wide_export(item$path)
  normalized <- imf_normalize_wide_export(parsed)
  contract <- validate_imf_wide_contract(item, parsed, normalized, root)
  dataset_identity <- imf_dataset_identity(unique(parsed$DATASET))
  frequency_column <- if ("FREQUENCY" %in% names(parsed)) "FREQUENCY" else "FREQ"
  parsed$series_id <- imf_series_id(
    item$source_id, parsed$DATASET, parsed$SERIES_CODE, parsed$OBS_MEASURE
  )
  normalized$series_id <- imf_series_id(
    item$source_id, normalized$DATASET, normalized$SERIES_CODE, normalized$OBS_MEASURE
  )
  statistical_normalized <- normalized |>
    dplyr::filter(!"OBS_MEASURE" %in% names(normalized) | .data$OBS_MEASURE == "OBS_VALUE")
  metadata_normalized <- normalized |>
    dplyr::filter("OBS_MEASURE" %in% names(normalized) & .data$OBS_MEASURE != "OBS_VALUE")

  raw_records <- parsed |> dplyr::transmute(
    vintage_id = item$vintage_id, release_id = release_id, source_id = item$source_id,
    source_file = item$source_file, source_record = as.numeric(.data$source_record),
    physical_start = as.numeric(.data$physical_start), physical_end = as.numeric(.data$physical_end),
    dataset = .data$DATASET, series_code = .data$SERIES_CODE,
    obs_measure = .data$OBS_MEASURE, raw_payload = .data$raw_payload
  )
  DBI::dbExecute(con, paste0(
    "DELETE FROM imf_raw_records WHERE vintage_id = ", sql_string(item$vintage_id)
  ))
  DBI::dbWriteTable(con, "imf_raw_records", raw_records, append = TRUE)

  metadata_columns <- setdiff(attr(parsed, "imf_header"), grep(
    IMF_PERIOD_PATTERN, attr(parsed, "imf_header"), value = TRUE, perl = TRUE
  ))
  series_rows <- parsed |> dplyr::distinct(.data$series_id, .keep_all = TRUE) |>
    dplyr::transmute(
      vintage_id = item$vintage_id, release_id = release_id, source_id = item$source_id,
      dataset = .data$DATASET, agency = .env$dataset_identity$agency,
      dataflow = .env$dataset_identity$dataflow,
      dataflow_version = .env$dataset_identity$version, series_id = .data$series_id,
      series_code = .data$SERIES_CODE, obs_measure = .data$OBS_MEASURE,
      frequency = .data[[frequency_column]], source_record = as.numeric(.data$source_record)
    )
  DBI::dbExecute(con, paste0(
    "DELETE FROM imf_series_snapshot WHERE vintage_id = ", sql_string(item$vintage_id)
  ))
  DBI::dbWriteTable(con, "imf_series_snapshot", series_rows, append = TRUE)

  dimension_rows <- lapply(metadata_columns, function(column) {
    parsed |> dplyr::transmute(
      series_id = .data$series_id, dimension = column,
      value = as.character(.data[[column]]), basis = "published_imf_export",
      evidence = paste0(item$source_file, "#record=", .data$source_record),
      derived_at = Sys.time()
    ) |> dplyr::filter(!is.na(.data$value), nzchar(.data$value))
  }) |> dplyr::bind_rows() |> dplyr::distinct(.data$series_id, .data$dimension, .keep_all = TRUE)
  series_ids_sql <- paste(vapply(unique(series_rows$series_id), sql_string, character(1)), collapse = ",")
  if (nzchar(series_ids_sql)) DBI::dbExecute(con, paste0(
    "DELETE FROM series_dimension WHERE series_id IN (", series_ids_sql,
    ") AND basis='published_imf_export'"
  ))
  if (nrow(dimension_rows)) DBI::dbWriteTable(con, "series_dimension", dimension_rows, append = TRUE)

  series_meta <- parsed |>
    dplyr::filter(!"OBS_MEASURE" %in% names(parsed) | .data$OBS_MEASURE == "OBS_VALUE") |>
    dplyr::distinct(.data$series_id, .keep_all = TRUE) |>
    dplyr::transmute(
      series_id = .data$series_id, source_id = item$source_id,
      label = if ("INDICATOR" %in% names(parsed)) .data$INDICATOR else .data$SERIES_CODE,
      unit = if ("UNIT" %in% names(parsed)) dplyr::na_if(.data$UNIT, "") else "source_units",
      scale = if ("SCALE" %in% names(parsed)) dplyr::na_if(.data$SCALE, "") else "source_scale",
      frequency = tolower(.data[[frequency_column]]), currency = NA_character_,
      index_base = NA_character_, hierarchy_level = "imf_series",
      parent_series_id = NA_character_, is_total = FALSE,
      identity_basis = paste(.data$DATASET, .data$SERIES_CODE, .data$OBS_MEASURE, sep = "|"),
      identity_stability = "semantic", hierarchy_status = "unreviewed",
      semantic_status = "provisional", first_vintage_id = item$vintage_id,
      price_base_year = NA_character_
    ) |>
    dplyr::mutate(
      unit = dplyr::coalesce(.data$unit, "source_units"),
      scale = dplyr::coalesce(.data$scale, "source_scale")
    )

  observation_snapshot <- statistical_normalized |> dplyr::transmute(
    vintage_id = item$vintage_id, release_id = release_id, source_id = item$source_id,
    series_id = .data$series_id, published_period = .data$published_period,
    period_start = .data$period_start, period_end = .data$period_end,
    value = .data$value, raw_value = .data$raw_value,
    source_record = as.numeric(.data$source_record), source_column = as.numeric(.data$source_column)
  )
  DBI::dbExecute(con, paste0(
    "DELETE FROM imf_observation_snapshot WHERE vintage_id = ", sql_string(item$vintage_id)
  ))
  DBI::dbWriteTable(con, "imf_observation_snapshot", observation_snapshot, append = TRUE)

  metadata_snapshot <- metadata_normalized |> dplyr::transmute(
    vintage_id = item$vintage_id, release_id = release_id, source_id = item$source_id,
    series_id = .data$series_id, metadata_measure = .data$OBS_MEASURE,
    published_period = .data$published_period, period_start = .data$period_start,
    period_end = .data$period_end, text_value = .data$raw_value,
    source_record = as.numeric(.data$source_record), source_column = as.numeric(.data$source_column)
  )
  DBI::dbExecute(con, paste0(
    "DELETE FROM imf_metadata_snapshot WHERE vintage_id = ", sql_string(item$vintage_id)
  ))
  if (nrow(metadata_snapshot)) {
    DBI::dbWriteTable(con, "imf_metadata_snapshot", metadata_snapshot, append = TRUE)
  }
  events <- if (nrow(observation_snapshot)) {
    write_sparse_series(
      con,
      observation_snapshot |> dplyr::transmute(
        series_id = .data$series_id, period = .data$period_start, value = .data$value
      ),
      series_meta, item, publication_date
    )
  } else 0L
  list(
    curated_rows = nrow(parsed), event_rows = events, publication_date = publication_date,
    source_sheet = "data", observations = nrow(observation_snapshot),
    metadata_values = nrow(metadata_snapshot), contract = contract
  )
}

# --- IMF SDMX 2.1 REST responses (SDMX-CSV 1.0) ------------------------------
#
# An SDMX-CSV response is ordinary RFC 4180 CSV: one record per observation,
# DATAFLOW first, then the dimensions in DSD order, TIME_PERIOD, OBS_VALUE and
# the attributes. Quoted attribute text may span physical lines. The contract
# for each source is config/imf_sdmx_contracts.csv; the frequency vocabulary is
# config/imf_sdmx_frequency_codes.csv. Series identity reuses imf_series_id()
# with DATASET = the DATAFLOW value and SERIES_CODE = the dimension codes joined
# by "." in DSD order, so the identity formula is the portal path's.

IMF_SDMX_NUMERIC_PATTERN <- "^[-+]?(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)(?:[eE][-+]?[0-9]+)?$"
IMF_SDMX_DIMENSION_BASIS <- "published_imf_sdmx"

# "sdmx_csv" when the first header field is DATAFLOW, "portal_wide" otherwise.
# Anything that is not SDMX-CSV keeps going to the portal reader, which has its
# own fail-closed header guard.
imf_export_format <- function(path) {
  if (is.null(path) || length(path) != 1L || is.na(path) || !file.exists(path)) return(NA_character_)
  bytes <- readBin(path, "raw", n = 64L)
  if (length(bytes) >= 3L && identical(as.integer(bytes[1:3]), c(239L, 187L, 191L))) {
    bytes <- bytes[-(1:3)]
  }
  if (!length(bytes) || any(bytes == as.raw(0L))) return("portal_wide")
  if (startsWith(rawToChar(bytes), "DATAFLOW,")) "sdmx_csv" else "portal_wide"
}

read_imf_sdmx_contracts <- function(root) {
  readr::read_csv(
    file.path(root, "config", "imf_sdmx_contracts.csv"),
    col_types = readr::cols(.default = readr::col_character()),
    na = character(), show_col_types = FALSE, progress = FALSE
  )
}

read_imf_sdmx_frequency_codes <- function(root) {
  codes <- readr::read_csv(
    file.path(root, "config", "imf_sdmx_frequency_codes.csv"),
    col_types = readr::cols(.default = readr::col_character()),
    na = character(), show_col_types = FALSE, progress = FALSE
  )
  if (anyDuplicated(codes$frequency_code) || any(!nzchar(codes$frequency_code)) ||
      any(!nzchar(codes$frequency)) || any(!nzchar(codes$period_pattern))) stop(
    "config/imf_sdmx_frequency_codes.csv must name each code once, with a frequency and a period pattern.",
    call. = FALSE
  )
  codes
}

# One contract row as the parser uses it. The key must name one position per
# dimension; a non-blank position is a code every keyed record must carry.
imf_sdmx_contract_from_row <- function(row) {
  dimensions <- strsplit(row$dimensions[[1]], "|", fixed = TRUE)[[1]]
  key <- strsplit(row$key[[1]], ".", fixed = TRUE)[[1]]
  # strsplit drops trailing empty pieces; restore them from the dot count.
  key <- c(key, rep("", lengths(regmatches(row$key[[1]], gregexpr(".", row$key[[1]], fixed = TRUE))) + 1L - length(key)))
  observation_attributes <- if (nzchar(row$observation_attributes[[1]])) {
    strsplit(row$observation_attributes[[1]], "|", fixed = TRUE)[[1]]
  } else character()
  if (!length(dimensions) || anyDuplicated(dimensions) || any(!nzchar(dimensions))) stop(
    "IMF SDMX contract for ", row$source_id[[1]], " has an invalid dimension list.", call. = FALSE
  )
  if (length(key) != length(dimensions)) stop(
    "IMF SDMX contract for ", row$source_id[[1]], ": key '", row$key[[1]], "' has ",
    length(key), " positions for ", length(dimensions), " dimensions.", call. = FALSE
  )
  if (!"FREQUENCY" %in% dimensions) stop(
    "IMF SDMX contract for ", row$source_id[[1]], " has no FREQUENCY dimension.", call. = FALSE
  )
  if (!row$download_enabled[[1]] %in% c("TRUE", "FALSE")) stop(
    "IMF SDMX contract for ", row$source_id[[1]], ": download_enabled must be TRUE or FALSE.",
    call. = FALSE
  )
  list(
    source_id = row$source_id[[1]], agency = row$agency[[1]], dataflow = row$dataflow[[1]],
    version = row$version[[1]], dimensions = dimensions, key = key,
    observation_attributes = observation_attributes,
    download_enabled = identical(row$download_enabled[[1]], "TRUE"),
    identity = paste0(row$agency[[1]], ":", row$dataflow[[1]], "(", row$version[[1]], ")")
  )
}

imf_sdmx_contract <- function(root, source_id) {
  contracts <- read_imf_sdmx_contracts(root)
  row <- contracts[contracts$source_id == source_id, , drop = FALSE]
  if (nrow(row) != 1L) stop(
    "IMF SDMX contract guard: expected exactly one row for ", source_id,
    " in config/imf_sdmx_contracts.csv, found ", nrow(row), ".", call. = FALSE
  )
  imf_sdmx_contract_from_row(row)
}

# Reads every record as character, quote-aware across physical lines. Each
# record keeps its ordinal (the header is record 1, as in the portal reader),
# its first and last physical line, and its exact text without the terminating
# line break as raw_payload.
imf_read_sdmx_csv <- function(path) {
  size <- file.info(path)$size
  if (is.na(size) || size == 0) stop("IMF SDMX-CSV file is empty: ", basename(path), call. = FALSE)
  encoding <- imf_detect_encoding(path)
  bytes <- readBin(path, "raw", n = size)
  if (encoding == "UTF-8-BOM") bytes <- bytes[-(1:3)]
  if (any(bytes == as.raw(0L))) stop(
    "IMF SDMX-CSV file contains NUL bytes: ", basename(path), call. = FALSE
  )
  text <- rawToChar(bytes)
  if (encoding == "windows-1252") {
    text <- iconv(text, from = "windows-1252", to = "UTF-8", sub = NA_character_)
  } else {
    Encoding(text) <- "UTF-8"
  }
  if (is.na(text)) stop(
    "IMF SDMX-CSV file cannot be converted to UTF-8: ", basename(path), call. = FALSE
  )
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  quotes <- nchar(lines, type = "bytes") - nchar(gsub("\"", "", lines, fixed = TRUE), type = "bytes")
  open <- cumsum(as.numeric(quotes)) %% 2
  if (open[[length(open)]] != 0) stop(
    "IMF SDMX-CSV file ends inside a quoted field: ", basename(path), call. = FALSE
  )
  ends <- which(open == 0)
  starts <- c(1L, utils::head(ends, -1L) + 1L)
  texts <- character(length(ends))
  single <- starts == ends
  texts[single] <- lines[starts[single]]
  multi <- which(!single)
  texts[multi] <- vapply(multi, function(k) paste(lines[starts[[k]]:ends[[k]]], collapse = "\n"), character(1))
  texts <- sub("\r$", "", texts)
  if (any(!nzchar(texts))) stop(
    "IMF SDMX-CSV file has a blank physical line at line ", starts[!nzchar(texts)][[1]],
    ": ", basename(path), call. = FALSE
  )
  fields <- readr::read_csv(
    I(paste(texts, collapse = "\n")), col_names = FALSE,
    col_types = readr::cols(.default = readr::col_character()), na = character(),
    quote = "\"", trim_ws = FALSE, skip_empty_rows = FALSE, comment = "",
    name_repair = "minimal", show_col_types = FALSE, progress = FALSE, lazy = FALSE
  )
  problems <- readr::problems(fields)
  if (nrow(problems) || nrow(fields) != length(texts) || anyNA(fields)) stop(
    "IMF SDMX-CSV width or quoting mismatch in ", basename(path),
    if (nrow(problems)) paste0(" at record ", problems$row[[1]], ": ", problems$expected[[1]],
                               ", got ", problems$actual[[1]]) else
      paste0(": ", nrow(fields), " parsed rows for ", length(texts), " records"),
    call. = FALSE
  )
  header <- unname(unlist(fields[1L, , drop = TRUE]))
  if (!length(header) || header[[1]] != "DATAFLOW") stop(
    "IMF SDMX-CSV header does not begin with DATAFLOW: ", basename(path), call. = FALSE
  )
  if (anyDuplicated(header) || any(!nzchar(header))) stop(
    "IMF SDMX-CSV header has blank or repeated column names: ", basename(path), call. = FALSE
  )
  data <- as.data.frame(fields[-1L, , drop = FALSE], stringsAsFactors = FALSE)
  names(data) <- header
  data$source_record <- seq_len(nrow(data)) + 1L
  data$physical_start <- as.integer(starts[-1L])
  data$physical_end <- as.integer(ends[-1L])
  data$raw_payload <- texts[-1L]
  attr(data, "imf_encoding") <- encoding
  attr(data, "imf_header") <- header
  attr(data, "imf_format") <- "sdmx_csv"
  data
}

imf_sdmx_guard_header <- function(header, contract) {
  prefix <- c("DATAFLOW", contract$dimensions, "TIME_PERIOD", "OBS_VALUE")
  if (length(header) < length(prefix) || !identical(header[seq_along(prefix)], prefix)) stop(
    "IMF SDMX header guard failed for ", contract$source_id, ": expected the header to begin ",
    paste(prefix, collapse = ","), "; found ",
    paste(utils::head(header, length(prefix)), collapse = ","), call. = FALSE
  )
  attributes <- header[-seq_along(prefix)]
  missing <- setdiff(contract$observation_attributes, attributes)
  if (length(missing)) stop(
    "IMF SDMX header guard failed for ", contract$source_id,
    ": contract observation attribute(s) absent from the header: ",
    paste(missing, collapse = ", "), call. = FALSE
  )
  attributes
}

# The whole SDMX interpretation without a database: guards, identity, period
# bounds, observations, observation-level metadata, series-level attributes
# and the record accounting. Every record is either an observation, a keyed
# record with a blank OBS_VALUE, or a record with a blank dimension code and a
# blank OBS_VALUE; anything else stops.
imf_sdmx_normalize <- function(parsed, contract, frequency_codes, source_id = contract$source_id) {
  header <- attr(parsed, "imf_header")
  attributes <- imf_sdmx_guard_header(header, contract)
  if (!nrow(parsed)) stop(
    "IMF SDMX-CSV response for ", source_id, " has a header and no records.", call. = FALSE
  )
  wrong <- parsed$DATAFLOW != contract$identity
  if (any(wrong)) stop(
    "IMF SDMX dataflow guard failed for ", source_id, ": record ",
    parsed$source_record[wrong][[1]], " carries DATAFLOW '", parsed$DATAFLOW[wrong][[1]],
    "', the contract names ", contract$identity, call. = FALSE
  )
  dims <- contract$dimensions
  blank_key <- Reduce(`|`, lapply(dims, function(d) parsed[[d]] == ""))
  blank_value <- parsed$OBS_VALUE == ""
  if (any(blank_key & !blank_value)) stop(
    "IMF SDMX key guard failed for ", source_id, ": record ",
    parsed$source_record[blank_key & !blank_value][[1]],
    " has a blank dimension code and a non-blank OBS_VALUE.", call. = FALSE
  )
  parsed$DATASET <- parsed$DATAFLOW
  parsed$SERIES_CODE <- do.call(paste, c(unname(as.list(parsed[dims])), sep = "."))
  parsed$OBS_MEASURE <- "OBS_VALUE"
  parsed$imf_blank_key <- blank_key

  keyed <- parsed[!blank_key, , drop = FALSE]
  for (j in seq_along(dims)) {
    if (!nzchar(contract$key[[j]])) next
    off <- keyed[[dims[[j]]]] != contract$key[[j]]
    if (any(off)) stop(
      "IMF SDMX key guard failed for ", source_id, ": record ", keyed$source_record[off][[1]],
      " has ", dims[[j]], " = '", keyed[[dims[[j]]]][off][[1]], "', the contract key fixes '",
      contract$key[[j]], "'.", call. = FALSE
    )
  }
  unknown <- setdiff(unique(keyed$FREQUENCY), frequency_codes$frequency_code)
  if (length(unknown)) stop(
    "IMF SDMX frequency code(s) not in config/imf_sdmx_frequency_codes.csv for ", source_id, ": ",
    paste(unknown, collapse = ", "), call. = FALSE
  )
  frequency_row <- match(keyed$FREQUENCY, frequency_codes$frequency_code)
  keyed$imf_frequency <- frequency_codes$frequency[frequency_row]
  period_ok <- logical(nrow(keyed))
  for (i in unique(frequency_row)) {
    rows <- frequency_row == i
    period_ok[rows] <- grepl(frequency_codes$period_pattern[[i]], keyed$TIME_PERIOD[rows], perl = TRUE)
  }
  if (any(!period_ok)) stop(
    "IMF SDMX period guard failed for ", source_id, ": record ", keyed$source_record[!period_ok][[1]],
    " has TIME_PERIOD '", keyed$TIME_PERIOD[!period_ok][[1]], "' for frequency ",
    keyed$FREQUENCY[!period_ok][[1]], call. = FALSE
  )
  duplicate <- duplicated(keyed[c("SERIES_CODE", "TIME_PERIOD")])
  if (any(duplicate)) stop(
    "IMF SDMX grain guard failed for ", source_id, ": series ", keyed$SERIES_CODE[duplicate][[1]],
    " repeats TIME_PERIOD ", keyed$TIME_PERIOD[duplicate][[1]], " at record ",
    keyed$source_record[duplicate][[1]], call. = FALSE
  )
  periods <- unique(keyed$TIME_PERIOD)
  first_frequency <- keyed$FREQUENCY[match(periods, keyed$TIME_PERIOD)]
  period_start <- as.Date(vapply(seq_along(periods), function(i) as.character(
    imf_parse_period(periods[[i]], first_frequency[[i]])
  ), character(1)))
  period_end <- as.Date(vapply(seq_along(periods), function(i) as.character(
    imf_period_end(period_start[[i]], periods[[i]])
  ), character(1)))
  position <- match(keyed$TIME_PERIOD, periods)
  keyed$period_start <- period_start[position]
  keyed$period_end <- period_end[position]

  has_value <- keyed$OBS_VALUE != ""
  numeric_ok <- grepl(IMF_SDMX_NUMERIC_PATTERN, keyed$OBS_VALUE, perl = TRUE)
  if (any(has_value & !numeric_ok)) stop(
    "IMF numeric observation contains a non-numeric token for ", source_id, " at record ",
    keyed$source_record[has_value & !numeric_ok][[1]], ", period ",
    keyed$TIME_PERIOD[has_value & !numeric_ok][[1]], call. = FALSE
  )
  observations <- keyed[has_value, , drop = FALSE]
  observations <- data.frame(
    SERIES_CODE = observations$SERIES_CODE, DATASET = observations$DATASET,
    published_period = observations$TIME_PERIOD, period_start = observations$period_start,
    period_end = observations$period_end, raw_value = observations$OBS_VALUE,
    value = as.numeric(observations$OBS_VALUE), source_record = observations$source_record,
    source_column = match("OBS_VALUE", header), stringsAsFactors = FALSE
  )

  metadata <- dplyr::bind_rows(lapply(contract$observation_attributes, function(attribute) {
    present <- keyed[[attribute]] != ""
    if (!any(present)) return(NULL)
    data.frame(
      SERIES_CODE = keyed$SERIES_CODE[present], DATASET = keyed$DATASET[present],
      metadata_measure = attribute, published_period = keyed$TIME_PERIOD[present],
      period_start = keyed$period_start[present], period_end = keyed$period_end[present],
      text_value = keyed[[attribute]][present], source_record = keyed$source_record[present],
      source_column = match(attribute, header), stringsAsFactors = FALSE
    )
  }))
  if (!nrow(metadata)) metadata <- data.frame(
    SERIES_CODE = character(), DATASET = character(), metadata_measure = character(),
    published_period = character(), period_start = as.Date(character()),
    period_end = as.Date(character()), text_value = character(), source_record = integer(),
    source_column = integer(), stringsAsFactors = FALSE
  )

  # Every non-observation attribute must be constant within a series. A blank
  # cell is the attribute's absence on that record (the long blank-value
  # padding carries no attributes), not a second value.
  series_attributes <- setdiff(attributes, contract$observation_attributes)
  first <- !duplicated(keyed$SERIES_CODE)
  series <- keyed[first, c("SERIES_CODE", "DATASET", dims, "imf_frequency", "source_record"), drop = FALSE]
  series_values <- list()
  for (attribute in series_attributes) {
    present <- keyed[[attribute]] != ""
    if (!any(present)) next
    counts <- tapply(keyed[[attribute]][present], keyed$SERIES_CODE[present], function(x) length(unique(x)))
    if (any(counts > 1L)) stop(
      "IMF SDMX series-attribute guard failed for ", source_id, ": ", attribute,
      " takes more than one value within series ", names(counts)[counts > 1L][[1]],
      ". If it is observation-level, list it in observation_attributes of ",
      "config/imf_sdmx_contracts.csv.", call. = FALSE
    )
    codes <- keyed$SERIES_CODE[present]
    keep <- !duplicated(codes)
    series_values[[attribute]] <- data.frame(
      SERIES_CODE = codes[keep], dimension = attribute, value = keyed[[attribute]][present][keep],
      source_record = keyed$source_record[present][keep], stringsAsFactors = FALSE
    )
  }
  dimension_values <- dplyr::bind_rows(c(
    lapply(dims, function(d) data.frame(
      SERIES_CODE = series$SERIES_CODE, dimension = d, value = series[[d]],
      source_record = series$source_record, stringsAsFactors = FALSE
    )),
    series_values
  ))
  attribute_of <- function(attribute) {
    rows <- series_values[[attribute]]
    if (is.null(rows)) return(rep(NA_character_, nrow(series)))
    rows$value[match(series$SERIES_CODE, rows$SERIES_CODE)]
  }
  series$label <- dplyr::coalesce(attribute_of("SERIES_NAME"), series$SERIES_CODE)
  series$unit <- if ("UNIT" %in% dims) dplyr::na_if(series$UNIT, "") else attribute_of("UNIT")
  series$scale <- if ("SCALE" %in% dims) dplyr::na_if(series$SCALE, "") else attribute_of("SCALE")

  accounting <- list(
    records = nrow(parsed),
    series = nrow(series),
    observations = nrow(observations),
    blank_value_records = sum(!blank_key & blank_value),
    blank_key_records = sum(blank_key),
    metadata_values = nrow(metadata)
  )
  if (accounting$records != accounting$observations + accounting$blank_value_records +
      accounting$blank_key_records) stop(
    "IMF SDMX record accounting does not reconcile for ", source_id, call. = FALSE
  )
  list(
    parsed = parsed, header = header, attributes = attributes,
    series_attributes = series_attributes, series = series, observations = observations,
    metadata = metadata, dimension_values = dimension_values, accounting = accounting,
    contract = contract
  )
}

# Contract validation for an SDMX file: dataflow identity and header (enforced
# in imf_sdmx_normalize) and a well-formed SHA-256. Counts are not pinned: the
# response is a query result, not a fixed export.
validate_imf_sdmx_contract <- function(item, prepared, root) {
  contract <- prepared$contract
  if (!isTRUE(grepl("^[0-9a-f]{64}$", item$sha256))) stop(
    "IMF SDMX contract guard failed for ", item$source_id, ": sha256", call. = FALSE
  )
  if (!identical(unique(prepared$parsed$DATASET), contract$identity)) stop(
    "IMF SDMX contract guard failed for ", item$source_id, ": dataset", call. = FALSE
  )
  wide <- read_imf_wide_contracts(root)
  wide <- wide[wide$source_id == item$source_id, , drop = FALSE]
  if (nrow(wide) == 1L && !identical(wide$dataset[[1]], contract$identity)) stop(
    "IMF SDMX contract guard failed for ", item$source_id, ": config/imf_sdmx_contracts.csv names ",
    contract$identity, " and config/imf_wide_contracts.csv names ", wide$dataset[[1]], call. = FALSE
  )
  invisible(contract)
}

imf_sdmx_parser <- function(con, item, dimensions, release_id, root, publication_date) {
  contract <- imf_sdmx_contract(root, item$source_id)
  parsed <- imf_read_sdmx_csv(item$path)
  prepared <- imf_sdmx_normalize(parsed, contract, read_imf_sdmx_frequency_codes(root), item$source_id)
  validate_imf_sdmx_contract(item, prepared, root)
  parsed <- prepared$parsed
  identity <- imf_dataset_identity(contract$identity)

  raw_records <- parsed |> dplyr::transmute(
    vintage_id = item$vintage_id, release_id = release_id, source_id = item$source_id,
    source_file = item$source_file, source_record = as.numeric(.data$source_record),
    physical_start = as.numeric(.data$physical_start), physical_end = as.numeric(.data$physical_end),
    dataset = .data$DATASET, series_code = .data$SERIES_CODE,
    obs_measure = .data$OBS_MEASURE, raw_payload = .data$raw_payload
  )
  DBI::dbExecute(con, paste0(
    "DELETE FROM imf_raw_records WHERE vintage_id = ", sql_string(item$vintage_id)
  ))
  DBI::dbWriteTable(con, "imf_raw_records", raw_records, append = TRUE)

  series <- prepared$series
  series$series_id <- imf_series_id(item$source_id, series$DATASET, series$SERIES_CODE, "OBS_VALUE")
  metadata <- prepared$metadata
  metadata$series_id <- if (nrow(metadata)) imf_series_id(
    item$source_id, metadata$DATASET, metadata$SERIES_CODE, metadata$metadata_measure
  ) else character()
  frequency_code <- stats::setNames(series$FREQUENCY, series$SERIES_CODE)
  metadata_series <- metadata[!duplicated(metadata$series_id), , drop = FALSE]
  series_rows <- dplyr::bind_rows(
    data.frame(
      series_id = series$series_id, series_code = series$SERIES_CODE, obs_measure = "OBS_VALUE",
      frequency = series$FREQUENCY, source_record = as.numeric(series$source_record),
      stringsAsFactors = FALSE
    ),
    data.frame(
      series_id = metadata_series$series_id, series_code = metadata_series$SERIES_CODE,
      obs_measure = metadata_series$metadata_measure,
      frequency = unname(frequency_code[metadata_series$SERIES_CODE]),
      source_record = as.numeric(metadata_series$source_record), stringsAsFactors = FALSE
    )
  ) |> dplyr::transmute(
    vintage_id = item$vintage_id, release_id = release_id, source_id = item$source_id,
    dataset = contract$identity, agency = identity$agency, dataflow = identity$dataflow,
    dataflow_version = identity$version, series_id = .data$series_id,
    series_code = .data$series_code, obs_measure = .data$obs_measure,
    frequency = .data$frequency, source_record = .data$source_record
  )
  DBI::dbExecute(con, paste0(
    "DELETE FROM imf_series_snapshot WHERE vintage_id = ", sql_string(item$vintage_id)
  ))
  DBI::dbWriteTable(con, "imf_series_snapshot", series_rows, append = TRUE)

  series_id_of <- stats::setNames(series$series_id, series$SERIES_CODE)
  dimension_rows <- prepared$dimension_values |>
    dplyr::filter(!is.na(.data$value), nzchar(.data$value)) |>
    dplyr::transmute(
      series_id = unname(series_id_of[.data$SERIES_CODE]), dimension = .data$dimension,
      value = .data$value, basis = IMF_SDMX_DIMENSION_BASIS,
      evidence = paste0(item$source_file, "#record=", .data$source_record),
      derived_at = Sys.time()
    )
  series_ids_sql <- paste(vapply(unique(series$series_id), sql_string, character(1)), collapse = ",")
  if (nzchar(series_ids_sql)) DBI::dbExecute(con, paste0(
    "DELETE FROM series_dimension WHERE series_id IN (", series_ids_sql,
    ") AND basis=", sql_string(IMF_SDMX_DIMENSION_BASIS)
  ))
  if (nrow(dimension_rows)) DBI::dbWriteTable(con, "series_dimension", dimension_rows, append = TRUE)

  series_meta <- series |> dplyr::transmute(
    series_id = .data$series_id, source_id = item$source_id, label = .data$label,
    unit = dplyr::coalesce(.data$unit, "source_units"),
    scale = dplyr::coalesce(.data$scale, "source_scale"),
    frequency = .data$imf_frequency, currency = NA_character_,
    index_base = NA_character_, hierarchy_level = "imf_series",
    parent_series_id = NA_character_, is_total = FALSE,
    identity_basis = paste(.data$DATASET, .data$SERIES_CODE, "OBS_VALUE", sep = "|"),
    identity_stability = "semantic", hierarchy_status = "unreviewed",
    semantic_status = "provisional", first_vintage_id = item$vintage_id,
    price_base_year = NA_character_
  )

  observation_snapshot <- prepared$observations |> dplyr::transmute(
    vintage_id = item$vintage_id, release_id = release_id, source_id = item$source_id,
    series_id = unname(series_id_of[.data$SERIES_CODE]), published_period = .data$published_period,
    period_start = .data$period_start, period_end = .data$period_end,
    value = .data$value, raw_value = .data$raw_value,
    source_record = as.numeric(.data$source_record), source_column = as.numeric(.data$source_column)
  )
  DBI::dbExecute(con, paste0(
    "DELETE FROM imf_observation_snapshot WHERE vintage_id = ", sql_string(item$vintage_id)
  ))
  DBI::dbWriteTable(con, "imf_observation_snapshot", observation_snapshot, append = TRUE)

  metadata_snapshot <- metadata |> dplyr::transmute(
    vintage_id = item$vintage_id, release_id = release_id, source_id = item$source_id,
    series_id = .data$series_id, metadata_measure = .data$metadata_measure,
    published_period = .data$published_period, period_start = .data$period_start,
    period_end = .data$period_end, text_value = .data$text_value,
    source_record = as.numeric(.data$source_record), source_column = as.numeric(.data$source_column)
  )
  DBI::dbExecute(con, paste0(
    "DELETE FROM imf_metadata_snapshot WHERE vintage_id = ", sql_string(item$vintage_id)
  ))
  if (nrow(metadata_snapshot)) {
    DBI::dbWriteTable(con, "imf_metadata_snapshot", metadata_snapshot, append = TRUE)
  }
  events <- if (nrow(observation_snapshot)) {
    write_sparse_series(
      con,
      observation_snapshot |> dplyr::transmute(
        series_id = .data$series_id, period = .data$period_start, value = .data$value
      ),
      series_meta, item, publication_date
    )
  } else 0L
  list(
    curated_rows = nrow(parsed), event_rows = events, publication_date = publication_date,
    source_sheet = "data", observations = nrow(observation_snapshot),
    metadata_values = nrow(metadata_snapshot), contract = contract,
    accounting = prepared$accounting, format = "sdmx_csv"
  )
}

# Stored-population guard for an SDMX vintage. Counts are not pinned, so the
# stored tables are checked against each other and against the contract
# identity: every record stored, one dataflow, every observation traceable to a
# stored record of its series, and every metadata series registered.
validate_imf_sdmx_stored_population <- function(con, item, root) {
  contract <- imf_sdmx_contract(root, item$source_id)
  vintage <- sql_string(item$vintage_id)
  counts <- DBI::dbGetQuery(con, paste0(
    "SELECT (SELECT count(*) FROM ", project_qualified_name("imf_raw_records"),
    " WHERE vintage_id=", vintage, ") records,",
    "(SELECT count(*) FROM ", project_qualified_name("imf_raw_records"),
    " WHERE vintage_id=", vintage, " AND dataset IS DISTINCT FROM ", sql_string(contract$identity),
    ") foreign_dataset,",
    "(SELECT count(*) FROM ", project_qualified_name("imf_observation_snapshot"),
    " WHERE vintage_id=", vintage, ") observations,",
    "(SELECT count(*) FROM ", project_qualified_name("imf_observation_snapshot"), " o LEFT JOIN ",
    project_qualified_name("imf_series_snapshot"), " s ON s.vintage_id=o.vintage_id AND ",
    "s.series_id=o.series_id AND s.obs_measure='OBS_VALUE' LEFT JOIN ",
    project_qualified_name("imf_raw_records"), " r ON r.vintage_id=o.vintage_id AND ",
    "r.source_record=o.source_record AND r.series_code=s.series_code",
    " WHERE o.vintage_id=", vintage, " AND r.source_record IS NULL) untraceable_observations,",
    "(SELECT count(*) FROM ", project_qualified_name("imf_metadata_snapshot"), " m LEFT JOIN ",
    project_qualified_name("imf_series_snapshot"), " s ON s.vintage_id=m.vintage_id AND ",
    "s.series_id=m.series_id AND s.obs_measure=m.metadata_measure",
    " WHERE m.vintage_id=", vintage, " AND s.series_id IS NULL) unregistered_metadata,",
    "(SELECT count(*) FROM ", project_qualified_name("imf_series_snapshot"),
    " WHERE vintage_id=", vintage, " AND obs_measure='OBS_VALUE') series,",
    "(SELECT count(*) FROM ", project_qualified_name("imf_metadata_snapshot"),
    " WHERE vintage_id=", vintage, ") metadata_values"
  ))
  # Counts are not pinned in configuration, so the file itself is the reference:
  # it is parsed again and every stored population must equal its accounting.
  # A lost or extra observation, metadata value, record or series fails here.
  expected <- imf_sdmx_normalize(
    imf_read_sdmx_csv(item$path), contract, read_imf_sdmx_frequency_codes(root), item$source_id
  )$accounting
  if (counts$records[[1]] == 0 || counts$foreign_dataset[[1]] != 0 ||
      counts$observations[[1]] > counts$records[[1]] ||
      counts$untraceable_observations[[1]] != 0 || counts$unregistered_metadata[[1]] != 0 ||
      counts$series[[1]] == 0 ||
      counts$records[[1]] != expected$records ||
      counts$observations[[1]] != expected$observations ||
      counts$metadata_values[[1]] != expected$metadata_values ||
      counts$series[[1]] != expected$series) stop(
    "IMF stored-population guard failed for ", item$source_id, " (SDMX): stored records/",
    "observations/metadata/series ", counts$records[[1]], "/", counts$observations[[1]], "/",
    counts$metadata_values[[1]], "/", counts$series[[1]], ", file accounting ",
    expected$records, "/", expected$observations, "/", expected$metadata_values, "/",
    expected$series, call. = FALSE
  )
  invisible(counts)
}
