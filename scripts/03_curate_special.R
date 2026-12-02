slug <- function(x) janitor::make_clean_names(normalize_label(x))

append_snapshot <- function(con, table_name, data, vintage_id) {
  if (table_has_vintage(con, table_name, vintage_id)) return(invisible(FALSE))
  if (DBI::dbExistsTable(con, table_name)) DBI::dbWriteTable(con, table_name, data, append = TRUE)
  else write_table_in_storage_layer(con, table_name, data)
  invisible(TRUE)
}

ensure_series_dimension <- function(con, series_meta) {
  defaults <- list(
    identity_basis = series_meta$series_id,
    identity_stability = rep("semantic", nrow(series_meta)),
    hierarchy_status = rep("not_applicable", nrow(series_meta)),
    # Only documented_source_parser() computes a real constant-price base year
    # today; every other series-dimension writer (icc, eve, fx_operations,
    # exchange-rate panels) gets NA here rather than being required to know
    # about a field that doesn't apply to them.
    price_base_year = rep(NA_character_, nrow(series_meta))
  )
  for (field in names(defaults)) if (!field %in% names(series_meta)) series_meta[[field]] <- defaults[[field]]
  expected <- c(
    "series_id", "source_id", "label", "unit", "scale", "frequency", "currency", "index_base",
    "hierarchy_level", "parent_series_id", "is_total", "identity_basis", "identity_stability",
    "hierarchy_status", "semantic_status", "first_vintage_id", "price_base_year"
  )
  missing <- setdiff(expected, names(series_meta))
  if (length(missing)) stop("Series-dimension contract missing field(s): ", paste(missing, collapse = ", "), call. = FALSE)
  series_meta <- series_meta %>% dplyr::select(dplyr::all_of(expected)) %>% distinct(series_id, .keep_all = TRUE)
  existing <- DBI::dbGetQuery(con, "SELECT series_id FROM dim_series")$series_id
  new <- series_meta %>% filter(!series_id %in% existing)
  if (nrow(new)) DBI::dbWriteTable(con, "dim_series", new, append = TRUE)
  if (exists("sync_source_specific_concepts", mode = "function")) sync_source_specific_concepts(con)
}

# The fact table is keyed on surrogate integers, so every row written to it has
# to carry them. They are looked up rather than generated here: assign_surrogate_keys()
# owns assignment, and a key invented at write time would not be the one the
# dimension already holds.
attach_surrogate_keys <- function(con, events) {
  if (!nrow(events)) return(events)
  columns <- table_column_names(con, "fact_series_events")
  if (!all(c("series_sk", "vintage_sk") %in% columns)) return(events)
  assign_surrogate_keys(con)
  series_keys <- DBI::dbGetQuery(con, "SELECT series_id, series_sk FROM dim_series")
  vintage_keys <- DBI::dbGetQuery(con, "SELECT vintage_id, vintage_sk FROM source_files")
  events <- events %>%
    left_join(series_keys, by = "series_id") %>%
    left_join(vintage_keys, by = "vintage_id")
  unresolved <- sum(is.na(events$series_sk) | is.na(events$vintage_sk))
  if (unresolved) stop(
    "Fact grain guard: ", unresolved, " observation(s) reference a series or vintage that has ",
    "no surrogate key.", call. = FALSE
  )
  events[intersect(columns, names(events))]
}

# A stored vintage that is not its own full statement must not be reused.
#
# Before commit 28fad59 a vintage recorded only the periods it changed. Those
# vintages are still stored, and both the pipeline (a completed vintage is
# reused without being written again) and the writer below (any existing event
# for the vintage returns early) would carry one forward as it is -- so a bundle
# that selects it drops every period it restated unchanged from the current
# views, the catalogue and the temporal gate.
#
# The guard does not try to reconstruct, from events, what a legacy vintage
# should have held: ingestion order is only first_ingested_at, which a retry
# keeps and which may be missing or tied, and a later tombstone can mask a gap.
# A vintage is accepted only on positive evidence, checked in this order:
#
# 1. Its own snapshot, where the parser kept one, must have a live event for
#    every series-period it holds a value for. A gap stops the update whatever
#    else holds.
# 2. vintage_statement_writes has a row for it: write_sparse_series() wrote it
#    as a whole statement, in the same transaction as its events.
# 3. It has a snapshot (and passed 1).
# 4. No other vintage has events for its source, or it is the first of them by
#    a known, strict first_ingested_at. The legacy writer compared a vintage
#    against earlier events only, so the first one wrote every observation.
#
# Anything else fails closed: an unknown or tied order, and a legacy vintage
# after the first with no snapshot, are refused rather than guessed. This
# stops; it never completes the data, because the missing values have to come
# from the vintage's own workbook.
VINTAGE_SNAPSHOT_TABLES <- c(
  "documented_series_snapshot", "consumer_confidence_snapshot",
  "eve_expectations_snapshot", "fx_operations_snapshot"
)

VINTAGE_STATEMENT_CONTRACT <- "whole_statement_28fad59"

vintage_snapshot_rows_sql <- function(con, vintage_id) {
  parts <- character()
  for (table in VINTAGE_SNAPSHOT_TABLES) {
    if (!database_object_exists(con, table)) next
    columns <- table_column_names(con, table)
    period <- intersect(c("period", "date"), columns)
    if (!all(c("vintage_id", "series_id", "value") %in% columns) || !length(period)) next
    parts <- c(parts, paste0(
      "SELECT DISTINCT s.series_id, CAST(s.", period[[1]], " AS DATE) AS period FROM ",
      project_qualified_name(table), " s WHERE s.vintage_id = ", sql_string(vintage_id),
      " AND s.value IS NOT NULL AND s.", period[[1]], " IS NOT NULL AND s.series_id IS NOT NULL"
    ))
  }
  if (!length(parts)) return(NULL)
  paste(parts, collapse = " UNION ")
}

vintage_statement_refusal <- function(item, reason) {
  stop(
    "Vintage ", item$vintage_id, " of source ", item$source_id, " cannot be reused: ", reason, " ",
    "Before commit 28fad59 a vintage recorded only the periods it changed, and reusing such a ",
    "vintage would drop every period it restated unchanged from the current views, the catalogue ",
    "and the temporal gate. Nothing has been completed or changed. Remediation: build a fresh ",
    "database from input_archive/ with rebuild_from_archive.R, which re-ingests every vintage with ",
    "the current writer and never overwrites production; check it, then run this update against it.",
    call. = FALSE
  )
}

assert_vintage_statement_complete <- function(con, item) {
  vintage <- sql_string(item$vintage_id)
  events <- project_qualified_name("fact_series_events")
  sources <- project_qualified_name("source_files")
  snapshot <- vintage_snapshot_rows_sql(con, item$vintage_id)
  if (!is.null(snapshot)) {
    gaps <- DBI::dbGetQuery(con, paste0(
      "SELECT count(*) AS n, count(DISTINCT series_id) AS series,",
      " min(series_id || ' ' || CAST(period AS VARCHAR)) AS example FROM (", snapshot, ") s",
      " WHERE NOT EXISTS (SELECT 1 FROM ", events, " x WHERE x.vintage_id = ", vintage,
      " AND x.series_id = s.series_id AND x.period = s.period AND NOT x.is_deleted)"
    ))
    if (gaps$n[[1]]) vintage_statement_refusal(item, paste0(
      "it has no live event for ", gaps$n[[1]], " series-period(s) across ", gaps$series[[1]],
      " series that its own snapshot records (e.g. ", gaps$example[[1]], ")."
    ))
  }
  # Every other vintage holding events for the source: through the series
  # dimension (which also finds a vintage missing from source_files) and through
  # source_files. A vintage with no events could not have been what the writer
  # compared against, so it does not count. Its ingestion order relative to this
  # vintage must be known and strict before anything else is judged: a peer with
  # no source_files row, no first_ingested_at, or the same one as this vintage or
  # as another peer -- or this vintage without one -- stops the check, because
  # neither which vintage came first nor which withdrawals this one had to record can then be established. No tie rule
  # and no ranking stands in for the missing order.
  registered <- DBI::dbGetQuery(con, paste0(
    "SELECT source_id, first_ingested_at FROM ", sources, " WHERE vintage_id = ", vintage
  ))
  source <- sql_string(if (nrow(registered)) dplyr::coalesce(
    registered$source_id[[1]], item$source_id
  ) else item$source_id)
  peers <- DBI::dbGetQuery(con, paste0(
    "WITH p AS (",
    " SELECT DISTINCT e.vintage_id FROM ", events, " e JOIN ",
    project_qualified_name("dim_series"), " d ON d.series_id = e.series_id",
    " WHERE d.source_id = ", source, " AND e.vintage_id <> ", vintage,
    " UNION SELECT f.vintage_id FROM ", sources, " f WHERE f.source_id = ", source,
    " AND f.vintage_id <> ", vintage,
    " AND EXISTS (SELECT 1 FROM ", events, " x WHERE x.vintage_id = f.vintage_id))",
    " SELECT count(*) AS n,",
    " count(*) FILTER (WHERE f.first_ingested_at IS NULL) AS unknown,",
    " count(*) FILTER (WHERE f.first_ingested_at = v.first_ingested_at) AS tied,",
    " count(*) FILTER (WHERE f.first_ingested_at < v.first_ingested_at) AS earlier,",
    " count(f.first_ingested_at) - count(DISTINCT f.first_ingested_at) AS peers_tied",
    " FROM p LEFT JOIN ", sources, " f USING (vintage_id)",
    " LEFT JOIN (SELECT first_ingested_at FROM ", sources, " WHERE vintage_id = ", vintage, ") v ON TRUE"
  ))
  own_order_unknown <- !nrow(registered) || is.na(registered$first_ingested_at[[1]])
  if (peers$n[[1]] && (own_order_unknown || peers$unknown[[1]] || peers$tied[[1]] ||
                       peers$peers_tied[[1]])) {
    vintage_statement_refusal(item, paste0(
      "its ingestion order relative to the ", peers$n[[1]], " other vintage(s) of its source is ",
      "unknown or tied (", if (own_order_unknown) "it has no first_ingested_at or no source_files row" else paste0(
        peers$unknown[[1]], " without a first_ingested_at or a source_files row, ",
        peers$tied[[1]], " ingested at the same time as it, ",
        peers$peers_tied[[1]], " ingested at the same time as another of them"
      ), "), so neither which vintage came first nor which withdrawals it had to record can be ",
      "established."
    ))
  }
  # A snapshot or a write record shows what the vintage published, not that it
  # recorded what it withdrew. So the retirements are reconciled first, as the
  # writer makes them: every series-period still live in the latest state of the
  # vintages before it needs an event in this vintage -- a value or a tombstone.
  # "Before" is a strictly earlier first_ingested_at (every peer's order is
  # known and strict by now), or a vintage this one's own revisions name as
  # their predecessor, which proves the order whatever was registered when. A
  # latest state that a publication-date tie leaves undecided between a value
  # and a tombstone, or that has no publication date, also stops.
  revised_from <- if (database_object_exists(con, "series_revisions")) paste0(
    " OR f.vintage_id IN (SELECT previous_vintage_id FROM ",
    project_qualified_name("series_revisions"), " WHERE new_vintage_id = ", vintage, ")"
  ) else ""
  retired <- DBI::dbGetQuery(con, paste0(
    "WITH v AS (SELECT vintage_id, first_ingested_at FROM ", sources, " WHERE vintage_id = ", vintage, "),",
    " prior AS (SELECT e.series_id, e.period, e.is_deleted, e.publication_date, rank() OVER (",
    "   PARTITION BY e.series_id, e.period ORDER BY e.publication_date DESC NULLS FIRST) AS rk",
    "  FROM ", events, " e LEFT JOIN ", sources, " f USING (vintage_id)",
    "  JOIN ", project_qualified_name("dim_series"), " d ON d.series_id = e.series_id",
    "  LEFT JOIN v ON TRUE",
    "  WHERE d.source_id = ", source, " AND e.vintage_id <> ", vintage,
    "  AND (f.first_ingested_at < v.first_ingested_at", revised_from, ")),",
    " latest AS (SELECT series_id, period, bool_and(NOT is_deleted) AS live,",
    "  bool_or(NOT is_deleted) AND bool_or(is_deleted) OR bool_or(publication_date IS NULL) AS undecided",
    "  FROM prior WHERE rk = 1 GROUP BY series_id, period)",
    " SELECT count(*) FILTER (WHERE live) AS n,",
    " count(DISTINCT series_id) FILTER (WHERE live) AS series,",
    " min(series_id || ' ' || CAST(period AS VARCHAR)) FILTER (WHERE live) AS example,",
    " count(*) FILTER (WHERE undecided) AS undecided",
    " FROM latest p WHERE (live OR undecided) AND NOT EXISTS (",
    "  SELECT 1 FROM ", events, " x WHERE x.vintage_id = ", vintage,
    "  AND x.series_id = p.series_id AND x.period = p.period)"
  ))
  if (retired$undecided[[1]]) vintage_statement_refusal(item, paste0(
    "for ", retired$undecided[[1]], " series-period(s) it has no event for, the vintages before ",
    "it leave the latest state undecided (a value and a tombstone with the same publication date, ",
    "or no publication date), so whether a withdrawal is unrecorded cannot be established."
  ))
  if (retired$n[[1]]) vintage_statement_refusal(item, paste0(
    "it has neither a value nor a tombstone for ", retired$n[[1]], " series-period(s) across ",
    retired$series[[1]], " series that the vintages before it still publish (e.g. ",
    retired$example[[1]], "), so a withdrawal is unrecorded."
  ))
  if (database_object_exists(con, "vintage_statement_writes") && DBI::dbGetQuery(con, paste0(
    "SELECT count(*) AS n FROM ", project_qualified_name("vintage_statement_writes"),
    " WHERE vintage_id = ", vintage
  ))$n[[1]]) return(invisible(TRUE))
  if (!is.null(snapshot) && DBI::dbGetQuery(con, paste0(
    "SELECT count(*) AS n FROM (", snapshot, ")"
  ))$n[[1]]) return(invisible(TRUE))
  if (!nrow(registered)) vintage_statement_refusal(item, paste0(
    "it is not registered in source_files, so its ingestion order is unknown, and it was not ",
    "written as a whole statement."
  ))
  # A legacy vintage passes below only as the first of its source, by its
  # registration. Its own revisions prove that it had a predecessor, whatever
  # was registered when -- a retry registered first and written after later
  # vintages -- and then the vintages it had to restate cannot be established
  # from the registration order. So any revision of it naming another vintage
  # stops the check (BZ-2).
  if (database_object_exists(con, "series_revisions")) {
    predecessors <- DBI::dbGetQuery(con, paste0(
      "SELECT count(DISTINCT previous_vintage_id) AS n, min(previous_vintage_id) AS example FROM ",
      project_qualified_name("series_revisions"), " WHERE new_vintage_id = ", vintage,
      " AND previous_vintage_id IS NOT NULL AND previous_vintage_id <> ", vintage
    ))
    if (predecessors$n[[1]]) vintage_statement_refusal(item, paste0(
      "its own revisions name ", predecessors$n[[1]], " predecessor vintage(s) (e.g. ",
      predecessors$example[[1]], "), so it was not the first vintage of its source whatever its ",
      "registration; it has no snapshot to check it against, and it was not written as a whole ",
      "statement."
    ))
  }
  if (!peers$n[[1]]) return(invisible(TRUE))
  if (peers$earlier[[1]]) vintage_statement_refusal(item, paste0(
    "it is not the first vintage of its source by a strict ingestion order (", peers$earlier[[1]],
    " other vintage(s) were ingested before it); it has no snapshot to check it against, and it ",
    "was not written as a whole statement."
  ))
  invisible(TRUE)
}

write_sparse_series <- function(con, observations, series_meta, item, publication_date) {
  # The vintage is checked before anything is written for it, dim_series included.
  existing_vintage <- DBI::dbGetQuery(con, paste0(
    "SELECT COUNT(*) AS n FROM fact_series_events WHERE vintage_id = ", sql_string(item$vintage_id)
  ))$n[[1]]
  if (existing_vintage) {
    assert_vintage_statement_complete(con, item)
    return(invisible(0L))
  }
  ensure_series_dimension(con, series_meta)
  observations <- observations %>%
    transmute(series_id, period = as.Date(period), value = as.numeric(value)) %>%
    filter(!is.na(period), !is.na(value)) %>% distinct(series_id, period, .keep_all = TRUE)
  historical_ids <- DBI::dbGetQuery(con, paste0(
    "SELECT series_id FROM dim_series WHERE source_id = ", sql_string(item$source_id)
  ))$series_id
  ids <- union(unique(series_meta$series_id), historical_ids)
  previous <- tibble(series_id = character(), period = as.Date(character()), previous_value = double(), previous_vintage_id = character())
  if (length(ids)) {
    id_sql <- paste(vapply(ids, sql_string, character(1)), collapse = ",")
    previous <- DBI::dbGetQuery(con, paste0(
      # The unfiltered twin: a revision is measured against what the database
      # already holds for the series, and during ingestion this release has not
      # been accepted yet. Reading the published view here would make every
      # observation of a not-yet-accepted release look new.
      "SELECT series_id, period, value AS previous_value, vintage_id AS previous_vintage_id FROM v_series_latest_all WHERE series_id IN (", id_sql, ")"
    )) %>% mutate(period = as.Date(period))
  }
  compared <- observations %>% left_join(previous, by = c("series_id", "period")) %>%
    mutate(changed = is.na(previous_vintage_id) | is.na(previous_value) | abs(value - previous_value) > 1e-12)
  # Every observation of the vintage gets an event, not only the changed ones.
  #
  # A bundle names one vintage per source, so replacing a workbook mints a
  # bundle without its predecessor, and the current carriers filter events to
  # the bundle the pointer names. An unchanged period whose only event sat in
  # the superseded vintage therefore vanished from v_series_latest,
  # v_series_observations and the catalogue, while the snapshot and the as-of
  # history still held it. Writing the vintage's whole statement keeps the
  # current views complete under the existing filter, and lets the as-of
  # ranking resolve any vintage on its own whatever order the files were
  # ingested in. Revisions and tombstones are still recorded only where the
  # value changed or disappeared.
  vintage_events <- compared %>% transmute(
    series_id, period, value, vintage_id = item$vintage_id,
    publication_date = as.Date(publication_date),
    value_hash = vapply(paste(series_id, period, format(value, digits = 17), sep = "|"), digest::digest, character(1), algo = "sha256", serialize = FALSE),
    is_deleted = FALSE, source_file = item$source_file
  )
  removed <- previous %>%
    anti_join(observations, by = c("series_id", "period")) %>%
    transmute(
      series_id, period, value = NA_real_, vintage_id = item$vintage_id,
      publication_date = as.Date(publication_date),
      value_hash = vapply(paste(series_id, period, "<deleted>", sep = "|"), digest::digest, character(1), algo = "sha256", serialize = FALSE),
      is_deleted = TRUE, source_file = item$source_file
    )
  events <- bind_rows(vintage_events, removed)
  if (nrow(events)) DBI::dbWriteTable(
    con, "fact_series_events", attach_surrogate_keys(con, events), append = TRUE
  )
  # The evidence assert_vintage_statement_complete() accepts for a vintage that
  # is neither the first of its source nor covered by a snapshot.
  DBI::dbExecute(con, paste0(
    "INSERT INTO ", project_qualified_name("vintage_statement_writes"),
    " VALUES (", sql_string(item$vintage_id), ", ", sql_string(VINTAGE_STATEMENT_CONTRACT),
    ", current_timestamp) ON CONFLICT DO NOTHING"
  ))
  changed_revisions <- compared %>% filter(changed, !is.na(previous_vintage_id)) %>% transmute(
    revision_id = vapply(paste(series_id, period, previous_vintage_id, item$vintage_id, sep = "|"), digest::digest, character(1), algo = "sha256", serialize = FALSE),
    series_id, period, previous_value, new_value = value, previous_vintage_id,
    new_vintage_id = item$vintage_id, publication_date = as.Date(publication_date),
    absolute_revision = abs(value - previous_value)
  )
  removal_revisions <- removed %>% left_join(previous, by = c("series_id", "period")) %>% transmute(
    revision_id = vapply(paste(series_id, period, previous_vintage_id, item$vintage_id, "deleted", sep = "|"), digest::digest, character(1), algo = "sha256", serialize = FALSE),
    series_id, period, previous_value, new_value = NA_real_, previous_vintage_id,
    new_vintage_id = item$vintage_id, publication_date = as.Date(publication_date),
    absolute_revision = NA_real_
  )
  revisions <- bind_rows(changed_revisions, removal_revisions)
  if (nrow(revisions)) DBI::dbWriteTable(con, "series_revisions", revisions, append = TRUE)
  create_series_views(con)
  nrow(events)
}

icc_parser <- function(con, item, dimensions, release_id, root, publication_date) {
  spec <- read_parser_spec(root, "icc")
  dims <- dimensions %>% filter(sheet_name == spec$sheet)
  if (nrow(dims) != 1L) stop("Structure guard: ICC sheet not found exactly once: ", spec$sheet, call. = FALSE)
  raw <- read_dimensioned_sheet(item$path, dims)
  anchor <- find_anchor_cell(raw, spec$anchor, spec$anchor_search_rows, spec$anchor_search_cols)
  metric_row <- anchor[["row"]] + spec$metric_row_offset
  first_metric_col <- anchor[["col"]] + 1L
  labels <- cell_character(extract_row_cells(raw, metric_row, first_metric_col:ncol(raw)))
  labels <- labels[!is.na(labels) & nzchar(trimws(labels))]
  check <- assert_same_structure(unlist(spec$expected_metrics), labels, "icc", spec$sheet, "metric_headers")
  record_structure_check(con, check, item$vintage_id, release_id)
  data_start <- anchor[["row"]] + spec$data_row_offset
  dates <- as_excel_date(raw[[anchor[["col"]]]][data_start:nrow(raw)])
  assert_plausible_dates(dates, "icc", spec$sheet)
  records <- lapply(seq_along(labels), function(j) {
    values <- as_number_or_na(raw[[first_metric_col + j - 1L]][data_start:nrow(raw)])
    tibble(
      vintage_id = item$vintage_id, release_id = release_id, publication_date = as.Date(publication_date),
      date = dates, metric = labels[[j]], value = values,
      source_file = item$source_file, source_sheet = spec$sheet,
      series_id = paste("icc", slug(labels[[j]]), sep = ":")
    ) %>% filter(!is.na(date), !is.na(value))
  })
  snapshot <- bind_rows(records)
  if (is.na(publication_date) && nrow(snapshot)) {
    publication_date <- max(snapshot$date)
    snapshot$publication_date <- publication_date
    set_source_publication_date(con, item$vintage_id, publication_date)
    update_archive_manifest_date(root, item$source_id, item$sha256, publication_date)
  }
  append_snapshot(con, "consumer_confidence_snapshot", snapshot, item$vintage_id)
  meta <- snapshot %>% distinct(series_id, metric) %>% transmute(
    series_id, source_id = "icc", label = metric, unit = spec$unit, scale = "units", frequency = spec$frequency,
    currency = NA_character_, index_base = NA_character_, hierarchy_level = "indicator",
    parent_series_id = NA_character_, is_total = FALSE, semantic_status = "curated",
    first_vintage_id = item$vintage_id
  )
  events <- write_sparse_series(con, snapshot %>% transmute(series_id, period = date, value), meta, item, publication_date)
  list(curated_rows = nrow(snapshot), event_rows = events, publication_date = publication_date, source_sheet = spec$sheet)
}

eve_unit <- function(block) {
  b <- normalize_label(block)
  if (str_detect(b, "tipo de cambio")) "pyg_per_usd"
  else if (str_detect(b, "pib")) "percent_change"
  else if (str_detect(b, "politica monetaria")) "percent"
  else "proportion"
}

eve_parser <- function(con, item, dimensions, release_id, root, publication_date) {
  spec <- read_parser_spec(root, "eve")
  dims <- dimensions %>% filter(sheet_name == spec$sheet)
  if (nrow(dims) != 1L) stop("Structure guard: EVE sheet not found exactly once: ", spec$sheet, call. = FALSE)
  raw <- read_dimensioned_sheet(item$path, dims)
  anchor <- find_anchor_cell(raw, spec$anchor, spec$anchor_search_rows, spec$anchor_search_cols)
  date_row <- anchor[["row"]] + spec$date_row_offset
  first_value_col <- anchor[["col"]] + spec$value_column_offset
  dates <- as_excel_date(extract_row_cells(raw, date_row, first_value_col:ncol(raw)))
  assert_plausible_dates(dates, "eve", spec$sheet)
  block <- NA_character_; records <- list(); layout <- character(); discarded <- list(); k <- 0L; d <- 0L
  expected_blocks <- unlist(spec$expected_blocks)
  for (r in (anchor[["row"]] + spec$data_row_offset):nrow(raw)) {
    label <- cell_character(raw[[anchor[["col"]]]][r])[[1]]
    if (is.na(label) || !nzchar(trimws(label))) next
    vals <- as_number_or_na(extract_row_cells(raw, r, first_value_col:ncol(raw)))
    if (normalize_label(label) %in% normalize_label(expected_blocks)) {
      block <- expected_blocks[[match(normalize_label(label), normalize_label(expected_blocks))]]
      layout <- c(layout, paste0("B:", block))
      next
    }
    if (all(is.na(vals))) {
      d <- d + 1L
      discarded[[d]] <- tibble(row_id = r, reason = "non_data_note", raw_label = label)
      next
    }
    if (is.na(block)) stop("Structure guard: EVE data row found before a recognized block at row ", r, call. = FALSE)
    layout <- c(layout, paste0("V:", label))
    keep <- !is.na(dates) & !is.na(vals)
    if (!any(keep)) next
    k <- k + 1L
    # Slug the scalars BEFORE tibble(). Inside tibble(), `block = block` creates
    # a column named `block`, and a later argument resolves `block` to that
    # recycled column, not to the loop scalar. slug() then uniquifies the
    # repeated values by position (bloque_de_inflacion, _2, ... _245), giving one
    # series_id per observation: 16 indicators became 2,760 one-observation series.
    block_slug <- slug(block); label_slug <- slug(label)
    records[[k]] <- tibble(
      vintage_id = item$vintage_id, release_id = release_id, publication_date = as.Date(publication_date),
      date = dates[keep], block = block, variable = label, value = vals[keep],
      source_file = item$source_file, source_sheet = spec$sheet,
      series_id = paste("eve", block_slug, label_slug, sep = ":")
    )
  }
  check <- assert_same_structure(unlist(spec$expected_layout), layout, "eve", spec$sheet, "block_variable_layout")
  record_structure_check(con, check, item$vintage_id, release_id)
  snapshot <- bind_rows(records)
  if (n_distinct(paste(snapshot$block, snapshot$variable)) != spec$expected_variable_count) {
    stop("Structure guard: EVE variable count differs from specification.", call. = FALSE)
  }
  if (is.na(publication_date) && nrow(snapshot)) {
    publication_date <- max(snapshot$date)
    snapshot$publication_date <- publication_date
    set_source_publication_date(con, item$vintage_id, publication_date)
    update_archive_manifest_date(root, item$source_id, item$sha256, publication_date)
  }
  append_snapshot(con, "eve_expectations_snapshot", snapshot, item$vintage_id)
  if (length(discarded)) {
    discarded_df <- bind_rows(discarded) %>% mutate(
      discard_id = vapply(paste(item$vintage_id, spec$sheet, row_id, reason, sep = "|"), digest::digest, character(1), algo = "sha256", serialize = FALSE),
      release_id = release_id, vintage_id = item$vintage_id, source_id = "eve", source_sheet = spec$sheet, .before = 1
    )
    DBI::dbWriteTable(con, "discarded_rows", discarded_df, append = TRUE)
  }
  meta <- snapshot %>% distinct(series_id, block, variable) %>% rowwise() %>% transmute(
    series_id, source_id = "eve", label = paste(block, variable, sep = " — "), unit = eve_unit(block), scale = "units",
    frequency = spec$frequency, currency = ifelse(str_detect(normalize_label(block), "tipo de cambio"), "PYG/USD", NA_character_),
    index_base = NA_character_, hierarchy_level = "expectation_horizon", parent_series_id = NA_character_,
    is_total = FALSE, semantic_status = "curated", first_vintage_id = item$vintage_id
  ) %>% ungroup()
  events <- write_sparse_series(con, snapshot %>% transmute(series_id, period = date, value), meta, item, publication_date)
  list(curated_rows = nrow(snapshot), event_rows = events, publication_date = publication_date, source_sheet = spec$sheet)
}

quarter_end <- function(year, quarter) month_end(year, quarter * 3L)

fx_parser <- function(con, item, dimensions, release_id, root, publication_date) {
  spec <- read_parser_spec(root, "fx_operations")
  dims <- dimensions %>% filter(sheet_name == spec$sheet)
  if (nrow(dims) != 1L) stop("Structure guard: FX sheet not found exactly once: ", spec$sheet, call. = FALSE)
  raw <- read_dimensioned_sheet(item$path, dims)
  anchor <- find_anchor_cell(raw, spec$anchor, spec$anchor_search_rows, spec$anchor_search_cols)
  header_row <- anchor[["row"]]
  observed_sectors <- cell_character(extract_row_cells(raw, header_row, anchor[["col"]]:(anchor[["col"]] + 10L)))
  observed_sectors <- observed_sectors[!is.na(observed_sectors) & nzchar(trimws(observed_sectors))]
  sector_check <- assert_same_structure(unlist(spec$expected_sector_headers), observed_sectors, "fx_operations", spec$sheet, "sector_headers")
  sub_row <- header_row + spec$subheader_row_offset
  observed_sub <- cell_character(extract_row_cells(raw, sub_row, (anchor[["col"]] + 1L):(anchor[["col"]] + 9L)))
  sub_check <- assert_same_structure(unlist(spec$expected_subheaders), observed_sub, "fx_operations", spec$sheet, "operation_headers")
  record_structure_check(con, bind_rows(sector_check, sub_check), item$vintage_id, release_id)
  mapping <- tibble(
    column_id = (anchor[["col"]] + 1L):(anchor[["col"]] + 10L),
    sector = c(rep("financial_sector", 3), rep("public_sector", 3), rep("other_operations", 3), "total"),
    operation = c("purchase", "sale", "net", "purchase", "sale", "net", "purchase", "sale", "net", "net")
  )
  start <- header_row + spec$data_row_offset
  current_year <- NA_integer_; rows <- list(); discarded <- list(); k <- 0L; d <- 0L
  month_map <- unlist(spec$month_labels)
  for (r in start:nrow(raw)) {
    label <- str_squish(cell_character(raw[[anchor[["col"]]]][r])[[1]])
    if (is.na(label) || !nzchar(label)) next
    numeric_values <- as_number_or_na(extract_row_cells(raw, r, mapping$column_id))
    is_year <- grepl("^[12][0-9]{3}$", label)
    is_quarter <- grepl("^T[1-4]$", toupper(label))
    is_month <- label %in% names(month_map)
    if (is_year) {
      current_year <- as.integer(label); frequency <- "annual"; period <- month_end(current_year, 12L); is_total <- TRUE; level <- "year"
    } else if (is_quarter && !is.na(current_year)) {
      q <- as.integer(sub("T", "", toupper(label))); frequency <- "quarterly"; period <- quarter_end(current_year, q); is_total <- TRUE; level <- "quarter"
    } else if (is_month && !is.na(current_year)) {
      frequency <- "monthly"; period <- month_end(current_year, month_map[[label]]); is_total <- FALSE; level <- "month"
    } else {
      d <- d + 1L
      discarded[[d]] <- tibble(row_id = r, reason = if (any(!is.na(numeric_values))) "unrecognized_period_with_values" else "non_data_note", raw_label = label)
      next
    }
    for (j in seq_len(nrow(mapping))) {
      if (is.na(numeric_values[[j]])) next
      k <- k + 1L
      parent_frequency <- if (frequency == "monthly") "quarterly" else if (frequency == "quarterly") "annual" else NA_character_
      rows[[k]] <- tibble(
        vintage_id = item$vintage_id, release_id = release_id, publication_date = as.Date(publication_date),
        period = as.Date(period), period_label = label, year = current_year, frequency = frequency,
        hierarchy_level = level, is_total = is_total, sector = mapping$sector[[j]], operation = mapping$operation[[j]],
        value = numeric_values[[j]], unit = "USD", scale = "millions",
        source_file = item$source_file, source_sheet = spec$sheet,
        series_id = paste("fx_operations", mapping$sector[[j]], mapping$operation[[j]], frequency, sep = ":"),
        parent_series_id = if (is.na(parent_frequency)) NA_character_ else paste("fx_operations", mapping$sector[[j]], mapping$operation[[j]], parent_frequency, sep = ":")
      )
    }
  }
  snapshot <- bind_rows(rows)
  if (nrow(snapshot)) assert_plausible_dates(snapshot$period, "fx_operations", spec$sheet)
  if (is.na(publication_date) && nrow(snapshot)) {
    monthly_periods <- snapshot$period[snapshot$frequency == "monthly"]
    publication_date <- if (length(monthly_periods)) max(monthly_periods) else max(snapshot$period)
    snapshot$publication_date <- publication_date
    set_source_publication_date(con, item$vintage_id, publication_date)
    update_archive_manifest_date(root, item$source_id, item$sha256, publication_date)
  }
  append_snapshot(con, "fx_operations_snapshot", snapshot, item$vintage_id)
  if (length(discarded)) {
    discarded_df <- bind_rows(discarded) %>% mutate(
      discard_id = vapply(paste(item$vintage_id, spec$sheet, row_id, reason, sep = "|"), digest::digest, character(1), algo = "sha256", serialize = FALSE),
      release_id = release_id, vintage_id = item$vintage_id, source_id = "fx_operations", source_sheet = spec$sheet, .before = 1
    )
    DBI::dbWriteTable(con, "discarded_rows", discarded_df, append = TRUE)
    risky <- discarded_df %>% filter(reason == "unrecognized_period_with_values")
    if (nrow(risky)) stop("FX parser found unrecognized period rows containing values; see discarded_rows.", call. = FALSE)
  }
  create_fx_operations_annual_views(con)
  meta <- snapshot %>% distinct(series_id, sector, operation, frequency, hierarchy_level, parent_series_id, is_total) %>% transmute(
    series_id, source_id = "fx_operations", label = paste(sector, operation, frequency, sep = " — "),
    unit = "USD", scale = "millions", frequency, currency = "USD", index_base = NA_character_, hierarchy_level,
    parent_series_id, is_total, semantic_status = "curated", first_vintage_id = item$vintage_id
  )
  events <- write_sparse_series(con, snapshot %>% transmute(series_id, period, value), meta, item, publication_date)
  list(curated_rows = nrow(snapshot), event_rows = events, publication_date = publication_date, source_sheet = spec$sheet)
}

ingest_curated_source <- function(con, item, dimensions, release_id, root, publication_date) {
  switch(item$ingest_mode,
         icc = icc_parser(con, item, dimensions, release_id, root, publication_date),
         eve = eve_parser(con, item, dimensions, release_id, root, publication_date),
         fx_operations = fx_parser(con, item, dimensions, release_id, root, publication_date),
         semantic_table = documented_source_parser(con, item, dimensions, release_id, root, publication_date),
         long_csv = long_csv_parser(con, item, dimensions, release_id, root, publication_date),
         imf_wide = imf_wide_parser(con, item, dimensions, release_id, root, publication_date),
         reference = ingest_reference_workbook(con, item, dimensions, release_id, root, publication_date),
         list(curated_rows = 0L, event_rows = 0L, publication_date = publication_date, source_sheet = NA_character_))
}

infer_credit_survey_publication_date <- function(item, dimensions) {
  dims <- dimensions %>% filter(sheet_name == "Índices")
  if (nrow(dims) != 1L) return(as.Date(NA))
  raw <- read_dimensioned_sheet(item$path, dims, max_rows = 12L)
  quarter_counts <- vapply(seq_len(nrow(raw)), function(r) {
    as.integer(sum(str_detect(normalize_label(cell_character(extract_row_cells(raw, r))), "trim"), na.rm = TRUE))
  }, integer(1))
  quarter_row <- which(quarter_counts >= 2L)
  if (length(quarter_row) != 1L || quarter_row[[1]] == 1L) return(as.Date(NA))
  year_row <- quarter_row[[1]] - 1L
  years <- suppressWarnings(as.integer(as_number_or_na(extract_row_cells(raw, year_row))))
  for (j in seq_along(years)) if (is.na(years[[j]]) && j > 1L) years[[j]] <- years[[j - 1L]]
  quarters <- suppressWarnings(as.integer(str_extract(cell_character(extract_row_cells(raw, quarter_row[[1]])), "[1-4]")))
  valid <- which(!is.na(years) & !is.na(quarters))
  if (!length(valid)) return(as.Date(NA))
  j <- tail(valid, 1)
  quarter_end(years[[j]], quarters[[j]])
}
