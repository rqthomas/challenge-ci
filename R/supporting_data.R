# Supporting data: observations a challenge publishes for participants but does
# not forecast or score, such as hourly profiles beside daily targets. They have
# the targets' columns and position rules, but their variables need not be in
# the config, and no stage reads them: no scoring, no baselines.
#
#   <supporting_data_bucket>/project_id=<id>/duration=<D>/<name>.parquet  (+ .csv)
#
# A dataset that grows every day (a weather forecast archive) is partitioned instead, one file per
# reference date or year, and only the partitions written in a run are touched:
#
#   <supporting_data_bucket>/project_id=<id>/duration=<D>/<name>/<partition>=<value>/part-0.parquet

#' Where a supporting data file is published
#'
#' @inheritParams config_get
#' @param name The file's name, as in the `supporting_data` config list (letters,
#'   digits, `_` and `-`).
#' @param duration ISO 8601 duration of its rows, e.g. `"PT1H"`.
#' @param format `"parquet"` or `"csv"`.
#' @param scheme Passed to [bucket_uri()]: `"https"` for the public address.
#' @param partition,value For a partitioned dataset ([write_supporting_partitions()]): the
#'   partition (`"reference_date"` or `"year"`) and one partition's value. Without `value`, the
#'   dataset's folder.
#' @return The address of the file (or folder).
#' @export
supporting_data_url <- function(cfg, name, duration, format = c("parquet", "csv"),
                                scheme = "https", partition = NULL, value = NULL) {
  format <- rlang::arg_match(format)
  base <- c(paste0("project_id=", cfg$project_id), paste0("duration=", duration))
  if (is.null(partition)) {
    file <- paste0(name, ".", format)
    return(bucket_uri(cfg, "supporting_data_bucket", base, file, scheme = scheme))
  }
  # A partitioned dataset: its folder, or one partition's file.
  parts <- c(base, name, if (!is.null(value)) c(paste0(partition, "=", value), "part-0.parquet"))
  url <- bucket_uri(cfg, "supporting_data_bucket", parts, scheme = scheme)
  if (is.null(value)) paste0(url, "/") else url
}

# The column sets the Data page can describe a supporting dataset with (`dataset_columns`).
supporting_columns <- c("targets", "forecasts", "weather")

#' Publish supporting data
#'
#' Writes observations that are published but not forecast (for example hourly
#' targets beside daily ones) as parquet, sorted by variable, site, position and
#' time, with a CSV copy beside it, at [supporting_data_url()]. The rows get the
#' targets' columns and position rules ([format_targets()]): position columns
#' checked and rounded, `z_ref` empty when `z` is. Unlike [write_targets()],
#' their variables need not be in the config. Duplicate rows (same site, time,
#' duration, variable and position) are an error. List the file in the config's
#' `supporting_data` so the dashboard's Data page shows it. Dry runs write
#' locally, like every upload.
#'
#' @param data A data frame with `site_id`, `datetime`, `variable` and
#'   `observation`, and any of the challenge's position columns.
#' @inheritParams supporting_data_url
#' @return The parquet file's destination, invisibly.
#' @export
write_supporting_data <- function(data, cfg, name, duration) {
  if (!rlang::is_string(name) || !grepl("^[A-Za-z0-9_-]+$", name)) {
    cli::cli_abort("{.arg name} must be letters, digits, `_` or `-`, not {.val {name}}.")
  }
  if (!rlang::is_string(duration) || !is_iso_duration(duration)) {
    cli::cli_abort("{.arg duration} must be an ISO 8601 duration such as {.val PT1H}.")
  }
  rows <- format_targets(data, cfg, duration)
  key <- c("site_id", "datetime", "duration", "variable", position_columns(cfg))
  n_dup <- sum(duplicated(rows[key]))
  if (n_dup > 0) {
    cli::cli_abort("{name}: {n_dup} duplicated row{?s} (same {paste(key, collapse = '/')}).")
  }

  folder <- tempfile("supporting")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))
  if (!is_dry_run()) remote_connect(cfg, "main")
  parquet <- file.path(folder, paste0(name, ".parquet"))
  conn <- local_duckdb()
  duckdb::duckdb_register(conn, "supporting_out", as.data.frame(rows))
  order_by <- paste(DBI::dbQuoteIdentifier(conn, c("variable", "site_id", position_columns(cfg),
                                                   "datetime")), collapse = ", ")
  DBI::dbExecute(conn, paste0(
    "COPY (SELECT * FROM supporting_out ORDER BY ", order_by, ") TO ",
    DBI::dbQuoteString(conn, parquet), " (FORMAT parquet, COMPRESSION zstd)"
  ))
  csv <- file.path(folder, paste0(name, ".csv"))
  readr::write_csv(rows, csv)
  dest <- supporting_data_url(cfg, name, duration, "parquet", scheme = "remote")
  upload_file(parquet, dest)
  upload_file(csv, supporting_data_url(cfg, name, duration, "csv", scheme = "remote"))
  log_step("{name}: {nrow(rows)} supporting row{?s} published")
  invisible(dest)
}

supporting_partitions <- c("reference_date", "year")

#' Publish a partitioned supporting dataset
#'
#' For supporting data that grows every day, such as an archive of weather forecasts: each
#' partition (one reference date, or one year) is written as one parquet file at
#' `<name>/<partition>=<value>/part-0.parquet` under [supporting_data_url()], and only the
#' partitions in `data` are written; the others are left as they are. Rows are sorted by
#' `site_id`, `parameter` (if present), `variable` and `datetime`, so a reader that filters on a
#' site skips the others. No CSV copy is written. Rows of a partition replace that partition
#' whole: to add to one, read it first ([read_supporting_partition()]). Dry runs write locally,
#' like every upload.
#'
#' @param data A data frame with `site_id`, `datetime` and `variable`, and the values in
#'   `observation` (observations) or `prediction` (a forecast, in the EFI long format with
#'   `reference_datetime`, `family` and `parameter`).
#' @param partition `"reference_date"` (the date of `reference_datetime`) or `"year"` (of
#'   `datetime`).
#' @inheritParams supporting_data_url
#' @return The files written, invisibly.
#' @export
write_supporting_partitions <- function(data, cfg, name, duration,
                                        partition = c("reference_date", "year")) {
  partition <- rlang::arg_match(partition)
  if (!rlang::is_string(name) || !grepl("^[A-Za-z0-9_-]+$", name)) {
    cli::cli_abort("{.arg name} must be letters, digits, `_` or `-`, not {.val {name}}.")
  }
  if (!rlang::is_string(duration) || !is_iso_duration(duration)) {
    cli::cli_abort("{.arg duration} must be an ISO 8601 duration such as {.val PT1H}.")
  }
  needed <- c("site_id", "datetime", "variable",
              if (partition == "reference_date") "reference_datetime")
  missing <- setdiff(needed, names(data))
  if (length(missing) > 0) cli::cli_abort("{name}: no {.field {missing}} column{?s}.")
  if (!any(c("observation", "prediction") %in% names(data))) {
    cli::cli_abort("{name}: the values must be in {.field observation} or {.field prediction}.")
  }
  data$datetime <- lubridate::as_datetime(data$datetime)
  key <- if (partition == "reference_date") {
    format(as.Date(lubridate::as_datetime(data$reference_datetime)))
  } else {
    format(data$datetime, "%Y", tz = "UTC")
  }
  if (anyNA(key)) cli::cli_abort("{name}: rows with no {partition}.")
  order <- intersect(c("site_id", "parameter", "variable", "datetime"), names(data))

  folder <- tempfile("supporting")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))
  if (!is_dry_run()) remote_connect(cfg, "main")
  conn <- local_duckdb()
  written <- character()
  for (value in sort(unique(key))) {
    rows <- data[key == value, , drop = FALSE]
    local <- file.path(folder, paste0(value, ".parquet"))
    duckdb::duckdb_register(conn, "partition_out", as.data.frame(rows), overwrite = TRUE)
    DBI::dbExecute(conn, paste0(
      "COPY (SELECT * FROM partition_out ORDER BY ",
      paste(DBI::dbQuoteIdentifier(conn, order), collapse = ", "), ") TO ",
      DBI::dbQuoteString(conn, local), " (FORMAT parquet, COMPRESSION zstd)"
    ))
    dest <- supporting_data_url(cfg, name, duration, scheme = "remote", partition = partition,
                                value = value)
    upload_file(local, dest)
    written <- c(written, dest)
  }
  log_step("{name}: {nrow(data)} row{?s} in {length(written)} partition{?s} published")
  invisible(written)
}

#' Read one partition of a partitioned supporting dataset
#'
#' @inheritParams write_supporting_partitions
#' @param value The partition's value (a date or a year).
#' @return A tibble, or `NULL` when the partition does not exist yet. In a dry run, a partition
#'   the run wrote locally is read from there.
#' @export
read_supporting_partition <- function(cfg, name, duration, partition, value) {
  dest <- supporting_data_url(cfg, name, duration, scheme = "remote", partition = partition,
                              value = value)
  local <- output_uri(dest)
  read <- function(path) {
    conn <- local_duckdb()
    query <- paste0("SELECT * FROM read_parquet(", DBI::dbQuoteString(conn, path),
                    ", hive_partitioning = false)")
    tibble::as_tibble(DBI::dbGetQuery(conn, query))
  }
  if (is_dry_run() && file.exists(local)) return(read(local))
  remote_connect(cfg, "main", anonymous = read_anonymously_without_key(cfg))
  if (!remote_exists(dest)) return(NULL)
  tmp <- tempfile(fileext = ".parquet")
  on.exit(unlink(tmp))
  remote_download(dest, tmp)
  read(tmp)
}

# The problems with the `supporting_data` list, for config_problems().
supporting_data_problems <- function(cfg) {
  entries <- cfg[["supporting_data"]]
  if (is.null(entries)) return(character())
  if (!is.list(entries) || !is.null(names(entries))) {
    return("must be a list of entries, each with `name`, `duration` and `description`")
  }
  problems <- character()
  if (!rlang::is_string(cfg$supporting_data_bucket)) {
    problems <- c(problems, "needs `supporting_data_bucket`, where the files are published")
  }
  for (i in seq_along(entries)) {
    e <- entries[[i]]
    where <- paste0("entry ", i, ": ")
    if (!is.list(e) || !rlang::is_string(e$name) || !grepl("^[A-Za-z0-9_-]+$", e$name)) {
      problems <- c(problems, paste0(where, "`name` must be letters, digits, `_` or `-`"))
    }
    if (!is.list(e) || !rlang::is_string(e$duration) || !is_iso_duration(e$duration)) {
      problems <- c(problems, paste0(where, "`duration` must be an ISO 8601 duration such as PT1H"))
    }
    if (is.list(e) && !is.null(e$description) && !rlang::is_string(e$description)) {
      problems <- c(problems, paste0(where, "`description` must be a single string"))
    }
    if (is.list(e) && !is.null(e$partition) && !isTRUE(e$partition %in% supporting_partitions)) {
      problems <- c(problems, paste0(where, "`partition` must be reference_date or year"))
    }
    if (is.list(e) && !is.null(e$columns) && !isTRUE(e$columns %in% supporting_columns)) {
      problems <- c(problems, paste0(where, "`columns` must be targets, forecasts or weather"))
    }
  }
  problems
}
