# Supporting data: observations a challenge publishes for participants but does
# not forecast or score, such as hourly profiles beside daily targets. They have
# the targets' columns and position rules, but their variables need not be in
# the config, and no stage reads them: no scoring, no baselines.
#
#   <supporting_data_bucket>/project_id=<id>/duration=<D>/<name>.parquet  (+ .csv)

#' Where a supporting data file is published
#'
#' @inheritParams config_get
#' @param name The file's name, as in the `supporting_data` config list (letters,
#'   digits, `_` and `-`).
#' @param duration ISO 8601 duration of its rows, e.g. `"PT1H"`.
#' @param format `"parquet"` or `"csv"`.
#' @param scheme Passed to [bucket_uri()]: `"https"` for the public address.
#' @return The address of the file.
#' @export
supporting_data_url <- function(cfg, name, duration, format = c("parquet", "csv"),
                                scheme = "https") {
  format <- rlang::arg_match(format)
  bucket_uri(cfg, "supporting_data_bucket", paste0("project_id=", cfg$project_id),
             paste0("duration=", duration), paste0(name, ".", format), scheme = scheme)
}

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
  }
  problems
}
