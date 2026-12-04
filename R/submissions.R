# Processing new submissions: download from the submissions bucket and from
# contributors' git repositories (see repo_submissions.R); check, filter to the
# challenge's own rows, standardise, and write to the forecasts bucket as
# parquet plus summaries. Both sources share one processed-submissions record
# and one record of the forecast units already stored.
#
# Since 2026-09-08 the NRP submissions key has had ListBucket permission only:
# GetObject and DeleteObject return "Insufficient permissions". The bucket's
# own policy grants GetObject-by-ACL and DeleteObject to everyone, so an
# anonymous client can read and delete but cannot list. We therefore list with
# the authenticated alias and read and delete through an anonymous one. Because
# deleting may fail, we also keep our own record (the "manifest") of every
# submission handled, on the main store, and skip those keys. Drop the
# anonymous alias once NRP restores the key's permissions. Operators: see
# "The submissions bucket workaround" in docs/operations.md.

# The file-name themes of the challenge's target groups.
challenge_themes <- function(cfg) {
  unname(purrr::imap_chr(cfg$target_groups, \(g, group) g$theme %||% tolower(group)))
}

# Remote connections (aliases) used for the submissions bucket.
submissions_alias <- "submissions"
submissions_public_alias <- "submissions_public"

# Files handled between two writes of the record.
record_batch_size <- 25L

# The record -----------------------------------------------------------------

empty_record <- function() {
  tibble::tibble(key = character(), sha = character(), status = character())
}

#' Read the record of processed submissions
#'
#' A CSV with a row for each file the CI has handled: its `key`, the file's
#' `sha` (a git blob SHA for repositories) and the `status` it ended with. A
#' file with only a `key` column (the first version of the record) counts as
#' processed.
#'
#' Only a record that does not exist yet starts a new, empty one. Any other
#' error (access, network) stops the run, because carrying on with an empty
#' record would overwrite the real one and reprocess every submission.
#'
#' @inheritParams config_get
#' @return A tibble with `key`, `sha` and `status`.
#' @export
read_manifest <- function(cfg) {
  remote <- bucket_uri(cfg, "processed_submissions", scheme = "remote")
  if (!remote_exists(remote)) {
    cli::cli_inform("No processed-submissions record found; starting a new one.")
    return(empty_record())
  }
  local <- tempfile(fileext = ".csv")
  on.exit(unlink(local))
  remote_download(remote, local)
  manifest <- readr::read_csv(local, col_types = readr::cols(.default = "c"), progress = FALSE)
  if (!"key" %in% names(manifest)) {
    cli::cli_abort("Processed-submissions record {.path {remote}} has no {.field key} column.")
  }
  for (col in setdiff(c("sha", "status"), names(manifest))) manifest[[col]] <- NA_character_
  manifest$status <- dplyr::coalesce(manifest$status, "processed")
  manifest[, c("key", "sha", "status")]
}

#' @rdname read_manifest
#' @param record The record to write: a tibble with `key`, `sha` and `status`.
#' @export
write_manifest <- function(cfg, record) {
  local <- tempfile(fileext = ".csv")
  on.exit(unlink(local))
  readr::write_csv(record[, c("key", "sha", "status")], local)
  upload_file(local, bucket_uri(cfg, "processed_submissions", scheme = "remote"))
}

#' What the record stops from being looked at again
#'
#' A file is held by its path and its content: the token is the key plus the
#' file's SHA (a repository's git blob SHA, a bucket object's ETag). A file whose
#' content changes under the same name (an edited file, or a bucket upload that
#' reuses a name such as `forecast.csv`) is therefore read again, whatever its
#' status was; only the units (model, reference date, variable, duration) not
#' stored yet are kept from it, see [process_submission()]. A row with no SHA
#' (records written before SHAs were kept) holds its key whatever the content.
#'
#' @param record From [read_manifest()].
#' @return A character vector of tokens: `key`, or `key@sha`.
#' @export
manifest_tokens <- function(record) {
  by_sha <- !is.na(record$sha) & nzchar(record$sha)
  # (paste0() of empty vectors is "@", not nothing.)
  held_by_sha <- character()
  if (any(by_sha)) held_by_sha <- paste0(record$key[by_sha], "@", record$sha[by_sha])
  unique(c(record$key[!by_sha], held_by_sha))
}

record_add <- function(state, key, sha, status) {
  state$record <- dplyr::bind_rows(
    state$record[state$record$key != key, ],
    tibble::tibble(key = key, sha = sha, status = status)
  )
}

# The forecast units already stored -------------------------------------------

# A unit is one model's forecast for one variable and duration issued on one
# reference date. A file holds many; the first rows stored for a unit win.
# The record is a CSV next to the processed-submissions record, read once per
# run into a set, so checking a file's units costs no remote calls.

units_remote <- function(cfg) {
  remote <- bucket_uri(cfg, "processed_submissions", scheme = "remote")
  if (endsWith(remote, ".csv")) {
    sub("\\.csv$", "_units.csv", remote)
  } else {
    paste0(remote, "_units.csv")
  }
}

new_units <- function(keys = character()) {
  units <- new.env()
  units$set <- new.env(hash = TRUE, parent = emptyenv())
  units$dirty <- FALSE
  for (key in unique(keys)) assign(key, TRUE, envir = units$set)
  units
}

unit_keys <- function(model_id, reference_date, variable, duration) {
  paste(model_id, as.character(reference_date), variable, duration, sep = "\t")
}

units_has <- function(units, keys) {
  vapply(keys, exists, logical(1), envir = units$set, inherits = FALSE, USE.NAMES = FALSE)
}

units_add <- function(units, keys) {
  for (key in unique(keys)) assign(key, TRUE, envir = units$set)
  units$dirty <- TRUE
  invisible(units)
}

#' Read the record of forecast units already stored
#'
#' One row per (model, reference date, variable, duration) stored, in a CSV next
#' to the processed-submissions record. It lets the submissions stage keep the
#' first forecast for each unit without asking the forecast store about every
#' variable and date in every file. A missing file is an empty record; if it is
#' lost, rebuild it with [rebuild_unit_record()].
#'
#' @inheritParams config_get
#' @return An environment used by the submissions stage.
#' @export
read_units <- function(cfg) {
  remote <- units_remote(cfg)
  if (!remote_exists(remote)) return(new_units())
  local <- tempfile(fileext = ".csv")
  on.exit(unlink(local))
  remote_download(remote, local)
  rows <- readr::read_csv(local, col_types = readr::cols(.default = "c"), progress = FALSE)
  new_units(unit_keys(rows$model_id, rows$reference_date, rows$variable, rows$duration))
}

write_units <- function(cfg, units) {
  keys <- ls(units$set, all.names = TRUE)
  parts <- strsplit(keys, "\t", fixed = TRUE)
  rows <- tibble::tibble(
    model_id = vapply(parts, `[`, character(1), 1),
    reference_date = vapply(parts, `[`, character(1), 2),
    variable = vapply(parts, `[`, character(1), 3),
    duration = vapply(parts, `[`, character(1), 4)
  )
  local <- tempfile(fileext = ".csv")
  on.exit(unlink(local))
  readr::write_csv(rows, local)
  upload_file(local, units_remote(cfg))
}

#' Rebuild the record of forecast units from the stored summaries
#'
#' Scans the stored summaries once, bundled (`bundled-summaries/`) and not yet
#' bundled (`summaries/`), and writes the units found to a local CSV.
#' Upload it to the place named in the log (next to the processed-submissions
#' record) to restore a lost record. Reads only; never writes to the stores.
#'
#' @inheritParams config_get
#' @param path Local CSV to write.
#' @return `path`, invisibly.
#' @export
rebuild_unit_record <- function(cfg, path = "processed_submissions_units.csv") {
  conn <- duckdbfs::cached_connection()
  # Bundled summaries hold almost everything; `summaries/` holds what is not bundled yet.
  units <- function(folder) {
    data <- open_dataset_if_any(bucket_uri(cfg, "summaries_bucket", folder, "**"),
                                format = "parquet", hive_style = TRUE, conn = conn)
    if (is.null(data)) return(NULL)
    data |>
      dplyr::filter(.data$project_id == !!cfg$project_id) |>
      dplyr::distinct(.data$model_id, .data$reference_datetime, .data$variable, .data$duration) |>
      dplyr::collect() |>
      # The date from the reference time (older bundles have no reference_date column),
      # in R: DuckDB cannot cast a time-zoned timestamp to a date without an extension.
      dplyr::transmute(.data$model_id,
                       reference_date = as.Date(.data$reference_datetime, tz = "UTC"),
                       .data$variable, .data$duration)
  }
  rows <- dplyr::bind_rows(units("bundled-summaries"), units("summaries")) |>
    dplyr::distinct()
  if (nrow(rows) == 0) {
    rows <- tibble::tibble(model_id = character(), reference_date = as.Date(character()),
                           variable = character(), duration = character())
  }
  readr::write_csv(rows, path)
  cli::cli_inform(
    "Wrote {nrow(rows)} unit{?s} to {.path {path}}; upload it to {.path {units_remote(cfg)}}."
  )
  invisible(path)
}

# Planning -------------------------------------------------------------------

#' Decide which submissions to download
#'
#' @param keys Every key in the submissions bucket.
#' @param processed Tokens of the processed-submissions record (see
#'   [manifest_tokens()]).
#' @param exclude_patterns Regular expressions. Keys matching any of them are
#'   never downloaded or recorded (`submissions$exclude_patterns` in the
#'   config).
#' @param themes If given, only keys whose file name starts with one of these
#'   themes (`<theme>-<date>-<model_id>`) are downloaded; all others, freely
#'   named files included, are left alone like excluded ones. Set from the target
#'   groups' themes when the config has `submissions$known_themes_only: true`, so
#'   that challenges can share a submissions bucket.
#' @param etags The objects' ETags, in the order of `keys` (from the listing). A
#'   key whose `key@etag` token is in `processed` is done; the same key with
#'   another ETag (new content under the same name) is new. `NULL`: keys only.
#' @return A list with `download` (new keys), `stale` (processed keys still in
#'   the bucket, to delete) and `n_excluded`.
#' @export
#' @examples
#' plan_submissions(c("a.csv", "b.csv", "old-2023.csv"), processed = "a.csv",
#'                  exclude_patterns = "2023")
#' plan_submissions(c("lakes-2026-01-01-m.csv", "aquatics-2026-01-01-m.csv"),
#'                  processed = character(), themes = "lakes")
#' # forecast.csv was processed, then uploaded again with new content.
#' plan_submissions("forecast.csv", processed = "forecast.csv@abc", etags = "def")
plan_submissions <- function(keys, processed, exclude_patterns = character(),
                             themes = NULL, etags = NULL) {
  excluded <- rep(FALSE, length(keys))
  for (pattern in exclude_patterns) excluded <- excluded | grepl(pattern, keys)
  if (!is.null(themes)) {
    excluded <- excluded | !parse_submission_filename(keys)$theme %in% themes
  }
  done <- keys %in% processed
  if (!is.null(etags)) {
    has_etag <- !is.na(etags) & nzchar(etags)
    done <- done | (has_etag & paste0(keys, "@", etags) %in% processed)
  }
  list(
    download = unique(keys[!excluded & !done]),
    stale = unique(keys[done]),
    n_excluded = sum(excluded)
  )
}

#' Decide which bucket files belong to a registered model
#'
#' Every model has a repository with a `challenge-model.yaml`, and the registry
#' says whether its forecasts go to a `repo` or the `bucket`. A bucket file is
#' processed when its model id (from the file name, so no download is needed) is
#' registered for the bucket, or is one of the challenge's own baselines. A model
#' registered for a repository is skipped: its forecasts must come from there.
#' A model that is not registered at all is processed with a note to register
#' until `strict`, and skipped after.
#'
#' File names are free, so a key may not give a model id (`model_id` is `NA`):
#' such a file is planned for processing, and the same rules are applied to the
#' `model_id` in it once it is read (the `owner` of [process_submission()]).
#'
#' @param keys Bucket keys.
#' @param models Registered models with `model_id`, `location` and `repo`, from
#'   [load_registry()]. `NULL` when the challenge has no registry; every file is
#'   then processed.
#' @param baseline_ids The challenge's own baseline model ids.
#' @param strict Skip models that are not registered.
#' @return A tibble with `key`, `model_id`, `action` (`"process"` or `"skip"`),
#'   `reason`, `registered` and `note` (a warning to publish, for a model that
#'   should register).
#' @export
plan_bucket_ownership <- function(keys, models, baseline_ids = character(), strict = FALSE) {
  out <- bucket_ownership(parse_submission_filename(keys)$model_id, models, baseline_ids, strict)
  tibble::add_column(out, key = keys, .before = 1)
}

# The ownership rules of plan_bucket_ownership() for model ids (NA: not known yet).
bucket_ownership <- function(model_id, models, baseline_ids = character(), strict = FALSE) {
  out <- tibble::tibble(model_id = model_id, action = rep("process", length(model_id)),
                        reason = NA_character_, registered = NA, note = NA_character_)
  if (is.null(models) || length(model_id) == 0) return(out)

  location <- models$location[match(model_id, models$model_id)]
  repo <- models$repo[match(model_id, models$model_id)]
  baseline <- model_id %in% baseline_ids
  # A file whose name does not parse is left to process_submission(), which says so.
  known_name <- !is.na(model_id)

  in_repo <- known_name & !baseline & location %in% "repo"
  out$action[in_repo] <- "skip"
  out$reason[in_repo] <- paste0("model_id ", model_id[in_repo], " is registered to submit from ",
                                repo[in_repo], ", not the bucket")

  out$registered[known_name] <- baseline[known_name] | !is.na(location[known_name])

  unregistered <- known_name & !baseline & is.na(location)
  message <- paste0("model_id ", model_id, " is not registered: add a repository with a ",
                    challenge_model_file, " to the challenge's registry")
  if (strict) {
    out$action[unregistered] <- "skip"
    out$reason[unregistered] <- message[unregistered]
  } else {
    out$note[unregistered] <- message[unregistered]
  }
  out
}

# Old-format bucket files are accepted (and unregistered models processed)
# until `submissions$bucket$strict_from`; with no date they always are.
bucket_is_strict <- function(cfg, today = Sys.Date()) {
  strict_from <- cfg$submissions$bucket$strict_from
  !is.null(strict_from) && today >= as.Date(as.character(strict_from))
}

# Processing one file -----------------------------------------------------------

#' Process one downloaded submission
#'
#' Checks the file, then reads, validates, filters to this challenge's rows and
#' standardises the forecast. For a valid forecast with rows left, writes parquet
#' and summaries under `out_dir` (in `parquet/` and `summaries/`) ready to
#' upload.
#'
#' File names are free: a forecast is identified by its `model_id` and
#' `reference_datetime` columns. A bucket file may still be named
#' `<theme>-<YYYY-MM-DD>-<model_id>`; such a name is then checked before the file is
#' read (a reference date before `submissions$min_reference_date` is skipped, and a
#' `model_id` column must agree with the name), and only such a file can be in the
#' old format, whose missing columns are filled in from the name.
#'
#' `context` says where the file came from:
#' * `route`: `"bucket"` or `"repo"`;
#' * `name`: the file's name or key (default: the file name of `path`);
#' * `allowed`: the model ids the file may hold (default: any);
#' * `owner`: for a bucket file whose name does not give its model, a function of
#'   the file's `model_id` returning a list with `action` (`"process"` or
#'   `"skip"`), `reason` and `note`, as a row of [plan_bucket_ownership()]; a
#'   file it skips is returned with `record = FALSE`;
#' * `legacy`: accept the old format (for a file with an old-style name), see
#'   [validate_forecast()];
#' * `max_bytes`: the largest file accepted;
#' * `rules`: from [submission_rules()] (default: read from `cfg`);
#' * `units`: the stored units, see [read_units()]; rows of a unit already
#'   stored are dropped (default: no check).
#'
#' @param path Local path of the downloaded file.
#' @inheritParams config_get
#' @param out_dir Local folder for the output.
#' @param pub_datetime Publication time stamped on the forecast: the time of
#'   processing, except for a file from a git repository when
#'   `submissions$repos$pub_datetime` is `commit`, which gets the time it was
#'   committed (`run_submissions()` passes it as `context$pub_datetime`).
#' @param context A list, see above.
#' @return A list with `status` and `reason`, and `warnings` (the validation
#'   warnings, joined), `model_id`, `rows_kept`, `rows_dropped` and `units` (the
#'   units written) when the file was read. `status` is `"processed"`, or
#'   `"invalid"` (failed validation) or `"skipped"` (a file type or date that is
#'   not processed, a model that may not use the bucket, or nothing in the file to
#'   store; `record = FALSE` when the file should not be recorded). Errors are raised,
#'   not returned, so a failure can be retried on the next run.
#' @export
process_submission <- function(path, cfg, out_dir, pub_datetime = Sys.time(),
                               context = list()) {
  route <- context$route %||% "bucket"
  name <- context$name %||% basename(path)
  legacy <- isTRUE(context$legacy)
  skipped <- function(reason, ...) list(status = "skipped", reason = reason, ...)
  invalid <- function(reason, warnings = "") {
    list(status = "invalid", reason = reason, warnings = warnings)
  }

  max_bytes <- context$max_bytes %||% Inf
  if (file.size(path) > max_bytes) {
    return(invalid(paste0("file is larger than ", round(max_bytes / 1e6), " MB")))
  }
  pointer <- lfs_pointer(path)
  if (!is.null(pointer)) {
    # A pointer that is still one was not resolved: too big, or the host would not serve it.
    if (pointer$size > max_bytes) {
      return(invalid(paste0("file is larger than ", round(max_bytes / 1e6), " MB")))
    }
    return(invalid(paste("the file is a Git LFS pointer, not the forecast, and the host would",
                         "not serve the file; commit it without LFS or check that the",
                         "repository is public")))
  }

  info <- parse_submission_filename(name)
  if (!is_submission_file(name)) {
    extension <- sub("^[^.]*\\.", "", basename(name))
    return(skipped(paste0(".", extension, " files are not accepted")))
  }
  # File names are free. A bucket file named <theme>-<YYYY-MM-DD>-<model_id> is
  # dated and owned by its name before it is read, and only such a file can be in
  # the old format (its missing columns are filled in from the name).
  named <- !is.na(info$model_id)
  if (!named) legacy <- FALSE
  # A reforecast is for a past date by design: the minimum reference date is real time's.
  if (route == "bucket" && named && !identical(context$stream, "reforecast")) {
    min_date <- config_get(cfg, "submissions", "min_reference_date", default = NA)
    if (!is.na(min_date) && as.Date(info$reference_datetime) < as.Date(min_date)) {
      return(skipped(paste("reference date before", min_date)))
    }
  }

  fc <- tryCatch(read_submission(path), error = function(e) e)
  if (inherits(fc, "error")) {
    # A damaged file, or one that is not what its name says (e.g. a CSV named .parquet).
    why <- strsplit(conditionMessage(fc), "\n", fixed = TRUE)[[1]][1]
    return(invalid(paste0("the file could not be read as ",
                          if (grepl("\\.parquet$", name)) "parquet" else "CSV", ": ",
                          substr(why, 1, 200))))
  }
  max_rows <- config_get(cfg, "submissions", "max_rows", default = Inf)
  if (nrow(fc) > max_rows) {
    return(invalid(paste0("the file has ", format(nrow(fc), big.mark = ","), " rows; this ",
                          "challenge reads at most ", format(max_rows, big.mark = ",",
                                                             scientific = FALSE),
                          " per file (split the forecast into several files)")))
  }
  problems <- validate_forecast(fc, cfg, legacy = legacy)
  for (i in seq_len(nrow(problems))) {
    cli::cli_inform(c("!" = "{problems$severity[i]}: {problems$message[i]}"))
  }
  warned <- problems$message[problems$severity == "warning"]
  if (any(problems$severity == "error")) {
    return(invalid(paste(problems$message[problems$severity == "error"], collapse = "; "),
                   paste(warned, collapse = "; ")))
  }

  if (legacy) fc <- fill_legacy_columns(fc, cfg, info)
  model_id <- as.character(fc$model_id[1])
  if (route == "bucket" && !is.na(info$model_id) && !identical(model_id, info$model_id)) {
    return(invalid(paste0("the model_id in the file (", model_id,
                          ") is not the one in the file name (", info$model_id, ")"),
                   paste(warned, collapse = "; ")))
  }
  if (!is.null(context$allowed) && !model_id %in% context$allowed) {
    return(invalid(paste0("model_id ", model_id, " is not listed for this folder in ",
                          challenge_model_file), paste(warned, collapse = "; ")))
  }
  # A bucket file whose name does not give its model: who owns it is decided now,
  # from the model_id in it, by the same rules as for a name (see
  # plan_bucket_ownership()). A file skipped for this is not recorded, so
  # registering the model makes it readable again.
  if (is.function(context$owner)) {
    own <- context$owner(model_id)
    if (own$action == "skip") return(skipped(own$reason, model_id = model_id, record = FALSE))
    if (!is.na(own$note)) warned <- c(warned, own$note)
  }

  # A reforecast (a file under the model's reforecast folder) goes its own way; a real-time
  # file must not be one.
  if (identical(context$stream, "reforecast")) {
    return(process_reforecast_rows(fc, cfg, context$reforecast_id, model_id, warned,
                                   pub_datetime))
  }
  if ("reforecast_id" %in% names(fc) && any(!is.na(fc$reforecast_id))) {
    return(invalid(paste("the file has a reforecast_id: this is a reforecast; put it under",
                         "reforecasts/<reforecast_id>/ in the repository"),
                   paste(warned, collapse = "; ")))
  }

  n_rows <- nrow(fc)
  none <- function(reason) {
    skipped(reason, model_id = model_id, rows_kept = 0L, rows_dropped = n_rows)
  }
  filtered <- filter_forecast_rows(fc, cfg, context$rules %||% submission_rules(cfg),
                                   pub_datetime = pub_datetime)
  notes <- c(warned, if (nrow(filtered$dropped) > 0) describe_dropped(filtered$dropped))
  if (nrow(filtered$forecast) == 0) {
    return(none(paste0("no rows for this challenge (", describe_dropped(filtered$dropped), ")")))
  }

  fc <- standardize_forecast(filtered$forecast, cfg, pub_datetime = pub_datetime)
  if (nrow(fc) == 0) {
    return(none(paste("no rows left after dropping rows before the reference date",
                      "or beyond the maximum horizon")))
  }

  fc$.unit <- unit_keys(fc$model_id, fc$reference_date, fc$variable, fc$duration)
  if (!is.null(context$units)) {
    units <- unique(fc$.unit)
    stored <- units[units_has(context$units, units)]
    if (length(stored) > 0) {
      notes <- c(notes, paste0(length(stored), " unit", if (length(stored) > 1) "s",
                               " already stored (model, reference date, variable, duration), ",
                               "dropped"))
      fc <- fc[!fc$.unit %in% stored, ]
    }
    if (nrow(fc) == 0) {
      return(none(paste("all", length(units), "unit(s) in the file were stored already")))
    }
  }
  new_units <- unique(fc$.unit)
  fc$.unit <- NULL

  file_id <- paste0("sub_", unname(tools::md5sum(path)))
  write_forecast_parquet(fc, file.path(out_dir, "parquet"), file_id)
  write_forecast_parquet(summarize_submission(fc), file.path(out_dir, "summaries"), file_id)
  list(status = "processed", reason = paste(nrow(fc), "rows"),
       warnings = paste(notes, collapse = "; "), model_id = model_id,
       rows_kept = nrow(fc), rows_dropped = n_rows - nrow(fc), units = new_units)
}

# Process a downloaded file and put everything it produces in its place:
# parquet and summaries (when valid) and the raw archive copy. Returns the
# outcome of process_submission(). Errors propagate, so the caller can leave the
# file out of the record and retry it. The file's units are remembered only once
# its output is uploaded.
store_submission <- function(cfg, local, key, out_dir, time_stamp, context = list()) {
  outcome <- process_submission(local, cfg, out_dir,
                                pub_datetime = context$pub_datetime %||% Sys.time(),
                                context = context)
  if (outcome$status == "processed" && isTRUE(outcome$reforecast)) {
    scored <- store_reforecast(cfg, outcome$set, outcome$forecast,
                               pub_datetime = outcome$pub_datetime)
    outcome$reason <- paste0(outcome$reason, ", ", scored, " scored")
    outcome$forecast <- NULL
  } else if (outcome$status == "processed") {
    upload_dir(file.path(out_dir, "parquet"),
               bucket_uri(cfg, "forecasts_bucket", "parquet", scheme = "remote"))
    upload_dir(file.path(out_dir, "summaries"),
               bucket_uri(cfg, "summaries_bucket", "summaries", scheme = "remote"))
    if (!is.null(context$units)) units_add(context$units, outcome$units)
  }
  # A file over the size limit is reported but not archived, nor one that is not
  # recorded (it is read again on every run until its model is registered).
  if (file.size(local) <= (context$max_bytes %||% Inf) && !isFALSE(outcome$record)) {
    upload_file(local, bucket_uri(cfg, "forecasts_bucket", "raw",
                                  paste0("T", time_stamp, "_", gsub("/", "_", key)),
                                  scheme = "remote"))
  }
  outcome
}

# Writing the record -----------------------------------------------------------

# Write the record (and the units, first: a unit remembered without its file in
# the record only costs a skipped repeat, the reverse would store duplicates),
# then delete the bucket files queued for deletion. Deleting only after the
# record is written means a failed write cannot lose a submission.
flush_state <- function(cfg, state) {
  if (state$pending > 0L) {
    if (state$units$dirty) {
      write_units(cfg, state$units)
      state$units$dirty <- FALSE
    }
    write_manifest(cfg, state$record)
    state$pending <- 0L
  }
  # The outcomes so far, published with each batch (after the record), not only at the end: a run
  # that is cancelled or times out must not leave processed files with no result, since
  # submitters (and their "already submitted?" checks) read them. Publishing the same outcome
  # again at the end adds nothing (write_submission_results() keeps one of each).
  if (length(state$results) > 0) {
    write_submission_results(cfg, dplyr::bind_rows(state$results))
    state$results <- list()
  }
  if (length(state$delete_queue) > 0 && is.function(state$remove)) {
    for (key in state$delete_queue) {
      state$n_removed <- state$n_removed + state$remove(key)
    }
  }
  state$delete_queue <- character()
  invisible(NULL)
}

# Download and process one file. `fetch(local)` downloads it (errors mean
# "unreadable"). Returns the results row and updates the record in `state`.
handle_submission <- function(cfg, state, key, source, sha, model_id, fetch, context,
                              results_name = model_id, file = key, record_sha = !is.na(sha),
                              delete_after = FALSE, note = NA_character_) {
  log_step("{key}")
  local <- file.path(state$work_dir, "raw", gsub("/", "_", key))
  dir.create(dirname(local), recursive = TRUE, showWarnings = FALSE)
  out_dir <- tempfile("out", tmpdir = state$work_dir)
  on.exit(unlink(c(local, out_dir), recursive = TRUE), add = TRUE)
  context$units <- state$units
  context$rules <- state$rules

  downloaded <- tryCatch({
    fetch(local)
    TRUE
  }, error = function(e) {
    cli::cli_warn("Could not download {.path {key}}: {conditionMessage(e)}")
    FALSE
  })
  if (!downloaded) {
    return(results_row(key, model_id, source, sha, "unreadable", "download failed",
                       results_name = results_name, file = file,
                       stream = context$stream %||% "realtime"))
  }
  if (is.na(sha)) sha <- unname(tools::md5sum(local))

  result <- tryCatch(
    store_submission(cfg, local, key, out_dir, state$time_stamp, context),
    error = function(e) list(status = "failed", reason = conditionMessage(e))
  )
  if (result$status != "failed" && !isFALSE(result$record)) {
    record_add(state, key, if (record_sha) sha else NA_character_, result$status)
    state$pending <- state$pending + 1L
    if (delete_after) state$delete_queue <- c(state$delete_queue, key)
    if (state$pending >= record_batch_size) flush_state(cfg, state)
  }
  if (result$status %in% c("invalid", "skipped", "failed")) {
    cli::cli_inform(c("!" = "{result$status}: {result$reason}"))
  }
  warnings <- paste(c(result$warnings[nzchar(result$warnings %||% "")], note[!is.na(note)]),
                    collapse = "; ")
  if (!is.null(result$model_id)) {
    model_id <- result$model_id
    results_name <- model_id
  }
  row <- results_row(key, model_id, source, sha, result$status, result$reason, warnings,
                     results_name = results_name, file = file,
                     rows_kept = result$rows_kept %||% NA_integer_,
                     rows_dropped = result$rows_dropped %||% NA_integer_,
                     stream = context$stream %||% "realtime")
  state$results[[length(state$results) + 1]] <- row
  row
}

# Whether the run has used its time budget (`submissions$time_budget_minutes`): no new file is
# started after that. Files not started stay for the next run (in the bucket, or as new files of
# a repository not recorded as read).
out_of_time <- function(state) {
  !is.null(state$deadline) && Sys.time() >= state$deadline
}

log_out_of_time <- function(state, left) {
  log_step("Time budget of {state$budget_minutes} minutes used: {left} file{?s} left for ",
           "the next run.")
}

# The stage ----------------------------------------------------------------------

#' Process all new submissions
#'
#' The `submissions` stage. New files come from up to two sources, used
#' together:
#'
#' * the submissions bucket (unless `submissions$use_bucket` is `false`): for
#'   models registered with `location: bucket`, and, until
#'   `submissions$bucket$strict_from`, models not registered at all;
#' * the contributors' git repositories listed in the registry named by
#'   `submissions$repos$registry`, when that is set (see
#'   [list_repo_submissions()]).
#'
#' For each new file:
#'
#' 1. download it (a file that cannot be read is skipped and retried next run);
#' 2. [process_submission()] it: keep the rows that belong to this challenge
#'    and drop those of a unit (model, reference date, variable, duration)
#'    already stored, then upload parquet and summaries to the forecasts and
#'    summaries buckets;
#' 3. archive the raw file in `<forecasts_bucket>/raw/`, valid or not;
#' 4. add it to the processed-submissions record and, for the bucket, delete it
#'    there (best effort) once the record is written.
#'
#' The record is written every few files and at the end, not after each file.
#' Afterwards what happened to each file is published for its submitter, see
#' [write_submission_results()].
#'
#' A submission that errors is logged and left out of the record, so it is
#' retried on the next run. The run carries on with the others, and with the
#' other source if one fails, and fails at the end if anything errored.
#'
#' @inheritParams config_get
#' @return A tibble with one row per file looked at: `key`, `status`
#'   (`"processed"`, `"invalid"`, `"skipped"`, `"unreadable"` or `"failed"`)
#'   and `reason`, with the columns described in [write_submission_results()],
#'   invisibly.
#' @export
run_submissions <- function(cfg) {
  log_step("Processing submissions")
  # A dry run without the main store's key reads its public buckets anonymously.
  remote_connect(cfg, "main", anonymous = is_dry_run() && read_anonymously_without_key(cfg))

  use_bucket <- isTRUE(config_get(cfg, "submissions", "use_bucket", default = TRUE))
  use_repos <- repos_enabled(cfg)
  if (!use_bucket && !use_repos) {
    cli::cli_abort(paste("No submission source is on: set {.field submissions$repos$registry}",
                         "or leave {.field submissions$use_bucket} true."))
  }

  state <- new.env()
  state$record <- read_manifest(cfg)
  state$units <- read_units(cfg)
  state$work_dir <- tempfile("submissions")
  state$time_stamp <- format(Sys.time(), "%Y%m%d%H%M%S")
  state$pending <- 0L
  state$results <- list()
  state$budget_minutes <- config_get(cfg, "submissions", "time_budget_minutes", default = 45)
  state$deadline <- Sys.time() + state$budget_minutes * 60
  state$delete_queue <- character()
  state$remove <- NULL
  state$n_removed <- 0L
  state$rules <- submission_rules(cfg)
  state$registry <- NULL
  on.exit(unlink(state$work_dir, recursive = TRUE), add = TRUE)

  source_errors <- character()
  if (use_repos) {
    log_step("Reading the repository registry")
    # The record of what was last read from each repository: an unchanged one is not cloned.
    repo_state <- read_repo_state(cfg)
    state$registry <- tryCatch(load_registry(cfg, state = repo_state), error = function(e) {
      source_errors <<- c(source_errors, paste0("registry: ", conditionMessage(e)))
      NULL
    })
    on.exit(if (!is.null(state$registry)) close_registry(state$registry), add = TRUE)
  }

  results <- list()
  run_source <- function(name, fun) {
    log_step("Source: {name}")
    out <- tryCatch(
      {
        res <- fun(cfg, state)
        flush_state(cfg, state)
        res
      },
      error = function(e) {
        cli::cli_alert_danger("Source {name} failed: {conditionMessage(e)}")
        source_errors <<- c(source_errors, paste0(name, ": ", conditionMessage(e)))
        # Keep what the failed source did get done.
        tryCatch(flush_state(cfg, state), error = function(e2) {
          cli::cli_warn("Could not write the record: {conditionMessage(e2)}")
        })
        NULL
      }
    )
    if (!is.null(out)) results[[name]] <<- out
  }
  if (use_bucket) run_source("bucket", process_bucket_submissions)
  if (use_repos && !is.null(state$registry)) run_source("repos", process_repo_submissions)

  results <- dplyr::bind_rows(c(unname(results), list(state$registry$registrations)))
  if (nrow(results) == 0) results <- empty_results()
  counts <- table(factor(results$status,
                         c("processed", "invalid", "skipped", "unreadable", "failed")))
  log_step(
    "Done: {counts[['processed']]} processed, {counts[['invalid']]} invalid, ",
    "{counts[['skipped']]} skipped, {counts[['unreadable']]} unreadable, ",
    "{counts[['failed']]} failed."
  )

  write_submission_results(cfg, results)

  failed <- results$key[results$status == "failed" & !is.na(results$key)]
  if (length(source_errors) > 0) {
    cli::cli_abort(c("A submission source failed:", rlang::set_names(source_errors, "x")))
  }
  if (length(failed) > 0) {
    cli::cli_abort(c(
      "{length(failed)} submission{?s} failed and will be retried next run:",
      rlang::set_names(failed, "x")
    ))
  }
  invisible(results)
}

# The submissions bucket: list with the key; read and delete anonymously (the
# NRP workaround, see the note at the top of this file) or, with
# `submissions$bucket$anonymous_access: false`, with the key too (a store whose
# key can read and delete, where anonymous deletes fail). Returns the results rows.
process_bucket_submissions <- function(cfg, state) {
  remote_connect(cfg, "submissions", alias = submissions_alias)
  anonymous <- !isFALSE(cfg$submissions$bucket$anonymous_access)
  if (anonymous) {
    remote_connect(cfg, "submissions", alias = submissions_public_alias, anonymous = TRUE)
  }
  read_alias <- if (anonymous) submissions_public_alias else submissions_alias

  # With a registry, who may submit through the bucket is decided by it; if it
  # could not be read, nothing can be decided, so the bucket waits.
  if (repos_enabled(cfg) && is.null(state$registry)) {
    cli::cli_abort("The repository registry could not be read, so bucket files cannot be checked.")
  }

  bucket <- config_get(cfg, "submissions_bucket")
  public_key <- function(key) paste0(read_alias, "/", bucket, "/", key)
  state$remove <- function(key) {
    tryCatch(
      {
        remove_remote(public_key(key))
        1L
      },
      error = function(e) {
        cli::cli_warn(
          "Could not delete {.path {key}} from the submissions bucket: {conditionMessage(e)}"
        )
        0L
      }
    )
  }
  delete <- isTRUE(config_get(cfg, "submissions", "bucket", "delete_processed", default = TRUE))

  listing <- remote_files(paste0(submissions_alias, "/", bucket))
  keys <- listing$key
  # A file is known by its key and its ETag, so a name used again for new content
  # (forecast.csv every day) is read again; see manifest_tokens().
  # A store that gives no ETag: the key alone, as in records without SHAs.
  if (!"etag" %in% names(listing)) listing$etag <- rep(NA_character_, nrow(listing))
  etag_of <- rlang::set_names(listing$etag, listing$key)
  plan <- plan_submissions(
    keys, manifest_tokens(state$record),
    exclude_patterns = unlist(config_get(cfg, "submissions", "exclude_patterns",
                                         default = character())),
    themes = if (isTRUE(cfg$submissions$known_themes_only)) challenge_themes(cfg),
    etags = listing$etag
  )
  log_step(
    "{length(keys)} object{?s} in the bucket: {plan$n_excluded} excluded, ",
    "{length(plan$stale)} already processed, {length(plan$download)} new."
  )

  # Processed submissions still in the bucket because an earlier delete failed.
  if (delete) state$delete_queue <- c(state$delete_queue, plan$stale)

  strict <- bucket_is_strict(cfg)
  models <- if (repos_enabled(cfg)) state$registry$models
  ownership <- plan_bucket_ownership(plan$download, models = models,
                                     baseline_ids = baseline_model_ids(cfg), strict = strict)
  # For a file whose name does not give its model: the same rules, once it is read.
  owner <- function(model_id) {
    as.list(bucket_ownership(model_id, models, baseline_model_ids(cfg), strict))
  }
  rows <- list()
  skipped <- ownership[ownership$action == "skip", ]
  if (nrow(skipped) > 0) {
    # Not recorded: registering the model makes the file readable again.
    rows[[1]] <- results_row(skipped$key, skipped$model_id, "bucket", NA_character_,
                             "skipped", skipped$reason)
  }
  todo <- ownership[ownership$action == "process", ]
  handled <- 0L
  for (i in seq_len(nrow(todo))) {
    if (out_of_time(state)) {
      log_out_of_time(state, nrow(todo) - i + 1)
      break
    }
    key <- todo$key[i]
    # A key under reforecasts/<id>/ is a reforecast of that set (never real time, never in the
    # old format); see reforecast_key().
    set_id <- reforecast_key(key)
    context <- list(route = "bucket", name = key, legacy = !strict && is.na(set_id),
                    allowed = if (isTRUE(todo$registered[i])) todo$model_id[i],
                    owner = if (is.na(todo$model_id[i])) owner,
                    stream = if (is.na(set_id)) "realtime" else "reforecast",
                    reforecast_id = set_id)
    etag <- unname(etag_of[key])
    has_etag <- !is.na(etag) && nzchar(etag)
    rows[[length(rows) + 1]] <- handle_submission(
      cfg, state, key, source = "bucket", sha = if (has_etag) etag else NA_character_,
      model_id = todo$model_id[i],
      fetch = function(local) remote_download(public_key(key), local),
      context = context, record_sha = has_etag, delete_after = delete, note = todo$note[i]
    )
    handled <- handled + 1L
  }
  flush_state(cfg, state)
  log_step("Bucket: {handled} of {nrow(todo)} new file{?s} handled; {state$n_removed} deleted ",
           "from the bucket.")
  dplyr::bind_rows(rows)
}

# The challenge's own baseline model ids: the CI writes these itself.
baseline_model_ids <- function(cfg) {
  as.character(unlist(purrr::map(cfg$target_groups, \(g) purrr::map(g$baselines, "model_id"))))
}

# Contributors' git repositories. The registry (and the open clones) are in
# state$registry; the registrations are published with the results by
# run_submissions().
process_repo_submissions <- function(cfg, state) {
  registry <- state$registry
  listing <- list_repo_submissions(cfg, manifest_tokens(state$record), registry)
  todo <- listing$files
  max_bytes <- config_get(cfg, "submissions", "repos", "max_file_mb") * 1e6
  use_commit_time <- identical(cfg$submissions$repos$pub_datetime, "commit")

  log_step("Repositories: {length(registry$entries)} to read, {nrow(todo)} new file{?s}.")
  rows <- list()
  incomplete <- listing$incomplete
  for (i in seq_len(nrow(todo))) {
    if (out_of_time(state)) {
      log_out_of_time(state, nrow(todo) - i + 1)
      # Their repositories are not recorded as read, so the next run lists these files again.
      incomplete <- union(incomplete, unique(todo$repo[i:nrow(todo)]))
      break
    }
    repo <- todo$repo[i]
    handle <- registry$entries[[repo]]$handle
    sha <- todo$sha[i]
    # By default a forecast is published when this stage processes it, as for the bucket.
    # `submissions$repos$pub_datetime: commit` uses the time of its commit instead; a
    # submitter can set a commit's date, so that is an option, not the default.
    committed <- as.POSIXct(NA, tz = "UTC")
    note <- NA_character_
    if (use_commit_time) {
      committed <- git_commit_time(handle, todo$path[i], sha)
      if (is.na(committed)) {
        note <- "commit time not found, processing time used as pub_datetime"
      } else if (committed > Sys.time()) {
        committed <- Sys.time()                  # a commit dated in the future
        note <- "commit time is in the future, processing time used as pub_datetime"
      }
    }
    context <- list(route = "repo", name = todo$path[i], legacy = FALSE,
                    allowed = todo$allowed[[i]], max_bytes = max_bytes,
                    pub_datetime = if (is.na(committed)) NULL else committed,
                    stream = todo$stream[i] %||% "realtime",
                    reforecast_id = todo$reforecast_id[i] %||% NA_character_)
    fallback <- paste0("repo_", gsub("[^A-Za-z0-9_.-]", "_", repo))
    rows[[length(rows) + 1]] <- handle_submission(
      cfg, state, todo$key[i], source = repo, sha = sha, model_id = todo$model_id[i],
      fetch = function(local) git_blob(handle, sha, local, max_bytes = max_bytes),
      context = context,
      results_name = if (is.na(todo$model_id[i])) fallback else todo$model_id[i],
      file = todo$path[i], note = note
    )
  }
  flush_state(cfg, state)
  rows <- dplyr::bind_rows(rows)
  update_repo_state(cfg, registry, incomplete, rows)
  rows
}

# After a run: a repository whose files at its new commit were all handled (none
# left for a later run, none failed) is recorded at that commit, so the next run
# does not clone it unless it changes. The record is written, and repositories
# that could not be read for 14 days are listed for the operators.
update_repo_state <- function(cfg, registry, incomplete, rows) {
  repo_state <- registry$state
  if (is.null(repo_state)) return(invisible(NULL))
  retry <- character()
  if (nrow(rows) > 0) retry <- unique(rows$source[rows$status %in% c("failed", "unreadable")])
  for (repo in setdiff(names(registry$pending), c(incomplete, retry))) {
    row <- repo_state_row(repo_state, repo)
    row$commit <- registry$pending[[repo]]
    repo_state <- repo_state_put(repo_state, row)
  }
  tryCatch(write_repo_state(cfg, repo_state), error = function(e) {
    cli::cli_warn("Could not write the repository record: {conditionMessage(e)}")
  })
  gone <- repos_unreadable_for(repo_state, days = 14)
  if (length(gone) > 0) {
    log_step("Repositories that could not be read for 14 days or more (remove them from the ",
             "registry, or leave them: they cost nothing): {.val {gone}}")
  }
  invisible(repo_state)
}
