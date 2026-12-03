# Scoring: compare forecasts with observations once the observations exist.
#
# 1. prepare_scoring() copies the recent forecasts, scores and targets to the
#    scratch store and works out which forecast rows have an observation but no
#    score yet ("score_me", partitioned by variable and model).
# 2. score_group() scores one model/variable at a time (score4cast works in
#    memory) and merges the result into that model's bundled scores file.

# Columns identifying an observation, and a scored forecast row.
obs_key_cols <- c("project_id", "site_id", "datetime", "duration", "variable")
score_key_cols <- c(obs_key_cols, "model_id", "family", "reference_datetime")
# Columns identifying one forecast row in the bundled scores (adds pub_datetime,
# so a resubmission's scores replace only its own rows).
score_row_cols <- c(score_key_cols, "pub_datetime")

# The same, with the challenge's position columns: a row is also identified by
# where it is (G1 of the VERA port plan). Joins on them match missing to missing.
obs_keys <- function(cfg) c(obs_key_cols, position_columns(cfg))
score_keys <- function(cfg) c(score_key_cols, position_columns(cfg))

# Opens a bundled dataset for scoring. With position columns, its files may
# differ in columns (written before a challenge had positions), so they are read
# by name and the missing columns added empty.
open_for_scoring <- function(uri, cfg, conn) {
  positioned <- length(position_columns(cfg)) > 0
  data <- open_dataset_if_any(uri, conn = conn, unify_schemas = positioned)
  if (is.null(data) || !positioned) return(data)
  with_position_columns(data, cfg)
}

#' Where scoring keeps its working files
#'
#' @inheritParams config_get
#' @param ... Folder within the scratch bucket.
#' @return An `s3://` URI, or a local folder in a dry run.
#' @noRd
scratch_uri <- function(cfg, ...) output_uri(bucket_uri(cfg, "scratch", ...))

#' Drop forecast rows beyond each variable's maximum horizon
#'
#' Works on a duckdb table. Variables not in the config are kept, as they have
#' no targets and so are never scored anyway.
#'
#' @param forecasts Lazy duckdb table of forecasts.
#' @inheritParams config_get
#' @return The filtered lazy table.
#' @noRd
filter_max_horizon <- function(forecasts, cfg) {
  max_horizons <- target_variables(cfg) |>
    dplyr::summarise(max_horizon = max(.data$max_horizon),
                     .by = c("variable", "duration"))
  forecasts |>
    dplyr::left_join(max_horizons, by = c("variable", "duration"), copy = TRUE) |>
    dplyr::mutate(horizon = date_diff("day", as.POSIXct(reference_datetime),
                                      as.POSIXct(datetime))) |>
    dplyr::filter(is.na(.data$max_horizon) | .data$horizon <= .data$max_horizon) |>
    dplyr::select(-"horizon", -"max_horizon")
}

#' Find the forecast rows that need scoring
#'
#' Copies recent forecasts, scores and targets to the scratch store, then writes
#' `score_me`: forecast rows with an observation but no score, partitioned by
#' variable and model.
#'
#' @inheritParams config_get
#' @param since Only forecasts and observations after this date are considered.
#' @param conn duckdb connection.
#' @return A tibble of the groups to score, one row per project, duration,
#'   variable, model and family.
#' @export
prepare_scoring <- function(cfg, since = Sys.Date() - lubridate::dmonths(6),
                            conn = duckdbfs::cached_connection()) {
  log_step("Clearing scratch space")
  for (folder in c("score_me", "forecasts", "scores", "targets")) {
    clear_scratch(cfg, folder)
  }

  # Forecasts and scores are public unless `public_read` is false; scratch
  # needs its own credentials.
  duckdb_connect(cfg, "main", anonymous = anonymous_reads(cfg), conn = conn)
  if (!is_dry_run()) duckdb_connect(cfg, "scratch", conn = conn)
  project <- cfg$project_id

  targets <- open_targets_dataset(targets_files(cfg), conn) |>
    with_position_columns(cfg) |>
    dplyr::filter(.data$project_id == project, .data$datetime > since,
                  !is.na(.data$observation))

  # Forecasts for dates not yet observed cannot be scored.
  last_observed <- targets |>
    dplyr::summarise(last = max(.data$datetime, na.rm = TRUE)) |>
    dplyr::pull(.data$last)

  # Either dataset may not exist yet: a new challenge has no bundled forecasts
  # until bundling has run, and no scores until the first scoring run. A missing
  # dataset is NULL, not an error.
  forecasts <- open_for_scoring(bucket_uri(cfg, "forecasts_bucket", "bundled-parquet"), cfg, conn)
  if (!is.null(forecasts)) {
    forecasts <- forecasts |>
      dplyr::filter(.data$project_id == project, .data$datetime > since,
                    .data$datetime <= last_observed, !is.na(.data$model_id),
                    !is.na(.data$parameter), !is.na(.data$prediction)) |>
      # Older bundles say "ensemble"; without this they would be rescored forever.
      dplyr::mutate(family = ifelse(.data$family == "ensemble", "sample", .data$family)) |>
      filter_max_horizon(cfg)
  }

  scores <- open_for_scoring(bucket_uri(cfg, "scores_bucket", "bundled-parquet"), cfg, conn)
  if (!is.null(scores)) {
    scores <- scores |>
      dplyr::filter(.data$project_id == project, .data$datetime > since,
                    !is.na(.data$observation))
  }

  # Copying the subsets to scratch first, then joining the copies, is much
  # faster and lighter on memory than joining the remote datasets directly.
  log_step("Copying forecasts, scores and targets to scratch")
  # Each copy is NULL when it has no rows: duckdb writes no files for an empty
  # result, so there is nothing to open (a new challenge, or all scored).
  copy <- function(data, folder) {
    if (is.null(data)) return(NULL)
    data |>
      dplyr::group_by(.data$variable) |>
      duckdbfs::write_dataset(scratch_uri(cfg, folder), conn = conn)
    open_scratch(cfg, folder, conn)
  }
  forecasts <- copy(forecasts, "forecasts")
  if (!is.null(scores)) scores <- dplyr::select(scores, dplyr::all_of(score_keys(cfg)))
  scores <- copy(scores, "scores")
  targets <- copy(targets, "targets")
  nothing <- tibble::tibble(project_id = character(), duration = character(),
                            variable = character(), model_id = character(),
                            family = character())
  if (is.null(forecasts) || is.null(targets)) {
    log_step("No forecasts with observations in the window; nothing to score")
    return(nothing)
  }

  log_step("Finding unscored forecasts with observations")
  if (!is.null(scores)) {
    forecasts <- dplyr::anti_join(forecasts, scores, by = score_keys(cfg), na_matches = "na")
  }
  forecasts |>
    dplyr::inner_join(targets, by = obs_keys(cfg), na_matches = "na") |>
    dplyr::group_by(.data$variable, .data$model_id) |>
    duckdbfs::write_dataset(scratch_uri(cfg, "score_me"), conn = conn)

  score_me <- open_scratch(cfg, "score_me", conn)
  if (is.null(score_me)) return(nothing)
  score_me |>
    dplyr::distinct(.data$project_id, .data$duration, .data$variable,
                    .data$model_id, .data$family) |>
    dplyr::collect()
}

# Open a scratch folder written by duckdb; NULL if the write produced no files.
open_scratch <- function(cfg, folder, conn) {
  open_dataset_if_any(scratch_uri(cfg, folder, "**"), conn = conn)
}

# Delete one scratch folder. Scratch is temporary, so a missing folder is fine.
clear_scratch <- function(cfg, folder) {
  if (is_dry_run()) {
    unlink(scratch_uri(cfg, folder), recursive = TRUE)
    return(invisible())
  }
  remote_connect(cfg, "scratch")
  path <- bucket_uri(cfg, "scratch", folder, scheme = "remote")
  remote_delete(path, recursive = TRUE)
  invisible()
}

#' Score forecast rows that have their observation joined
#'
#' A thin wrapper around `score4cast::crps_logs_score()`, which takes forecasts
#' and observations separately.
#'
#' @param joined Forecast rows with an `observation` column.
#' @return One row per forecast row: identifying columns, `observation`, `crps`,
#'   `logs`, and the forecast's `mean`, `median`, `sd` and 80% and 95%
#'   quantiles.
#' @export
score_rows <- function(joined) {
  rlang::check_installed("score4cast")
  # Position columns (z, lat, ...) identify the row too; score4cast groups and
  # joins by them (missing matches missing in its in-memory joins).
  positions <- present_positions(joined)
  observations <- joined |>
    dplyr::distinct(dplyr::across(dplyr::all_of(c(obs_key_cols, positions, "observation"))))
  joined |>
    dplyr::select(-"observation") |>
    score4cast::crps_logs_score(observations,
                                extra_groups = c("project_id", "duration", positions))
}

#' Score a forecast against targets
#'
#' Scores a forecast in memory with the code the `score` stage runs, so a
#' participant (or a model's training loop) gets the same numbers the
#' leaderboard will. The forecast is put through [standardize_forecast()] (rows
#' before the reference date or beyond a variable's maximum horizon are
#' dropped, `ensemble` is read as `sample`, positions are rounded), rows
#' without a prediction are dropped, and each remaining row is matched to its
#' observation on the targets' key columns (and position columns). Rows with no
#' observation are not scored, as in the `score` stage. Rows labelled for
#' another challenge are not removed; give the function only what you want
#' scored.
#'
#' @param forecast A forecast, as read by [read_submission()].
#' @param targets The observations: a tibble with `site_id`, `datetime`,
#'   `variable`, `observation` and, for a challenge that has them, `duration`
#'   and position columns. A missing `project_id` is taken to be the
#'   challenge's. Use [read_targets_data()] on a targets file.
#' @inheritParams config_get
#' @return One row per scored forecast row, as [score_rows()] returns.
#' @export
score_forecast <- function(forecast, targets, cfg) {
  need <- c("site_id", "datetime", "variable", "observation")
  absent <- setdiff(need, names(targets))
  if (length(absent) > 0) cli::cli_abort("The targets lack column{?s} {.field {absent}}.")
  if (!"project_id" %in% names(targets)) targets$project_id <- cfg$project_id
  if (!"duration" %in% names(targets)) {
    # One duration per variable in the config: use it; the join needs the column.
    durations <- dplyr::distinct(target_variables(cfg), .data$variable, .data$duration)
    targets <- dplyr::left_join(targets, durations, by = "variable")
  }
  observations <- targets |>
    with_position_columns(cfg) |>
    dplyr::mutate(project_id = as.character(.data$project_id),
                  site_id = as.character(.data$site_id),
                  duration = as.character(.data$duration),
                  datetime = lubridate::as_datetime(.data$datetime)) |>
    dplyr::filter(!is.na(.data$observation)) |>
    dplyr::select(dplyr::all_of(c(obs_keys(cfg), "observation"))) |>
    dplyr::distinct(dplyr::across(dplyr::all_of(obs_keys(cfg))), .keep_all = TRUE)

  forecast <- standardize_forecast(forecast, cfg) |>
    dplyr::filter(!is.na(.data$model_id), !is.na(.data$parameter), !is.na(.data$prediction)) |>
    dplyr::mutate(site_id = as.character(.data$site_id))
  joined <- dplyr::inner_join(forecast, observations, by = obs_keys(cfg), na_matches = "na")
  if (nrow(joined) == 0) {
    cli::cli_abort(c(
      "No forecast row has an observation in the targets.",
      "i" = "Rows are matched on {.field {obs_keys(cfg)}}; check the dates and the sites."
    ))
  }
  score_rows(joined)
}

#' Summarise scores, with skill against a reference model
#'
#' Means of the scores by variable and model (and any `by` columns), the way
#' the leaderboard computes them: `skill` is one minus the ratio of the mean
#' CRPS of the model to that of the reference model over the forecasts both
#' made (the same site, reference date and valid time), so a model that beats
#' the reference has a positive skill and a model that matches it has 0.
#'
#' @param scores Scores from [score_forecast()], or rows of the published
#'   scores, with `model_id`, `variable`, `site_id`, `reference_datetime`,
#'   `datetime`, `crps` and `logs`.
#' @param reference The `model_id` of the reference model (for example the
#'   challenge's climatology baseline) in `scores`, or `NULL` for no skill.
#' @param by Further columns to summarise by: `"horizon"` (days from the
#'   reference date to the valid time, computed here) or any column of `scores`.
#' @return A tibble with `variable`, `model_id` and `by`, then `n` (scored
#'   rows), `n_dates` (reference dates), `crps` and `logs` (means), `skill`
#'   (`NA` without a reference or a matching forecast) and `n_matched` (rows
#'   with a reference forecast).
#' @export
summarize_scores <- function(scores, reference = NULL, by = character()) {
  rows <- scores |>
    dplyr::filter(!is.na(.data$crps)) |>
    dplyr::mutate(
      horizon = as.numeric(difftime(.data$datetime, .data$reference_datetime, units = "days")),
      date = as.Date(.data$reference_datetime)
    )
  positions <- present_positions(rows)
  keys <- c("variable", "site_id", positions, "reference_datetime", "datetime")
  base <- if (is.null(reference)) {
    NULL
  } else {
    rows |>
      dplyr::filter(.data$model_id == !!reference) |>
      dplyr::select(dplyr::all_of(keys), crps_base = "crps") |>
      dplyr::distinct(dplyr::across(dplyr::all_of(keys)), .keep_all = TRUE)
  }
  rows <- if (is.null(base) || nrow(base) == 0) {
    dplyr::mutate(rows, crps_base = NA_real_)
  } else {
    dplyr::left_join(rows, base, by = keys, na_matches = "na")
  }
  rows$matched <- !is.na(rows$crps_base)
  summary <- cell_skill(rlang::inject(sum_scores(rows, !!!as.list(by))))
  logs <- rows |>
    dplyr::summarise(logs = mean(.data$logs, na.rm = TRUE),
                     .by = dplyr::all_of(c("variable", "model_id", by))) |>
    dplyr::mutate(logs = dplyr::if_else(is.nan(.data$logs), NA_real_, .data$logs))
  summary |>
    dplyr::left_join(logs, by = c("variable", "model_id", by)) |>
    dplyr::select("variable", "model_id", dplyr::all_of(by), "n", n_dates = "nd", "crps",
                  "logs", "skill", "n_matched") |>
    dplyr::arrange(.data$variable, .data$crps)
}

#' Merge new scores into existing ones
#'
#' Rows in `existing` for the same forecast rows as `new` are replaced, not
#' kept beside them. Forecast rows are matched on their identifying columns
#' (missing values match each other), not on score values, so a row rescored
#' against a revised observation replaces its old score.
#'
#' @param new Tibble of new scores.
#' @param existing Path of the existing scores (any path duckdb can read), or
#'   `NULL`.
#' @param conn duckdb connection.
#' @return A lazy duckdb table of the merged scores, without duplicate rows.
#' @export
merge_scores <- function(new, existing, conn = duckdbfs::cached_connection()) {
  positions <- present_positions(new)
  new <- duckdbfs::as_dataset(new, conn = conn)
  if (is.null(existing)) return(dplyr::distinct(new))
  kept <- duckdbfs::open_dataset(existing, conn = conn, unify_schemas = length(positions) > 0)
  # Scores written before the challenge had positions lack the columns: empty.
  for (column in setdiff(positions, colnames(kept))) {
    type <- if (is.character(dplyr::pull(utils::head(new, 1), column))) "VARCHAR" else "DOUBLE"
    kept <- dplyr::mutate(kept, !!column := dplyr::sql(paste0("CAST(NULL AS ", type, ")")))
  }
  kept <- kept |>
    dplyr::anti_join(new, by = c(score_row_cols, positions), na_matches = "na") |>
    dplyr::select(dplyr::all_of(colnames(new))) |>
    dplyr::compute()
  dplyr::distinct(dplyr::union_all(kept, new))
}

#' Score one group and update its bundled scores
#'
#' @param group One row of [prepare_scoring()]'s result.
#' @inheritParams config_get
#' @return The number of rows scored, invisibly.
#' @export
score_group <- function(group, cfg) {
  # A separate connection per group, closed afterwards, keeps memory from
  # building up across hundreds of groups.
  conn <- local_duckdb()
  if (!is_dry_run()) duckdb_connect(cfg, "scratch", conn = conn)

  # Filtering on the partition columns lets duckdb read only this partition.
  joined <- duckdbfs::open_dataset(scratch_uri(cfg, "score_me", "**"), conn = conn) |>
    dplyr::filter(.data$variable == !!group$variable,
                  .data$model_id == !!group$model_id,
                  .data$project_id == !!group$project_id,
                  .data$duration == !!group$duration,
                  .data$family == !!group$family) |>
    dplyr::collect()
  new_scores <- score_rows(joined)

  partition <- c("bundled-parquet",
                 paste0("project_id=", group$project_id),
                 paste0("duration=", group$duration),
                 paste0("variable=", group$variable),
                 paste0("model_id=", group$model_id))
  existing <- remote_files(bucket_uri(cfg, "scores_bucket", partition, scheme = "remote"))
  duckdb_connect(cfg, "main", anonymous = read_anonymously_without_key(cfg), conn = conn)
  merged <- merge_scores(
    new_scores,
    if (nrow(existing) > 0) bucket_uri(cfg, "scores_bucket", partition) else NULL,
    conn = conn
  )

  out_dir <- tempfile("scores")
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)
  merged |>
    dplyr::group_by(.data$project_id, .data$duration, .data$variable, .data$model_id) |>
    duckdbfs::write_dataset(out_dir, conn = conn)
  upload_dir(out_dir, bucket_uri(cfg, "scores_bucket", "bundled-parquet", scheme = "remote"))
  invisible(nrow(new_scores))
}

#' Score all new forecasts
#'
#' The `score` stage: [prepare_scoring()], then [score_group()] for each group.
#' A group that fails is logged and the rest carry on. Its rows stay unscored,
#' so they are picked up next run, and the run fails at the end.
#'
#' @inheritParams prepare_scoring
#' @return A tibble of groups with `n_scored` and `error` columns, invisibly.
#' @export
run_scoring <- function(cfg, since = Sys.Date() - lubridate::dmonths(6)) {
  log_step("Scoring")
  remote_connect(cfg, "main", anonymous = read_anonymously_without_key(cfg))
  groups <- prepare_scoring(cfg, since = since)
  log_step("{nrow(groups)} group{?s} to score")

  outcomes <- purrr::map(seq_len(nrow(groups)), function(i) {
    group <- groups[i, ]
    log_step("[{i}/{nrow(groups)}] {group$variable} {group$model_id} ({group$family})")
    tryCatch(
      list(n = score_group(group, cfg), error = NA_character_),
      error = function(e) {
        cli::cli_inform(c("x" = "Failed: {conditionMessage(e)}"))
        list(n = NA_integer_, error = conditionMessage(e))
      }
    )
  })
  groups$n_scored <- purrr::map_int(outcomes, "n")
  groups$error <- purrr::map_chr(outcomes, "error")

  failed <- groups[!is.na(groups$error), ]
  if (nrow(failed) > 0) {
    cli::cli_abort(c(
      "{nrow(failed)} group{?s} failed to score and will be retried next run:",
      rlang::set_names(paste(failed$variable, failed$model_id, failed$family), "x")
    ))
  }
  log_step("Scored {sum(groups$n_scored)} forecast row{?s}")
  invisible(groups)
}
