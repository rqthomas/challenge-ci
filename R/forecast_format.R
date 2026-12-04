# Reading, checking and standardising one submitted forecast file.
#
# These replace neon4cast::forecast_output_validator() and
# read4cast::read_forecast(). The validator read the NEON config from GitHub
# main on every call, so it could not check another challenge's rules, and the
# file was read twice (once to validate, once to process).

#' Columns a forecast is partitioned by in the forecasts bucket
#' @noRd
forecast_partitions <- c("project_id", "duration", "variable", "model_id",
                         "reference_date")

#' Parse a submission file name
#'
#' File names are free, but a bucket file may be named
#' `<theme>-<YYYY-MM-DD>-<model_id>.<ext>`, e.g.
#' `aquatics-2024-03-01-climatology.csv.gz` (the challenge's baselines are). Such a
#' name dates and owns the file before it is read, and lets an old-format file be
#' filled in (see [process_submission()]). The model id may contain dashes.
#' Only the file name is used, so keys under a prefix (`folder/aquatics-...`)
#' parse the same way.
#'
#' @param path File paths or bucket keys.
#' @return A tibble with one row per path and columns `file`, `theme`,
#'   `reference_datetime` (POSIXct, UTC midnight), `model_id` and `extension`.
#'   All but `file` are `NA` when the name does not follow the pattern or the
#'   date is not a real date.
#' @export
#' @examples
#' parse_submission_filename("aquatics-2024-03-01-my-model.csv.gz")
parse_submission_filename <- function(path) {
  file <- basename(path)
  pattern <- "^([^-]+)-([0-9]{4}-[0-9]{2}-[0-9]{2})-(.+)\\.(csv\\.gz|csv|nc|parquet)$"
  parts <- regmatches(file, regexec(pattern, file))
  part <- function(i) {
    vapply(parts, function(p) if (length(p) == 0) NA_character_ else p[i], character(1))
  }
  date <- suppressWarnings(as.Date(part(3), format = "%Y-%m-%d"))
  ok <- !is.na(date)
  tibble::tibble(
    file = file,
    theme = ifelse(ok, part(2), NA_character_),
    reference_datetime = as.POSIXct(ifelse(ok, format(date), NA_character_),
                                    tz = "UTC"),
    model_id = ifelse(ok, part(4), NA_character_),
    extension = ifelse(ok, part(5), NA_character_)
  )
}

# The file types a forecast can be submitted as, told by the end of the name.
submission_file_pattern <- "\\.(csv|csv\\.gz|parquet)$"

#' Is a file name one of a forecast's file types?
#'
#' A forecast is submitted as `.csv`, `.csv.gz` or `.parquet`; other files in a
#' bucket or a repository folder are not read.
#'
#' @param name File names, paths or keys.
#' @return A logical vector.
#' @export
#' @examples
#' is_submission_file(c("f.csv", "f.csv.gz", "f.parquet", "f.nc", "README.md"))
is_submission_file <- function(name) {
  grepl(submission_file_pattern, name)
}

#' Read a submitted forecast
#'
#' A `.csv` or `.csv.gz` file is read with readr, its column types guessed from up
#' to a million rows so a long file of `NA`s does not make a column logical. A
#' `.parquet` file is read with DuckDB and keeps the types it was written with,
#' except that a `datetime` or `reference_datetime` written as text is read as
#' a CSV's would be (a date, or a date-time), so the two formats give the same
#' forecast.
#'
#' @param path Path to a `.csv`, `.csv.gz` or `.parquet` file.
#' @return A tibble.
#' @export
read_submission <- function(path) {
  if (grepl("\\.parquet$", path)) return(read_submission_parquet(path))
  readr::read_csv(path, guess_max = 1e6, lazy = FALSE,
                  show_col_types = FALSE, progress = FALSE)
}

read_submission_parquet <- function(path) {
  conn <- local_duckdb()
  fc <- DBI::dbGetQuery(conn, paste0("SELECT * FROM read_parquet(",
                                     DBI::dbQuoteString(conn, path), ")"))
  fc <- tibble::as_tibble(fc)
  for (col in intersect(c("datetime", "reference_datetime"), names(fc))) {
    if (is.character(fc[[col]])) {
      fc[[col]] <- readr::parse_guess(fc[[col]], guess_integer = FALSE)
    }
  }
  fc
}

#' Check a forecast against the challenge's format rules
#'
#' The rules match those of `neon4cast::forecast_output_validator()` but take
#' the variables and durations from `cfg`, with these differences: the file is
#' checked for no rows, a prediction column that is not numeric, and (below) the
#' columns that identify each row.
#'
#' Errors (the file is rejected and archived unprocessed):
#' * no rows;
#' * more than one `model_id`, or a `model_id` that is `NA`;
#' * no `variable` or `prediction` column, or a `prediction` column that is not
#'   numeric;
#' * an `ensemble` column (it must be called `parameter`);
#' * no `family` or `parameter` column, more than one `family`, or more than 500
#'   ensemble members;
#' * for `family = quantile`, a problem with the levels (see [quantile_problems()]);
#' * no `datetime` column, or one that is not a date or date-time;
#' * no `model_id`, `reference_datetime`, `site_id` or `duration` column. With
#'   `legacy = TRUE` these are warnings instead, because the old format left
#'   them out and [fill_legacy_columns()] can fill them in: `model_id` and
#'   `reference_datetime` from the file name (a `start_time` column counts as
#'   `reference_datetime`) and `duration` from the variable.
#'
#' Warnings (the file is processed, and the problem is logged):
#' * variables that are not in the challenge, or a duration the challenge does
#'   not use (those rows are dropped, see [filter_forecast_rows()]).
#'
#' A `project_id` column is optional. It labels the challenge a row is for; see
#' [filter_forecast_rows()].
#'
#' Position columns are checked by [apply_position_rules()]: their types,
#' ranges, pairs (`z_ref` with `z`) and `rejected_columns` are errors; unused
#' position columns and `lon` above 180 are warnings.
#'
#' Rows beyond a variable's `max_horizon` are not an error here.
#' [standardize_forecast()] drops them.
#'
#' @param fc Forecast from [read_submission()].
#' @inheritParams config_get
#' @param legacy Accept the old format (see above).
#' @return A tibble with columns `severity` (`"error"` or `"warning"`) and
#'   `message`, with one row per problem. No rows means the file is valid.
#' @export
validate_forecast <- function(fc, cfg, legacy = FALSE) {
  problems <- character()
  severity <- character()
  add <- function(sev, msg) {
    severity <<- c(severity, sev)
    problems <<- c(problems, msg)
  }
  cols <- names(fc)
  vars <- target_variables(cfg)

  if (nrow(fc) == 0) add("error", "the file has no rows")

  if ("model_id" %in% cols) {
    ids <- unique(fc$model_id)
    if (length(ids) > 1) {
      add("error", "more than one model_id; each file must hold one model")
    } else if (length(ids) == 1 && is.na(ids)) {
      add("error", "model_id is NA")
    }
  } else if (legacy) {
    add("warning", "no model_id column; using the model_id in the file name")
  } else {
    add("error", "missing the model_id column")
  }

  if (!all(c("variable", "prediction") %in% cols)) {
    add("error", "missing the variable and/or prediction column")
  } else {
    if (!is.numeric(fc$prediction)) {
      add("error", "the prediction column is not numeric")
    }
    unknown <- setdiff(unique(fc$variable), vars$variable)
    if (length(unknown) > 0) {
      add("warning", paste("not challenge variables:", paste(unknown, collapse = ", ")))
    }
  }

  if ("ensemble" %in% cols) {
    add("error", "the ensemble column must be named parameter")
  } else if (!"family" %in% cols) {
    add("error", "missing the family column")
  } else if (!"parameter" %in% cols) {
    add("error", "missing the parameter column")
  } else {
    families <- unique(fc$family)
    if (length(families) > 1) {
      add("error", "more than one family; each file must use one")
    } else if (length(families) == 1 && families %in% c("ensemble", "sample")) {
      if (dplyr::n_distinct(fc$parameter) > 500) {
        add("error", "more than 500 ensemble members")
      }
    } else if (identical(as.character(families), "quantile")) {
      for (msg in quantile_problems(fc, cfg)) add("error", msg)
    }
  }

  if (!"datetime" %in% cols) {
    add("error", "missing the datetime column")
  } else if (!inherits(fc$datetime, c("Date", "POSIXct"))) {
    add("error", "datetime must be YYYY-MM-DD or YYYY-MM-DD hh:mm:ss")
  }

  if (!"reference_datetime" %in% cols) {
    if (legacy && "start_time" %in% cols) {
      add("warning", paste("start_time should be named reference_datetime;",
                           "using the date in the file name"))
    } else {
      add("error", "missing the reference_datetime column")
    }
  }

  missing_column <- function(name, why) {
    if (name %in% cols) return(invisible())
    if (legacy) add("warning", paste0("missing the ", name, " column", why))
    else add("error", paste0("missing the ", name, " column"))
  }
  missing_column("site_id", "")
  if (!"duration" %in% cols) {
    missing_column("duration", "; using the variable's duration")
  } else {
    unknown <- setdiff(unique(fc$duration), c(vars$duration, if (legacy) "PT30"))
    if (length(unknown) > 0) {
      add("warning", paste("durations the challenge does not use:",
                           paste(unknown, collapse = ", ")))
    }
  }

  positions <- apply_position_rules(fc, cfg)$problems
  tibble::tibble(severity = c(severity, positions$severity),
                 message = c(problems, positions$message))
}

#' The quantile rules of a challenge
#'
#' @inheritParams config_get
#' @return A list: `min_levels` (the fewest levels a quantile forecast may have)
#'   and `required_levels` (levels every quantile forecast must include).
#' @export
quantile_settings <- function(cfg) {
  list(min_levels = as.integer(config_get(cfg, "submissions", "quantiles", "min_levels",
                                          default = 9)),
       required_levels = as.numeric(unlist(config_get(cfg, "submissions", "quantiles",
                                                      "required_levels", default = 0.5))))
}

# Whether the installed score4cast scores quantile forecasts (crps_quantile(), added with the
# quantile family). A function, so tests can stand in for either version.
score4cast_scores_quantiles <- function() {
  requireNamespace("score4cast", quietly = TRUE) &&
    exists("crps_quantile", envir = asNamespace("score4cast"), inherits = FALSE)
}

#' Problems with a quantile forecast
#'
#' A forecast with `family = quantile` has one row per quantile level for each
#' forecast (a reference date, site, position, datetime, variable and
#' duration): the level in `parameter`, the value at that level in
#' `prediction`. Each is an error that rejects the file:
#' * a level that is not a number between 0 and 1 (0 and 1 excluded);
#' * a level given twice for the same forecast;
#' * fewer levels than `submissions$quantiles$min_levels` (default 9);
#' * a level of `submissions$quantiles$required_levels` (default 0.5, the
#'   median) missing;
#' * values that decrease as the level increases (crossing quantiles);
#' * a score4cast too old to score quantile forecasts.
#'
#' The CRPS of a quantile forecast is approximated from its levels (see
#' `score4cast::crps_quantile()`); it has no log score.
#'
#' @param fc A forecast with `family = quantile`.
#' @inheritParams config_get
#' @return A character vector of problems (empty when there are none).
#' @export
quantile_problems <- function(fc, cfg) {
  if (!score4cast_scores_quantiles()) {
    return(paste("this challenge cannot score quantile forecasts yet (its score4cast predates",
                 "the quantile family)"))
  }
  rules <- quantile_settings(cfg)
  levels <- suppressWarnings(as.numeric(as.character(fc$parameter)))
  bad <- is.na(levels) | levels <= 0 | levels >= 1
  if (any(bad)) {
    examples <- utils::head(unique(as.character(fc$parameter[bad])), 3)
    return(paste0("quantile levels (the parameter column) must be numbers between 0 and 1, ",
                  "not 0 or 1; found ", paste0("'", examples, "'", collapse = ", ")))
  }
  if (!is.numeric(fc$prediction)) return(character())
  keys <- intersect(c("project_id", "reference_datetime", "site_id", present_positions(fc),
                      "datetime", "variable", "duration"), names(fc))
  # Levels to 10 decimals, so 0.1 and 0.10000000001 (a float written out) are one level.
  required <- round(rules$required_levels, 10)
  per_forecast <- tibble::as_tibble(fc[keys]) |>
    dplyr::mutate(level = round(levels, 10), prediction = fc$prediction) |>
    dplyr::arrange(.data$level) |>
    dplyr::summarise(
      n = dplyr::n(),
      repeated = anyDuplicated(.data$level) > 0,
      missing = !all(required %in% .data$level),
      crossing = any(diff(.data$prediction) < 0, na.rm = TRUE),
      .by = dplyr::all_of(keys)
    )
  problems <- character()
  count <- function(n) paste(format(n, big.mark = ","), if (n == 1) "forecast" else "forecasts")
  if (any(per_forecast$repeated)) {
    problems <- c(problems, paste("a quantile level given more than once, in",
                                  count(sum(per_forecast$repeated))))
  }
  few <- per_forecast$n < rules$min_levels
  if (any(few)) {
    problems <- c(problems, paste0("fewer than ", rules$min_levels, " quantile levels (the ",
                                   "fewest this challenge accepts), in ", count(sum(few))))
  }
  if (any(per_forecast$missing)) {
    problems <- c(problems, paste0("the required quantile level(s) ",
                                   paste(rules$required_levels, collapse = ", "), " missing, in ",
                                   count(sum(per_forecast$missing))))
  }
  if (any(per_forecast$crossing)) {
    problems <- c(problems, paste("values that decrease as the quantile level increases, in",
                                  count(sum(per_forecast$crossing))))
  }
  problems
}

#' Fill in the columns the old submission format left out
#'
#' Forecasts submitted in the old format may lack columns that every row now
#' needs. Used only for such files (`legacy`, see [validate_forecast()]):
#' * `duration` is the variable's duration in the config when it has exactly
#'   one, otherwise `P1D`; the old `PT30` spelling becomes `PT30M`;
#' * `model_id` and `reference_datetime` come from the file name when the
#'   columns are missing (or `model_id` is `"null"`).
#'
#' @param fc Forecast from [read_submission()].
#' @inheritParams config_get
#' @param file_info One row of [parse_submission_filename()] for the file.
#' @return The forecast with the columns filled in.
#' @export
fill_legacy_columns <- function(fc, cfg, file_info) {
  vars <- target_variables(cfg)
  if (!"duration" %in% names(fc)) {
    one_duration <- vars |>
      dplyr::distinct(.data$variable, .data$duration) |>
      dplyr::filter(dplyr::n() == 1, .by = "variable")
    fc <- fc |>
      dplyr::left_join(one_duration, by = "variable") |>
      dplyr::mutate(duration = dplyr::coalesce(.data$duration, "P1D"))
  }
  fc$duration <- as.character(fc$duration)
  fc$duration[fc$duration %in% "PT30"] <- "PT30M"
  if (!"model_id" %in% names(fc) || isTRUE(fc$model_id[1] == "null")) {
    fc$model_id <- file_info$model_id
  }
  if (!"reference_datetime" %in% names(fc)) {
    fc$reference_datetime <- file_info$reference_datetime
  }
  fc
}

#' What a challenge accepts: its (variable, duration, site) combinations
#'
#' Each target group lists variables and durations, and the site metadata file
#' marks the group's sites. A forecast row belongs to the challenge when its
#' variable, duration and site fit one group. Read once per run and passed to
#' [filter_forecast_rows()], so the site file is not read for every submission.
#'
#' @inheritParams config_get
#' @return A list with `valid` (a tibble of `variable`, `duration`, `site_id`)
#'   and `min_reference_date` (a date, or `NA`).
#' @export
submission_rules <- function(cfg) {
  vars <- target_variables(cfg)
  sites <- purrr::map(unique(vars$group), function(group) {
    tibble::tibble(group = group, site_id = as.character(read_sites(cfg, group)$site_id))
  }) |>
    purrr::list_rbind()
  valid <- vars |>
    dplyr::distinct(.data$group, .data$variable, .data$duration) |>
    dplyr::inner_join(sites, by = "group", relationship = "many-to-many") |>
    dplyr::distinct(.data$variable, .data$duration, .data$site_id)
  min_date <- config_get(cfg, "submissions", "min_reference_date", default = NA)
  late <- config_get(cfg, "submissions", "max_late_days", default = NA)
  list(valid = valid, min_reference_date = as.Date(min_date),
       max_late_days = as.numeric(late %||% NA))
}

#' Keep the rows that belong to this challenge
#'
#' One file can go to several challenges, so each challenge keeps only its own
#' rows. A row is dropped when
#' * its `project_id` label is another challenge's (a row with no label, or this
#'   challenge's, is kept: the label is how a file sends different data to two
#'   challenges that use the same site id);
#' * its `reference_datetime` is missing, or before `submissions$min_reference_date`;
#' * its reference date is more than `submissions$max_late_days` days before `pub_datetime`
#'   (a forecast for a past date belongs in the challenge's reforecasts, not in real time;
#'   not checked when the setting or `pub_datetime` is missing);
#' * its variable and duration are not a combination the challenge forecasts;
#' * its site is not one of the sites of the group that forecasts them.
#'
#' @param fc Forecast with `variable`, `duration`, `site_id` and
#'   `reference_datetime` columns (see [validate_forecast()] and
#'   [fill_legacy_columns()]).
#' @inheritParams config_get
#' @param rules From [submission_rules()].
#' @param pub_datetime When the forecast is published, for `submissions$max_late_days`.
#' @return A list with `forecast` (the rows kept) and `dropped`, a tibble of
#'   `reason` and `n` for each reason rows were dropped.
#' @export
filter_forecast_rows <- function(fc, cfg, rules = submission_rules(cfg), pub_datetime = NULL) {
  label <- rep(NA_character_, nrow(fc))
  if ("project_id" %in% names(fc)) label <- as.character(fc$project_id)
  reference <- lubridate::as_date(lubridate::as_datetime(fc$reference_datetime))
  too_early <- !is.na(rules$min_reference_date) & !is.na(reference) &
    reference < rules$min_reference_date
  max_late <- rules$max_late_days %||% NA
  published <- if (is.null(pub_datetime)) NA else as.Date(format(pub_datetime, tz = "UTC"))
  too_late <- !is.na(max_late) & !is.na(published) & !is.na(reference) &
    reference < published - max_late
  known <- paste(fc$variable, fc$duration, sep = "\r") %in%
    paste(rules$valid$variable, rules$valid$duration, sep = "\r")
  at_site <- paste(fc$variable, fc$duration, fc$site_id, sep = "\r") %in%
    paste(rules$valid$variable, rules$valid$duration, rules$valid$site_id, sep = "\r")

  reason <- dplyr::case_when(
    !is.na(label) & label != cfg$project_id ~ "labelled for another challenge",
    is.na(reference) ~ "no reference_datetime",
    too_early ~ paste0("reference date before ", rules$min_reference_date),
    too_late ~ paste0("reference date more than ", max_late, " days before the forecast was ",
                      "published (a forecast for a past date belongs under reforecasts/)"),
    !known ~ "variable and duration are not forecast by this challenge",
    !at_site ~ "site is not one of this challenge's sites for the variable",
    .default = NA_character_
  )
  counts <- table(reason[!is.na(reason)])
  list(
    forecast = fc[is.na(reason), ],
    dropped = tibble::tibble(reason = names(counts), n = as.integer(counts))
  )
}

# "dropped 12 rows: 10 variable and duration ..., 2 site ..."
describe_dropped <- function(dropped) {
  if (nrow(dropped) == 0) return("")
  paste0("dropped ", sum(dropped$n), " row", if (sum(dropped$n) != 1) "s", ": ",
         paste0(dropped$n, " ", dropped$reason, collapse = "; "))
}

#' Put a valid forecast into the stored format
#'
#' * Renames family `ensemble` to `sample`.
#' * Adds `pub_datetime`, `reference_date` and the challenge's `project_id`.
#' * Applies the challenge's position rules ([apply_position_rules()]): the
#'   position columns in the standard order, rounded, empty where left out.
#' * Drops rows before the reference datetime, and rows beyond the variable's
#'   `max_horizon` (in days; 35 for variables not in the config).
#'
#' With `legacy`, the columns the old format left out are filled in first, see
#' [fill_legacy_columns()].
#'
#' @param fc Forecast that passed [validate_forecast()].
#' @inheritParams config_get
#' @param file_info One row of [parse_submission_filename()] for the file; only
#'   used with `legacy`.
#' @param pub_datetime When the forecast was published: processed, or for a git
#'   repository's file optionally committed.
#' @param legacy Fill in missing columns from the file name and config.
#' @return The standardised forecast as a tibble.
#' @export
standardize_forecast <- function(fc, cfg, file_info = NULL, pub_datetime = Sys.time(),
                                 legacy = FALSE) {
  vars <- target_variables(cfg)
  if (legacy) fc <- fill_legacy_columns(fc, cfg, file_info)
  # Position columns in the standard order, rounded, empty where a file left them out.
  fc <- apply_position_rules(fc, cfg)$data

  # Whole seconds, UTC, as the bundles have always stored it.
  pub_datetime <- lubridate::as_datetime(
    format(pub_datetime, "%Y-%m-%d %H:%M:%S", tz = "UTC")
  )
  max_horizons <- vars |>
    dplyr::summarise(max_horizon = max(.data$max_horizon),
                     .by = c("variable", "duration"))

  n_before <- nrow(fc)
  fc <- fc |>
    # as.character() first: a column that is all NA is read as logical.
    dplyr::mutate(
      duration = as.character(.data$duration),
      family = as.character(.data$family),
      family = dplyr::if_else(.data$family == "ensemble", "sample", .data$family),
      pub_datetime = pub_datetime,
      datetime = lubridate::as_datetime(.data$datetime),
      reference_datetime = lubridate::as_datetime(.data$reference_datetime),
      reference_date = lubridate::as_date(.data$reference_datetime),
      parameter = as.character(.data$parameter),
      project_id = cfg$project_id
    ) |>
    dplyr::filter(.data$datetime >= .data$reference_datetime) |>
    dplyr::left_join(max_horizons, by = c("variable", "duration")) |>
    # difftime needs explicit units: left to choose, it picks the unit of the
    # smallest gap, which once let every row through this filter.
    dplyr::mutate(
      horizon = as.numeric(difftime(.data$datetime, .data$reference_datetime,
                                    units = "days"))
    ) |>
    dplyr::filter(.data$horizon <= dplyr::coalesce(.data$max_horizon, 35)) |>
    dplyr::select(-"horizon", -"max_horizon")

  dropped <- n_before - nrow(fc)
  if (dropped > 0) {
    cli::cli_inform(
      "Dropped {dropped} row{?s} before the reference date or beyond the maximum horizon."
    )
  }
  fc
}

#' Summary statistics of a forecast
#'
#' Mean, median, standard deviation and 90% and 95% intervals for each forecast
#' row, as stored in the summaries bucket. Duplicate rows for the same ensemble
#' member are averaged first. Position columns (`z`, `lat`, ...) are kept: each
#' position has its own summary.
#'
#' @param fc Forecast from [standardize_forecast()].
#' @return A tibble of summaries with a `reference_date` column.
#' @export
summarize_submission <- function(fc) {
  # Position columns are part of a row's identity: without them, every depth (or
  # grid cell) of a variable would be averaged into one summary.
  positions <- present_positions(fc)
  keys <- c("site_id", "datetime", "reference_datetime", "family", "duration",
            "model_id", "parameter", "pub_datetime", "reference_date",
            "variable", "project_id", positions)
  fc <- dplyr::mutate(fc, family = ifelse(.data$family == "ensemble", "sample", .data$family))
  sample <- fc$family == "sample"
  # Ensembles, which make the large forecasts, are summarised in DuckDB: the same
  # statistics as score4cast's, about fifty times faster (5 million rows: 4 s, not
  # 190). Parametric families, two or three rows a point, go through score4cast.
  parts <- list()
  if (any(sample)) parts$sample <- summarize_ensemble(fc[sample, ], intersect(keys, names(fc)))
  if (any(!sample)) {
    rlang::check_installed("score4cast")
    parts$parametric <- fc[!sample, ] |>
      dplyr::summarise(prediction = mean(.data$prediction), .by = dplyr::any_of(keys)) |>
      score4cast::summarize_forecast(extra_groups = c("duration", "project_id", positions))
  }
  dplyr::bind_rows(parts) |>
    dplyr::mutate(reference_date = lubridate::as_date(.data$reference_datetime))
}

# Summaries of ensemble (sample) rows in DuckDB, as score4cast::summarize_forecast()
# gives them: duplicate rows of a member averaged first, then per forecast row the
# mean, median, standard deviation (n - 1) and the 95% and 90% intervals' ends
# (quantile02.5/97.5 and, for the 90% interval, quantile10/90 hold the 5% and 95%
# quantiles, as score4cast's hilo(dist, 90) does), all with linear interpolation
# between members (R's quantile type 7, DuckDB's quantile_cont).
summarize_ensemble <- function(fc, keys) {
  conn <- local_duckdb()
  duckdb::duckdb_register(conn, "ensemble_in", as.data.frame(fc))
  q <- function(x) DBI::dbQuoteIdentifier(conn, x)
  member_keys <- paste(q(keys), collapse = ", ")
  # The row's identity: score4cast's grouping columns that the forecast has.
  row_keys <- intersect(c("model_id", "reference_datetime", "site_id", "datetime", "family",
                          "variable", "pub_datetime", "duration", "project_id",
                          present_positions(fc)), keys)
  by <- paste(q(row_keys), collapse = ", ")
  sql <- paste0(
    "WITH members AS (SELECT ", member_keys, ", avg(prediction) AS prediction ",
    "FROM ensemble_in GROUP BY ", member_keys, ") ",
    "SELECT ", by, ", avg(prediction) AS mean, quantile_cont(prediction, 0.5) AS median, ",
    "stddev_samp(prediction) AS sd, ",
    "quantile_cont(prediction, 0.975) AS \"quantile97.5\", ",
    "quantile_cont(prediction, 0.025) AS \"quantile02.5\", ",
    "quantile_cont(prediction, 0.95) AS quantile90, ",
    "quantile_cont(prediction, 0.05) AS quantile10 ",
    "FROM members GROUP BY ", by
  )
  tibble::as_tibble(DBI::dbGetQuery(conn, sql))
}

#' Write a forecast as partitioned parquet
#'
#' Writes under `dir`, partitioned by project, duration, variable, model and
#' reference date. Files are named `<file_id>_0.parquet`. Giving each
#' submission its own `file_id` stops two submissions for the same model and
#' date overwriting each other's file. Deriving it from the file's contents
#' makes reprocessing the same file replace its own output, not duplicate it.
#'
#' @param df Forecast or summaries.
#' @param dir Local output folder.
#' @param file_id File name stem, unique to the submission.
#' @return `dir`, invisibly.
#' @export
write_forecast_parquet <- function(df, dir, file_id) {
  # duckdb's partitioned write fails, with an empty error message, when the
  # parent folder does not exist.
  dir.create(dirname(dir), recursive = TRUE, showWarnings = FALSE)
  duckdbfs::write_dataset(
    df, dir,
    format = "parquet",
    partitioning = forecast_partitions,
    options = list("PER_THREAD_OUTPUT false",
                   paste0("FILENAME_PATTERN '", file_id, "_{i}'"))
  )
  invisible(dir)
}
