# Reforecasts: forecasts made now for past dates, using only the data and weather forecasts that
# existed on each date. A test bed for a model before it forecasts in real time; a model whose
# real-time skill falls clearly below its reforecast skill is flagged (see reforecast_summary()).
#
# A challenge lists reforecast sets in its config's `reforecasts` block. For each set and each
# reference date (a past date) the `reforecast` stage publishes a frozen package, in trees of
# their own beside the real-time ones (never mixed with them):
#
#   <targets_bucket>-reforecast/project_id=<p>/reforecast_id=<id>/
#     train/reference_date=<date>/part-0.parquet             targets known at the date
#     eval/reference_date=<date>/part-0.parquet              the observations scored
#     weather_forecast/reference_date=<date>/part-0.parquet  the GEFS run initialised then
#     weather_history/reference_date=<date>/part-0.parquet   the GEFS analysis before it
#     manifest/reference_date=<date>.json                    how each file was cut, rows, checksums
#
# Forecasts (the reference baselines' and the teams') and their scores go to
#
#   <forecasts_bucket>-reforecast/project_id=<p>/reforecast_id=<id>/model_id=<m>/reference_date=<d>/
#     <t>.parquet
#   <summaries_bucket>-reforecast/   (the same layout: the mean, median, sd and intervals of
#                                     every forecast row, as real time's summaries;
#                                     <forecasts_bucket>-reforecast-summaries/ when the two
#                                     buckets are the same, as by default)
#   <scores_bucket>-reforecast/      (the same layout; the rows with an observation)
#
# one file per submission of one reference date, <t> its publication time. Nothing is replaced: the
# summary takes each model's latest file for each reference date.

# The reference dates of the manifests listed in a set's manifest folder.
built_reference_dates <- function(keys) {
  keys <- keys[grepl("\\.json$", keys)]
  as.Date(sub(".*reference_date=([0-9-]{10})\\.json$", "\\1", keys))
}

# Settings ---------------------------------------------------------------------------------------

reforecast_kinds <- c("train", "eval", "weather_forecast", "weather_history")
reforecast_as_of <- c("latency", "snapshot", "auto")

# The days between two reference dates, from an ISO 8601 duration of whole days or weeks.
reforecast_step_days <- function(every) {
  seconds <- duration_seconds(every)
  if (seconds %% 86400 != 0) {
    cli::cli_abort("`every` must be whole days or weeks, not {.val {every}}.")
  }
  seconds / 86400
}

# The reference dates of a set: a list of dates, or `from`, `to` and `every`.
reforecast_reference_dates <- function(dates) {
  if (is.list(dates) && !is.null(dates$from)) {
    step <- reforecast_step_days(dates$every %||% "P7D")
    reference_dates <- seq(as.Date(dates$from), as.Date(dates$to), by = step)
  } else {
    reference_dates <- as.Date(as.character(unlist(dates)))
  }
  sort(unique(reference_dates))
}

#' The reforecast sets of a challenge
#'
#' Reads the config's `reforecasts` list and fills in the defaults: `sites` (the group's sites),
#' `variables` (the group's), `horizon` (the smallest `max_horizon` of the variables), `as_of`
#' (`latency`), `positions` (none: every position; see [reforecast_at_positions()]),
#' `train_from` (none), `weather_history_days` (none: the whole published analysis
#' from `train_from`, or from the `weather` stage's `analysis_start`), `references` (the group's
#' baselines) and `events` (none). `reference_dates` (a list of dates, or `from`, `to` and
#' `every`) become the `reference_dates`.
#'
#' @inheritParams config_get
#' @return A named list of sets (by id), each a list; empty when the challenge has none.
#' @export
reforecast_sets <- function(cfg) {
  entries <- cfg[["reforecasts"]] %||% list()
  sets <- lapply(entries, function(e) {
    group <- e$group %||% names(cfg$target_groups)[1]
    vars <- target_variables(cfg)
    vars <- vars[vars$group == group, ]
    variables <- as.character(unlist(e$variables %||% vars$variable))
    references <- as.character(unlist(e$references %||%
                                        purrr::map_chr(group_config(cfg, group)$baselines,
                                                       "model_id")))
    list(
      id = e$id, title = e$title %||% e$id, group = group, variables = variables,
      sites = if (is.null(e$sites)) NULL else as.character(unlist(e$sites)),
      reference_dates = reforecast_reference_dates(e$reference_dates),
      horizon = e$horizon %||%
        suppressWarnings(min(vars$max_horizon[vars$variable %in% variables])),
      as_of = e$as_of %||% "latency",
      train_from = if (is.null(e$train_from)) NULL else as.Date(e$train_from),
      truth_as_of = if (is.null(e$truth_as_of)) NULL else as.Date(e$truth_as_of),
      weather_history_days = e$weather_history_days,
      references = references,
      positions = reforecast_positions(e$positions),
      events = lapply(e$events %||% list(), function(ev) {
        list(name = ev$name, dates = as.Date(as.character(unlist(ev$dates))))
      })
    )
  })
  rlang::set_names(sets, vapply(sets, function(s) as.character(s$id %||% NA), ""))
}

# One set by id.
reforecast_set <- function(cfg, id) {
  sets <- reforecast_sets(cfg)
  if (!id %in% names(sets)) {
    cli::cli_abort("No reforecast set {.val {id}}; the config has {.val {names(sets)}}.")
  }
  sets[[id]]
}

# The `latency_days` of each of a set's variables (NA where the config gives none).
reforecast_latency_days <- function(cfg, set) {
  resolved <- resolve_target_groups(cfg)
  vapply(rlang::set_names(set$variables), function(v) {
    value <- purrr::pluck(resolved$target_groups, set$group, "group_vars", v, "latency_days")
    if (is.null(value)) NA_real_ else as.numeric(value)
  }, numeric(1))
}

# The problems with the `reforecasts` block, for config_problems().
reforecast_problems <- function(cfg) {
  entries <- cfg[["reforecasts"]]
  if (is.null(entries)) return(character())
  if (!is.list(entries) || !is.null(names(entries))) {
    return(c(reforecasts = "must be a list of reforecast sets, each with an `id`"))
  }
  problems <- character()
  add <- function(key, message) problems[[key]] <<- message
  ids <- vapply(entries, function(e) as.character(e$id %||% NA), "")
  vars <- tryCatch(target_variables(cfg), error = function(e) NULL)
  for (i in seq_along(entries)) {
    e <- entries[[i]]
    key <- paste0("reforecasts[", i, "]")
    if (!rlang::is_string(e$id) || !grepl("^[A-Za-z0-9][A-Za-z0-9_.-]*$", e$id)) {
      add(paste0(key, "$id"), "required: letters, digits, `_`, `.` or `-`")
      next
    }
    key <- paste0("reforecasts$", e$id)
    if (sum(ids == e$id, na.rm = TRUE) > 1) add(key, "the id is used twice")
    group <- e$group %||% names(cfg$target_groups)[1]
    if (!group %in% names(cfg$target_groups)) {
      add(paste0(key, "$group"), paste0("`", group, "` is not a target group"))
      next
    }
    reference_dates <- tryCatch(reforecast_reference_dates(e$reference_dates),
                                error = function(err) NULL)
    if (is.null(e$reference_dates) || length(reference_dates) == 0 || anyNA(reference_dates)) {
      add(paste0(key, "$reference_dates"),
          "required: a list of dates, or `from`, `to` and `every` (e.g. P7D)")
    }
    if (!is.null(vars)) {
      known <- vars$variable[vars$group == group]
      unknown <- setdiff(as.character(unlist(e$variables)), known)
      if (length(unknown) > 0) {
        add(paste0(key, "$variables"),
            paste0("not variables of ", group, ": ", paste(unknown, collapse = ", ")))
      }
      mine <- vars[vars$group == group & vars$variable %in% (unlist(e$variables) %||% known), ]
      if (!is.null(e$horizon) && nrow(mine) > 0 && e$horizon > min(mine$max_horizon)) {
        add(paste0(key, "$horizon"), "is beyond a variable's max_horizon")
      }
    }
    as_of <- e$as_of %||% "latency"
    if (!as_of %in% reforecast_as_of) {
      add(paste0(key, "$as_of"),
          paste0("must be one of ", paste(reforecast_as_of, collapse = ", ")))
    } else if (as_of %in% c("latency", "auto") && !is.null(vars)) {
      set <- tryCatch(reforecast_sets(list2cfg(cfg, e))[[1]], error = function(err) NULL)
      if (!is.null(set)) {
        lags <- reforecast_latency_days(cfg, set)
        missing <- names(which(is.na(lags[names(lags) %in% vars$variable])))
        if (length(missing) > 0) {
          need <- paste0("latency mode needs `group_vars$<variable>$latency_days` for ",
                         paste(missing, collapse = ", "))
          add(paste0(key, "$as_of"), need)
        }
      }
    }
    position_problems <- reforecast_position_problems(e, cfg)
    if (length(position_problems) > 0) {
      add(paste0(key, "$positions"), paste(position_problems, collapse = "; "))
    }
    for (field in c("train_from", "truth_as_of")) {
      value <- e[[field]]
      parsed <- suppressWarnings(as.Date(as.character(value %||% NA), optional = TRUE))
      if (!is.null(value) && is.na(parsed)) {
        add(paste0(key, "$", field), "must be a date (YYYY-MM-DD)")
      }
    }
  }
  problems
}

# What is wrong with an entry's `positions`, as messages.
reforecast_position_problems <- function(e, cfg) {
  entries <- e$positions
  if (is.null(entries)) return(character())
  if (!is.list(entries) || !is.null(names(entries)) || length(entries) == 0) {
    return("must be a list of positions, each with `z` (and `z_ref`, `site_id`, `variable`)")
  }
  rules <- position_rules(cfg)
  if (!"z" %in% names(rules)) {
    return("the challenge has no vertical positions (`key_columns: [z, z_ref]`)")
  }
  found <- character()
  allowed_refs <- rules$z_ref$values
  for (i in seq_along(entries)) {
    p <- entries[[i]]
    where <- paste0("position ", i, ": ")
    z <- suppressWarnings(as.numeric(p$z))
    if (length(z) != 1 || is.na(z)) found <- c(found, paste0(where, "`z` must be a number"))
    if (is.null(p$z_ref)) {
      found <- c(found, paste0(where, "`z_ref` is required with `z`"))
    } else if (!is.null(allowed_refs) && !p$z_ref %in% allowed_refs) {
      found <- c(found, paste0(where, "`z_ref` must be ", paste(allowed_refs, collapse = " or ")))
    }
    if (!is.null(e$sites) && !all(unlist(p$site_id) %in% unlist(e$sites))) {
      found <- c(found, paste0(where, "`site_id` is not one of the set's sites"))
    }
    if (!is.null(e$variables) && !all(unlist(p$variable) %in% unlist(e$variables))) {
      found <- c(found, paste0(where, "`variable` is not one of the set's variables"))
    }
  }
  found
}

# A config holding only one reforecast entry (for checking that entry alone).
list2cfg <- function(cfg, entry) {
  cfg$reforecasts <- list(entry)
  cfg
}

# Where things are --------------------------------------------------------------------------------

# The config with the reforecast trees as bucket settings, named from the real-time ones.
reforecast_buckets <- function(cfg) {
  tree <- function(key) paste0(sub("/+$", "", config_get(cfg, key)), "-reforecast")
  cfg$reforecast_targets_bucket <- tree("targets_bucket")
  cfg$reforecast_forecasts_bucket <- tree("forecasts_bucket")
  # Real time keeps summaries in a folder of their own, often in the forecasts bucket; here a
  # tree of their own, so they never land on the forecast files.
  same <- identical(sub("/+$", "", config_get(cfg, "summaries_bucket")),
                    sub("/+$", "", config_get(cfg, "forecasts_bucket")))
  cfg$reforecast_summaries_bucket <- if (same) {
    paste0(tree("forecasts_bucket"), "-summaries")
  } else {
    tree("summaries_bucket")
  }
  cfg$reforecast_scores_bucket <- tree("scores_bucket")
  cfg
}

#' Where a reforecast file is
#'
#' @inheritParams config_get
#' @param id The set's id.
#' @param kind `"train"`, `"eval"`, `"weather_forecast"`, `"weather_history"` or `"manifest"`.
#' @param reference_date The reference date (a date); `NULL` for the kind's folder.
#' @param scheme As in [bucket_uri()].
#' @return A string.
#' @export
reforecast_url <- function(cfg, id, kind, reference_date = NULL, scheme = "https") {
  cfg <- reforecast_buckets(cfg)
  base <- c(paste0("project_id=", cfg$project_id), paste0("reforecast_id=", id))
  if (kind == "manifest") {
    file <- if (!is.null(reference_date)) paste0("reference_date=", format(reference_date), ".json")
    parts <- c(base, "manifest", file)
  } else {
    file <- if (!is.null(reference_date)) {
      c(paste0("reference_date=", format(reference_date)), "part-0.parquet")
    }
    parts <- c(base, kind, file)
  }
  bucket_uri(cfg, "reforecast_targets_bucket", parts, scheme = scheme)
}

# The folder of one model's forecasts, summaries or scores for a reference date (kind "forecasts",
# "summaries" or "scores").
reforecast_results_uri <- function(cfg, id, kind, model_id = NULL, reference_date = NULL,
                                   scheme = "remote") {
  cfg <- reforecast_buckets(cfg)
  key <- paste0("reforecast_", kind, "_bucket")
  parts <- c(paste0("project_id=", cfg$project_id), paste0("reforecast_id=", id),
             if (!is.null(model_id)) paste0("model_id=", model_id),
             if (!is.null(reference_date)) paste0("reference_date=", format(reference_date)))
  bucket_uri(cfg, key, parts, scheme = scheme)
}

# Reading and writing -----------------------------------------------------------------------------

# A remote path (`main/<bucket>/<key>`) for an https address on the main store.
https_to_remote <- function(cfg, url) {
  prefix <- paste0("https://", config_get(cfg, "endpoint"), "/")
  if (!startsWith(url, prefix)) return(NULL)
  paste0("main/", substring(url, nchar(prefix) + 1))
}

# Read a parquet file of the main store by its https address: in a dry run, the copy an earlier
# dry run wrote if there is one; a public store by its address; a private one with the key.
# NULL when the file does not exist.
read_store_parquet <- function(cfg, url) {
  remote <- https_to_remote(cfg, url)
  if (is_dry_run() && !is.null(remote)) {
    local <- file.path(dry_run_dir(), remote)
    if (file.exists(local)) return(read_targets_data(local))
  }
  if (anonymous_reads(cfg) || is.null(remote)) {
    return(tryCatch(read_targets_data(url), error = function(e) {
      missing <- grepl("404|not found|No files|HTTP", conditionMessage(e), ignore.case = TRUE)
      if (missing) NULL else stop(e)
    }))
  }
  local <- tempfile(fileext = ".parquet")
  on.exit(unlink(local))
  ok <- tryCatch({
    remote_download(remote, local)
    TRUE
  }, http_404 = function(e) FALSE)
  if (!ok) return(NULL)
  read_targets_data(local)
}

# The files under a remote folder, here and (in a dry run) in the dry-run folder.
list_store_files <- function(cfg, remote) {
  found <- character()
  if (is_dry_run()) {
    local <- file.path(dry_run_dir(), remote)
    if (dir.exists(local)) {
      found <- file.path(remote, list.files(local, recursive = TRUE))
    }
  }
  listed <- tryCatch({
    remote_connect(cfg, "main", anonymous = read_anonymously_without_key(cfg))
    remote_files(remote)$path
  }, error = function(e) character())
  unique(c(found, listed))
}

# Write rows as parquet (zstd, sorted) and upload them to a remote path.
write_store_parquet <- function(rows, remote) {
  local <- tempfile(fileext = ".parquet")
  on.exit(unlink(local))
  conn <- local_duckdb()
  duckdb::duckdb_register(conn, "rows_out", as.data.frame(rows), overwrite = TRUE)
  order <- intersect(c("variable", "site_id", "datetime", "parameter"), names(rows))
  sort_by <- if (length(order) > 0) {
    paste0(" ORDER BY ", paste(DBI::dbQuoteIdentifier(conn, order), collapse = ", "))
  }
  DBI::dbExecute(conn, paste0("COPY (SELECT * FROM rows_out", sort_by, ") TO ",
                              DBI::dbQuoteString(conn, local),
                              " (FORMAT parquet, COMPRESSION zstd)"))
  checksum <- unname(tools::md5sum(local))
  upload_file(local, remote)
  invisible(checksum)
}

# The packages ------------------------------------------------------------------------------------

#' Split targets into what is known at a reference date and what a forecast from it is scored on
#'
#' The rule of a reforecast package. A row observed over `[datetime, datetime + duration)` is
#'
#' * **train** when its period has ended and been published by the reference date:
#'   `datetime + duration <= reference_date - latency_days` (and `datetime >= train_from`);
#' * **eval** when `reference_date <= datetime <= reference_date + horizon` (days), as real-time
#'   scoring counts it;
#' * in neither when its period straddles the reference date, or ended before it but was not
#'   published yet.
#'
#' The end of the period decides: a weekly observation dated three days before the reference date
#' covers four days after it, so it is in neither. The train rows come from `as_of_rows` (the
#' targets as they were known at the reference date: a snapshot, or today's targets in latency
#' mode); the eval rows from `truth_rows` (the targets frozen at the set's `truth_as_of`).
#'
#' @param as_of_rows,truth_rows Targets (`datetime`, `duration`, `variable`, `observation`, ...).
#' @param reference_date The reference date, a date or date-time (UTC).
#' @param horizon Days ahead to score.
#' @param latency_days A number, or a named number per variable: days between the end of an
#'   observation's period and its publication. 0 in the exact (snapshot) modes.
#' @param train_from First date of the train rows, or `NULL`.
#' @return A list with `train` and `eval`.
#' @export
#' @examples
#' t <- tibble::tibble(datetime = as.POSIXct("2024-01-01", tz = "UTC") + 86400 * 0:9,
#'                     duration = "P1D", variable = "v", observation = 1:10)
#' s <- reforecast_split(t, t, as.Date("2024-01-06"), horizon = 2, latency_days = 1)
#' s$train$datetime
#' s$eval$datetime
reforecast_split <- function(as_of_rows, truth_rows, reference_date, horizon, latency_days = 0,
                             train_from = NULL) {
  reference_date <- lubridate::as_datetime(format(as.Date(reference_date)), tz = "UTC")
  lag_of <- function(variable) {
    if (is.null(names(latency_days))) return(rep(latency_days, length(variable)))
    unname(latency_days[variable])
  }
  period_end <- function(rows) {
    seconds <- vapply(unique(rows$duration), duration_seconds, numeric(1))
    lubridate::as_datetime(rows$datetime) + unname(seconds[rows$duration])
  }
  as_of_rows$datetime <- lubridate::as_datetime(as_of_rows$datetime)
  truth_rows$datetime <- lubridate::as_datetime(truth_rows$datetime)
  published_by <- reference_date - lag_of(as_of_rows$variable) * 86400
  keep <- !is.na(as_of_rows$observation) & period_end(as_of_rows) <= published_by
  if (!is.null(train_from)) {
    keep <- keep & as_of_rows$datetime >= lubridate::as_datetime(format(as.Date(train_from)))
  }
  in_eval <- !is.na(truth_rows$observation) & truth_rows$datetime >= reference_date &
    truth_rows$datetime <= reference_date + horizon * 86400
  list(train = as_of_rows[keep, , drop = FALSE], eval = truth_rows[in_eval, , drop = FALSE])
}

# The targets of a set's variables and sites.
reforecast_rows <- function(rows, set) {
  rows <- rows[rows$variable %in% set$variables, , drop = FALSE]
  if (!is.null(set$sites)) rows <- rows[rows$site_id %in% set$sites, , drop = FALSE]
  rows[reforecast_at_positions(rows, set), , drop = FALSE]
}

# A set's focal positions: a list of `z` (required), `z_ref`, and optionally the `site_id` and the
# `variable` the position is for (NULL when the set has none: every position).
reforecast_positions <- function(entries) {
  if (is.null(entries)) return(NULL)
  lapply(entries, function(p) {
    # A `z` that is not a number is reported by the config check, not here.
    list(z = suppressWarnings(as.numeric(p$z)),
         z_ref = if (!is.null(p$z_ref)) as.character(p$z_ref),
         site_id = if (!is.null(p$site_id)) as.character(unlist(p$site_id)),
         variable = if (!is.null(p$variable)) as.character(unlist(p$variable)))
  })
}

#' Which rows are at a set's focal positions
#'
#' A set's `positions` lists the vertical positions it is about (for example a reservoir's focal
#' depth), each a `z` with its `z_ref`, and optionally the `site_id` and `variable` it is for. A
#' row with a position (`z`) is kept when it matches one of them (`z` compared at the
#' position rules' 3 decimals); a row with no position (a variable measured without a depth) is
#' always kept. A set without `positions` keeps every row.
#'
#' @param rows Target or forecast rows (`site_id`, `variable`, and `z`, `z_ref` when they have a
#'   position).
#' @param set A set from [reforecast_sets()].
#' @return A logical vector, one value per row.
#' @export
reforecast_at_positions <- function(rows, set) {
  if (is.null(set$positions) || !"z" %in% names(rows) || nrow(rows) == 0) {
    return(rep(TRUE, nrow(rows)))
  }
  z <- round(suppressWarnings(as.numeric(rows$z)), 3)
  z_ref <- rep(NA_character_, nrow(rows))
  if ("z_ref" %in% names(rows)) z_ref <- as.character(rows$z_ref)
  keep <- is.na(z)
  for (p in set$positions) {
    match <- !is.na(z) & z == round(p$z, 3)
    if (!is.null(p$z_ref)) match <- match & z_ref %in% p$z_ref
    if (!is.null(p$site_id)) match <- match & rows$site_id %in% p$site_id
    if (!is.null(p$variable)) match <- match & rows$variable %in% p$variable
    keep <- keep | match
  }
  keep
}

# The snapshots of a group: their pub_dates and https addresses, oldest first.
group_snapshots <- function(cfg, group) {
  parts <- tryCatch(extra_parts(cfg, group, "snapshots"), error = function(e) NULL)
  if (is.null(parts)) return(tibble::tibble(pub_date = as.Date(character()), url = character()))
  tree <- https_to_remote(cfg, paste0(parts$root, parts$folder))
  files <- list_store_files(cfg, sub("/$", "", tree))
  files <- files[basename(files) == parts$file]
  dates <- as.Date(sub(".*pub_date=([0-9-]{10})/.*", "\\1", files))
  urls <- vapply(dates, function(d) snapshot_url(cfg, group, d), "")
  out <- tibble::tibble(pub_date = dates, url = urls)
  out[order(out$pub_date), ]
}

# The weather of a reference date from the challenge's own `weather` datasets: the run initialised
# at the reference date, and the analysis before it: from `train_from` (or the weather stage's
# `analysis_start`),
# or only the last `weather_history_days` days when the set caps it. NULL each when the
# challenge has no `weather` block or the data are not published.
reforecast_weather <- function(cfg, set, reference_date) {
  if (is.null(cfg$weather)) return(list(forecast = NULL, history = NULL))
  s <- weather_settings(cfg)
  sites <- set$sites
  run_url <- supporting_data_url(cfg, s$forecast_name, "PT1H", "parquet",
                                 partition = "reference_date", value = format(reference_date))
  forecast <- read_store_parquet(cfg, run_url)
  # The whole past by default, so a model can train on every year of targets with its weather.
  start <- if (!is.null(set$weather_history_days)) reference_date - set$weather_history_days else
    max(set$train_from %||% as.Date(s$analysis_start), as.Date(s$analysis_start))
  years <- seq(as.integer(format(start, "%Y")), as.integer(format(reference_date, "%Y")))
  history <- purrr::map(years, function(y) {
    read_store_parquet(cfg, supporting_data_url(cfg, s$analysis_name, "PT1H", "parquet",
                                                partition = "year", value = y))
  }) |>
    purrr::compact() |>
    purrr::list_rbind()
  cut <- lubridate::as_datetime(format(reference_date))
  if (nrow(history) > 0) {
    history$datetime <- lubridate::as_datetime(history$datetime)
    history <- history[history$datetime < cut &
                         history$datetime >= lubridate::as_datetime(format(start)), ]
  }
  keep_sites <- function(rows) {
    if (is.null(rows) || nrow(rows) == 0) return(NULL)
    if (!is.null(sites)) rows <- rows[rows$site_id %in% sites, , drop = FALSE]
    if (nrow(rows) == 0) NULL else rows
  }
  list(forecast = keep_sites(forecast), history = keep_sites(history))
}

# What a manifest says about a file.
file_record <- function(rows, url, checksum) {
  if (is.null(rows)) return(list(url = NULL, rows = 0L, missing = TRUE))
  list(url = url, rows = nrow(rows), md5 = checksum,
       first_datetime = format_utc(min(lubridate::as_datetime(rows$datetime))),
       last_datetime = format_utc(max(lubridate::as_datetime(rows$datetime))))
}

#' Build the packages of a reforecast set
#'
#' For each reference date not built yet (or every reference date with `rebuild`), writes the train,
#' eval and weather files and the manifest (see the top of `R/reforecast.R` for the layout), then
#' runs the set's reference baselines on each reference date's train file and scores them on its
#' eval file. A package is never changed afterwards unless rebuilt: a set is frozen.
#'
#' The train rows are cut by the set's `as_of`: `latency` (today's targets, the rows published
#' `latency_days` after their period ended), `snapshot` (the latest snapshot strictly before the
#' reference date; a reference date with none is an error) or `auto` (a snapshot where there is one,
#' else latency). The eval rows come from today's targets, or from the snapshot of `truth_as_of`
#' when the set gives an earlier date. The manifest records the method used for each reference date.
#'
#' @inheritParams config_get
#' @param id The set's id.
#' @param reference_dates Only these reference dates (dates); default all of the set's.
#' @param rebuild Build reference dates that are built already again.
#' @param now The time of the build (the default `truth_as_of`).
#' @param kinds Rewrite only these files of reference dates already built (`"weather_forecast"`,
#'   `"weather_history"`), leaving the train and eval files, the baselines and their scores as
#'   they are; see [refresh_reforecast_files()]. `NULL` builds whole packages.
#' @return A tibble with one row per reference date built: `reference_date`, `as_of_method`, the
#'   rows of each file.
#' @export
build_reforecast <- function(cfg, id, reference_dates = NULL, rebuild = FALSE, now = Sys.time(),
                             kinds = NULL) {
  if (!is.null(kinds)) {
    return(refresh_reforecast_files(cfg, id, kinds, reference_dates = reference_dates, now = now))
  }
  set <- reforecast_set(cfg, id)
  reference_dates <- if (is.null(reference_dates)) set$reference_dates else as.Date(reference_dates)
  unknown <- setdiff(format(reference_dates), format(set$reference_dates))
  if (length(unknown) > 0) cli::cli_abort("Not reference dates of {.val {id}}: {.val {unknown}}.")
  remote_connect(cfg, "main", anonymous = read_anonymously_without_key(cfg))

  if (!rebuild) {
    folder <- reforecast_url(cfg, id, "manifest", scheme = "remote")
    built <- list_store_files(cfg, folder)
    done <- built_reference_dates(built)
    reference_dates <- reference_dates[!format(reference_dates) %in% format(done)]
  }
  if (length(reference_dates) == 0) {
    log_step("Reforecast {id}: every reference date is built")
    return(invisible(tibble::tibble(reference_date = as.Date(character()))))
  }

  vars <- target_variables(cfg)
  vars <- vars[vars$group == set$group & vars$variable %in% set$variables, ]
  log_step("Reforecast {id}: reading the targets")
  today_rows <- reforecast_rows(read_targets_data(targets_files(cfg, vars$targets_file)), set)
  latency <- reforecast_latency_days(cfg, set)
  snapshots <- if (set$as_of %in% c("snapshot", "auto")) group_snapshots(cfg, set$group) else NULL
  truth <- today_rows
  truth_as_of <- as.Date(format(now, tz = "UTC"))
  if (!is.null(set$truth_as_of) && set$truth_as_of < truth_as_of) {
    pick <- snapshots %||% group_snapshots(cfg, set$group)
    pick <- pick[pick$pub_date <= set$truth_as_of, ]
    if (nrow(pick) == 0) {
      cli::cli_abort("{id}: no snapshot on or before truth_as_of {set$truth_as_of}.")
    }
    truth <- reforecast_rows(read_store_parquet(cfg, pick$url[nrow(pick)]), set)
    truth_as_of <- pick$pub_date[nrow(pick)]
  }

  rows <- purrr::map(as.list(reference_dates), function(reference_date) {
    reference_date <- as.Date(reference_date)
    log_step("Reforecast {id}: reference date {reference_date}")
    method <- "latency"
    snapshot_date <- NULL
    as_of <- today_rows
    lag <- latency
    if (!is.null(snapshots)) {
      before <- snapshots[snapshots$pub_date < reference_date, ]
      if (nrow(before) > 0) {
        method <- "snapshot"
        snapshot_date <- before$pub_date[nrow(before)]
        as_of <- reforecast_rows(read_store_parquet(cfg, before$url[nrow(before)]), set)
        lag <- 0
      } else if (set$as_of == "snapshot") {
        cli::cli_abort(paste("{id}: no snapshot before reference date {reference_date};",
                             "use `as_of: auto` or `latency`."))
      }
    }
    split <- reforecast_split(as_of, truth, reference_date, set$horizon, lag, set$train_from)
    weather <- reforecast_weather(cfg, set, reference_date)
    files <- list(train = split$train, eval = split$eval,
                  weather_forecast = weather$forecast, weather_history = weather$history)
    records <- purrr::imap(files, function(data, kind) {
      if (is.null(data)) return(file_record(NULL))
      remote <- reforecast_url(cfg, id, kind, reference_date, scheme = "remote")
      checksum <- write_store_parquet(data, remote)
      file_record(data, reforecast_url(cfg, id, kind, reference_date), checksum)
    })
    manifest <- list(
      schema = 1L, reforecast_id = id, reference_date = format(reference_date),
      built = format_utc(now),
      as_of_method = method, snapshot_pub_date = if (!is.null(snapshot_date)) format(snapshot_date),
      latency_days = if (method == "latency") as.list(latency), truth_as_of = format(truth_as_of),
      horizon = set$horizon, variables = as.list(set$variables), files = records
    )
    path <- tempfile(fileext = ".json")
    jsonlite::write_json(purrr::compact(manifest), path, auto_unbox = TRUE, null = "null",
                         digits = NA, pretty = TRUE)
    upload_file(path, reforecast_url(cfg, id, "manifest", reference_date, scheme = "remote"))
    unlink(path)
    if (is.null(weather$forecast)) {
      cli::cli_warn(paste("{id} {reference_date}: no GEFS forecast published for this date;",
                          "none in the package."))
    }
    run_reforecast_references(cfg, set, reference_date, split, now)
    tibble::tibble(reference_date = reference_date, as_of_method = method,
                   train = nrow(split$train),
                   eval = nrow(split$eval), weather_forecast = records$weather_forecast$rows,
                   weather_history = records$weather_history$rows)
  })
  invisible(purrr::list_rbind(rows))
}

#' Rewrite the weather files of a set's packages, or rerun its baselines, and nothing else
#'
#' For a change in how the weather is packaged (for example the whole analysis instead of a year
#' of it): the `weather_forecast` and/or `weather_history` files of every reference date already
#' built are written again and their entries in the manifest replaced. The train and eval files, the
#' reference baselines and every score stay as they are, so a published set is not unfrozen and
#' no submission's score changes. Run by the `reforecast` stage with `rebuild` and the kinds,
#' e.g. `reforecast build <id> rebuild weather_history`.
#'
#' With `"baselines"` in `kinds`, the set's `references` are run again on each reference date's
#' frozen train file and scored on its eval file (for example after adding a baseline to
#' `references`): a new submission of each reference, which the summary takes as its latest. The
#' packages are not rewritten.
#'
#' @inheritParams build_reforecast
#' @return A tibble with one row per reference date rewritten: `reference_date` and the rows of each
#'   file written.
#' @export
refresh_reforecast_files <- function(cfg, id, kinds = "weather_history", reference_dates = NULL,
                                     now = Sys.time()) {
  allowed <- c("weather_forecast", "weather_history", "baselines")
  bad <- setdiff(kinds, allowed)
  if (length(bad) > 0) {
    why <- "Only the weather files and the baselines can be redone on their own, not {.val {bad}}."
    frozen <- "Train and eval files are frozen; a change to them makes a new set."
    cli::cli_abort(c(why, "i" = frozen))
  }
  baselines <- "baselines" %in% kinds
  kinds <- setdiff(kinds, "baselines")
  set <- reforecast_set(cfg, id)
  remote_connect(cfg, "main", anonymous = read_anonymously_without_key(cfg))
  built <- list_store_files(cfg, reforecast_url(cfg, id, "manifest", scheme = "remote"))
  done <- built_reference_dates(built)
  reference_dates <- if (is.null(reference_dates)) {
    done
  } else {
    as.Date(reference_dates)[as.Date(reference_dates) %in% done]
  }
  rows <- purrr::map(as.list(sort(reference_dates)), function(reference_date) {
    reference_date <- as.Date(reference_date)
    manifest <- read_store_json(cfg, reforecast_url(cfg, id, "manifest", reference_date))
    if (is.null(manifest)) return(NULL)
    if (baselines) {
      # The references again, on the reference date's own frozen train file, scored on its eval
      # file: a new submission of each, which the summary uses (each model's latest per reference
      # date).
      split <- list(train = read_store_parquet(cfg,
                                               reforecast_url(cfg, id, "train", reference_date)),
                    eval = read_store_parquet(cfg, reforecast_url(cfg, id, "eval", reference_date)))
      if (!is.null(split$train) && !is.null(split$eval)) {
        run_reforecast_references(cfg, set, reference_date, split, now)
        log_step(paste("Reforecast {id}: reference date {reference_date}:",
                       "baselines {toString(set$references)} run"))
      }
      if (length(kinds) == 0) return(tibble::tibble(reference_date = reference_date))
    }
    weather <- reforecast_weather(cfg, set, reference_date)
    files <- list(weather_forecast = weather$forecast, weather_history = weather$history)[kinds]
    for (kind in kinds) {
      data <- files[[kind]]
      if (is.null(data)) {
        manifest$files[[kind]] <- file_record(NULL)
        next
      }
      checksum <- write_store_parquet(data, reforecast_url(cfg, id, kind, reference_date, "remote"))
      manifest$files[[kind]] <- file_record(data, reforecast_url(cfg, id, kind, reference_date),
                                            checksum)
    }
    refreshed <- list(at = format_utc(now), files = as.list(kinds))
    manifest$refreshed <- c(manifest$refreshed, list(refreshed))
    path <- tempfile(fileext = ".json")
    on.exit(unlink(path), add = TRUE)
    jsonlite::write_json(purrr::compact(manifest), path, auto_unbox = TRUE, null = "null",
                         digits = NA, pretty = TRUE)
    upload_file(path, reforecast_url(cfg, id, "manifest", reference_date, scheme = "remote"))
    log_step(paste("Reforecast {id}: reference date {reference_date}:",
                   "{paste(kinds, collapse = ', ')} rewritten"))
    tibble::as_tibble(c(list(reference_date = reference_date),
                        lapply(files, function(d) if (is.null(d)) 0L else nrow(d))))
  })
  invisible(purrr::list_rbind(purrr::compact(rows)))
}

# A JSON file of the main store by its https address (the dry-run copy first), or NULL.
read_store_json <- function(cfg, url) {
  remote <- https_to_remote(cfg, url)
  if (is_dry_run() && !is.null(remote)) {
    local <- file.path(dry_run_dir(), remote)
    if (file.exists(local)) return(jsonlite::read_json(local))
  }
  if (anonymous_reads(cfg) || is.null(remote)) {
    return(tryCatch(jsonlite::read_json(url), error = function(e) NULL))
  }
  local <- tempfile(fileext = ".json")
  on.exit(unlink(local))
  ok <- tryCatch({
    remote_download(remote, local)
    TRUE
  }, error = function(e) FALSE)
  if (ok) jsonlite::read_json(local) else NULL
}

# The set's reference baselines at one reference date: each runs on the reference date's train file
# (so it knows only what a forecaster knew), and its forecast is stored and scored like a team's.
run_reforecast_references <- function(cfg, set, reference_date, split, now = Sys.time()) {
  baselines <- Filter(function(b) b$model_id %in% set$references,
                      group_config(cfg, set$group)$baselines %||% list())
  vars <- target_variables(cfg)
  vars <- vars[vars$group == set$group & vars$variable %in% set$variables, ]
  for (baseline in baselines) {
    listed <- unlist(baseline$args$variables) %||% vars$variable
    mine <- vars[vars$variable %in% listed, ]
    for (duration in unique(mine$duration)) {
      b <- baseline
      b$args$variables <- mine$variable[mine$duration == duration]
      own_horizon <- b$args$horizon
      b$args$horizon <- if (is.null(own_horizon)) set$horizon else min(set$horizon, own_horizon)
      these <- mine[mine$duration == duration, ]
      failed <- function(e) {
        cli::cli_warn(paste("{set$id} {reference_date}: baseline {b$model_id} failed:",
                            "{conditionMessage(e)}"))
        NULL
      }
      forecast <- tryCatch(run_baseline(b, split$train, these, cfg,
                                        reference_date = reference_date),
                           error = failed)
      if (is.null(forecast) || nrow(forecast) == 0) next
      if (!is.null(set$sites)) forecast <- forecast[forecast$site_id %in% set$sites, ]
      store_reforecast(cfg, set, forecast, split$eval, pub_datetime = now)
    }
  }
  invisible(NULL)
}

# Forecasts and scores -----------------------------------------------------------------------------

# Read a reference date's eval file.
read_reforecast_eval <- function(cfg, id, reference_date) {
  read_store_parquet(cfg, reforecast_url(cfg, id, "eval", reference_date))
}

#' Store and score one reforecast submission
#'
#' Writes the forecast rows of each reference date to the forecasts tree, their summaries (mean,
#' median, sd and interval ends of every row, as real time's) to the summaries tree and their scores
#' on the reference date's eval file to the scores tree, one file per model, reference date and
#' publication time. Scoring uses [score_rows()], as real time does; only rows with an observation
#' are in the scores (the forecasts and summaries files have them all).
#'
#' @inheritParams config_get
#' @param set A set from [reforecast_sets()].
#' @param forecast Standardised forecast rows (one model) for reference dates of the set.
#' @param eval The eval rows, or `NULL` to read each reference date's eval file.
#' @param pub_datetime The publication time of this submission.
#' @return The number of rows scored, invisibly.
#' @export
store_reforecast <- function(cfg, set, forecast, eval = NULL, pub_datetime = Sys.time()) {
  forecast$pub_datetime <- lubridate::as_datetime(format(pub_datetime, "%Y-%m-%d %H:%M:%S",
                                                         tz = "UTC"))
  forecast$reference_datetime <- lubridate::as_datetime(forecast$reference_datetime)
  forecast$family <- dplyr::if_else(forecast$family == "ensemble", "sample", forecast$family)
  forecast$parameter <- as.character(forecast$parameter)
  if (!"project_id" %in% names(forecast)) forecast$project_id <- cfg$project_id
  model <- as.character(forecast$model_id[1])
  stamp <- format(pub_datetime, "%Y%m%dT%H%M%SZ", tz = "UTC")
  scored <- 0L
  for (o in unique(format(as.Date(forecast$reference_datetime)))) {
    rows <- forecast[format(as.Date(forecast$reference_datetime)) == o, ]
    observations <- eval %||% read_reforecast_eval(cfg, set$id, o)
    folder <- function(kind) reforecast_results_uri(cfg, set$id, kind, model, o)
    write_store_parquet(rows, paste0(folder("forecasts"), "/", stamp, ".parquet"))
    write_store_parquet(reforecast_summaries(rows),
                        paste0(folder("summaries"), "/", stamp, ".parquet"))
    if (is.null(observations) || nrow(observations) == 0) next
    observations <- with_position_columns(observations, cfg)
    observations$project_id <- cfg$project_id
    truth <- dplyr::distinct(observations[c(obs_keys(cfg), "observation")])
    joined <- dplyr::inner_join(with_position_columns(rows, cfg), truth, by = obs_keys(cfg),
                                na_matches = "na")
    if (nrow(joined) == 0) next
    scores <- score_rows(joined)
    scores$crps <- unname(scores$crps)
    scores$logs <- unname(scores$logs)
    write_store_parquet(scores, paste0(folder("scores"), "/", stamp, ".parquet"))
    scored <- scored + nrow(scores)
  }
  invisible(scored)
}

# The summaries of a reforecast's rows, as real time's (summarize_submission()); the reference date
# is the folder, so not a column.
reforecast_summaries <- function(rows) {
  out <- summarize_submission(rows)
  out[setdiff(names(out), "reference_date")]
}

#' The reforecast set a submissions-bucket key belongs to
#'
#' A file uploaded to the submissions bucket under `reforecasts/<id>/` (for example with
#' `challenge submit FILE --reforecast <id>`) is a reforecast of set `<id>`; any other key is a
#' real-time forecast.
#'
#' @param key Keys within the submissions bucket.
#' @return The set ids, `NA` for real-time keys.
#' @export
#' @examples
#' reforecast_key(c("reforecasts/lakes-v1/f.parquet", "aquatics-2024-01-01-m.csv"))
reforecast_key <- function(key) {
  found <- regmatches(key, regexec("^reforecasts/([^/]+)/.+", key))
  vapply(found, function(m) if (length(m) == 2) m[2] else NA_character_, character(1))
}

#' Check a submitted reforecast and keep the rows the set takes
#'
#' Used by the submissions stage for a file under a model's reforecast folder
#' (`reforecasts/<id>/`). The set must exist, and every row must name it in a `reforecast_id`
#' column (required, on both routes); rows are kept when their reference date is one of the
#' set's reference dates, their variable,
#' duration and site are the set's, and they are from the reference date to the set's horizon. The
#' rows are standardised as real-time forecasts are. Storing and scoring them is
#' [store_reforecast()]'s.
#'
#' @inheritParams config_get
#' @param fc The forecast, read and validated.
#' @param id The set's id (the folder name).
#' @param model_id The file's model.
#' @param warned Warnings so far.
#' @param pub_datetime The publication time.
#' @return An outcome list as [process_submission()] returns, with `reforecast = TRUE`, the `set`
#'   and the `forecast` rows when it is processed.
#' @export
process_reforecast_rows <- function(fc, cfg, id, model_id, warned = character(),
                                    pub_datetime = Sys.time()) {
  n_rows <- nrow(fc)
  invalid <- function(reason) {
    list(status = "invalid", reason = reason, warnings = paste(warned, collapse = "; "),
         model_id = model_id)
  }
  sets <- reforecast_sets(cfg)
  if (is.na(id) || !id %in% names(sets)) {
    return(invalid(paste0("no reforecast set `", id, "` in this challenge (its sets: ",
                          paste(names(sets), collapse = ", "), ")")))
  }
  set <- sets[[id]]
  # Every row names its set, so a reforecast cannot be mistaken for real time, or put in the
  # wrong set's folder, anywhere it goes.
  named <- if ("reforecast_id" %in% names(fc)) as.character(fc$reforecast_id) else NULL
  if (is.null(named) || anyNA(named) || any(!nzchar(named))) {
    return(invalid(paste0("a reforecast needs a reforecast_id column naming its set (", id,
                          ") in every row")))
  }
  if (!identical(unique(named), id)) {
    return(invalid(paste0("the reforecast_id in the file (", paste(unique(named), collapse = ", "),
                          ") is not the folder's (", id, ")")))
  }
  reference <- as.Date(lubridate::as_datetime(fc$reference_datetime))
  vars <- target_variables(cfg)
  vars <- vars[vars$group == set$group & vars$variable %in% set$variables, ]
  sites <- set$sites %||% as.character(read_sites(cfg, set$group)$site_id)
  reason <- dplyr::case_when(
    !format(reference) %in% format(set$reference_dates) ~ "reference date is not one of the set's",
    !paste(fc$variable, fc$duration) %in% paste(vars$variable, vars$duration) ~
      "variable and duration are not the set's",
    !as.character(fc$site_id) %in% sites ~ "site is not one of the set's",
    !reforecast_at_positions(fc, set) ~ "position (z, z_ref) is not one of the set's",
    .default = NA_character_
  )
  counts <- table(reason[!is.na(reason)])
  dropped <- tibble::tibble(reason = names(counts), n = as.integer(counts))
  kept <- fc[is.na(reason), ]
  notes <- c(warned, if (nrow(dropped) > 0) describe_dropped(dropped))
  if (nrow(kept) == 0) {
    return(list(status = "skipped", model_id = model_id, rows_kept = 0L, rows_dropped = n_rows,
                reason = paste0("no rows for reforecast set ", id, " (",
                                describe_dropped(dropped), ")")))
  }
  kept <- standardize_forecast(kept, cfg, pub_datetime = pub_datetime)
  days <- as.numeric(difftime(kept$datetime, kept$reference_datetime, units = "days"))
  kept <- kept[days <= set$horizon, ]
  if (nrow(kept) == 0) {
    return(list(status = "skipped", model_id = model_id, rows_kept = 0L, rows_dropped = n_rows,
                reason = "no rows left within the set's horizon"))
  }
  kept$reference_date <- NULL
  list(status = "processed", reforecast = TRUE, set = set, forecast = kept,
       reason = paste(nrow(kept), "rows for reforecast set", id),
       warnings = paste(notes, collapse = "; "), model_id = model_id,
       rows_kept = nrow(kept), rows_dropped = n_rows - nrow(kept),
       pub_datetime = pub_datetime)
}

# Summaries ----------------------------------------------------------------------------------------

#' Read the scores of a reforecast set
#'
#' @inheritParams config_get
#' @param id The set's id.
#' @return A tibble of every scored row of every model and submission (with `model_id`,
#'   `reference_date` and `pub_datetime`), or `NULL` when nothing is scored yet.
#' @export
read_reforecast_scores <- function(cfg, id) {
  read_reforecast_results(cfg, id, "scores")
}

#' Read the forecast summaries of a reforecast set
#'
#' @inheritParams read_reforecast_scores
#' @return A tibble of the summary of every forecast row (mean, median, sd and interval ends) of
#'   every model and submission, or `NULL` when nothing is submitted yet.
#' @export
read_reforecast_summaries <- function(cfg, id) {
  read_reforecast_results(cfg, id, "summaries")
}

# Every file of one kind of a set's results (`scores`, `summaries`), as one table.
read_reforecast_results <- function(cfg, id, kind) {
  remote <- reforecast_results_uri(cfg, id, kind, scheme = "remote")
  local <- if (is_dry_run()) file.path(dry_run_dir(), remote)
  conn <- local_duckdb()
  # A folder: duckdbfs reads every parquet file under it.
  if (!is.null(local) && dir.exists(local)) {
    uri <- local
  } else {
    duckdb_connect(cfg, "main", anonymous = anonymous_reads(cfg), conn = conn)
    uri <- reforecast_results_uri(cfg, id, kind, scheme = "s3")
  }
  data <- open_dataset_if_any(uri, conn = conn, unify_schemas = TRUE)
  if (is.null(data)) return(NULL)
  dplyr::collect(data)
}

# Two sets of score rows as one.
rbind_scores <- function(a, b) dplyr::bind_rows(a, b)

# Each model's latest forecast of each cell (reference date, site, variable, position and time),
# among those published before `before` when given. Per cell, not per file: a model submitted in
# several files (shards) keeps them all, and a later submission replaces only the cells it has.
latest_reforecast <- function(scores, before = NULL) {
  scores$pub_datetime <- lubridate::as_datetime(scores$pub_datetime)
  if (!is.null(before)) scores <- scores[scores$pub_datetime < before, ]
  scores$reference_date <- format(as.Date(lubridate::as_datetime(scores$reference_datetime)))
  cell <- c("model_id", "reference_date", "site_id", "variable", present_positions(scores),
            "datetime", intersect("duration", names(scores)))
  scores |>
    dplyr::filter(.data$pub_datetime == max(.data$pub_datetime), .by = dplyr::all_of(cell))
}

# The cells (reference date, site, position, variable, datetime) a row stands for.
reforecast_cell <- function(rows) {
  positions <- present_positions(rows)
  parts <- c(list(rows$reference_date, rows$site_id, rows$variable,
                  format(lubridate::as_datetime(rows$datetime))),
             lapply(positions, function(p) rows[[p]]))
  do.call(paste, c(parts, sep = "\r"))
}

#' Summarise a reforecast set
#'
#' From each model's latest forecast of each cell (a model submitted in several files keeps them
#' all): coverage (the share of the cells the reference baselines scored that the model scored too),
#' the mean CRPS and log score (within each reference date first, then across reference dates, so
#' a reference date with more rows does not weigh more), skill against the reference model on the
#' cells both scored, bootstrap intervals over reference dates, and the same by horizon and by named
#' event.
#'
#' @param scores Rows from [read_reforecast_scores()].
#' @param set A set from [reforecast_sets()].
#' @param reference The reference model skill is measured against (default the set's first).
#' @param before Use only submissions published before this time (see [reforecast_flags()]).
#' @param n_boot Bootstrap resamples of the reference dates.
#' @param seed Random seed of the bootstrap.
#' @return A list with `models` (one row per model), `horizon` and `events`.
#' @export
summarize_reforecast <- function(scores, set, reference = set$references[1], before = NULL,
                                 n_boot = 500, seed = 1) {
  rows <- latest_reforecast(scores[!is.na(scores$crps), ], before)
  rows$cell <- reforecast_cell(rows)
  rows$horizon <- round(as.numeric(difftime(lubridate::as_datetime(rows$datetime),
                                            lubridate::as_datetime(rows$reference_datetime),
                                            units = "days")))
  expected <- unique(rows$cell[rows$model_id %in% set$references])
  base <- rows[rows$model_id %in% reference, c("cell", "crps")]
  names(base)[2] <- "crps_base"
  rows <- dplyr::left_join(rows, base[!duplicated(base$cell), ], by = "cell")

  # Per reference date, then across reference dates; skill from the per-reference-date means of the
  # matched cells.
  per_reference_date <- function(r) {
    # The matched means first: once `crps` is summarised it hides the column.
    dplyr::summarise(r,
                     crps_matched = mean(.data$crps[!is.na(.data$crps_base)]),
                     base_matched = mean(.data$crps_base[!is.na(.data$crps_base)]),
                     logs = mean(.data$logs[is.finite(.data$logs)]), crps = mean(.data$crps),
                     .by = c("model_id", "reference_date"))
  }
  across <- function(o) {
    skill <- if (all(is.na(o$base_matched))) NA_real_ else
      1 - mean(o$crps_matched, na.rm = TRUE) / mean(o$base_matched, na.rm = TRUE)
    c(crps = mean(o$crps), logs = mean(o$logs, na.rm = TRUE), skill = skill)
  }
  set.seed(seed)
  models <- purrr::map(split(rows, rows$model_id), function(r) {
    o <- per_reference_date(r)
    point <- across(o)
    boot <- vapply(seq_len(n_boot), function(i) {
      across(o[sample(nrow(o), replace = TRUE), ])
    }, numeric(3))
    interval <- function(k) unname(stats::quantile(boot[k, ], c(0.025, 0.975), na.rm = TRUE))
    tibble::tibble(
      model_id = r$model_id[1], reference = r$model_id[1] %in% set$references,
      n_reference_dates = nrow(o), coverage = if (length(expected) == 0) NA_real_ else
        mean(expected %in% r$cell),
      crps = point[["crps"]], crps_low = interval("crps")[1], crps_high = interval("crps")[2],
      logs = point[["logs"]], skill = point[["skill"]],
      skill_low = interval("skill")[1], skill_high = interval("skill")[2],
      last_submitted = format_utc(max(r$pub_datetime))
    )
  }) |>
    purrr::list_rbind()
  horizon <- rows |>
    dplyr::summarise(skill = 1 - mean(.data$crps[!is.na(.data$crps_base)]) /
                       mean(.data$crps_base[!is.na(.data$crps_base)]),
                     crps = mean(.data$crps),
                     .by = c("model_id", "horizon")) |>
    dplyr::arrange(.data$model_id, .data$horizon)
  events <- purrr::map(set$events, function(ev) {
    r <- rows[rows$reference_date %in% format(ev$dates), ]
    if (nrow(r) == 0) return(NULL)
    o <- per_reference_date(r)
    purrr::map(split(o, o$model_id), function(m) {
      a <- across(m)
      tibble::tibble(event = ev$name, model_id = m$model_id[1], crps = a[["crps"]],
                     skill = a[["skill"]])
    }) |>
      purrr::list_rbind()
  }) |>
    purrr::compact() |>
    purrr::list_rbind()
  list(models = dplyr::arrange(models, dplyr::desc(.data$coverage == 1), .data$crps),
       horizon = horizon, events = events, reference = reference)
}

#' Compare each model's reforecast skill with its real-time skill
#'
#' The leakage check. For a model with reforecast scores and real-time scores, the reforecast
#' that counts is the latest forecast of each cell made **before the model's first real-time
#' forecast** (later ones could be tuned to what it saw in real time). A model that was already
#' forecasting in real time when the set was published (its reference baselines first scored) could
#' not have done that, so for it the **first** forecast of each cell counts instead (later
#' ones could be tuned to the reforecast and real-time scores it had seen). Its skill against the
#' reference, with the bootstrap interval over reference dates, is compared with the model's
#' real-time skill against the same model, on the set's variables and sites, at matched horizons,
#' and only in the months of the year the set's reference dates are in (skill varies with season). A
#' model is flagged when its real-time skill is below the interval, once it has `min_dates`
#' real-time reference dates.
#'
#' @param scores Rows from [read_reforecast_scores()].
#' @param realtime Real-time scores (`model_id`, `variable`, `site_id`, `reference_datetime`,
#'   `datetime`, `crps`, `pub_datetime`) of the set's variables and sites, any position columns.
#' @inheritParams summarize_reforecast
#' @param min_dates Real-time reference dates needed before a model is compared.
#' @return A tibble with one row per model that has both: `model_id`, `reforecast_skill`, its
#'   interval, `realtime_skill`, `realtime_dates`, `flag` (`TRUE`, `FALSE` or `NA` when there is no
#'   verdict), `status`: `compared`, `few_dates` (fewer than `min_dates` real-time reference
#'   dates) or `reforecast_after_live` (every reforecast of the model was made after its first
#'   real-time forecast, so none is compared; its real-time skill is still given), and `basis`:
#'   `before_live` or `first_submission` (the model was live before the set was published), `NA`
#'   with `reforecast_after_live`.
#' @export
reforecast_flags <- function(scores, realtime, set, reference = set$references[1],
                             min_dates = 30, n_boot = 500) {
  empty <- tibble::tibble(model_id = character(), reforecast_skill = numeric(),
                          reforecast_low = numeric(), reforecast_high = numeric(),
                          realtime_skill = numeric(), realtime_dates = integer(),
                          flag = logical(), status = character(), basis = character())
  if (is.null(realtime) || nrow(realtime) == 0 || is.null(scores)) return(empty)
  realtime$pub_datetime <- lubridate::as_datetime(realtime$pub_datetime)
  realtime$reference_datetime <- lubridate::as_datetime(realtime$reference_datetime)
  realtime <- realtime[realtime$variable %in% set$variables & !is.na(realtime$crps), ]
  if (!is.null(set$sites)) realtime <- realtime[realtime$site_id %in% set$sites, ]
  months <- unique(format(set$reference_dates, "%m"))
  realtime <- realtime[format(realtime$reference_datetime, "%m") %in% months, ]
  realtime$horizon <- round(as.numeric(difftime(lubridate::as_datetime(realtime$datetime),
                                                realtime$reference_datetime, units = "days")))
  realtime <- realtime[realtime$horizon >= 0 & realtime$horizon <= set$horizon, ]
  keys <- c("variable", "site_id", present_positions(realtime), "reference_datetime", "datetime")
  base <- realtime[realtime$model_id == reference, c(keys, "crps")]
  names(base)[names(base) == "crps"] <- "crps_base"
  models <- intersect(unique(scores$model_id), unique(realtime$model_id))
  models <- setdiff(models, set$references)
  # When the set was published: its reference baselines are scored as it is built.
  refs <- scores[scores$model_id %in% set$references, ]
  published <- if (nrow(refs) > 0) min(lubridate::as_datetime(refs$pub_datetime)) else NA
  rows <- purrr::map(models, function(m) {
    mine <- realtime[realtime$model_id == m, ]
    first <- min(mine$pub_datetime)
    theirs <- scores[scores$model_id == m, ]
    theirs$pub_datetime <- lubridate::as_datetime(theirs$pub_datetime)
    # Live before the set existed: each cell's first forecast (a model submitted in shards keeps
    # every shard). Otherwise the ones from before it went live. The references' count whatever
    # their date.
    first_submission <- !is.na(published) && first < published
    own <- if (first_submission) {
      cell <- c("reference_datetime", "site_id", "variable", present_positions(theirs), "datetime")
      dplyr::filter(theirs, .data$pub_datetime == min(.data$pub_datetime),
                    .by = dplyr::all_of(cell))
    } else {
      theirs[theirs$pub_datetime < first, ]
    }
    basis <- if (first_submission) "first_submission" else "before_live"
    matched <- dplyr::inner_join(mine[c(keys, "crps")], base, by = keys, na_matches = "na")
    dates <- length(unique(matched$reference_datetime))
    skill <- if (nrow(matched) == 0) NA_real_ else 1 - mean(matched$crps) / mean(matched$crps_base)
    # Its real-time record is reported even when no reforecast of it counts.
    after_live <- tibble::tibble(model_id = m, reforecast_skill = NA_real_,
                                 reforecast_low = NA_real_, reforecast_high = NA_real_,
                                 realtime_skill = skill, realtime_dates = dates, flag = NA,
                                 status = "reforecast_after_live", basis = NA_character_)
    if (nrow(own) == 0) return(after_live)
    both <- rbind_scores(own, scores[scores$model_id %in% set$references, ])
    summary <- tryCatch(summarize_reforecast(both, set, reference, n_boot = n_boot)$models,
                        error = function(e) NULL)
    if (is.null(summary) || !m %in% summary$model_id) return(after_live)
    r <- summary[summary$model_id == m, ]
    compared <- !(dates < min_dates || is.na(skill) || is.na(r$skill_low))
    tibble::tibble(model_id = m, reforecast_skill = r$skill, reforecast_low = r$skill_low,
                   reforecast_high = r$skill_high, realtime_skill = skill,
                   realtime_dates = dates, flag = if (compared) skill < r$skill_low else NA,
                   status = if (compared) "compared" else "few_dates", basis = basis)
  })
  out <- purrr::list_rbind(purrr::compact(rows))
  if (nrow(out) == 0) empty else out
}

# The dashboard ------------------------------------------------------------------------------------

# What the dashboard needs of each set, read from the stores: its scores, and the real-time scores
# of its variables and sites (from the lazy `scores` tables of `inputs`, by duration).
stage_reforecasts <- function(cfg, inputs) {
  sets <- reforecast_sets(cfg)
  if (length(sets) == 0) return(NULL)
  lapply(sets, function(set) {
    scores <- tryCatch(read_reforecast_scores(cfg, set$id), error = function(e) {
      cli::cli_warn("Reforecast {set$id}: could not read the scores: {conditionMessage(e)}")
      NULL
    })
    summaries <- tryCatch(read_reforecast_summaries(cfg, set$id), error = function(e) {
      cli::cli_warn("Reforecast {set$id}: could not read the summaries: {conditionMessage(e)}")
      NULL
    })
    realtime <- NULL
    if (!is.null(scores) && nrow(scores) > 0) {
      models <- unique(c(scores$model_id, set$references))
      vars <- set$variables
      realtime <- purrr::map(inputs, function(input) {
        if (is.null(input$scores)) return(NULL)
        rows <- input$scores |>
          dplyr::filter(.data$variable %in% !!vars, .data$model_id %in% !!models)
        if (!is.null(set$sites)) rows <- dplyr::filter(rows, .data$site_id %in% !!set$sites)
        dplyr::collect(rows)
      }) |>
        purrr::compact() |>
        purrr::list_rbind()
    }
    list(set = set, scores = scores, summaries = summaries, realtime = realtime)
  })
}

# data/reforecasts.json: the sets, their reference dates and where their files are.
reforecast_index_json <- function(cfg, staged, now) {
  sets <- lapply(staged, function(s) {
    set <- s$set
    events <- lapply(set$events, function(e) list(name = e$name, dates = as.list(format(e$dates))))
    files <- lapply(rlang::set_names(c(reforecast_kinds, "manifest")), function(k) {
      paste0(reforecast_url(cfg, set$id, k), "/")
    })
    # The submitted forecasts, their summaries and scores: partitioned by model_id, then
    # reference_date, one file per submission.
    results <- lapply(rlang::set_names(c("forecasts", "summaries", "scores")), function(k) {
      paste0(reforecast_results_uri(cfg, set$id, k, scheme = "https"), "/")
    })
    purrr::compact(list(
      id = set$id, title = set$title, group = set$group, variables = as.list(set$variables),
      sites = if (!is.null(set$sites)) as.list(set$sites), horizon = set$horizon,
      as_of = set$as_of, reference_dates = as.list(format(set$reference_dates)),
      references = as.list(set$references), events = events, files = files, results = results,
      positions = if (!is.null(set$positions)) lapply(set$positions, purrr::compact),
      n_models = if (!is.null(s$scores)) length(unique(s$scores$model_id)) else 0L
    ))
  })
  list(schema = dashboard_data_schema, updated = format_utc(now), sets = unname(sets))
}

# One leaderboard (models and events) from a set of scores: all of a set's variables, or one.
reforecast_board <- function(scores, realtime, set) {
  if (is.null(scores) || nrow(scores) == 0) return(list(models = list()))
  summary <- summarize_reforecast(scores, set)
  flags <- reforecast_flags(scores, realtime, set)
  models <- purrr::map(seq_len(nrow(summary$models)), function(i) {
    m <- summary$models[i, ]
    f <- flags[flags$model_id == m$model_id, ]
    h <- summary$horizon[summary$horizon$model_id == m$model_id, ]
    realtime_cell <- if (nrow(f) > 0) {
      purrr::compact(list(
        skill = jnum(f$realtime_skill), dates = f$realtime_dates,
        reforecast_skill = jnum(f$reforecast_skill),
        reforecast_interval = jarr(c(f$reforecast_low, f$reforecast_high), 4),
        flag = if (is.na(f$flag)) NULL else f$flag, status = f$status,
        basis = if (is.na(f$basis)) NULL else f$basis
      ))
    }
    purrr::compact(list(
      model_id = m$model_id, reference = m$reference, n_reference_dates = m$n_reference_dates,
      coverage = jnum(m$coverage), crps = jnum(m$crps),
      crps_interval = jarr(c(m$crps_low, m$crps_high), 4),
      logs = jnum(m$logs), skill = jnum(m$skill),
      skill_interval = jarr(c(m$skill_low, m$skill_high), 4),
      last_submitted = m$last_submitted,
      h = list(h = jarr(h$horizon), crps = jarr(h$crps, 4), skill = jarr(h$skill, 4)),
      realtime = realtime_cell
    ))
  })
  events <- if (nrow(summary$events) > 0) {
    purrr::map(seq_len(nrow(summary$events)), function(i) {
      e <- summary$events[i, ]
      list(event = e$event, model_id = e$model_id, crps = jnum(e$crps), skill = jnum(e$skill))
    })
  }
  purrr::compact(list(models = models, events = events))
}

# Three-month blocks of the year, named by their months so they read the same in either hemisphere.
reforecast_season_blocks <- list(c(12L, 1L, 2L), 3:5, 6:8, 9:11)

# The leaderboard of each block of the year the set's reference dates fall in (`periods`), when they
# fall in more than one: the same summary on that block's reference dates only. The real-time
# comparison is not repeated (it is over the whole set).
reforecast_periods <- function(scores, set) {
  months <- as.integer(format(set$reference_dates, "%m"))
  blocks <- Filter(function(b) any(months %in% b), reforecast_season_blocks)
  if (length(blocks) < 2) return(NULL)
  scored_month <- as.integer(format(lubridate::as_datetime(scores$reference_datetime), "%m"))
  periods <- purrr::map(blocks, function(b) {
    part <- scores[scored_month %in% b, ]
    if (nrow(part) == 0) return(NULL)
    label <- paste0(month.abb[b[1]], "\u2013", month.abb[b[length(b)]])
    list(period = label, months = as.list(b), models = reforecast_board(part, NULL, set)$models)
  })
  purrr::compact(periods)
}

# The leaderboard of each position (depth, grid cell) of one variable's scores, when they have
# more than one: the same summary on that position's rows only (completeness against
# the reference models' cells there), each with the data contract's `key`, `label` (with the sites
# the position is at) and `position`, and its `periods`.
reforecast_position_boards <- function(scores, realtime, set) {
  columns <- present_positions(scores)
  if (length(columns) == 0) return(NULL)
  found <- position_rows(list(scores), columns)
  if (length(found) < 2) return(NULL)
  purrr::map(found, function(pos) {
    at <- rows_at(scores, pos)
    rt <- if (!is.null(realtime) && nrow(realtime) > 0) rows_at(realtime, pos)
    entry <- position_entry(pos)
    sites <- sort(unique(at$site_id))
    entry$label <- paste0(entry$label, " (", paste(sites, collapse = ", "), ")")
    entry$sites <- as.list(sites)
    c(entry, reforecast_board(at, rt, set),
      purrr::compact(list(periods = reforecast_periods(at, set))))
  })
}

# data/reforecast/<id>.json: the leaderboard of each variable (coverage, scores and the real-time
# comparison of a variable measured against that variable's cells only, so a model of one variable
# ranks fully on it; and of each of its positions, see reforecast_position_boards()), and of all
# the set's variables together.
reforecast_set_json <- function(cfg, staged, now) {
  set <- staged$set
  scores <- staged$scores
  base <- list(schema = dashboard_data_schema, id = set$id, title = set$title,
               updated = format_utc(now), reference = set$references[1])
  if (is.null(scores) || nrow(scores) == 0) {
    return(c(base, list(models = list(), variables = list())))
  }
  realtime <- staged$realtime
  scored <- intersect(set$variables, unique(scores$variable))
  by_variable <- purrr::map(scored, function(v) {
    rt <- if (!is.null(realtime) && nrow(realtime) > 0) realtime[realtime$variable == v, ]
    mine <- scores[scores$variable == v, ]
    c(list(variable = v), reforecast_board(mine, rt, set),
      purrr::compact(list(periods = reforecast_periods(mine, set),
                          positions = reforecast_position_boards(mine, rt, set))))
  })
  c(base, reforecast_board(scores, realtime, set),
    purrr::compact(list(periods = reforecast_periods(scores, set))), list(variables = by_variable))
}

# The reforecast explorer --------------------------------------------------------------------------

# Its files: one per variable, site and reference date,
# data/reforecast/<id>/<variable>__<site>__<date>.json, so a page loads only the date it shows.
reforecast_explorer_path <- function(id, variable, site_id, reference_date) {
  name <- paste(dashboard_slug(variable), dashboard_slug(site_id), format(as.Date(reference_date)),
                sep = "__")
  file.path(dashboard_slug(id), paste0(name, ".json"))
}

# The observations of a set, from its scores (every scored row has the observation it was scored
# on): one row per variable, site, position and time.
reforecast_observations <- function(scores) {
  if (is.null(scores) || nrow(scores) == 0) return(NULL)
  keys <- c("variable", "site_id", present_positions(scores), "datetime")
  scores[!is.na(scores$observation), c(keys, "observation")] |>
    dplyr::distinct(dplyr::across(dplyr::all_of(keys)), .keep_all = TRUE) |>
    dplyr::arrange(.data$datetime)
}

# One reference date's forecasts at one variable and site (and position) in the explorer's shape:
# per model, the median and the 95% interval at each day, as offsets from the reference date (days),
# and the observations from 30 days before the reference date to the end of the forecasts.
reforecast_explorer_payload <- function(rows, obs, reference) {
  rows <- dplyr::arrange(rows, .data$model_id, .data$datetime)
  days <- function(t) as.numeric(difftime(lubridate::as_datetime(t), reference, units = "days"))
  models <- purrr::map(split(rows, rows$model_id), function(m) {
    m <- m[thin_index(nrow(m)), ]
    list(d = jarr(days(m$datetime), 5), m = jarr(m$median, 4), l = jarr(m$`quantile02.5`, 4),
         u = jarr(m$`quantile97.5`, 4))
  })
  last <- max(lubridate::as_datetime(rows$datetime))
  t <- character()
  v <- numeric()
  if (!is.null(obs)) {
    when <- lubridate::as_datetime(obs$datetime)
    obs <- obs[when >= reference - 30 * 86400 & when <= last, ]
    t <- format_utc(obs$datetime)
    v <- obs$observation
  }
  list(obs = list(t = jarr(t), v = jarr(v, 5)), models = models)
}

# The explorer file of one variable, site and reference date; with positions (depths, grid cells),
# one entry per position, the top-level forecasts and observations being the first's (as the
# forecast explorer's files).
reforecast_explorer_json <- function(set, variable, site_id, reference_date, rows, obs, now) {
  reference <- lubridate::as_datetime(as.character(reference_date))
  head <- list(schema = dashboard_data_schema, id = set$id, variable = variable, site_id = site_id,
               reference_date = format(as.Date(reference_date)))
  columns <- present_positions(rows)
  found <- if (length(columns) > 0) position_rows(list(rows), columns) else list()
  if (length(found) == 0) {
    payload <- reforecast_explorer_payload(rows, obs, reference)
    return(c(head, payload, list(updated = format_utc(now))))
  }
  entries <- purrr::map(found, function(pos) {
    here <- if (!is.null(obs)) rows_at(obs, pos)
    c(position_entry(pos), reforecast_explorer_payload(rows_at(rows, pos), here, reference))
  })
  c(head, entries[[1]][c("obs", "models")], list(positions = entries, updated = format_utc(now)))
}

# Write the explorer files of a set (each model's latest forecast of each cell), and
# return what the page may ask for: per variable, its sites and their reference dates.
write_reforecast_explorer <- function(staged, out_dir, now) {
  set <- staged$set
  summaries <- staged$summaries
  if (is.null(summaries) || nrow(summaries) == 0) return(NULL)
  rows <- latest_reforecast(summaries)
  rows <- rows[rows$variable %in% set$variables & !is.na(rows$median), ]
  observations <- reforecast_observations(staged$scores)
  index <- list()
  for (v in intersect(set$variables, unique(rows$variable))) {
    sites <- list()
    for (site in sort(unique(rows$site_id[rows$variable == v]))) {
      here <- rows[rows$variable == v & rows$site_id == site, ]
      obs <- if (!is.null(observations)) {
        observations[observations$variable == v & observations$site_id == site, ]
      }
      dates <- sort(unique(here$reference_date))
      for (d in dates) {
        file <- file.path(out_dir, "reforecast", reforecast_explorer_path(set$id, v, site, d))
        at <- here[here$reference_date == d, ]
        json <- reforecast_explorer_json(set, v, site, d, at, obs, now)
        write_dashboard_json(json, file)
      }
      sites[[site]] <- as.list(dates)
    }
    index[[length(index) + 1]] <- list(variable = v, sites = sites)
  }
  index
}

# Write the reforecast files of the dashboard's data folder.
write_reforecast_data <- function(cfg, out_dir, staged, now) {
  if (is.null(staged)) return(invisible(NULL))
  write_dashboard_json(reforecast_index_json(cfg, staged, now),
                       file.path(out_dir, "reforecasts.json"))
  for (s in staged) {
    file <- paste0(dashboard_slug(s$set$id), ".json")
    board <- reforecast_set_json(cfg, s, now)
    explorer <- tryCatch(write_reforecast_explorer(s, out_dir, now), error = function(e) {
      cli::cli_warn("Reforecast {s$set$id}: could not write the explorer: {conditionMessage(e)}")
      NULL
    })
    if (length(explorer) > 0) board$explorer <- explorer
    write_dashboard_json(board, file.path(out_dir, "reforecast", file))
  }
  invisible(out_dir)
}

#' Run the `reforecast` stage
#'
#' Builds the packages of the challenge's reforecast sets (all, or those named), each reference date
#' once, with the reference baselines; see [build_reforecast()]. Submissions are scored by the
#' submissions stage as they arrive, so this stage is run only when a set is added or rebuilt.
#'
#' @inheritParams config_get
#' @param ids Set ids; default every set.
#' @param rebuild Build reference dates that are built already again.
#' @param kinds With `rebuild`, redo only these for the reference dates built (`weather_forecast`,
#'   `weather_history`, `baselines`); see [refresh_reforecast_files()].
#' @return The reference dates built, by set, invisibly.
#' @export
run_reforecast <- function(cfg, ids = NULL, rebuild = FALSE, kinds = NULL) {
  sets <- reforecast_sets(cfg)
  if (length(sets) == 0) cli::cli_abort("The config has no {.field reforecasts}.")
  ids <- ids %||% names(sets)
  built <- list()
  run_each(ids, function(id) {
    built[[id]] <<- build_reforecast(cfg, id, rebuild = rebuild, kinds = kinds)
  }, "Reforecast")
  invisible(built)
}
