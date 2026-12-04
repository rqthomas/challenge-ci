# Reforecasts: forecasts made now for past dates, using only the data and weather forecasts that
# existed on each date. A test bed for a model before it forecasts in real time; a model whose
# real-time skill falls clearly below its reforecast skill is flagged (see reforecast_summary()).
#
# A challenge lists reforecast sets in its config's `reforecasts` block. For each set and each
# origin (a past reference datetime) the `reforecast` stage publishes a frozen package, in trees of
# their own beside the real-time ones (never mixed with them):
#
#   <targets_bucket>-reforecast/project_id=<p>/reforecast_id=<id>/
#     train/origin=<date>/part-0.parquet             targets known at the origin
#     eval/origin=<date>/part-0.parquet              the observations the forecasts are scored on
#     weather_forecast/origin=<date>/part-0.parquet  the GEFS run initialised at the origin
#     weather_history/origin=<date>/part-0.parquet   the GEFS analysis before the origin
#     manifest/origin=<date>.json                    how each file was cut, rows, checksums
#
# Forecasts (the reference baselines' and the teams') and their scores go to
#
#   <forecasts_bucket>-reforecast/project_id=<p>/reforecast_id=<id>/model_id=<m>/origin=<d>/
#     <t>.parquet
#   <scores_bucket>-reforecast/   (the same layout)
#
# one file per submission of one origin, <t> its publication time. Nothing is replaced: the
# summary takes each model's latest file for each origin.

# Settings ---------------------------------------------------------------------------------------

reforecast_kinds <- c("train", "eval", "weather_forecast", "weather_history")
reforecast_as_of <- c("latency", "snapshot", "auto")

# The days between two origins, from an ISO 8601 duration of whole days or weeks.
reforecast_step_days <- function(every) {
  seconds <- duration_seconds(every)
  if (seconds %% 86400 != 0) {
    cli::cli_abort("`every` must be whole days or weeks, not {.val {every}}.")
  }
  seconds / 86400
}

# The origins of a set: a list of dates, or `from`, `to` and `every`.
reforecast_origins <- function(dates) {
  if (is.list(dates) && !is.null(dates$from)) {
    step <- reforecast_step_days(dates$every %||% "P7D")
    origins <- seq(as.Date(dates$from), as.Date(dates$to), by = step)
  } else {
    origins <- as.Date(as.character(unlist(dates)))
  }
  sort(unique(origins))
}

#' The reforecast sets of a challenge
#'
#' Reads the config's `reforecasts` list and fills in the defaults: `sites` (the group's sites),
#' `variables` (the group's), `horizon` (the smallest `max_horizon` of the variables), `as_of`
#' (`latency`), `train_from` (none), `weather_history_days` (365), `references` (the group's
#' baselines) and `events` (none). `reference_dates` (a list of dates, or `from`, `to` and
#' `every`) become the `origins`.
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
      origins = reforecast_origins(e$reference_dates),
      horizon = e$horizon %||%
        suppressWarnings(min(vars$max_horizon[vars$variable %in% variables])),
      as_of = e$as_of %||% "latency",
      train_from = if (is.null(e$train_from)) NULL else as.Date(e$train_from),
      truth_as_of = if (is.null(e$truth_as_of)) NULL else as.Date(e$truth_as_of),
      weather_history_days = e$weather_history_days %||% 365,
      references = references,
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
    origins <- tryCatch(reforecast_origins(e$reference_dates), error = function(err) NULL)
    if (is.null(e$reference_dates) || length(origins) == 0 || anyNA(origins)) {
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
  cfg$reforecast_scores_bucket <- tree("scores_bucket")
  cfg
}

#' Where a reforecast file is
#'
#' @inheritParams config_get
#' @param id The set's id.
#' @param kind `"train"`, `"eval"`, `"weather_forecast"`, `"weather_history"` or `"manifest"`.
#' @param origin The origin (a date); `NULL` for the kind's folder.
#' @param scheme As in [bucket_uri()].
#' @return A string.
#' @export
reforecast_url <- function(cfg, id, kind, origin = NULL, scheme = "https") {
  cfg <- reforecast_buckets(cfg)
  base <- c(paste0("project_id=", cfg$project_id), paste0("reforecast_id=", id))
  if (kind == "manifest") {
    parts <- c(base, "manifest", if (!is.null(origin)) paste0("origin=", format(origin), ".json"))
  } else {
    file <- if (!is.null(origin)) c(paste0("origin=", format(origin)), "part-0.parquet")
    parts <- c(base, kind, file)
  }
  bucket_uri(cfg, "reforecast_targets_bucket", parts, scheme = scheme)
}

# The folder of one model's forecasts or scores for an origin (kind "forecasts" or "scores").
reforecast_results_uri <- function(cfg, id, kind, model_id = NULL, origin = NULL,
                                   scheme = "remote") {
  cfg <- reforecast_buckets(cfg)
  key <- paste0("reforecast_", kind, "_bucket")
  parts <- c(paste0("project_id=", cfg$project_id), paste0("reforecast_id=", id),
             if (!is.null(model_id)) paste0("model_id=", model_id),
             if (!is.null(origin)) paste0("origin=", format(origin)))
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

#' Split targets into what is known at an origin and what a forecast from it is scored on
#'
#' The rule of a reforecast package. A row observed over `[datetime, datetime + duration)` is
#'
#' * **train** when its period has ended and been published by the origin:
#'   `datetime + duration <= origin - latency_days` (and `datetime >= train_from`);
#' * **eval** when `origin <= datetime <= origin + horizon` (days), as real-time scoring counts it;
#' * in neither when its period straddles the origin, or ended before it but was not published yet.
#'
#' The end of the period decides: a weekly observation dated three days before the origin covers
#' four days after it, so it is in neither. The train rows come from `as_of_rows` (the targets as
#' they were known at the origin: a snapshot, or today's targets in latency mode); the eval rows
#' from `truth_rows` (the targets frozen at the set's `truth_as_of`).
#'
#' @param as_of_rows,truth_rows Targets (`datetime`, `duration`, `variable`, `observation`, ...).
#' @param origin The origin, a date or date-time (UTC).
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
reforecast_split <- function(as_of_rows, truth_rows, origin, horizon, latency_days = 0,
                             train_from = NULL) {
  origin <- lubridate::as_datetime(format(as.Date(origin)), tz = "UTC")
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
  published_by <- origin - lag_of(as_of_rows$variable) * 86400
  keep <- !is.na(as_of_rows$observation) & period_end(as_of_rows) <= published_by
  if (!is.null(train_from)) {
    keep <- keep & as_of_rows$datetime >= lubridate::as_datetime(format(as.Date(train_from)))
  }
  in_eval <- !is.na(truth_rows$observation) & truth_rows$datetime >= origin &
    truth_rows$datetime <= origin + horizon * 86400
  list(train = as_of_rows[keep, , drop = FALSE], eval = truth_rows[in_eval, , drop = FALSE])
}

# The targets of a set's variables and sites.
reforecast_rows <- function(rows, set) {
  rows <- rows[rows$variable %in% set$variables, , drop = FALSE]
  if (!is.null(set$sites)) rows <- rows[rows$site_id %in% set$sites, , drop = FALSE]
  rows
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

# The weather of an origin from the challenge's own `weather` datasets: the run initialised at
# the origin, and the analysis in the `weather_history_days` before it. NULL each when the
# challenge has no `weather` block or the data are not published.
reforecast_weather <- function(cfg, set, origin) {
  if (is.null(cfg$weather)) return(list(forecast = NULL, history = NULL))
  s <- weather_settings(cfg)
  sites <- set$sites
  run_url <- supporting_data_url(cfg, s$forecast_name, "PT1H", "parquet",
                                 partition = "reference_date", value = format(origin))
  forecast <- read_store_parquet(cfg, run_url)
  start <- origin - set$weather_history_days
  years <- seq(as.integer(format(start, "%Y")), as.integer(format(origin, "%Y")))
  history <- purrr::map(years, function(y) {
    read_store_parquet(cfg, supporting_data_url(cfg, s$analysis_name, "PT1H", "parquet",
                                                partition = "year", value = y))
  }) |>
    purrr::compact() |>
    purrr::list_rbind()
  cut <- lubridate::as_datetime(format(origin))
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
#' For each origin not built yet (or every origin with `rebuild`), writes the train, eval and
#' weather files and the manifest (see the top of `R/reforecast.R` for the layout), then runs the
#' set's reference baselines on each origin's train file and scores them on its eval file. A
#' package is never changed afterwards unless rebuilt: a set is frozen.
#'
#' The train rows are cut by the set's `as_of`: `latency` (today's targets, the rows published
#' `latency_days` after their period ended), `snapshot` (the latest snapshot strictly before the
#' origin; an origin with none is an error) or `auto` (a snapshot where there is one, else latency).
#' The eval rows come from today's targets, or from the snapshot of `truth_as_of` when the set
#' gives an earlier date. The manifest records the method used for each origin.
#'
#' @inheritParams config_get
#' @param id The set's id.
#' @param origins Only these origins (dates); default all of the set's.
#' @param rebuild Build origins that are built already again.
#' @param now The time of the build (the default `truth_as_of`).
#' @return A tibble with one row per origin built: `origin`, `as_of_method`, the rows of each file.
#' @export
build_reforecast <- function(cfg, id, origins = NULL, rebuild = FALSE, now = Sys.time()) {
  set <- reforecast_set(cfg, id)
  origins <- if (is.null(origins)) set$origins else as.Date(origins)
  unknown <- setdiff(format(origins), format(set$origins))
  if (length(unknown) > 0) cli::cli_abort("Not origins of {.val {id}}: {.val {unknown}}.")
  remote_connect(cfg, "main", anonymous = read_anonymously_without_key(cfg))

  if (!rebuild) {
    folder <- reforecast_url(cfg, id, "manifest", scheme = "remote")
    built <- list_store_files(cfg, folder)
    done <- as.Date(sub(".*origin=([0-9-]{10})\\.json$", "\\1", built[grepl("\\.json$", built)]))
    origins <- origins[!format(origins) %in% format(done)]
  }
  if (length(origins) == 0) {
    log_step("Reforecast {id}: every origin is built")
    return(invisible(tibble::tibble(origin = as.Date(character()))))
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

  rows <- purrr::map(as.list(origins), function(origin) {
    origin <- as.Date(origin)
    log_step("Reforecast {id}: origin {origin}")
    method <- "latency"
    snapshot_date <- NULL
    as_of <- today_rows
    lag <- latency
    if (!is.null(snapshots)) {
      before <- snapshots[snapshots$pub_date < origin, ]
      if (nrow(before) > 0) {
        method <- "snapshot"
        snapshot_date <- before$pub_date[nrow(before)]
        as_of <- reforecast_rows(read_store_parquet(cfg, before$url[nrow(before)]), set)
        lag <- 0
      } else if (set$as_of == "snapshot") {
        cli::cli_abort("{id}: no snapshot before origin {origin}; use `as_of: auto` or `latency`.")
      }
    }
    split <- reforecast_split(as_of, truth, origin, set$horizon, lag, set$train_from)
    weather <- reforecast_weather(cfg, set, origin)
    files <- list(train = split$train, eval = split$eval,
                  weather_forecast = weather$forecast, weather_history = weather$history)
    records <- purrr::imap(files, function(data, kind) {
      if (is.null(data)) return(file_record(NULL))
      remote <- reforecast_url(cfg, id, kind, origin, scheme = "remote")
      checksum <- write_store_parquet(data, remote)
      file_record(data, reforecast_url(cfg, id, kind, origin), checksum)
    })
    manifest <- list(
      schema = 1L, reforecast_id = id, origin = format(origin), built = format_utc(now),
      as_of_method = method, snapshot_pub_date = if (!is.null(snapshot_date)) format(snapshot_date),
      latency_days = if (method == "latency") as.list(latency), truth_as_of = format(truth_as_of),
      horizon = set$horizon, variables = as.list(set$variables), files = records
    )
    path <- tempfile(fileext = ".json")
    jsonlite::write_json(purrr::compact(manifest), path, auto_unbox = TRUE, null = "null",
                         digits = NA, pretty = TRUE)
    upload_file(path, reforecast_url(cfg, id, "manifest", origin, scheme = "remote"))
    unlink(path)
    if (is.null(weather$forecast)) {
      cli::cli_warn("{id} {origin}: no GEFS forecast published for this date; none in the package.")
    }
    run_reforecast_references(cfg, set, origin, split, now)
    tibble::tibble(origin = origin, as_of_method = method, train = nrow(split$train),
                   eval = nrow(split$eval), weather_forecast = records$weather_forecast$rows,
                   weather_history = records$weather_history$rows)
  })
  invisible(purrr::list_rbind(rows))
}

# The set's reference baselines at one origin: each runs on the origin's train file (so it knows
# only what a forecaster knew), and its forecast is stored and scored like a team's.
run_reforecast_references <- function(cfg, set, origin, split, now = Sys.time()) {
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
        cli::cli_warn("{set$id} {origin}: baseline {b$model_id} failed: {conditionMessage(e)}")
        NULL
      }
      forecast <- tryCatch(run_baseline(b, split$train, these, cfg, reference_date = origin),
                           error = failed)
      if (is.null(forecast) || nrow(forecast) == 0) next
      if (!is.null(set$sites)) forecast <- forecast[forecast$site_id %in% set$sites, ]
      store_reforecast(cfg, set, forecast, split$eval, pub_datetime = now)
    }
  }
  invisible(NULL)
}

# Forecasts and scores -----------------------------------------------------------------------------

# Read an origin's eval file.
read_reforecast_eval <- function(cfg, id, origin) {
  read_store_parquet(cfg, reforecast_url(cfg, id, "eval", origin))
}

#' Store and score one reforecast submission
#'
#' Writes the forecast rows of each origin to the forecasts tree and their scores on the origin's
#' eval file to the scores tree, one file per model, origin and publication time. Scoring uses
#' [score_rows()], as real time does; rows with no observation are kept unscored.
#'
#' @inheritParams config_get
#' @param set A set from [reforecast_sets()].
#' @param forecast Standardised forecast rows (one model) for origins of the set.
#' @param eval The eval rows, or `NULL` to read each origin's eval file.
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
#' set's origins, their variable,
#' duration and site are the set's, and they are from the origin to the set's horizon. The rows are
#' standardised as real-time forecasts are. Storing and scoring them is [store_reforecast()]'s.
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
    !format(reference) %in% format(set$origins) ~ "reference date is not an origin of the set",
    !paste(fc$variable, fc$duration) %in% paste(vars$variable, vars$duration) ~
      "variable and duration are not the set's",
    !as.character(fc$site_id) %in% sites ~ "site is not one of the set's",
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
#'   `origin` and `pub_datetime`), or `NULL` when nothing is scored yet.
#' @export
read_reforecast_scores <- function(cfg, id) {
  remote <- reforecast_results_uri(cfg, id, "scores", scheme = "remote")
  local <- if (is_dry_run()) file.path(dry_run_dir(), remote)
  conn <- local_duckdb()
  # A folder: duckdbfs reads every parquet file under it.
  if (!is.null(local) && dir.exists(local)) {
    uri <- local
  } else {
    duckdb_connect(cfg, "main", anonymous = anonymous_reads(cfg), conn = conn)
    uri <- reforecast_results_uri(cfg, id, "scores", scheme = "s3")
  }
  data <- open_dataset_if_any(uri, conn = conn, unify_schemas = TRUE)
  if (is.null(data)) return(NULL)
  dplyr::collect(data)
}

# Two sets of score rows as one.
rbind_scores <- function(a, b) dplyr::bind_rows(a, b)

# Each model's latest submission for each origin (those published before `before`, when given).
latest_reforecast <- function(scores, before = NULL) {
  scores$pub_datetime <- lubridate::as_datetime(scores$pub_datetime)
  if (!is.null(before)) scores <- scores[scores$pub_datetime < before, ]
  scores$origin <- format(as.Date(lubridate::as_datetime(scores$reference_datetime)))
  scores |>
    dplyr::filter(.data$pub_datetime == max(.data$pub_datetime), .by = c("model_id", "origin"))
}

# The cells (origin, site, position, variable, datetime) a row stands for.
reforecast_cell <- function(rows) {
  positions <- present_positions(rows)
  parts <- c(list(rows$origin, rows$site_id, rows$variable,
                  format(lubridate::as_datetime(rows$datetime))),
             lapply(positions, function(p) rows[[p]]))
  do.call(paste, c(parts, sep = "\r"))
}

#' Summarise a reforecast set
#'
#' From each model's latest submission for each origin: coverage (the share of the cells the
#' reference baselines scored that the model scored too), the mean CRPS and log score (within
#' each origin first, then across origins, so an origin with more rows does not weigh more),
#' skill against the reference model on the cells both scored, bootstrap intervals over origins,
#' and the same by horizon and by named event.
#'
#' @param scores Rows from [read_reforecast_scores()].
#' @param set A set from [reforecast_sets()].
#' @param reference The reference model skill is measured against (default the set's first).
#' @param before Use only submissions published before this time (see [reforecast_flags()]).
#' @param n_boot Bootstrap resamples of the origins.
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

  # Per origin, then across origins; skill from the per-origin means of the matched cells.
  per_origin <- function(r) {
    # The matched means first: once `crps` is summarised it hides the column.
    dplyr::summarise(r,
                     crps_matched = mean(.data$crps[!is.na(.data$crps_base)]),
                     base_matched = mean(.data$crps_base[!is.na(.data$crps_base)]),
                     logs = mean(.data$logs[is.finite(.data$logs)]), crps = mean(.data$crps),
                     .by = c("model_id", "origin"))
  }
  across <- function(o) {
    skill <- if (all(is.na(o$base_matched))) NA_real_ else
      1 - mean(o$crps_matched, na.rm = TRUE) / mean(o$base_matched, na.rm = TRUE)
    c(crps = mean(o$crps), logs = mean(o$logs, na.rm = TRUE), skill = skill)
  }
  set.seed(seed)
  models <- purrr::map(split(rows, rows$model_id), function(r) {
    o <- per_origin(r)
    point <- across(o)
    boot <- vapply(seq_len(n_boot), function(i) {
      across(o[sample(nrow(o), replace = TRUE), ])
    }, numeric(3))
    interval <- function(k) unname(stats::quantile(boot[k, ], c(0.025, 0.975), na.rm = TRUE))
    tibble::tibble(
      model_id = r$model_id[1], reference = r$model_id[1] %in% set$references,
      n_origins = nrow(o), coverage = if (length(expected) == 0) NA_real_ else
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
    r <- rows[rows$origin %in% format(ev$dates), ]
    if (nrow(r) == 0) return(NULL)
    o <- per_origin(r)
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
#' that counts is each origin's latest submission made **before the model's first real-time
#' forecast** (later ones could be tuned to what it saw in real time). Its skill against the
#' reference, with the bootstrap interval over origins, is compared with the model's real-time
#' skill against the same model, on the set's variables and sites, at matched horizons, and
#' only in the months of the year the set's origins are in (skill varies with season). A model
#' is flagged when its real-time skill is below the interval, once it has `min_dates` real-time
#' reference dates.
#'
#' @param scores Rows from [read_reforecast_scores()].
#' @param realtime Real-time scores (`model_id`, `variable`, `site_id`, `reference_datetime`,
#'   `datetime`, `crps`, `pub_datetime`) of the set's variables and sites, any position columns.
#' @inheritParams summarize_reforecast
#' @param min_dates Real-time reference dates needed before a model is compared.
#' @return A tibble with one row per model that has both: `model_id`, `reforecast_skill`, its
#'   interval, `realtime_skill`, `realtime_dates`, `flag` (`TRUE`, `FALSE` or `NA` when not
#'   enough real-time record).
#' @export
reforecast_flags <- function(scores, realtime, set, reference = set$references[1],
                             min_dates = 30, n_boot = 500) {
  empty <- tibble::tibble(model_id = character(), reforecast_skill = numeric(),
                          reforecast_low = numeric(), reforecast_high = numeric(),
                          realtime_skill = numeric(), realtime_dates = integer(),
                          flag = logical())
  if (is.null(realtime) || nrow(realtime) == 0 || is.null(scores)) return(empty)
  realtime$pub_datetime <- lubridate::as_datetime(realtime$pub_datetime)
  realtime$reference_datetime <- lubridate::as_datetime(realtime$reference_datetime)
  realtime <- realtime[realtime$variable %in% set$variables & !is.na(realtime$crps), ]
  if (!is.null(set$sites)) realtime <- realtime[realtime$site_id %in% set$sites, ]
  months <- unique(format(set$origins, "%m"))
  realtime <- realtime[format(realtime$reference_datetime, "%m") %in% months, ]
  realtime$horizon <- round(as.numeric(difftime(lubridate::as_datetime(realtime$datetime),
                                                realtime$reference_datetime, units = "days")))
  realtime <- realtime[realtime$horizon >= 0 & realtime$horizon <= set$horizon, ]
  keys <- c("variable", "site_id", present_positions(realtime), "reference_datetime", "datetime")
  base <- realtime[realtime$model_id == reference, c(keys, "crps")]
  names(base)[names(base) == "crps"] <- "crps_base"
  models <- intersect(unique(scores$model_id), unique(realtime$model_id))
  models <- setdiff(models, set$references)
  rows <- purrr::map(models, function(m) {
    mine <- realtime[realtime$model_id == m, ]
    first <- min(mine$pub_datetime)
    # The model's submissions from before it went live; the references' whatever their date.
    own <- scores[scores$model_id == m &
                    lubridate::as_datetime(scores$pub_datetime) < first, ]
    both <- rbind_scores(own, scores[scores$model_id %in% set$references, ])
    summary <- tryCatch(summarize_reforecast(both, set, reference, n_boot = n_boot)$models,
                        error = function(e) NULL)
    if (is.null(summary) || !m %in% summary$model_id) return(NULL)
    r <- summary[summary$model_id == m, ]
    matched <- dplyr::inner_join(mine[c(keys, "crps")], base, by = keys, na_matches = "na")
    dates <- length(unique(matched$reference_datetime))
    skill <- if (nrow(matched) == 0) NA_real_ else 1 - mean(matched$crps) / mean(matched$crps_base)
    flag <- if (dates < min_dates || is.na(skill) || is.na(r$skill_low)) NA else
      skill < r$skill_low
    tibble::tibble(model_id = m, reforecast_skill = r$skill, reforecast_low = r$skill_low,
                   reforecast_high = r$skill_high, realtime_skill = skill,
                   realtime_dates = dates, flag = flag)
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
    list(set = set, scores = scores, realtime = realtime)
  })
}

# data/reforecasts.json: the sets, their origins and where their files are.
reforecast_index_json <- function(cfg, staged, now) {
  sets <- lapply(staged, function(s) {
    set <- s$set
    events <- lapply(set$events, function(e) list(name = e$name, dates = as.list(format(e$dates))))
    files <- lapply(rlang::set_names(c(reforecast_kinds, "manifest")), function(k) {
      paste0(reforecast_url(cfg, set$id, k), "/")
    })
    purrr::compact(list(
      id = set$id, title = set$title, group = set$group, variables = as.list(set$variables),
      sites = if (!is.null(set$sites)) as.list(set$sites), horizon = set$horizon,
      as_of = set$as_of, origins = as.list(format(set$origins)),
      references = as.list(set$references), events = events, files = files,
      n_models = if (!is.null(s$scores)) length(unique(s$scores$model_id)) else 0L
    ))
  })
  list(schema = dashboard_data_schema, updated = format_utc(now), sets = unname(sets))
}

# data/reforecast/<id>.json: the leaderboard, by horizon and event, and the real-time comparison.
reforecast_set_json <- function(cfg, staged, now) {
  set <- staged$set
  scores <- staged$scores
  base <- list(schema = dashboard_data_schema, id = set$id, title = set$title,
               updated = format_utc(now), reference = set$references[1])
  if (is.null(scores) || nrow(scores) == 0) return(c(base, list(models = list())))
  summary <- summarize_reforecast(scores, set)
  flags <- reforecast_flags(scores, staged$realtime, set)
  models <- purrr::map(seq_len(nrow(summary$models)), function(i) {
    m <- summary$models[i, ]
    f <- flags[flags$model_id == m$model_id, ]
    h <- summary$horizon[summary$horizon$model_id == m$model_id, ]
    realtime <- if (nrow(f) > 0) {
      purrr::compact(list(
        skill = jnum(f$realtime_skill), dates = f$realtime_dates,
        reforecast_skill = jnum(f$reforecast_skill),
        reforecast_interval = jarr(c(f$reforecast_low, f$reforecast_high), 4),
        flag = if (is.na(f$flag)) NULL else f$flag
      ))
    }
    purrr::compact(list(
      model_id = m$model_id, reference = m$reference, origins = m$n_origins,
      coverage = jnum(m$coverage), crps = jnum(m$crps),
      crps_interval = jarr(c(m$crps_low, m$crps_high), 4),
      logs = jnum(m$logs), skill = jnum(m$skill),
      skill_interval = jarr(c(m$skill_low, m$skill_high), 4),
      last_submitted = m$last_submitted,
      h = list(h = jarr(h$horizon), crps = jarr(h$crps, 4), skill = jarr(h$skill, 4)),
      realtime = realtime
    ))
  })
  events <- if (nrow(summary$events) > 0) {
    purrr::map(seq_len(nrow(summary$events)), function(i) {
      e <- summary$events[i, ]
      list(event = e$event, model_id = e$model_id, crps = jnum(e$crps), skill = jnum(e$skill))
    })
  }
  c(base, purrr::compact(list(models = models, events = events)))
}

# Write the reforecast files of the dashboard's data folder.
write_reforecast_data <- function(cfg, out_dir, staged, now) {
  if (is.null(staged)) return(invisible(NULL))
  write_dashboard_json(reforecast_index_json(cfg, staged, now),
                       file.path(out_dir, "reforecasts.json"))
  for (s in staged) {
    file <- paste0(dashboard_slug(s$set$id), ".json")
    write_dashboard_json(reforecast_set_json(cfg, s, now), file.path(out_dir, "reforecast", file))
  }
  invisible(out_dir)
}

#' Run the `reforecast` stage
#'
#' Builds the packages of the challenge's reforecast sets (all, or those named), each origin once,
#' with the reference baselines; see [build_reforecast()]. Submissions are scored by the
#' submissions stage as they arrive, so this stage is run only when a set is added or rebuilt.
#'
#' @inheritParams config_get
#' @param ids Set ids; default every set.
#' @param rebuild Build origins that are built already again.
#' @return The origins built, by set, invisibly.
#' @export
run_reforecast <- function(cfg, ids = NULL, rebuild = FALSE) {
  sets <- reforecast_sets(cfg)
  if (length(sets) == 0) cli::cli_abort("The config has no {.field reforecasts}.")
  ids <- ids %||% names(sets)
  built <- list()
  run_each(ids, function(id) built[[id]] <<- build_reforecast(cfg, id, rebuild = rebuild),
           "Reforecast")
  invisible(built)
}
