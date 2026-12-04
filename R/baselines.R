# Baseline (null) models: simple reference forecasts every submitted model is
# compared against. Each variable names its baselines in the config, in its
# `group_vars` entry (a mapping from model_id to settings, see group_var_baselines()
# in config.R), and the group's `baselines` list, which this file reads, is made
# from them. A group may instead list its baselines itself:
#
#   target_groups:
#     Aquatics:
#       baselines:
#         - {model_id: climatology, method: climatology, schedule: daily}
#         - {model_id: persistenceRW, method: persistence_rw, schedule: daily,
#            args: {transform: {chla: log, oxygen: log}}}
#
# `method` picks one of the baseline_*() functions below (see
# baseline_methods). `args` are passed to it, apart from two that
# run_baselines() handles itself: `variables` (default: all of the group's
# variables) and `horizon` (in days; default: the variables' max_horizon).
#
# Every method takes targets, a reference date and a horizon, and returns rows
# of site_id, variable, datetime, family, parameter and prediction.
# run_baselines() adds the remaining standard columns and submits the forecast.
# By default it goes through the submissions bucket, exactly as a participant's
# would. With `submissions$baselines_destination: forecasts_bucket` it is
# processed on the spot and written straight to the forecasts bucket instead,
# so the baselines need no submissions-bucket key.

#' Reference date for a forecast made today
#'
#' Daily forecasts are issued today. Weekly forecasts are issued on the Monday
#' that starts the current ISO week, the date weekly targets are stamped with.
#'
#' @param duration ISO 8601 duration of the forecast, `"P1D"` or `"P1W"`.
#' @param today The date the forecast is made.
#' @return A Date.
#' @export
#' @examples
#' reference_date_for("P1W", as.Date("2026-11-19"))  # a Thursday
reference_date_for <- function(duration, today = Sys.Date()) {
  switch(duration,
    P1D = as.Date(today),
    P1W = lubridate::floor_date(as.Date(today), "week", week_start = 1),
    cli::cli_abort("Baselines support durations P1D and P1W, not {.val {duration}}.")
  )
}

#' Dates a forecast covers
#'
#' @param reference_date Reference date (from [reference_date_for()]).
#' @param horizon Horizon in days.
#' @param duration `"P1D"` (every day) or `"P1W"` (every 7 days).
#' @return A vector of Dates after `reference_date`, up to `horizon` days
#'   ahead.
#' @noRd
forecast_dates <- function(reference_date, horizon, duration) {
  step <- if (duration == "P1W") 7 else 1
  reference_date + seq(step, horizon, by = step)
}

#' Day-of-year climatology (daily, normal distribution)
#'
#' For each site, variable and forecast day: the mean and standard deviation of
#' all past observations on that day of the year. Days with no past
#' observations are filled by linear interpolation (constant beyond the ends).
#' The standard deviation is the median over the forecast window, so it is
#' smooth. A series needs at least two days with data in the window.
#'
#' @param targets Targets: `site_id`, `variable`, `datetime`, `observation`.
#' @param reference_date Reference date. The forecast starts the day after.
#' @param horizon Days to forecast.
#' @param exclude_current_year Only use years before the reference date's
#'   year, so the climatology is not partly made of this year's observations.
#' @return Forecast rows with family `normal`, parameters `mu` and `sigma`.
#' @export
baseline_climatology <- function(targets, reference_date, horizon,
                                 exclude_current_year = FALSE) {
  history <- dplyr::filter(targets, !is.na(.data$observation))
  if (exclude_current_year) {
    history <- dplyr::filter(history, lubridate::year(.data$datetime) <
                               lubridate::year(reference_date))
  }
  climatology <- history |>
    dplyr::mutate(doy = lubridate::yday(.data$datetime)) |>
    dplyr::summarise(mean = mean(.data$observation), sd = stats::sd(.data$observation),
                     .by = c("site_id", "variable", "doy"))

  dates <- forecast_dates(reference_date, horizon, "P1D")
  forecast <- climatology |>
    dplyr::distinct(.data$site_id, .data$variable) |>
    dplyr::cross_join(tibble::tibble(datetime = dates, doy = lubridate::yday(dates))) |>
    dplyr::left_join(climatology, by = c("site_id", "variable", "doy")) |>
    dplyr::arrange(.data$site_id, .data$variable, .data$datetime) |>
    dplyr::filter(sum(!is.na(.data$mean)) >= 2, .by = c("site_id", "variable")) |>
    dplyr::mutate(mu = fill_linear(.data$mean),
                  sigma = stats::median(.data$sd, na.rm = TRUE),
                  .by = c("site_id", "variable")) |>
    dplyr::filter(!is.na(.data$sigma))

  dplyr::bind_rows(
    dplyr::mutate(forecast, parameter = "mu", prediction = .data$mu),
    dplyr::mutate(forecast, parameter = "sigma", prediction = .data$sigma)
  ) |>
    dplyr::mutate(family = "normal") |>
    dplyr::select("site_id", "variable", "datetime", "family", "parameter", "prediction")
}

#' ISO-week climatology (weekly, log-normal ensemble)
#'
#' For each site and variable: the mean and standard deviation of past
#' observations in each ISO week, with weeks that have no data filled by
#' linear interpolation. Missing or zero standard deviations get the site's
#' mean standard deviation. Each forecast week is then a `n_members`
#' ensemble drawn from a log-normal distribution with that mean (plus
#' `shift`) and standard deviation, which keeps the forecast above zero.
#'
#' `shift` is added to the mean so that a mean of zero still gives a valid
#' log-normal, and is not subtracted afterwards. Predictions are therefore
#' about `shift` higher than the climatological mean. This matches the
#' original ticks model.
#'
#' @inheritParams baseline_climatology
#' @param n_members Ensemble members.
#' @param shift Added to the mean before the log-normal is fitted.
#' @return Forecast rows with family `ensemble`, one parameter per member.
#' @export
baseline_weekly_climatology <- function(targets, reference_date, horizon,
                                        n_members = 500, shift = 1) {
  weekly <- targets |>
    dplyr::filter(!is.na(.data$observation)) |>
    dplyr::mutate(week = lubridate::isoweek(.data$datetime)) |>
    dplyr::summarise(mean = mean(.data$observation), sd = stats::sd(.data$observation),
                     .by = c("site_id", "variable", "week"))

  filled <- weekly |>
    dplyr::distinct(.data$site_id, .data$variable) |>
    dplyr::cross_join(tibble::tibble(week = 1:53)) |>
    dplyr::left_join(weekly, by = c("site_id", "variable", "week")) |>
    dplyr::arrange(.data$site_id, .data$variable, .data$week) |>
    dplyr::mutate(
      mean = fill_linear(.data$mean),
      sd = dplyr::coalesce(.data$sd, mean(.data$sd, na.rm = TRUE)),
      sd = dplyr::if_else(.data$sd == 0, mean(.data$sd), .data$sd),
      .by = c("site_id", "variable")
    )

  dates <- forecast_dates(reference_date, horizon, "P1W")
  forecast <- filled |>
    dplyr::inner_join(tibble::tibble(datetime = dates, week = lubridate::isoweek(dates)),
                      by = "week", relationship = "many-to-many") |>
    dplyr::filter(!is.na(.data$mean), !is.na(.data$sd))

  # Log-normal parameters from the (shifted) mean and standard deviation.
  mu <- forecast$mean + shift
  sdlog <- sqrt(log(1 + forecast$sd^2 / mu^2))
  meanlog <- log(mu) - sdlog^2 / 2
  forecast[rep(seq_len(nrow(forecast)), each = n_members), ] |>
    dplyr::mutate(
      family = "ensemble",
      parameter = as.character(rep(seq_len(n_members), times = nrow(forecast))),
      prediction = stats::rlnorm(dplyr::n(), rep(meanlog, each = n_members),
                                 rep(sdlog, each = n_members))
    ) |>
    dplyr::select("site_id", "variable", "datetime", "family", "parameter", "prediction")
}

#' Persistence (random walk) forecast
#'
#' Fits a random walk to each site and variable with `fable::RW()` and
#' simulates `n_members` bootstrapped paths. Each path starts at the series'
#' last observation, so a site that has not reported recently starts further
#' back, with wider uncertainty by the reference date. Only days after the
#' reference date are kept.
#'
#' @inheritParams baseline_climatology
#' @param transform `"none"`, `"log"`, `"log1p"` or `"sqrt"`: one for every
#'   variable, or a named list by variable (unlisted ones are modelled
#'   untransformed).
#' @param log_floor Before `"log"`, observations at or below zero are set to
#'   this value; before `"log1p"`, at or below -1 to `log_floor - 1`.
#' @param n_members Bootstrapped paths.
#' @return Forecast rows with family `ensemble`, one parameter per path.
#' @export
baseline_persistence_rw <- function(targets, reference_date, horizon,
                                    transform = list(), log_floor = 1e-5,
                                    n_members = 200) {
  rlang::check_installed(c("fable", "fabletools", "tsibble"))
  end_date <- reference_date + horizon
  data <- dplyr::filter(targets, !is.na(.data$observation))
  data$how <- vapply(data$variable, \(v) transform_for(transform, v), character(1))
  data <- floor_for_transform(data, log_floor) |>
    dplyr::mutate(datetime = as.Date(.data$datetime)) |>
    # One value per day: several rows on a day (times within it) are averaged.
    dplyr::summarise(observation = mean(.data$observation),
                     .by = c("site_id", "variable", "datetime", "how")) |>
    # A random walk needs at least two observations.
    dplyr::filter(dplyr::n() >= 2, .by = c("site_id", "variable"))

  # Series that need the same transformation share one model fit.
  purrr::map(split(data, data$how), function(series) {
    ts <- series |>
      dplyr::select("site_id", "variable", "datetime", "observation") |>
      tsibble::as_tsibble(key = c("site_id", "variable"), index = "datetime") |>
      tsibble::fill_gaps()
    fit <- switch(series$how[1],
      none = fabletools::model(ts, RW = fable::RW(observation)),
      log = fabletools::model(ts, RW = fable::RW(log(observation))),
      log1p = fabletools::model(ts, RW = fable::RW(log1p(observation))),
      sqrt = fabletools::model(ts, RW = fable::RW(sqrt(observation))),
      cli::cli_abort("Unknown transform {.val {series$how[1]}}.")
    )
    # Each series is simulated from its last observation to the end date.
    future <- ts |>
      tibble::as_tibble() |>
      dplyr::summarise(last = max(.data$datetime), .by = c("site_id", "variable")) |>
      dplyr::filter(.data$last < end_date) |>
      dplyr::reframe(datetime = seq(.data$last + 1, end_date, by = "day"),
                     .by = c("site_id", "variable")) |>
      tsibble::as_tsibble(key = c("site_id", "variable"), index = "datetime")
    fabletools::generate(fit, new_data = future, bootstrap = TRUE, times = n_members) |>
      tibble::as_tibble()
  }) |>
    purrr::list_rbind() |>
    dplyr::filter(.data$datetime > reference_date) |>
    dplyr::transmute(.data$site_id, .data$variable,
                     datetime = .data$datetime, family = "ensemble",
                     parameter = as.character(.data$.rep), prediction = .data$.sim)
}

#' Historical mean forecast
#'
#' Fits the mean of each site and variable's observations before the reference
#' date (`fable::MEAN()`) and forecasts every step up to `horizon` days ahead,
#' daily or weekly as the series is. With `family = "ensemble"` (the default),
#' `n_members` bootstrapped values per step, on the `transform`ed scale and
#' back-transformed; with `family = "normal"`, the mean and standard deviation
#' of the observations as `mu` and `sigma` (no transformation). A series needs
#' at least two observations.
#'
#' Until v0.2.0 this method always modelled `log(observation + 1)`; that is now
#' `transform: log1p`.
#'
#' @inheritParams baseline_climatology
#' @param transform `"none"`, `"log"`, `"log1p"` or `"sqrt"`: one for every
#'   variable, or a named list by variable (unlisted ones: `"none"`).
#' @param log_floor Before `"log"`, observations at or below zero are set to
#'   this value; before `"log1p"`, at or below -1 to `log_floor - 1`.
#' @param family `"ensemble"` or `"normal"`.
#' @param n_members Bootstrapped values per step (ensemble only).
#' @return Forecast rows: family `ensemble` (one parameter per member) or
#'   `normal` (`mu`, `sigma`).
#' @export
baseline_mean <- function(targets, reference_date, horizon, transform = "none",
                          log_floor = 1e-5, family = c("ensemble", "normal"),
                          n_members = 500) {
  family <- rlang::arg_match(family)
  data <- targets |>
    dplyr::filter(!is.na(.data$observation)) |>
    dplyr::transmute(.data$site_id, .data$variable,
                     datetime = as.Date(.data$datetime), .data$observation) |>
    dplyr::filter(.data$datetime < reference_date) |>
    # One value per day: several rows on a day (times within it) are averaged.
    dplyr::summarise(observation = mean(.data$observation),
                     .by = c("site_id", "variable", "datetime")) |>
    dplyr::filter(dplyr::n() >= 2, .by = c("site_id", "variable"))
  if (nrow(data) == 0) return(empty_baseline())

  if (family == "normal") {
    if (any(vapply(unique(data$variable), \(v) transform_for(transform, v), "") != "none")) {
      cli::cli_abort("The mean baseline's {.val normal} family takes no {.arg transform}.")
    }
    # The step of each series: a week for weekly targets, else a day.
    weekly <- function(dates) all(as.numeric(diff(sort(unique(dates)))) %% 7 == 0)
    stats_by <- data |>
      dplyr::summarise(mu = mean(.data$observation), sigma = stats::sd(.data$observation),
                       step = if (weekly(.data$datetime)) 7 else 1,
                       .by = c("site_id", "variable"))
    forecast <- stats_by |>
      dplyr::reframe(datetime = reference_date + seq(.data$step, horizon, by = .data$step),
                     mu = .data$mu, sigma = .data$sigma, .by = c("site_id", "variable"))
    return(dplyr::bind_rows(
      dplyr::mutate(forecast, parameter = "mu", prediction = .data$mu),
      dplyr::mutate(forecast, parameter = "sigma", prediction = .data$sigma)
    ) |>
      dplyr::mutate(family = "normal") |>
      dplyr::select("site_id", "variable", "datetime", "family", "parameter", "prediction"))
  }

  rlang::check_installed(c("fable", "fabletools", "tsibble"))
  data$how <- vapply(data$variable, \(v) transform_for(transform, v), character(1))
  data <- floor_for_transform(data, log_floor)
  # Series that need the same transformation share one model fit.
  purrr::map(split(data, data$how), function(series) {
    # An empty row at the reference date makes every series end there, so the
    # simulated steps start the one after it.
    ends <- series |>
      dplyr::distinct(.data$site_id, .data$variable) |>
      dplyr::mutate(datetime = reference_date, observation = NA_real_)
    ts <- dplyr::bind_rows(dplyr::select(series, -"how"), ends) |>
      tsibble::as_tsibble(key = c("site_id", "variable"), index = "datetime")
    fit <- switch(series$how[1],
      none = fabletools::model(ts, mean = fable::MEAN(observation)),
      log = fabletools::model(ts, mean = fable::MEAN(log(observation))),
      log1p = fabletools::model(ts, mean = fable::MEAN(log(observation + 1))),
      sqrt = fabletools::model(ts, mean = fable::MEAN(sqrt(observation))),
      cli::cli_abort("Unknown transform {.val {series$how[1]}}.")
    )
    # A time span, not a number of steps: fable converts it with each series'
    # own interval (daily or weekly).
    fabletools::generate(fit, h = paste(horizon, "days"), bootstrap = TRUE, times = n_members) |>
      tibble::as_tibble()
  }) |>
    purrr::list_rbind() |>
    dplyr::transmute(.data$site_id, .data$variable,
                     datetime = .data$datetime, family = "ensemble",
                     parameter = as.character(.data$.rep), prediction = .data$.sim)
}

# The transform a method applies to one variable: `transform` is one value for every
# variable, or a named list by variable (unlisted ones: "none").
transform_for <- function(transform, variable) {
  if (rlang::is_string(transform)) return(transform)
  as.character(transform[[variable]] %||% "none")
}

# Before a log, values outside its domain are moved just inside it.
floor_for_transform <- function(data, log_floor) {
  dplyr::mutate(data, observation = dplyr::case_when(
    .data$how == "log" & .data$observation <= 0 ~ log_floor,
    .data$how == "log1p" & .data$observation <= -1 ~ log_floor - 1,
    TRUE ~ .data$observation
  ))
}

# A method's result with no rows.
empty_baseline <- function() {
  tibble::tibble(site_id = character(), variable = character(),
                 datetime = as.Date(character()), family = character(),
                 parameter = character(), prediction = numeric())
}

#' The baseline methods a config can name
#'
#' Maps each `method` in a group's `baselines` list to its function.
#'
#' @return A named list of functions.
#' @export
baseline_methods <- function() {
  list(
    climatology = baseline_climatology,
    weekly_climatology = baseline_weekly_climatology,
    persistence_rw = baseline_persistence_rw,
    mean = baseline_mean
  )
}

#' Run one configured baseline
#'
#' @param baseline One entry of a group's `baselines` list.
#' @param targets The group's targets.
#' @param vars The group's rows of [target_variables()].
#' @inheritParams config_get
#' @param today The date the forecast is made.
#' @param reference_date The forecast's reference date, for a forecast of a past date (a
#'   reforecast reference date); default the one [reference_date_for()] gives for `today`.
#' @return The forecast in the standard submission format, with the
#'   challenge's position columns: each method runs per site, variable and
#'   position.
#' @export
run_baseline <- function(baseline, targets, vars, cfg, today = Sys.Date(),
                         reference_date = NULL) {
  method <- baseline_methods()[[baseline$method]]
  if (is.null(method)) {
    cli::cli_abort(c(
      "Unknown baseline method {.val {baseline$method}}.",
      "i" = "Methods: {.val {names(baseline_methods())}}."
    ))
  }
  args <- baseline$args %||% list()
  variables <- unlist(args$variables) %||% vars$variable
  vars <- dplyr::filter(vars, .data$variable %in% variables)
  duration <- unique(vars$duration)
  if (length(duration) != 1) {
    cli::cli_abort("The variables of baseline {.val {baseline$model_id}} must share one duration.")
  }
  horizon <- args$horizon %||% min(vars$max_horizon)
  # A reforecast gives its reference date; otherwise the reference date is today's.
  reference_date <- if (is.null(reference_date)) reference_date_for(duration, today) else
    as.Date(reference_date)

  extra <- args[setdiff(names(args), c("variables", "horizon"))]
  # Only what was known before the reference date: a run for a past date (a backfill) must not
  # see later observations (a random walk would start from the newest one).
  start <- as.POSIXct(format(reference_date), tz = "UTC")
  targets <- dplyr::filter(targets, .data$variable %in% variables,
                           lubridate::as_datetime(.data$datetime) < start)
  # A series is a site, a variable and a position (depth, grid cell): each
  # (site, position) gets a series id the methods use as their site, and the
  # site and position are put back afterwards.
  positions <- intersect(position_columns(cfg), names(targets))
  series <- NULL
  if (length(positions) > 0) {
    series <- dplyr::distinct(targets[c("site_id", positions)])
    series$.series <- sprintf("series%08d", seq_len(nrow(series)))
    targets <- targets |>
      dplyr::left_join(series, by = c("site_id", positions), na_matches = "na") |>
      dplyr::mutate(site_id = .data$.series)
  }
  forecast <- do.call(method, c(list(
    targets = targets,
    reference_date = reference_date,
    horizon = horizon
  ), extra))
  if (!is.null(series)) {
    forecast <- forecast |>
      dplyr::rename(.series = "site_id") |>
      dplyr::left_join(series, by = ".series")
  }

  forecast |>
    dplyr::filter(!is.na(.data$prediction)) |>
    dplyr::transmute(
      project_id = cfg$project_id,
      model_id = baseline$model_id,
      datetime = as.POSIXct(format(.data$datetime), tz = "UTC"),
      reference_datetime = as.POSIXct(format(reference_date), tz = "UTC"),
      duration = !!duration,
      .data$site_id, dplyr::across(dplyr::all_of(positions)),
      .data$family, .data$parameter, .data$variable, .data$prediction
    )
}

#' Submit a forecast
#'
#' Checks the forecast with [validate_forecast()] and writes it as
#' `<theme>-<reference date>-<model_id>.csv.gz`. Where it goes depends on
#' `submissions$baselines_destination` in the config:
#'
#' * `submissions_bucket` (the default): uploaded to the submissions bucket,
#'   where the submissions stage processes it like any other submission.
#' * `forecasts_bucket`: processed here and written straight to the forecasts
#'   bucket (parquet, summaries and the raw copy in `raw/`, exactly as the
#'   submissions stage would), and recorded in
#'   `submission_results/<model_id>.csv` with source `baseline`. A forecast
#'   already written for that model and reference date is not written again,
#'   as the submissions stage ignores a file name it has seen: an empty marker
#'   in `<forecasts_bucket>/baseline_records/` says so. Delete the marker to
#'   write it again.
#'
#' In a dry run the file goes to [dry_run_dir()] instead.
#'
#' @param forecast Forecast in the standard format.
#' @inheritParams config_get
#' @param theme File name prefix.
#' @return The file's name, invisibly.
#' @export
submit_forecast <- function(forecast, cfg, theme) {
  problems <- validate_forecast(forecast, cfg)
  errors <- problems$message[problems$severity == "error"]
  if (length(errors) > 0) {
    cli::cli_abort(c("The forecast is not valid:", rlang::set_names(errors, "x")))
  }
  file <- file.path(tempdir(), paste0(theme, "-", as.Date(forecast$reference_datetime[1]),
                                      "-", forecast$model_id[1], ".csv.gz"))
  on.exit(unlink(file))
  readr::write_csv(forecast, file)

  if (baselines_destination(cfg) == "forecasts_bucket") {
    write_baseline(cfg, file)
  } else {
    if (!is_dry_run()) remote_connect(cfg, "submissions", alias = submissions_alias)
    upload_file(file, paste0(submissions_alias, "/", config_get(cfg, "submissions_bucket"),
                             "/", basename(file)))
  }
  invisible(basename(file))
}

baseline_destinations <- c("submissions_bucket", "forecasts_bucket")

baselines_destination <- function(cfg) {
  config_get(cfg, "submissions", "baselines_destination", default = "submissions_bucket")
}

# Where the marker for a written baseline file is kept.
baseline_marker <- function(cfg, file) {
  bucket_uri(cfg, "forecasts_bucket", "baseline_records", paste0(basename(file), ".done"),
             scheme = "remote")
}

baseline_written <- function(marker) {
  remote_exists(marker)
}

# Process a baseline file and write it to the forecasts bucket, unless it was
# written already.
write_baseline <- function(cfg, file) {
  remote_connect(cfg, "main", anonymous = is_dry_run() && read_anonymously_without_key(cfg))
  marker <- baseline_marker(cfg, file)
  if (baseline_written(marker)) {
    cli::cli_inform("{.path {basename(file)}} was already written; leaving it.")
    return(invisible(FALSE))
  }

  out_dir <- tempfile("baseline")
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)
  outcome <- store_submission(cfg, file, basename(file), out_dir,
                              format(Sys.time(), "%Y%m%d%H%M%S"))
  info <- parse_submission_filename(file)
  write_submission_results(cfg, results_row(
    basename(file), info$model_id, "baseline", unname(tools::md5sum(file)),
    outcome$status, outcome$reason, outcome$warnings %||% ""
  ))
  if (outcome$status != "processed") {
    cli::cli_abort("The baseline {.path {basename(file)}} was {outcome$status}: {outcome$reason}")
  }

  record <- tempfile()
  on.exit(unlink(record), add = TRUE)
  writeLines(format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), record)
  upload_file(record, marker)
  invisible(TRUE)
}

#' Run a target group's baselines
#'
#' The `baselines` stage. Reads the group's targets once, then runs and submits
#' each baseline in the group's config that has the given schedule. A baseline
#' that fails is logged and the rest carry on, and the run fails at the end.
#'
#' @inheritParams group_config
#' @param schedule Only run baselines with this `schedule` (e.g. `"daily"`,
#'   `"weekly"`). `NULL` runs them all.
#' @param today The date the forecasts are made.
#' @return A tibble with one row per baseline run: `model_id`, `rows` and
#'   `error`, invisibly.
#' @export
run_baselines <- function(cfg, group, schedule = NULL, today = Sys.Date()) {
  settings <- group_config(cfg, group)
  baselines <- settings$baselines
  if (!is.null(schedule)) {
    baselines <- purrr::keep(baselines, \(b) identical(b$schedule, schedule))
  }
  if (length(baselines) == 0) {
    log_step("{group}: no {schedule} baselines configured")
    return(invisible(tibble::tibble(model_id = character(), rows = integer(),
                                    error = character())))
  }
  vars <- dplyr::filter(target_variables(cfg), .data$group == !!group)
  log_step("{group}: reading targets")
  targets <- read_targets_data(targets_files(cfg, vars$targets_file))
  theme <- settings$theme %||% tolower(group)

  results <- purrr::map(baselines, function(baseline) {
    log_step("{group}: {baseline$model_id} ({baseline$method})")
    tryCatch(
      {
        forecast <- run_baseline(baseline, targets, vars, cfg, today = today)
        submit_forecast(forecast, cfg, theme)
        tibble::tibble(model_id = baseline$model_id, rows = nrow(forecast),
                       error = NA_character_)
      },
      error = function(e) {
        cli::cli_inform(c("x" = "Failed: {conditionMessage(e)}"))
        tibble::tibble(model_id = baseline$model_id, rows = NA_integer_,
                       error = conditionMessage(e))
      }
    )
  }) |>
    purrr::list_rbind()

  failed <- results$model_id[!is.na(results$error)]
  if (length(failed) > 0) {
    cli::cli_abort("{group}: baseline{?s} {.val {failed}} failed.")
  }
  invisible(results)
}

# Fill NAs by linear interpolation, constant beyond the first and last values.
fill_linear <- function(y) {
  known <- which(!is.na(y))
  if (length(known) == 0) return(y)
  if (length(known) == 1) return(rep(y[known], length(y)))
  stats::approx(known, y[known], xout = seq_along(y), rule = 2)$y
}
