# Daily targets for two sites and two variables: three years of a seasonal
# cycle, with the observation equal to the day of year (plus year noise).
daily_targets <- function(end = as.Date("2026-11-17")) {
  dates <- seq(end - 3 * 365, end - 1, by = "day")
  tidyr::expand_grid(site_id = c("AAAA", "BBBB"), variable = c("temperature", "oxygen"),
                     datetime = dates) |>
    dplyr::mutate(observation = lubridate::yday(datetime) +
                    (lubridate::year(datetime) - 2024),
                  datetime = as.POSIXct(datetime, tz = "UTC"))
}

weekly_targets <- function(ref = as.Date("2026-11-16")) {
  dates <- seq(ref - 7 * 150, ref - 7, by = 7)
  tidyr::expand_grid(site_id = c("AAAA", "BBBB"), variable = "richness", datetime = dates) |>
    dplyr::mutate(observation = rep(c(0, 2, 4, 6), length.out = dplyr::n()))
}

test_that("reference dates: today for daily, the ISO week's Monday for weekly", {
  thursday <- as.Date("2026-11-19")
  expect_equal(reference_date_for("P1D", thursday), thursday)
  expect_equal(reference_date_for("P1W", thursday), as.Date("2026-11-16"))
  expect_equal(reference_date_for("P1W", as.Date("2026-11-16")), as.Date("2026-11-16"))
  expect_error(reference_date_for("PT30M", thursday), "P1D and P1W")
})

test_that("climatology forecasts each day's historical mean", {
  ref <- as.Date("2026-11-17")
  fc <- baseline_climatology(daily_targets(), ref, horizon = 10)
  expect_named(fc, c("site_id", "variable", "datetime", "family", "parameter", "prediction"))
  expect_equal(sort(unique(fc$datetime)), ref + 1:10)
  mu <- dplyr::filter(fc, parameter == "mu", site_id == "AAAA", variable == "oxygen")
  # Years 2023-2025 on each day of year: mean of doy + (-1, 0, 1) = doy.
  expect_equal(mu$prediction, lubridate::yday(ref + 1:10))
  expect_true(all(fc$prediction[fc$parameter == "sigma"] == 1))
})

test_that("climatology fills missing days and can exclude the current year", {
  ref <- as.Date("2026-11-17")
  targets <- daily_targets() |>
    dplyr::filter(lubridate::yday(datetime) != lubridate::yday(ref + 3))
  mu <- baseline_climatology(targets, ref, horizon = 5) |>
    dplyr::filter(parameter == "mu", site_id == "AAAA", variable == "oxygen")
  expect_equal(nrow(mu), 5)   # the missing day is interpolated
  expect_equal(mu$prediction[3], lubridate::yday(ref + 3))

  this_year <- daily_targets() |> dplyr::filter(lubridate::year(datetime) == 2026)
  expect_equal(nrow(baseline_climatology(this_year, ref, 5, exclude_current_year = TRUE)), 0)
})

test_that("weekly climatology is a positive weekly ensemble", {
  ref <- as.Date("2026-11-16")
  fc <- baseline_weekly_climatology(weekly_targets(), ref, horizon = 365, n_members = 50)
  expect_equal(sort(unique(fc$datetime)), ref + 7 * 1:52)
  expect_equal(dplyr::n_distinct(fc$parameter), 50)
  expect_true(all(fc$prediction > 0))
  expect_equal(unique(fc$family), "ensemble")
})

test_that("persistence starts from the last observation and covers the horizon", {
  skip_if_not_installed("fable")
  ref <- as.Date("2026-11-17")
  targets <- daily_targets() |>
    dplyr::filter(variable == "oxygen") |>
    # BBBB stopped reporting five days ago; AAAA has a zero to log-transform.
    dplyr::filter(!(site_id == "BBBB" & datetime > as.POSIXct(ref - 5))) |>
    dplyr::mutate(observation = dplyr::if_else(dplyr::row_number() == 10, 0, observation))
  fc <- baseline_persistence_rw(targets, ref, horizon = 7,
                                transform = list(oxygen = "log"), n_members = 5)
  expect_equal(sort(unique(fc$datetime)), ref + 1:7)
  expect_equal(dplyr::n_distinct(fc$parameter), 5)
  expect_equal(nrow(fc), 2 * 7 * 5)
  expect_false(anyNA(fc$prediction))
})

test_that("the mean model gives a year of weekly forecasts", {
  skip_if_not_installed("fable")
  ref <- as.Date("2026-11-16")
  fc <- baseline_mean(weekly_targets(), ref, horizon = 365, n_members = 10)
  expect_equal(sort(unique(fc$datetime)), ref + 7 * 1:52)
  expect_equal(nrow(fc), 2 * 52 * 10)
})

test_that("run_baseline() returns a valid forecast in the standard format", {
  cfg <- test_config()
  vars <- dplyr::filter(target_variables(cfg), group == "Lakes")
  fc <- run_baseline(group_config(cfg, "Lakes")$baselines[[1]], daily_targets(), vars, cfg,
                     today = as.Date("2026-11-17"))
  expect_named(fc, c("project_id", "model_id", "datetime", "reference_datetime", "duration",
                     "site_id", "family", "parameter", "variable", "prediction"))
  expect_equal(unique(fc$reference_datetime), as.POSIXct("2026-11-17", tz = "UTC"))
  expect_equal(length(unique(fc$datetime)), 35)   # the variables' max_horizon
  expect_equal(nrow(validate_forecast(fc, cfg)), 0)
})

test_that("run_baseline() explains configuration mistakes", {
  cfg <- test_config()
  vars <- target_variables(cfg)
  expect_error(run_baseline(list(model_id = "x", method = "magic"), daily_targets(),
                            vars, cfg), "Unknown baseline method")
  # Lakes (P1D) and Birds (P1W) variables together have no single duration.
  expect_error(run_baseline(list(model_id = "x", method = "climatology"), daily_targets(),
                            vars, cfg), "one duration")
})

test_that("run_baselines() submits each baseline and carries on past failures", {
  skip_if_not_installed("fable")
  dir <- withr::local_tempdir()
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = dir)
  cfg <- test_config()
  targets_file <- file.path(dir, "lakes-targets.csv")
  readr::write_csv(daily_targets(Sys.Date()), targets_file)
  cfg$target_groups$Lakes$targets_file <- targets_file
  broken <- list(model_id = "broken", method = "magic", schedule = "daily")
  cfg$target_groups$Lakes$baselines[[3]] <- broken

  expect_error(suppressMessages(run_baselines(cfg, "Lakes", schedule = "daily")), "broken")
  submitted <- list.files(file.path(dir, "submissions", "submissions"))
  expect_setequal(submitted, paste0("lakes-", Sys.Date(), c("-climatology", "-persistenceRW"),
                                    ".csv.gz"))
  # Nothing is scheduled weekly for Lakes.
  expect_equal(nrow(suppressMessages(run_baselines(cfg, "Lakes", schedule = "weekly"))), 0)
})

test_that("submit_forecast() refuses an invalid forecast", {
  cfg <- test_config()
  fc <- dplyr::select(example_forecast(), -"family")
  expect_error(submit_forecast(fc, cfg, "lakes"), "not valid")
})

direct_cfg <- function() {
  cfg <- test_config()
  cfg$submissions$baselines_destination <- "forecasts_bucket"
  cfg
}

test_that("baselines can be written straight to the forecasts bucket", {
  skip_if_not_installed("score4cast")
  skip_if_not_installed("arrow")
  dir <- withr::local_tempdir()
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = dir)
  results <- NULL
  testthat::local_mocked_bindings(
    remote_connect = function(...) invisible(NULL),
    baseline_written = function(marker) FALSE,
    write_submission_results = function(cfg, rows) results <<- rows
  )
  fc <- example_forecast()
  fc$model_id <- "my-model"
  suppressMessages(submit_forecast(fc, direct_cfg(), "lakes"))

  written <- list.files(dir, recursive = TRUE)
  expect_true(any(grepl("forecasts/parquet/.*\\.parquet$", written)))
  expect_true(any(grepl("forecasts/summaries/.*\\.parquet$", written)))
  expect_true(any(grepl("forecasts/raw/T[0-9]+_lakes-2024-03-01-my-model\\.csv\\.gz$", written)))
  expect_true(any(grepl("baseline_records/lakes-2024-03-01-my-model\\.csv\\.gz\\.done$", written)))
  # Nothing goes to the submissions bucket.
  expect_false(any(grepl("^submissions/", written)))
  expect_equal(c(results$status, results$source, results$model_id),
               c("processed", "baseline", "my-model"))
})

test_that("a baseline already written is left alone", {
  dir <- withr::local_tempdir()
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = dir)
  testthat::local_mocked_bindings(
    remote_connect = function(...) invisible(NULL),
    baseline_written = function(marker) TRUE
  )
  expect_message(submit_forecast(example_forecast(), direct_cfg(), "lakes"),
                 "already written")
  expect_length(list.files(dir, recursive = TRUE), 0)
})

test_that("a baseline that cannot be processed fails and leaves no marker", {
  dir <- withr::local_tempdir()
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = dir)
  cfg <- direct_cfg()
  cfg$submissions$min_reference_date <- "2030-01-01"
  testthat::local_mocked_bindings(
    remote_connect = function(...) invisible(NULL),
    baseline_written = function(marker) FALSE,
    write_submission_results = function(cfg, rows) NULL
  )
  expect_error(suppressMessages(submit_forecast(example_forecast(), cfg, "lakes")),
               "skipped")
  expect_false(any(grepl("baseline_records", list.files(dir, recursive = TRUE))))
})

test_that("an unknown baselines_destination is a config error", {
  cfg <- test_config()
  cfg$submissions$baselines_destination <- "somewhere"
  problems <- config_problems(cfg)
  expect_match(problems$message[problems$key == "submissions$baselines_destination"],
               "must be one of")
})

# Step 6: the general mean, shared transforms, and baselines per position.

test_that("the mean with transform log1p is the v0.1 mean, draw for draw", {
  skip_if_not_installed("fable")
  ref <- as.Date("2026-11-16")
  set.seed(1)
  old <- baseline_mean_v0_1(weekly_targets(), ref, horizon = 365, n_members = 20)
  set.seed(1)
  new <- baseline_mean(weekly_targets(), ref, horizon = 365, transform = "log1p",
                       n_members = 20)
  expect_equal(nrow(new), nrow(old))
  key <- c("site_id", "variable", "datetime", "parameter")
  joined <- dplyr::inner_join(old, new, by = key, suffix = c("_old", "_new"))
  expect_equal(nrow(joined), nrow(old))
  expect_equal(joined$prediction_new, joined$prediction_old, tolerance = 1e-8)
})

test_that("the mean is untransformed by default, so values at or below -1 are fine", {
  skip_if_not_installed("fable")
  ref <- as.Date("2026-11-17")
  targets <- dplyr::mutate(daily_targets(), observation = observation - 400)   # all negative
  fc <- baseline_mean(targets, ref, horizon = 5, n_members = 10)
  expect_false(anyNA(fc$prediction))
  expect_equal(sort(unique(fc$datetime)), ref + 1:5)          # daily steps for daily series
  expect_lt(mean(fc$prediction), 0)
})

test_that("the mean can be a normal forecast, daily or weekly", {
  ref <- as.Date("2026-11-17")
  fc <- baseline_mean(daily_targets(), ref, horizon = 3, family = "normal")
  one <- dplyr::filter(fc, site_id == "AAAA", variable == "oxygen")
  history <- dplyr::filter(daily_targets(), site_id == "AAAA", variable == "oxygen")
  expect_equal(unique(one$family), "normal")
  expect_equal(unique(one$prediction[one$parameter == "mu"]), mean(history$observation))
  expect_equal(unique(one$prediction[one$parameter == "sigma"]), sd(history$observation))
  expect_equal(sort(unique(one$datetime)), ref + 1:3)
  weekly <- baseline_mean(weekly_targets(), as.Date("2026-11-16"), horizon = 21, family = "normal")
  expect_equal(sort(unique(weekly$datetime)), as.Date("2026-11-16") + c(7, 14, 21))
  expect_error(baseline_mean(daily_targets(), ref, 3, family = "normal", transform = "log"),
               "takes no")
})

test_that("a series with fewer than two observations gets no mean forecast", {
  ref <- as.Date("2026-11-17")
  short <- tibble::tibble(site_id = "CCCC", variable = "temperature",
                          datetime = as.POSIXct("2026-11-10", tz = "UTC"), observation = 3)
  fc <- baseline_mean(dplyr::bind_rows(daily_targets(), short), ref, 3, family = "normal")
  expect_false("CCCC" %in% fc$site_id)
  expect_equal(nrow(baseline_mean(short, ref, 3, family = "normal")), 0)
})

test_that("a transform is one value or a list by variable, and logs are floored", {
  expect_equal(transform_for("log", "anything"), "log")
  expect_equal(transform_for(list(chla = "log"), "chla"), "log")
  expect_equal(transform_for(list(chla = "log"), "temperature"), "none")
  floored <- floor_for_transform(tibble::tibble(how = c("log", "log1p", "none"),
                                                observation = c(0, -2, -5)), 1e-5)
  expect_equal(floored$observation, c(1e-5, 1e-5 - 1, -5))
})

test_that("baselines run per site, variable and position, and keep the positions", {
  cfg <- test_config()
  cfg$key_columns <- c("z", "z_ref")
  vars <- dplyr::filter(target_variables(cfg), group == "Lakes")
  at <- function(z, z_ref, shift) {
    dplyr::mutate(daily_targets(), z = z, z_ref = z_ref, observation = observation + shift)
  }
  targets <- dplyr::bind_rows(at(1, "depth_m", 0), at(5, "depth_m", 1000),
                              at(NA_real_, NA_character_, 5000))
  baseline <- list(model_id = "climatology", method = "climatology", schedule = "daily")
  fc <- run_baseline(baseline, targets, vars, cfg, today = as.Date("2026-11-17"))
  expect_equal(names(fc)[6:8], c("site_id", "z", "z_ref"))
  mu <- fc |>
    dplyr::filter(parameter == "mu", site_id == "AAAA", variable == "temperature") |>
    dplyr::summarise(mu = mean(prediction), .by = c("z", "z_ref"))
  expect_equal(nrow(mu), 3)                                  # one series per depth, and none
  expect_gt(mu$mu[mu$z %in% 5], mu$mu[mu$z %in% 1] + 900)    # each from its own observations
  expect_gt(mu$mu[is.na(mu$z)], 4000)
  expect_true(all(is.na(fc$z_ref[is.na(fc$z)])))
  expect_equal(sum(validate_forecast(fc, cfg)$severity == "error"), 0)

  skip_if_not_installed("fable")
  rw <- run_baseline(list(model_id = "persistenceRW", method = "persistence_rw",
                          args = list(n_members = 5, horizon = 3)),
                     targets, vars, cfg, today = as.Date("2026-11-17"))
  expect_equal(nrow(dplyr::distinct(rw, site_id, variable, z, z_ref)), 2 * 2 * 3)
})

test_that("several rows on one day are averaged before the random walk and the mean", {
  skip_if_not_installed("fable")
  ref <- as.Date("2026-11-17")
  targets <- daily_targets() |> dplyr::filter(variable == "oxygen")
  # The same day again, at two times within it (as VERA's CTD casts were).
  twice <- dplyr::bind_rows(targets, dplyr::mutate(targets, datetime = datetime + 3600 * 14,
                                                    observation = observation + 1))
  fc <- baseline_persistence_rw(twice, ref, horizon = 3, n_members = 3)
  expect_equal(nrow(fc), 2 * 3 * 3)
  fc <- baseline_mean(twice, ref, horizon = 3, n_members = 3)
  expect_equal(sort(unique(fc$datetime)), ref + 1:3)
})

test_that("a baseline for a past date sees only the observations before it", {
  skip_if_not_installed("fable")
  cfg <- test_config()
  vars <- dplyr::filter(target_variables(cfg), variable == "oxygen")
  targets <- daily_targets() |> dplyr::filter(variable == "oxygen")
  ref <- as.Date("2026-11-10")
  later <- dplyr::filter(targets, as.Date(datetime) >= ref)
  expect_gt(nrow(later), 0)
  # Later observations far off: if they were seen, the walk would start near 1000.
  targets <- dplyr::mutate(targets, observation = dplyr::if_else(as.Date(datetime) >= ref, 1000,
                                                                  observation))
  rw <- list(model_id = "persistenceRW", method = "persistence_rw", args = list(n_members = 5))
  fc <- run_baseline(rw, targets, vars, cfg, today = ref)
  expect_equal(min(as.Date(fc$datetime)), ref + 1)
  expect_lt(max(fc$prediction), 500)
})
