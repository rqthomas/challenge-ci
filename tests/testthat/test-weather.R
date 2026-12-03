weather_cfg <- function() {
  cfg <- test_config()
  cfg$supporting_data_bucket <- "test-bucket/supporting"
  cfg$weather <- list(sites = c("AAAA"), variables = c("temperature_2m", "wind_u_10m"))
  cfg
}

fake_hourly <- function(mode, sites, date, extra, variables) {
  if (mode == "forecast") {
    if (as.Date(date) >= as.Date("2026-12-05")) return(NULL)     # not complete yet
    hours <- as.POSIXct(format(date), tz = "UTC") + 3600 * 1:3
    tidyr::expand_grid(site_id = sites$site_id, ensemble_member = 0:1, datetime = hours) |>
      dplyr::mutate(latitude = 37.25, longitude = -79.75, init_date = format(date),
                    temperature_2m = 10, wind_u_10m = 1)
  } else {
    days <- as.numeric(extra[2])
    start <- as.POSIXct(format(as.Date(date) - days + 1), tz = "UTC")
    hours <- seq(start, start + 86400 * days - 3600, by = "hour")
    tidyr::expand_grid(site_id = sites$site_id, datetime = hours) |>
      dplyr::mutate(latitude = 37.25, longitude = -79.75, temperature_2m = 5, wind_u_10m = 2)
  }
}

test_that("the weather block is checked and has defaults", {
  cfg <- weather_cfg()
  expect_length(weather_problems(cfg), 0)
  expect_equal(weather_settings(cfg)$forecast_name, "gefs-forecast")
  expect_length(weather_settings(test_config())$variables, 9)
  cfg$weather$sites <- NULL
  cfg$weather$horizon <- 0
  p <- weather_problems(cfg)
  expect_true(any(grepl("sites", p)) && any(grepl("horizon", p)))
})

test_that("forecast runs are published one partition each, skipping published and unfinished runs", {
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = withr::local_tempdir())
  cfg <- weather_cfg()
  local_mocked_bindings(gefs_hourly = fake_hourly, remote_connect = function(...) invisible(),
                        remote_exists = function(...) FALSE,
                        read_sites = function(...) tibble::tibble(site_id = c("AAAA", "BBBB"), latitude = 1, longitude = 2))
  runs <- as.Date(c("2026-12-03", "2026-12-04", "2026-12-05"))
  expect_message(written <- publish_gefs_forecasts(cfg, runs), "not complete")
  expect_equal(written, runs[1:2])
  part <- read_supporting_partition(cfg, "gefs-forecast", "PT1H", "reference_date", "2026-12-03")
  expect_named(part, c("site_id", "latitude", "longitude", "reference_datetime", "datetime", "family",
                       "parameter", "variable", "prediction"))
  expect_equal(nrow(part), 1 * 2 * 3 * 2)    # site x members x hours x variables
  expect_equal(unique(part$family), "ensemble")
  # Published runs are not made again.
  expect_length(publish_gefs_forecasts(cfg, runs[1:2]), 0)
})

test_that("the analysis is merged into its year, overlap rows replaced, and checked for gaps", {
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = withr::local_tempdir())
  cfg <- weather_cfg()
  local_mocked_bindings(gefs_hourly = fake_hourly, remote_connect = function(...) invisible(),
                        remote_exists = function(...) FALSE,
                        read_sites = function(...) tibble::tibble(site_id = "AAAA", latitude = 1, longitude = 2))
  publish_gefs_analysis(cfg, from = as.Date("2025-12-30"), to = as.Date("2026-01-02"))
  y25 <- read_supporting_partition(cfg, "gefs-analysis", "PT1H", "year", 2025)
  y26 <- read_supporting_partition(cfg, "gefs-analysis", "PT1H", "year", 2026)
  expect_equal(nrow(y25), 2 * 24 * 2)       # 30 and 31 December
  expect_equal(nrow(y26), 2 * 24 * 2)
  expect_equal(unique(y26$parameter), 0L)
  expect_false("reference_datetime" %in% names(y26))
  # Rebuilding the same days replaces rows instead of adding to them.
  publish_gefs_analysis(cfg, from = as.Date("2026-01-01"), to = as.Date("2026-01-02"))
  expect_equal(nrow(read_supporting_partition(cfg, "gefs-analysis", "PT1H", "year", 2026)), 96)
  # A gap is an error.
  rows <- y26[!(y26$datetime == as.POSIXct("2026-01-01 05:00", tz = "UTC")), ]
  expect_length(analysis_gaps(rows), 2)
})

test_that("the daily analysis update reads the year back and continues it", {
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = withr::local_tempdir())
  cfg <- weather_cfg()
  cfg$weather$overlap_days <- 2
  calls <- list()
  record <- function(mode, sites, date, extra, variables) {
    calls[[length(calls) + 1]] <<- list(date = as.Date(date), days = as.numeric(extra[2]))
    fake_hourly(mode, sites, date, extra, variables)
  }
  local_mocked_bindings(gefs_hourly = record, remote_connect = function(...) invisible(),
                        remote_exists = function(...) FALSE,
                        read_sites = function(...) tibble::tibble(site_id = "AAAA", latitude = 1, longitude = 2))
  local_mocked_bindings(Sys.Date = function() as.Date("2026-03-10"), .package = "base")
  publish_gefs_analysis(cfg)                      # nothing yet: from 1 January (less the overlap)
  publish_gefs_analysis(cfg)                      # again: from the last day less the overlap
  expect_equal(calls[[2]]$date, as.Date("2026-03-09"))
  expect_equal(calls[[2]]$days, 3)                # 7, 8 and 9 March
  y <- read_supporting_partition(cfg, "gefs-analysis", "PT1H", "year", 2026)
  expect_equal(max(y$datetime), as.POSIXct("2026-03-09 23:00", tz = "UTC"))
  expect_length(analysis_gaps(y), 0)
})

test_that("kind runs one product, and the stage reads it before the dates", {
  calls <- character()
  local_mocked_bindings(
    weather_problems = function(cfg) character(),
    publish_gefs_forecasts = function(cfg, runs = NULL) {
      calls <<- c(calls, if (is.null(runs)) "forecast daily" else paste("forecast", length(runs), format(min(runs))))
    },
    publish_gefs_analysis = function(cfg, from = NULL, to = NULL) {
      calls <<- c(calls, paste("analysis", from %||% "daily", to %||% "yesterday"))
    }
  )
  cfg <- weather_cfg()
  run_weather(cfg, "2021-01-01", "2021-01-10", kind = "analysis")
  expect_equal(calls, "analysis 2021-01-01 2021-01-10")
  calls <- character()
  run_weather(cfg, "2021-01-01", "2021-01-10", kind = "forecast")
  expect_equal(calls, "forecast 10 2021-01-01")
  calls <- character()
  run_weather(cfg)
  expect_equal(calls, c("forecast daily", "analysis daily yesterday"))
  expect_error(run_weather(cfg, kind = "both-ish"))

  local_mocked_bindings(read_config = function(...) cfg)
  calls <- character()
  stage_runners$weather(c("analysis", "2015-01-01"))
  expect_equal(calls, "analysis 2015-01-01 yesterday")
  calls <- character()
  stage_runners$weather(c("2021-01-01", "2021-01-02"))
  expect_equal(calls, c("forecast 2 2021-01-01", "analysis 2021-01-01 2021-01-02"))
})

test_that("published rows use gefs4cast's names and units, winds the right way round", {
  wide <- tibble::tibble(site_id = "AAAA", latitude = 37.25, longitude = -79.75,
                         ensemble_member = 3L,
                         datetime = as.POSIXct("2026-12-01 00:00", tz = "UTC"),
                         temperature_2m = 10, relative_humidity_2m = 80,
                         total_cloud_cover_atmosphere = 50, wind_u_10m = 2, wind_v_10m = -1,
                         some_other = 7)
  vars <- c("temperature_2m", "relative_humidity_2m", "total_cloud_cover_atmosphere",
            "wind_u_10m", "wind_v_10m", "some_other")
  long <- weather_long(wide, vars, reference = as.POSIXct("2026-12-01", tz = "UTC"))
  got <- stats::setNames(long$prediction, long$variable)
  expect_equal(got[["air_temperature"]], 283.15)
  expect_equal(got[["relative_humidity"]], 0.8)
  expect_equal(got[["cloud_area_fraction"]], 0.5)
  expect_equal(got[["eastward_wind"]], 2)
  expect_equal(got[["northward_wind"]], -1)
  expect_equal(got[["some_other"]], 7)
  expect_type(long$parameter, "double")
  expect_equal(unique(long$parameter), 3)
})

test_that("short gaps in the analysis are filled, long ones still fail", {
  hours <- as.POSIXct("2019-10-19 00:00", tz = "UTC") + 3600 * 0:23
  rows <- tibble::tibble(site_id = "AAAA", latitude = 37.25, longitude = -79.75, datetime = hours,
                         family = "ensemble", parameter = 0, variable = "cloud_area_fraction",
                         prediction = seq(0, 1, length.out = 24))
  gappy <- rows[-(2:7), ]                               # 01-06 UTC missing, as in the dataset
  filled <- fill_analysis_gaps(gappy, 12)
  expect_equal(filled$datetime, hours)
  expect_equal(filled$prediction, rows$prediction)      # linear in time here
  expect_length(analysis_gaps(filled), 0)
  expect_equal(fill_analysis_gaps(gappy, 0), gappy)
  expect_length(analysis_gaps(fill_analysis_gaps(gappy, 5)), 1)
  cfg <- weather_cfg()
  cfg$weather$fill_gap_hours <- -1
  expect_match(weather_problems(cfg), "fill_gap_hours", all = FALSE)
})

test_that("merging drops old names and warns about a variable missing for a year", {
  cfg <- weather_cfg()
  s <- weather_settings(cfg)                    # temperature_2m and wind_u_10m
  hours <- as.POSIXct("2019-01-01 00:00", tz = "UTC") + 3600 * 0:3
  base <- tibble::tibble(site_id = "AAAA", latitude = 37.25, longitude = -79.75,
                         datetime = hours, family = "ensemble", parameter = 0)
  old <- dplyr::mutate(base, variable = "temperature_2m", prediction = 10)   # the old name
  new <- dplyr::mutate(base, variable = "air_temperature", prediction = 283.15)
  written <- NULL
  local_mocked_bindings(
    read_supporting_partition = function(...) old,
    write_supporting_partitions = function(data, ...) written <<- data
  )
  expect_warning(merge_analysis_year(cfg, s, 2019, new), "eastward_wind")
  expect_equal(sort(unique(written$variable)), "air_temperature")
  expect_equal(nrow(written), 4)
})
