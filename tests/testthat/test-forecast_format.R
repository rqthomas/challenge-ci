test_that("file names parse, including model ids with dashes and prefixes", {
  info <- parse_submission_filename(c(
    "aquatics-2024-03-01-my-model.csv.gz",
    "folder/ticks-2025-01-06-tg_arima.csv",
    "phenology-2024-03-01-m.nc"
  ))
  expect_equal(info$theme, c("aquatics", "ticks", "phenology"))
  expect_equal(info$model_id, c("my-model", "tg_arima", "m"))
  expect_equal(info$extension, c("csv.gz", "csv", "nc"))
  expect_equal(format(info$reference_datetime[2]), "2025-01-06")
})

test_that("bad file names and impossible dates give NA", {
  info <- parse_submission_filename(c("notes.txt", "a-2024-02-30-m.csv",
                                      "a-2024-03-01-m.xlsx"))
  expect_true(all(is.na(info$model_id)))
  expect_true(all(is.na(info$reference_datetime)))
})

test_that("a good forecast has no problems", {
  expect_equal(nrow(validate_forecast(example_forecast(), test_config())), 0)
  expect_equal(nrow(validate_forecast(example_forecast(family = "sample"),
                                      test_config())), 0)
})

test_that("format errors make a forecast invalid", {
  cfg <- test_config()
  errors <- function(fc) {
    p <- validate_forecast(fc, cfg)
    p$message[p$severity == "error"]
  }
  fc <- example_forecast()
  expect_match(errors(fc[0, ]), "no rows", all = FALSE)
  expect_match(errors(dplyr::mutate(fc, model_id = c("a", rep("b", nrow(fc) - 1)))),
               "more than one model_id")
  expect_match(errors(dplyr::mutate(fc, model_id = NA)), "model_id is NA")
  expect_match(errors(dplyr::select(fc, -"prediction")), "prediction")
  expect_match(errors(dplyr::mutate(fc, prediction = "high")), "not numeric")
  expect_match(errors(dplyr::rename(fc, ensemble = "parameter")), "ensemble")
  expect_match(errors(dplyr::select(fc, -"family")), "family")
  expect_match(errors(dplyr::select(fc, -"parameter")), "parameter")
  expect_match(errors(dplyr::mutate(fc, family = c("normal", rep("sample", nrow(fc) - 1)))),
               "more than one family")
  expect_match(errors(dplyr::mutate(fc, datetime = "soon")), "datetime")
  expect_match(errors(dplyr::select(fc, -"reference_datetime")), "reference_datetime")

  big <- tidyr::expand_grid(dplyr::distinct(dplyr::select(fc, -"parameter", -"prediction")),
                            parameter = as.character(1:501)) |>
    dplyr::mutate(family = "sample", prediction = 1)
  expect_match(errors(big), "500")
})

test_that("the columns that identify a row are required", {
  cfg <- test_config()
  fc <- example_forecast()
  errors <- function(fc, legacy = FALSE) {
    p <- validate_forecast(fc, cfg, legacy = legacy)
    p$message[p$severity == "error"]
  }
  expect_match(errors(dplyr::select(fc, -"model_id")), "model_id")
  expect_match(errors(dplyr::select(fc, -"duration")), "duration")
  expect_match(errors(dplyr::select(fc, -"site_id")), "site_id")
  expect_match(errors(dplyr::rename(fc, start_time = "reference_datetime")), "reference_datetime")
  # The project_id label is optional.
  expect_length(errors(dplyr::select(fc, -"project_id")), 0)
})

test_that("the old format is accepted with warnings when asked for", {
  cfg <- test_config()
  warnings <- function(fc) {
    p <- validate_forecast(fc, cfg, legacy = TRUE)
    expect_false(any(p$severity == "error"))
    p$message
  }
  fc <- example_forecast()
  expect_match(warnings(dplyr::select(fc, -"model_id")), "file name")
  expect_match(warnings(dplyr::select(fc, -"duration")), "duration")
  expect_match(warnings(dplyr::rename(fc, start_time = "reference_datetime")), "start_time")
  expect_match(warnings(dplyr::select(fc, -"site_id")), "site_id")
  expect_length(warnings(dplyr::mutate(fc, duration = "PT30")), 0)
})

test_that("other recoverable problems are warnings", {
  cfg <- test_config()
  warnings <- function(fc) {
    p <- validate_forecast(fc, cfg)
    expect_false(any(p$severity == "error"))
    p$message
  }
  fc <- example_forecast()
  expect_match(warnings(dplyr::mutate(fc, variable = "salinity")), "salinity")
  expect_match(warnings(dplyr::mutate(fc, duration = "P1M")), "P1M")
})

test_that("legacy standardize_forecast() fills in and fixes columns", {
  cfg <- test_config()
  pub <- as.POSIXct("2024-03-02 10:11:12.7", tz = "UTC")
  fc <- example_forecast(family = "sample") |>
    dplyr::mutate(family = "ensemble", model_id = "null", project_id = NULL) |>
    dplyr::select(-"duration", -"reference_datetime")
  out <- standardize_forecast(fc, cfg, example_file_info(), pub_datetime = pub, legacy = TRUE)

  expect_equal(unique(out$duration), "P1D")        # from the config
  expect_equal(unique(out$family), "sample")
  expect_equal(unique(out$model_id), "my-model")   # from the file name
  expect_equal(unique(out$reference_date), as.Date("2024-03-01"))
  expect_equal(unique(out$project_id), "testcast")
  expect_equal(unique(out$pub_datetime), as.POSIXct("2024-03-02 10:11:12", tz = "UTC"))
  expect_type(out$parameter, "character")
})

test_that("standardize_forecast() fixes the old PT30 spelling", {
  fc <- dplyr::mutate(example_forecast(), duration = "PT30")
  out <- standardize_forecast(fc, test_config(), example_file_info(), legacy = TRUE)
  expect_equal(unique(out$duration), "PT30M")
})

test_that("rows before the reference date or beyond the horizon are dropped", {
  cfg <- test_config()   # temperature: P1D, max_horizon 35
  fc <- example_forecast(n_days = 1) |>
    dplyr::select(-"datetime") |>
    tidyr::expand_grid(datetime = as.POSIXct("2024-03-01", tz = "UTC") +
                         c(-1, 0, 35, 35.5, 36) * 86400)
  expect_message(out <- standardize_forecast(fc, cfg, example_file_info()), "Dropped")
  horizons <- as.numeric(difftime(unique(out$datetime), as.POSIXct("2024-03-01", tz = "UTC"),
                                  units = "days"))
  expect_equal(sort(horizons), c(0, 35))

  # A weekly variable with a long horizon keeps rows a daily one would drop.
  weekly <- dplyr::mutate(fc, variable = "richness", duration = "P1W")
  out <- suppressMessages(standardize_forecast(weekly, cfg, example_file_info()))
  expect_equal(length(unique(out$datetime)), 4)

  # Variables not in the config get 35 days.
  other <- dplyr::mutate(fc, variable = "salinity")
  out <- suppressMessages(standardize_forecast(other, cfg, example_file_info()))
  expect_equal(length(unique(out$datetime)), 2)
})

test_that("each submission writes its own parquet files", {
  dir <- withr::local_tempdir()
  out <- file.path(dir, "nested", "parquet")
  fc <- standardize_forecast(example_forecast(), test_config(), example_file_info())
  write_forecast_parquet(fc, out, "sub_a")
  write_forecast_parquet(fc, out, "sub_b")
  write_forecast_parquet(fc, out, "sub_a")   # reprocessing replaces its own file
  files <- list.files(out, recursive = TRUE)
  expect_equal(basename(files), c("sub_a_0.parquet", "sub_b_0.parquet"))
  expect_match(files[1], paste0("project_id=testcast/duration=P1D/variable=temperature/",
                                "model_id=my-model/reference_date=2024-03-01"))
})

test_that("summaries have one row per forecast row", {
  skip_if_not_installed("score4cast")
  fc <- standardize_forecast(example_forecast(), test_config(), example_file_info())
  s <- summarize_submission(fc)
  expect_equal(nrow(s), nrow(fc) / 2)
  expect_equal(unique(s$mean), 10)
  expected <- c("median", "sd", "quantile02.5", "quantile97.5", "reference_date")
  expect_true(all(expected %in% names(s)))
})

test_that("filter_forecast_rows() keeps only this challenge's rows", {
  cfg <- test_config()
  rules <- submission_rules(cfg)
  # Lakes sites are AAAA and BBBB; the richness (P1W) sites are BBBB and CCCC.
  expect_setequal(paste(rules$valid$variable, rules$valid$duration, rules$valid$site_id),
                  c(paste("temperature P1D", c("AAAA", "BBBB")),
                    paste("oxygen P1D", c("AAAA", "BBBB")),
                    paste("richness P1W", c("BBBB", "CCCC"))))

  row <- function(...) {
    dplyr::mutate(example_forecast(n_days = 1, family = "sample")[1, ], ...)
  }
  fc <- dplyr::bind_rows(
    row(),                                            # kept
    row(site_id = "CCCC"),                            # not a lakes site
    row(variable = "salinity"),                       # not forecast here
    row(duration = "PT1H"),                           # variable, not this duration
    row(project_id = "other"),                        # labelled for another challenge
    row(project_id = NA),                             # unlabelled: kept
    row(variable = "richness", duration = "P1W", site_id = "CCCC")  # birds site: kept
  )
  out <- filter_forecast_rows(fc, cfg, rules)
  expect_equal(nrow(out$forecast), 3)
  expect_equal(sort(out$dropped$n), c(1, 1, 2))
  expect_match(describe_dropped(out$dropped), "dropped 4 rows")
  expect_equal(describe_dropped(out$dropped[0, ]), "")

  # The same site can sit in the challenge for one variable and not another.
  expect_equal(nrow(filter_forecast_rows(row(variable = "richness", duration = "P1W",
                                             site_id = "AAAA"), cfg, rules)$forecast), 0)

  cfg$submissions$min_reference_date <- "2024-04-01"
  early <- filter_forecast_rows(row(), cfg, submission_rules(cfg))
  expect_equal(nrow(early$forecast), 0)
  expect_match(early$dropped$reason, "before 2024-04-01")
})

test_that("ensemble summaries from DuckDB equal score4cast's", {
  skip_if_not_installed("score4cast")
  set.seed(42)
  ens <- tidyr::expand_grid(site_id = c("AAAA", "BBBB"), z = c(1, 5),
                            datetime = as.POSIXct("2024-03-02", tz = "UTC") + 86400 * 0:2,
                            parameter = as.character(1:31)) |>
    dplyr::mutate(z_ref = "depth_m", variable = "temperature", family = "ensemble",
                  prediction = stats::rnorm(dplyr::n(), 10 + z), model_id = "m",
                  reference_datetime = as.POSIXct("2024-03-01", tz = "UTC"),
                  pub_datetime = as.POSIXct("2024-03-01 12:00", tz = "UTC"),
                  reference_date = as.Date("2024-03-01"), duration = "P1D", project_id = "p")
  ens <- dplyr::bind_rows(ens, dplyr::mutate(ens[1, ], prediction = 99))   # a duplicated member
  norm <- dplyr::filter(ens, parameter %in% c("1", "2")) |>
    dplyr::mutate(family = "normal", parameter = ifelse(parameter == "1", "mu", "sigma"),
                  prediction = ifelse(parameter == "mu", 3, 1), variable = "oxygen")
  fc <- dplyr::bind_rows(ens, norm)

  ours <- summarize_submission(fc)
  reference <- fc |>
    dplyr::mutate(family = ifelse(family == "ensemble", "sample", family)) |>
    dplyr::summarise(prediction = mean(prediction),
                     .by = c(site_id, z, z_ref, datetime, reference_datetime, family, duration,
                             model_id, parameter, pub_datetime, reference_date, variable,
                             project_id)) |>
    score4cast::summarize_forecast(extra_groups = c("duration", "project_id", "z", "z_ref"))
  key <- c("site_id", "z", "z_ref", "datetime", "variable", "family")
  joined <- dplyr::inner_join(ours, reference, by = key, suffix = c("", "_ref"))
  expect_equal(nrow(ours), nrow(reference))
  expect_equal(nrow(joined), nrow(reference))
  for (col in c("mean", "median", "sd", "quantile97.5", "quantile02.5", "quantile90", "quantile10")) {
    expect_equal(joined[[col]], joined[[paste0(col, "_ref")]], tolerance = 1e-9, info = col)
  }
  expect_setequal(names(ours), c(names(reference), "reference_date"))
})

# A quantile forecast: the hubs' 23 levels of a normal(10, 1) at each site and day.
quantile_example <- function(levels = c(0.01, 0.025, seq(0.05, 0.95, by = 0.05), 0.975, 0.99)) {
  fc <- example_forecast(family = "sample")
  fc <- dplyr::distinct(dplyr::select(fc, -"parameter", -"prediction"))
  fc <- tidyr::crossing(fc, level = levels)
  dplyr::mutate(fc, family = "quantile", parameter = as.character(.data$level),
                prediction = stats::qnorm(.data$level, 10, 1), level = NULL)
}

test_that("a valid quantile forecast has no problems", {
  local_mocked_bindings(score4cast_scores_quantiles = function() TRUE)
  expect_equal(nrow(validate_forecast(quantile_example(), test_config())), 0)
  # Nine levels, 0.1 to 0.9, is the default minimum.
  expect_equal(nrow(validate_forecast(quantile_example(seq(0.1, 0.9, by = 0.1)), test_config())), 0)
})

test_that("quantile forecasts with bad levels are invalid", {
  local_mocked_bindings(score4cast_scores_quantiles = function() TRUE)
  cfg <- test_config()
  errors <- function(fc, cfg = test_config()) {
    p <- validate_forecast(fc, cfg)
    p$message[p$severity == "error"]
  }
  fc <- quantile_example()
  bad <- fc
  bad$parameter[1] <- "mu"
  expect_match(errors(bad), "must be numbers between 0 and 1.*'mu'")
  bad$parameter[1] <- "1"
  expect_match(errors(bad), "must be numbers between 0 and 1.*'1'")
  # A level twice (written differently).
  bad <- fc
  bad$parameter[bad$parameter == "0.05"] <- "0.050"
  bad$parameter[bad$parameter == "0.1"] <- "0.05"
  expect_match(errors(bad), "a quantile level given more than once, in 6 forecasts")
  # Too few levels.
  expect_match(errors(quantile_example(c(0.05, 0.5, 0.95))),
               "fewer than 9 quantile levels .*, in 6 forecasts")
  # No median.
  no_median <- quantile_example(c(0.01, 0.025, 0.05, 0.1, 0.2, 0.3, 0.7, 0.8, 0.9, 0.95, 0.975))
  expect_match(errors(no_median), "required quantile level\\(s\\) 0.5 missing, in 6 forecasts")
  # Crossing quantiles in one forecast.
  bad <- fc
  bad$prediction[bad$site_id == "AAAA" & bad$datetime == min(bad$datetime) & bad$parameter == "0.99"] <- 0
  expect_match(errors(bad), "values that decrease as the quantile level increases, in 1 forecast$")
  # The challenge's own rules.
  cfg$submissions$quantiles <- list(min_levels = 25, required_levels = list(0.5, 0.025))
  expect_match(errors(fc, cfg), "fewer than 25 quantile levels")
  cfg$submissions$quantiles <- list(min_levels = 3, required_levels = list(0.5, 0.3))
  expect_match(errors(quantile_example(c(0.1, 0.5, 0.9)), cfg), "required quantile level\\(s\\) 0.5, 0.3 missing")
})

test_that("each depth is its own quantile forecast", {
  local_mocked_bindings(score4cast_scores_quantiles = function() TRUE)
  fc <- dplyr::bind_rows(dplyr::mutate(quantile_example(), z = 1),
                         dplyr::mutate(quantile_example(), z = 5))
  p <- validate_forecast(fc, test_config())
  expect_false(any(grepl("more than once", p$message)))
})

test_that("quantile forecasts are refused when score4cast cannot score them", {
  local_mocked_bindings(score4cast_scores_quantiles = function() FALSE)
  p <- validate_forecast(quantile_example(), test_config())
  expect_match(p$message, "cannot score quantile forecasts yet")
})

test_that("quantile forecasts are summarised and scored by score4cast", {
  skip_if_not(score4cast_scores_quantiles(), "the installed score4cast predates the quantile family")
  fc <- standardize_forecast(quantile_example(), test_config(), example_file_info())
  s <- summarize_submission(fc)
  expect_equal(nrow(s), 6)
  expect_equal(s$median, rep(10, 6))
  expect_equal(s$mean, rep(10, 6), tolerance = 1e-6)
  expect_equal(s$quantile97.5, rep(stats::qnorm(0.975, 10, 1), 6))
  scored <- score_rows(dplyr::mutate(fc, observation = 10.5))
  expect_equal(nrow(scored), 6)
  expect_equal(unname(scored$crps), rep(scoringRules::crps_norm(10.5, 10, 1), 6), tolerance = 0.01)
  expect_true(all(is.na(scored$logs)))
})
