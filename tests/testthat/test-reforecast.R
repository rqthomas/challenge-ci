# Reforecasts: the config, the train/eval split, the packages, intake, scoring and the summary.

daily_rows <- function(from = "2024-01-01", days = 60, variable = "temperature", site = "AAAA",
                       value = function(i) 10 + sin(i / 5)) {
  i <- seq_len(days) - 1
  tibble::tibble(project_id = "testcast", site_id = site,
                 datetime = as.POSIXct(from, tz = "UTC") + 86400 * i, duration = "P1D",
                 variable = variable, observation = value(i))
}

reforecast_cfg <- function(...) {
  cfg <- test_config()
  cfg$target_groups$Lakes$group_vars$temperature$latency_days <- 1
  cfg$target_groups$Lakes$group_vars$oxygen$latency_days <- 1
  entry <- list(
    id = "lakes-v1", group = "Lakes", variables = list("temperature"), sites = list("AAAA"),
    reference_dates = list("2024-02-01", "2024-02-08"), horizon = 5,
    references = list("climatology")
  )
  # Each setting replaces the default whole (modifyList() would merge unnamed lists).
  changes <- list(...)
  for (name in names(changes)) entry[name] <- list(changes[[name]])
  cfg$reforecasts <- list(entry)
  cfg
}

test_that("reference dates come from a list or a rule", {
  expect_equal(reforecast_reference_dates(list("2024-01-08", "2024-01-01")),
               as.Date(c("2024-01-01", "2024-01-08")))
  expect_equal(reforecast_reference_dates(list(from = "2024-01-01", to = "2024-01-29", every = "P14D")),
               as.Date(c("2024-01-01", "2024-01-15", "2024-01-29")))
  expect_length(reforecast_reference_dates(list(from = "2024-01-01", to = "2024-12-31", every = "P1W")), 53)
})

test_that("the sets are read with their defaults", {
  set <- reforecast_sets(reforecast_cfg())[["lakes-v1"]]
  expect_equal(set$reference_dates, as.Date(c("2024-02-01", "2024-02-08")))
  expect_equal(set$as_of, "latency")
  expect_equal(set$references, "climatology")
  expect_equal(reforecast_latency_days(reforecast_cfg(), set), c(temperature = 1))
  defaults <- reforecast_sets(reforecast_cfg(variables = NULL, references = NULL,
                                             horizon = NULL))[[1]]
  expect_equal(defaults$variables, c("temperature", "oxygen"))
  expect_equal(defaults$references, c("climatology", "persistenceRW"))
  expect_equal(defaults$horizon, 35)
})

test_that("the config check reports wrong reforecast settings", {
  expect_length(reforecast_problems(reforecast_cfg()), 0)
  expect_equal(nrow(dplyr::filter(config_problems(reforecast_cfg()), grepl("reforecast", .data$key))),
               0)
  bad <- function(...) names(reforecast_problems(reforecast_cfg(...)))
  expect_true("reforecasts$lakes-v1$variables" %in% bad(variables = list("salinity")))
  expect_true("reforecasts$lakes-v1$horizon" %in% bad(horizon = 99))
  expect_true("reforecasts$lakes-v1$as_of" %in% bad(as_of = "magic"))
  expect_true("reforecasts$lakes-v1$truth_as_of" %in% bad(truth_as_of = "soon"))
  expect_true("reforecasts$lakes-v1$reference_dates" %in% bad(reference_dates = NULL))
  no_latency <- reforecast_cfg()
  no_latency$target_groups$Lakes$group_vars$temperature$latency_days <- NULL
  expect_match(reforecast_problems(no_latency)[["reforecasts$lakes-v1$as_of"]], "latency_days")
  twice <- reforecast_cfg()
  twice$reforecasts <- c(twice$reforecasts, twice$reforecasts)
  expect_match(reforecast_problems(twice)[["reforecasts$lakes-v1"]], "twice")
})

test_that("the split keeps only what was published by the reference date, and scores what follows", {
  rows <- daily_rows("2024-01-01", 20)
  s <- reforecast_split(rows, rows, as.Date("2024-01-10"), horizon = 3, latency_days = 1)
  # The day of 2024-01-08 ends at 01-09 00:00, published a day later: the last one known.
  expect_equal(max(s$train$datetime), as.POSIXct("2024-01-08", tz = "UTC"))
  expect_equal(range(s$eval$datetime), as.POSIXct(c("2024-01-10", "2024-01-13"), tz = "UTC"))
  # Without latency the day before the reference date is known; never the reference date's own day.
  s0 <- reforecast_split(rows, rows, as.Date("2024-01-10"), horizon = 3, latency_days = 0)
  expect_equal(max(s0$train$datetime), as.POSIXct("2024-01-09", tz = "UTC"))
  # A weekly observation straddling the reference date is in neither file.
  weekly <- tibble::tibble(datetime = as.POSIXct(c("2024-01-01", "2024-01-08", "2024-01-15"),
                                                 tz = "UTC"),
                           duration = "P1W", variable = "v", observation = 1:3)
  w <- reforecast_split(weekly, weekly, as.Date("2024-01-11"), horizon = 14, latency_days = 0)
  expect_equal(w$train$observation, 1)
  expect_equal(w$eval$observation, 3)
  # Latency by variable, and a first training date.
  both <- dplyr::bind_rows(rows, daily_rows("2024-01-01", 20, variable = "oxygen"))
  by_var <- reforecast_split(both, both, as.Date("2024-01-10"), 3,
                             latency_days = c(temperature = 1, oxygen = 3),
                             train_from = as.Date("2024-01-03"))
  last <- tapply(by_var$train$datetime, by_var$train$variable, max)
  expect_equal(as.POSIXct(last[["oxygen"]], tz = "UTC", origin = "1970-01-01"),
               as.POSIXct("2024-01-06", tz = "UTC"))
  expect_equal(min(by_var$train$datetime), as.POSIXct("2024-01-03", tz = "UTC"))
  # Missing observations are in neither.
  rows$observation[rows$datetime == as.POSIXct("2024-01-11", tz = "UTC")] <- NA
  expect_false(as.POSIXct("2024-01-11", tz = "UTC") %in%
                 reforecast_split(rows, rows, as.Date("2024-01-10"), 3, 1)$eval$datetime)
})

test_that("addresses are in trees of their own", {
  cfg <- reforecast_cfg()
  url <- reforecast_url(cfg, "lakes-v1", "train", as.Date("2024-02-01"))
  expect_match(url, "targets-reforecast/project_id=testcast/reforecast_id=lakes-v1/train/reference_date=2024-02-01/part-0.parquet$")
  expect_match(reforecast_url(cfg, "lakes-v1", "manifest", as.Date("2024-02-01")),
               "manifest/reference_date=2024-02-01.json$")
  expect_match(reforecast_results_uri(cfg, "lakes-v1", "scores", "m", as.Date("2024-02-01")),
               "^main/test-bucket/challenges/scores-reforecast/project_id=testcast/reforecast_id=lakes-v1/model_id=m/reference_date=2024-02-01$")
})

test_that("a repository's files are split into real-time and reforecast streams", {
  tree <- tibble::tibble(
    path = c("forecasts/a.csv", "reforecasts/lakes-v1/o1.csv", "reforecasts/x.csv",
             "elsewhere/b.csv"),
    type = "blob", sha = c("1", "2", "3", "4"))
  models <- tibble::tibble(model_id = "m", path = "forecasts/", reforecast_path = "reforecasts/")
  plan <- plan_repo_files(tree, models, "github.com/o/r")
  expect_equal(plan$path, c("forecasts/a.csv", "reforecasts/lakes-v1/o1.csv"))
  expect_equal(plan$stream, c("realtime", "reforecast"))
  expect_equal(plan$reforecast_id, c(NA, "lakes-v1"))
  # The real-time folder is the repository root: reforecast files are still not real time.
  root <- plan_repo_files(tree, dplyr::mutate(models, path = ""), "github.com/o/r")
  expect_equal(root$stream[root$path == "reforecasts/lakes-v1/o1.csv"], "reforecast")
  expect_false("reforecasts/x.csv" %in% root$path)          # under the folder but not in a set
  # A model registered before reforecasts has no reforecast_path: the default folder.
  old <- plan_repo_files(tree, tibble::tibble(model_id = "m", path = "forecasts/"), "r")
  expect_equal(old$stream, c("realtime", "reforecast"))
})

test_that("challenge-model.yaml takes a reforecast_path", {
  text <- "challenge: testcast\nmodels:\n  - model_id: m\n    reforecast_path: past\n"
  parsed <- parse_challenge_model(text, test_config())
  expect_equal(parsed$models$reforecast_path, "past/")
  default <- parse_challenge_model("challenge: testcast\nmodels:\n  - model_id: m\n", test_config())
  expect_equal(default$models$reforecast_path, "reforecasts/")
  bad <- parse_challenge_model("challenge: testcast\nmodels:\n  - model_id: m\n    reforecast_path: ../x\n",
                               test_config())
  expect_match(bad$problems$message, "reforecast_path")
})

test_that("real-time rows dated too long before publication are dropped when asked", {
  cfg <- test_config()
  fc <- example_forecast()
  rules <- submission_rules(cfg)
  later <- as.POSIXct("2024-03-20", tz = "UTC")
  expect_equal(nrow(filter_forecast_rows(fc, cfg, rules, pub_datetime = later)$forecast),
               nrow(fc))                                   # not set: no check
  cfg$submissions$max_late_days <- 5
  rules <- submission_rules(cfg)
  out <- filter_forecast_rows(fc, cfg, rules, pub_datetime = later)
  expect_equal(nrow(out$forecast), 0)
  expect_match(out$dropped$reason, "belongs under reforecasts/")
  on_time <- filter_forecast_rows(fc, cfg, rules, pub_datetime = as.POSIXct("2024-03-03", tz = "UTC"))
  expect_equal(nrow(on_time$forecast), nrow(fc))
  expect_equal(nrow(filter_forecast_rows(fc, cfg, rules)$forecast), nrow(fc))   # no pub time
})

test_that("a submitted reforecast keeps the set's rows and refuses what is not its", {
  cfg <- reforecast_cfg()
  fc <- example_forecast() |>
    dplyr::mutate(reference_datetime = as.POSIXct("2024-02-01", tz = "UTC"),
                  datetime = .data$reference_datetime + 86400 * as.numeric(.data$datetime -
                                                                              min(.data$datetime)) / 86400 + 86400)
  # The reforecast_id column is required, in every row.
  missing <- process_reforecast_rows(fc, cfg, "lakes-v1", "my-model")
  expect_equal(missing$status, "invalid")
  expect_match(missing$reason, "needs a reforecast_id column")
  gaps <- dplyr::mutate(fc, reforecast_id = dplyr::if_else(dplyr::row_number() == 1, NA, "lakes-v1"))
  expect_match(process_reforecast_rows(gaps, cfg, "lakes-v1", "my-model")$reason, "in every row")
  fc$reforecast_id <- "lakes-v1"
  out <- process_reforecast_rows(fc, cfg, "lakes-v1", "my-model")
  expect_equal(out$status, "processed")
  expect_true(all(out$forecast$site_id == "AAAA"))         # BBBB is not one of the set's sites
  expect_match(out$warnings, "site is not one of the set's")
  expect_equal(process_reforecast_rows(fc, cfg, "nope", "my-model")$status, "invalid")
  named <- dplyr::mutate(fc, reforecast_id = "other")
  expect_match(process_reforecast_rows(named, cfg, "lakes-v1", "my-model")$reason, "not the folder's")
  off <- dplyr::mutate(fc, reference_datetime = as.POSIXct("2024-02-02", tz = "UTC"))
  expect_equal(process_reforecast_rows(off, cfg, "lakes-v1", "my-model")$status, "skipped")
})

test_that("a real-time file carrying a reforecast_id is refused", {
  skip_if_not_installed("duckdbfs")
  cfg <- test_config()
  path <- withr::local_tempfile(fileext = ".csv")
  readr::write_csv(dplyr::mutate(example_forecast(), reforecast_id = "lakes-v1"), path)
  out <- process_submission(path, cfg, withr::local_tempdir(),
                            context = list(route = "repo", name = "f.csv"))
  expect_equal(out$status, "invalid")
  expect_match(out$reason, "this is a reforecast")
})

# A dry run on local files: the targets from a local parquet, nothing listed in the store.
local_reforecast_run <- function(cfg, targets, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = dir, .local_envir = env)
  file <- file.path(dir, "targets.parquet")
  arrow::write_parquet(targets, file)
  local_mocked_bindings(targets_files = function(cfg, files) file,
                        remote_files = function(path) tibble::tibble(path = character()),
                        remote_connect = function(...) invisible(NULL), .env = env)
  dir
}

test_that("a set is built, its baseline scored, a team's forecast scored, and summarised", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("score4cast")
  cfg <- reforecast_cfg()
  # Three years: climatology needs at least two values for each day of the year.
  targets <- dplyr::bind_rows(daily_rows("2021-01-01", 1150),
                              daily_rows("2021-01-01", 1150, site = "BBBB"))
  dir <- local_reforecast_run(cfg, targets)
  now <- as.POSIXct("2026-12-01 12:00:00", tz = "UTC")
  built <- suppressMessages(suppressWarnings(build_reforecast(cfg, "lakes-v1", now = now)))
  expect_equal(built$reference_date, as.Date(c("2024-02-01", "2024-02-08")))
  expect_equal(built$as_of_method, c("latency", "latency"))
  expect_equal(built$eval, c(6, 6))                         # reference date day plus 5 days, one site

  manifest <- jsonlite::read_json(output_uri(reforecast_url(cfg, "lakes-v1", "manifest",
                                                            as.Date("2024-02-01"), "remote")))
  expect_equal(manifest$as_of_method, "latency")
  expect_equal(manifest$files$train$last_datetime, "2024-01-30T00:00:00Z")
  expect_true(manifest$files$weather_forecast$missing)       # the test config has no weather
  train <- arrow::read_parquet(output_uri(reforecast_url(cfg, "lakes-v1", "train",
                                                         as.Date("2024-02-01"), "remote")))
  expect_true(all(train$site_id == "AAAA"))
  expect_true(all(train$datetime < as.POSIXct("2024-01-31", tz = "UTC")))

  # Built reference dates are not built again.
  again <- suppressMessages(build_reforecast(cfg, "lakes-v1", now = now))
  expect_equal(nrow(again), 0)

  # A team's forecast: normal, centred on the truth for one reference date.
  set <- reforecast_sets(cfg)[["lakes-v1"]]
  team <- tibble::tibble(
    model_id = "team", reference_datetime = as.POSIXct("2024-02-01", tz = "UTC"),
    datetime = as.POSIXct("2024-02-01", tz = "UTC") + 86400 * rep(0:5, each = 2),
    duration = "P1D", site_id = "AAAA", variable = "temperature", family = "normal",
    parameter = rep(c("mu", "sigma"), 6), prediction = rep(c(10.5, 0.5), 6))
  team <- suppressMessages(standardize_forecast(team, cfg))
  team$reference_date <- NULL
  scored <- store_reforecast(cfg, set, team, pub_datetime = now + 3600)
  expect_equal(scored, 6)
  # Its summaries, beside the forecast: one row per forecast row, the reference date as the folder.
  folder <- reforecast_results_uri(cfg, "lakes-v1", "summaries", "team", "2024-02-01")
  stored <- list.files(file.path(dry_run_dir(), folder), full.names = TRUE)
  expect_length(stored, 1)
  summaries <- read_parquet_file(stored)
  expect_equal(nrow(summaries), 6)
  expect_true(all(c("mean", "median", "sd", "quantile02.5", "quantile97.5") %in% names(summaries)))
  expect_false("reference_date" %in% names(summaries))
  expect_equal(summaries$mean, rep(10.5, 6))
  # In a tree of their own, even with the summaries in the forecasts bucket (the default): the
  # forecast file is still the forecast.
  expect_identical(config_get(cfg, "summaries_bucket"), config_get(cfg, "forecasts_bucket"))
  forecast_dir <- reforecast_results_uri(cfg, "lakes-v1", "forecasts", "team", "2024-02-01")
  kept <- read_parquet_file(list.files(file.path(dry_run_dir(), forecast_dir), full.names = TRUE))
  expect_true(all(c("parameter", "prediction") %in% names(kept)))

  scores <- read_reforecast_scores(cfg, "lakes-v1")
  expect_setequal(unique(scores$model_id), c("climatology", "team"))
  summary <- summarize_reforecast(scores, set, n_boot = 50)
  m <- summary$models
  expect_equal(m$coverage[m$model_id == "climatology"], 1)
  expect_equal(m$coverage[m$model_id == "team"], 0.5)         # one reference date of two
  expect_true(is.finite(m$skill[m$model_id == "team"]))
  expect_equal(m$skill[m$model_id == "climatology"], 0)

  # A second submission replaces the first in the summary; both are kept.
  store_reforecast(cfg, set, dplyr::mutate(team, prediction = ifelse(parameter == "mu", 50, 0.5)),
                   pub_datetime = now + 7200)
  scores <- read_reforecast_scores(cfg, "lakes-v1")
  expect_equal(length(unique(scores$pub_datetime[scores$model_id == "team"])), 2)
  worse <- summarize_reforecast(scores, set, n_boot = 50)$models
  expect_gt(worse$crps[worse$model_id == "team"], m$crps[m$model_id == "team"])

  # Through the submissions stage: a file under reforecasts/lakes-v1/ is processed, stored and
  # scored in the reforecast trees, and recorded as the reforecast stream.
  file <- withr::local_tempfile(fileext = ".csv")
  readr::write_csv(dplyr::mutate(team, model_id = "team2", reforecast_id = "lakes-v1",
                                 reference_datetime = format(.data$reference_datetime, "%Y-%m-%d"),
                                 datetime = format(.data$datetime, "%Y-%m-%d")), file)
  context <- list(route = "repo", name = "reforecasts/lakes-v1/a.csv", stream = "reforecast",
                  reforecast_id = "lakes-v1", pub_datetime = now + 9000,
                  rules = submission_rules(cfg))
  outcome <- suppressMessages(store_submission(cfg, file, "github.com/o/r/reforecasts/lakes-v1/a.csv",
                                               withr::local_tempdir(), "x", context))
  expect_equal(outcome$status, "processed")
  expect_match(outcome$reason, "6 scored")
  expect_true("team2" %in% read_reforecast_scores(cfg, "lakes-v1")$model_id)
  # Nothing went to the real-time trees.
  expect_false(dir.exists(file.path(dir, "main", "test-bucket", "challenges", "forecasts", "parquet")))

  # The dashboard files.
  staged <- list(`lakes-v1` = list(set = set, scores = scores, realtime = NULL))
  out <- withr::local_tempdir()
  write_reforecast_data(cfg, out, staged, now)
  index <- jsonlite::read_json(file.path(out, "reforecasts.json"))
  expect_equal(index$sets[[1]]$id, "lakes-v1")
  expect_match(index$sets[[1]]$files$train, "/train/$")
  expect_match(index$sets[[1]]$results$summaries,
               "forecasts-reforecast-summaries/project_id=testcast/reforecast_id=lakes-v1/$")
  board <- jsonlite::read_json(file.path(out, "reforecast", "lakes-v1.json"))
  expect_setequal(vapply(board$models, `[[`, "", "model_id"), c("climatology", "team"))
})

test_that("a model whose real-time skill falls below its reforecast skill is flagged", {
  set <- reforecast_sets(reforecast_cfg())[["lakes-v1"]]
  set$reference_dates <- as.Date("2024-02-01") + 0:39
  cell <- function(model, reference_date, crps, pub) {
    tibble::tibble(model_id = model, site_id = "AAAA", variable = "temperature",
                   reference_datetime = as.POSIXct(reference_date, tz = "UTC"),
                   datetime = as.POSIXct(reference_date, tz = "UTC") + 86400, crps = crps, logs = 1,
                   pub_datetime = as.POSIXct(pub, tz = "UTC"))
  }
  reference_dates <- format(set$reference_dates)
  scores <- dplyr::bind_rows(
    purrr::map(reference_dates, \(o) cell("climatology", o, 2, "2026-01-01")),
    purrr::map(reference_dates, \(o) cell("leaky", o, 0.2, "2026-01-01")),
    purrr::map(reference_dates, \(o) cell("honest", o, 1.6, "2026-01-01"))
  )
  days <- format(as.Date("2026-02-01") + 0:39)
  realtime <- dplyr::bind_rows(
    purrr::map(days, \(d) cell("climatology", d, 2, d)),
    purrr::map(days, \(d) cell("leaky", d, 1.9, d)),
    purrr::map(days, \(d) cell("honest", d, 1.6, d))
  )
  flags <- reforecast_flags(scores, realtime, set, n_boot = 50)
  expect_true(flags$flag[flags$model_id == "leaky"])
  expect_false(flags$flag[flags$model_id == "honest"])
  # Not enough real-time record yet: no verdict.
  few <- reforecast_flags(scores, realtime, set, min_dates = 100, n_boot = 50)
  expect_true(all(is.na(few$flag)))
  # A reforecast submitted after going live does not count.
  late <- dplyr::mutate(scores, pub_datetime = dplyr::if_else(
    .data$model_id == "leaky", as.POSIXct("2026-06-01", tz = "UTC"), .data$pub_datetime))
  after <- reforecast_flags(late, realtime, set, n_boot = 50)
  leaky <- after[after$model_id == "leaky", ]
  expect_equal(leaky$status, "reforecast_after_live")
  expect_true(is.na(leaky$flag) && is.na(leaky$reforecast_skill))
  expect_equal(leaky$realtime_dates, 40)            # its real-time record is still reported
  expect_equal(flags$status[flags$model_id == "honest"], "compared")
  expect_true(all(few$status == "few_dates"))
  expect_equal(flags$basis[flags$model_id == "honest"], "before_live")

  # A set published after the models went live (its references scored on 1 March, the models live
  # since 1 February): each reference date's first submission counts, so a later resubmission made to
  # look like the real-time record does not hide the leak.
  published <- dplyr::mutate(scores, pub_datetime = as.POSIXct("2026-03-01", tz = "UTC"))
  published$pub_datetime[published$model_id != "climatology"] <- as.POSIXct("2026-03-02", tz = "UTC")
  tuned <- dplyr::mutate(scores[scores$model_id == "leaky", ], crps = 1.9,
                         pub_datetime = as.POSIXct("2026-04-01", tz = "UTC"))
  live_first <- reforecast_flags(dplyr::bind_rows(published, tuned), realtime, set, n_boot = 50)
  expect_equal(live_first$basis[live_first$model_id == "leaky"], "first_submission")
  expect_true(live_first$flag[live_first$model_id == "leaky"])
  expect_false(live_first$flag[live_first$model_id == "honest"])
})

test_that("the Reforecasts page is in the navigation only with reforecast sets", {
  hrefs <- function(cfg) vapply(dashboard_nav(cfg), `[[`, "", "href")
  expect_false("reforecasts.html" %in% hrefs(test_config()))
  nav <- hrefs(reforecast_cfg())
  expect_equal(match("reforecasts.html", nav), match("forecasts.html", nav) + 1)
})

test_that("auto mode uses a snapshot from before the reference date where there is one, else latency", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("score4cast")
  cfg <- reforecast_cfg(as_of = "auto", references = list())
  targets <- daily_rows("2021-01-01", 1150)
  dir <- local_reforecast_run(cfg, targets)
  # A snapshot taken on 2024-02-03: it knows rows to 2024-01-25 only, with an older value.
  snapshot <- targets[targets$datetime <= as.POSIXct("2024-01-25", tz = "UTC"), ]
  snapshot$observation[nrow(snapshot)] <- -99
  snap_file <- file.path(dir, "snap.parquet")
  arrow::write_parquet(snapshot, snap_file)
  local_mocked_bindings(
    group_snapshots = function(cfg, group) {
      tibble::tibble(pub_date = as.Date("2024-02-03"), url = "snapshot-url")
    },
    read_store_parquet = function(cfg, url) {
      if (identical(url, "snapshot-url")) arrow::read_parquet(snap_file) else NULL
    })
  built <- suppressMessages(suppressWarnings(build_reforecast(cfg, "lakes-v1")))
  # 2024-02-01 is before the snapshot: latency; 2024-02-08 after it: the snapshot, exactly.
  expect_equal(built$as_of_method, c("latency", "snapshot"))
  train <- arrow::read_parquet(output_uri(reforecast_url(cfg, "lakes-v1", "train",
                                                         as.Date("2024-02-08"), "remote")))
  expect_equal(format(max(train$datetime), tz = "UTC"), "2024-01-25")
  expect_equal(train$observation[nrow(train)], -99)          # the value as it was then
  manifest <- jsonlite::read_json(output_uri(reforecast_url(cfg, "lakes-v1", "manifest",
                                                            as.Date("2024-02-08"), "remote")))
  expect_equal(manifest$snapshot_pub_date, "2024-02-03")
  # Strict snapshot mode refuses a reference date with no earlier snapshot.
  strict <- reforecast_cfg(as_of = "snapshot", references = list())
  expect_error(suppressMessages(build_reforecast(strict, "lakes-v1", rebuild = TRUE)),
               "no snapshot before reference date 2024-02-01")
})

test_that("the leaderboard is broken down by variable, so a model of one variable ranks fully on it", {
  set <- reforecast_sets(reforecast_cfg(variables = list("temperature", "oxygen")))[["lakes-v1"]]
  cell <- function(model, variable, day, crps) {
    tibble::tibble(model_id = model, site_id = "AAAA", variable = variable,
                   reference_datetime = as.POSIXct("2024-02-01", tz = "UTC"),
                   datetime = as.POSIXct("2024-02-01", tz = "UTC") + 86400 * day, crps = crps,
                   logs = 1, pub_datetime = as.POSIXct("2026-01-01", tz = "UTC"))
  }
  scores <- dplyr::bind_rows(
    cell("climatology", "temperature", 1:3, 2), cell("climatology", "oxygen", 1, 2),
    cell("temp-only", "temperature", 1:3, 1))
  board <- reforecast_set_json(list(), list(set = set, scores = scores, realtime = NULL),
                               as.POSIXct("2026-12-01", tz = "UTC"))
  coverage <- function(models, id) models[[which(vapply(models, `[[`, "", "model_id") == id)]]$coverage
  # Over the whole set it misses the oxygen cell; on temperature it has every cell.
  expect_equal(coverage(board$models, "temp-only"), 0.75)
  expect_equal(vapply(board$variables, `[[`, "", "variable"), c("temperature", "oxygen"))
  temperature <- board$variables[[1]]
  expect_equal(coverage(temperature$models, "temp-only"), 1)
  expect_equal(temperature$models[[1]]$model_id, "temp-only")       # complete, and the lower CRPS
  oxygen <- board$variables[[2]]
  expect_false("temp-only" %in% vapply(oxygen$models, `[[`, "", "model_id"))
})

test_that("a model submitted in shards keeps every shard; a resubmission replaces the cells it has", {
  row <- function(site, pub, crps = 1) {
    tibble::tibble(model_id = "m", site_id = site, variable = "temperature",
                   reference_datetime = as.POSIXct("2024-02-01", tz = "UTC"),
                   datetime = as.POSIXct("2024-02-02", tz = "UTC"), crps = crps,
                   pub_datetime = as.POSIXct(pub, tz = "UTC"))
  }
  # Two shards (different sites, published minutes apart), then site A again.
  rows <- dplyr::bind_rows(row("A", "2026-01-01 10:00", 3), row("B", "2026-01-01 10:05"),
                           row("A", "2026-01-02 10:00", 2))
  kept <- latest_reforecast(rows)
  expect_setequal(kept$site_id, c("A", "B"))
  expect_equal(kept$crps[kept$site_id == "A"], 2)
  # Before the resubmission: both shards as they were.
  early <- latest_reforecast(rows, before = as.POSIXct("2026-01-02", tz = "UTC"))
  expect_equal(early$crps[early$site_id == "A"], 3)
})

test_that("the reforecast plot has a file per variable, site and reference date", {
  set <- reforecast_sets(reforecast_cfg())[["lakes-v1"]]
  summary <- function(model, site, z, pub, median) {
    tibble::tibble(model_id = model, site_id = site, variable = "temperature", z = z,
                   z_ref = "depth_m", reference_datetime = as.POSIXct("2024-02-01", tz = "UTC"),
                   datetime = as.POSIXct("2024-02-01", tz = "UTC") + 86400 * 1:3,
                   median = median, mean = median, `quantile02.5` = median - 1,
                   `quantile97.5` = median + 1, pub_datetime = as.POSIXct(pub, tz = "UTC"))
  }
  summaries <- dplyr::bind_rows(summary("m", "AAAA", 1, "2026-01-01", 5),
                                summary("m", "AAAA", 8, "2026-01-01 00:05", 4),
                                summary("old", "AAAA", 1, "2026-01-01", 9),
                                summary("old", "AAAA", 1, "2026-01-02", 6))
  scores <- dplyr::mutate(summary("climatology", "AAAA", 1, "2026-01-01", 5), observation = 5.5,
                          crps = 1)
  out <- withr::local_tempdir()
  index <- write_reforecast_explorer(list(set = set, summaries = summaries, scores = scores),
                                     out, as.POSIXct("2026-12-01", tz = "UTC"))
  expect_equal(index[[1]]$variable, "temperature")
  expect_equal(index[[1]]$sites$AAAA, list("2024-02-01"))
  file <- file.path(out, "reforecast", "lakes-v1", "temperature__AAAA__2024-02-01.json")
  json <- jsonlite::read_json(file)
  expect_equal(vapply(json$positions, `[[`, "", "key"), c("z=1;z_ref=depth_m", "z=8;z_ref=depth_m"))
  at1 <- json$positions[[1]]
  expect_setequal(names(at1$models), c("m", "old"))
  expect_equal(unlist(at1$models$old$m), c(6, 6, 6))            # its latest submission
  expect_equal(unlist(at1$models$m$d), c(1, 2, 3))               # days after the reference date
  expect_equal(unlist(at1$models$m$l), c(4, 4, 4))
  expect_equal(unlist(at1$obs$v), c(5.5, 5.5, 5.5))
  expect_length(json$positions[[2]]$obs$v, 0)                    # nothing observed at 8 m
  expect_equal(names(json$positions[[2]]$models), "m")           # the shard with 8 m
})

test_that("a variable at more than one position has a leaderboard for each position", {
  set <- reforecast_sets(reforecast_cfg())[["lakes-v1"]]
  cell <- function(model, site, z, day, crps) {
    tibble::tibble(model_id = model, site_id = site, variable = "temperature", z = z,
                   z_ref = "depth_m", reference_datetime = as.POSIXct("2024-02-01", tz = "UTC"),
                   datetime = as.POSIXct("2024-02-01", tz = "UTC") + 86400 * day, crps = crps,
                   logs = 1, pub_datetime = as.POSIXct("2026-01-01", tz = "UTC"))
  }
  scores <- dplyr::bind_rows(
    cell("climatology", "AAAA", 1, 1:2, 2), cell("climatology", "AAAA", 8, 1:2, 2),
    cell("climatology", "BBBB", 1, 1:2, 2),
    cell("surface", "AAAA", 1, 1:2, 1), cell("surface", "BBBB", 1, 1:2, 3))
  board <- reforecast_set_json(list(), list(set = set, scores = scores, realtime = NULL),
                               as.POSIXct("2026-12-01", tz = "UTC"))
  positions <- board$variables[[1]]$positions
  expect_equal(vapply(positions, `[[`, "", "key"), c("z=1;z_ref=depth_m", "z=8;z_ref=depth_m"))
  expect_equal(positions[[1]]$label, "1 m deep (AAAA, BBBB)")
  expect_equal(positions[[2]]$label, "8 m deep (AAAA)")
  model <- function(models, id) models[[which(vapply(models, `[[`, "", "model_id") == id)]]
  # At 1 m the surface model has every cell; over all positions it misses the 8 m ones.
  expect_equal(model(positions[[1]]$models, "surface")$coverage, 1)
  expect_equal(model(board$variables[[1]]$models, "surface")$coverage, 4 / 6, tolerance = 1e-3)
  expect_equal(model(positions[[1]]$models, "surface")$crps, 2)
  expect_false("surface" %in% vapply(positions[[2]]$models, `[[`, "", "model_id"))
  # One position only: no breakdown.
  one <- reforecast_set_json(list(), list(set = set, scores = scores[scores$z == 1, ], realtime = NULL),
                             as.POSIXct("2026-12-01", tz = "UTC"))
  expect_null(one$variables[[1]]$positions)
})

test_that("a set over more than one block of the year has a leaderboard for each block", {
  set <- reforecast_sets(reforecast_cfg())[["lakes-v1"]]
  set$reference_dates <- as.Date(c("2024-01-07", "2024-07-07"))
  cell <- function(model, reference_date, crps) {
    tibble::tibble(model_id = model, site_id = "AAAA", variable = "temperature",
                   reference_datetime = as.POSIXct(reference_date, tz = "UTC"),
                   datetime = as.POSIXct(reference_date, tz = "UTC") + 86400 * 1:2, crps = crps,
                   logs = 1, pub_datetime = as.POSIXct("2026-01-01", tz = "UTC"))
  }
  # "team" is good in winter (half climatology's CRPS) and no better in summer.
  scores <- dplyr::bind_rows(cell("climatology", "2024-01-07", 2), cell("climatology", "2024-07-07", 2),
                             cell("team", "2024-01-07", 1), cell("team", "2024-07-07", 2))
  board <- reforecast_set_json(list(), list(set = set, scores = scores, realtime = NULL),
                               as.POSIXct("2026-12-01", tz = "UTC"))
  periods <- board$periods
  expect_equal(vapply(periods, `[[`, "", "period"), c("Dec–Feb", "Jun–Aug"))
  skill_in <- function(p) {
    models <- p$models
    models[[which(vapply(models, `[[`, "", "model_id") == "team")]]$skill
  }
  expect_equal(skill_in(periods[[1]]), 0.5)
  expect_equal(skill_in(periods[[2]]), 0)
  expect_length(board$variables[[1]]$periods, 2)
  # One block only: no periods.
  set$reference_dates <- as.Date("2024-01-07")
  one <- reforecast_set_json(list(), list(set = set, scores = scores[scores$reference_datetime <
                                                                       as.POSIXct("2024-03-01", tz = "UTC"), ],
                                          realtime = NULL), as.POSIXct("2026-12-01", tz = "UTC"))
  expect_null(one$periods)
})

test_that("the weather history is the whole published analysis, and can be rewritten on its own", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("score4cast")
  cfg <- reforecast_cfg(train_from = "2022-01-01", references = list("climatology"))
  cfg$weather <- list(sites = list("AAAA"), analysis_start = "2020-01-01")
  dir <- local_reforecast_run(cfg, daily_rows("2021-01-01", 1150))
  # The weather stage's analysis, a value a day, in year partitions (as it publishes them).
  for (year in 2020:2024) {
    hours <- seq(as.POSIXct(paste0(year, "-01-01"), tz = "UTC"),
                 as.POSIXct(paste0(year, "-12-31"), tz = "UTC"), by = "day")
    rows <- tibble::tibble(site_id = "AAAA", latitude = 1, longitude = 1, datetime = hours,
                           family = "ensemble", parameter = 0, variable = "air_temperature",
                           prediction = 280)
    url <- supporting_data_url(cfg, "gefs-analysis", "PT1H", "parquet", partition = "year",
                               value = year)
    path <- file.path(dir, https_to_remote(cfg, url))
    dir.create(dirname(path), recursive = TRUE)
    arrow::write_parquet(rows, path)
  }
  suppressMessages(suppressWarnings(build_reforecast(cfg, "lakes-v1")))
  history <- function(reference_date) {
    arrow::read_parquet(output_uri(reforecast_url(cfg, "lakes-v1", "weather_history",
                                                  as.Date(reference_date), "remote")))
  }
  # From train_from (2022) to the day before the reference date, not a year.
  h <- history("2024-02-01")
  expect_equal(format(min(h$datetime), tz = "UTC"), "2022-01-01")
  expect_equal(format(max(h$datetime), tz = "UTC"), "2024-01-31")
  train_md5 <- tools::md5sum(output_uri(reforecast_url(cfg, "lakes-v1", "train",
                                                       as.Date("2024-02-01"), "remote")))
  scores_before <- read_reforecast_scores(cfg, "lakes-v1")

  # A cap, applied by rewriting the weather history only.
  capped <- reforecast_cfg(train_from = "2022-01-01", references = list("climatology"),
                           weather_history_days = 30)
  capped$weather <- cfg$weather
  out <- suppressMessages(build_reforecast(capped, "lakes-v1", rebuild = TRUE,
                                           kinds = "weather_history"))
  expect_equal(out$reference_date, as.Date(c("2024-02-01", "2024-02-08")))
  expect_equal(nrow(history("2024-02-01")), 30)
  manifest <- jsonlite::read_json(output_uri(reforecast_url(cfg, "lakes-v1", "manifest",
                                                            as.Date("2024-02-01"), "remote")))
  expect_equal(manifest$files$weather_history$rows, 30)
  expect_equal(manifest$refreshed[[1]]$files[[1]], "weather_history")
  # Train, eval and the scores are untouched.
  expect_equal(tools::md5sum(output_uri(reforecast_url(cfg, "lakes-v1", "train",
                                                       as.Date("2024-02-01"), "remote"))),
               train_md5)
  expect_equal(nrow(read_reforecast_scores(cfg, "lakes-v1")), nrow(scores_before))
  expect_error(build_reforecast(cfg, "lakes-v1", rebuild = TRUE, kinds = "eval"),
               "Only the weather files and the baselines")
})

test_that("a set can be limited to focal vertical positions", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("score4cast")
  cfg <- reforecast_cfg(
    sites = list("AAAA", "BBBB"), references = list("climatology"),
    positions = list(list(z = 1.6, z_ref = "depth_m", site_id = "AAAA"),
                     list(z = 1.5, z_ref = "depth_m", site_id = "BBBB")))
  cfg$key_columns <- c("z", "z_ref")
  expect_length(reforecast_problems(cfg), 0)
  set <- reforecast_sets(cfg)[["lakes-v1"]]
  rows <- tibble::tibble(site_id = c("AAAA", "AAAA", "BBBB", "BBBB", "AAAA"),
                         variable = "temperature", z = c(1.6, 5, 1.5, 1.6, NA),
                         z_ref = c("depth_m", "depth_m", "depth_m", "depth_m", NA))
  expect_equal(reforecast_at_positions(rows, set), c(TRUE, FALSE, TRUE, FALSE, TRUE))
  # The packages hold the focal depths only; the baseline and its scores follow.
  at <- function(site, z) dplyr::mutate(daily_rows("2021-01-01", 1150, site = site), z = z, z_ref = "depth_m")
  dir <- local_reforecast_run(cfg, dplyr::bind_rows(at("AAAA", 1.6), at("AAAA", 5), at("BBBB", 1.5),
                                                     at("BBBB", 9)))
  suppressMessages(suppressWarnings(build_reforecast(cfg, "lakes-v1")))
  train <- arrow::read_parquet(output_uri(reforecast_url(cfg, "lakes-v1", "train",
                                                         as.Date("2024-02-01"), "remote")))
  expect_setequal(paste(train$site_id, train$z), c("AAAA 1.6", "BBBB 1.5"))
  scores <- read_reforecast_scores(cfg, "lakes-v1")
  expect_setequal(paste(scores$site_id, scores$z), c("AAAA 1.6", "BBBB 1.5"))
  # A submission's rows at other depths are dropped, with the reason.
  fc <- example_forecast() |>
    dplyr::mutate(reference_datetime = as.POSIXct("2024-02-01", tz = "UTC"),
                  datetime = as.POSIXct("2024-02-02", tz = "UTC"), z = 5, z_ref = "depth_m",
                  reforecast_id = "lakes-v1")
  focal <- dplyr::mutate(fc, z = dplyr::if_else(.data$site_id == "AAAA", 1.6, 1.5))
  out <- process_reforecast_rows(dplyr::bind_rows(fc, focal), cfg, "lakes-v1", "my-model")
  expect_equal(out$status, "processed")
  expect_setequal(paste(out$forecast$site_id, out$forecast$z), c("AAAA 1.6", "BBBB 1.5"))
  expect_match(out$warnings, "position \\(z, z_ref\\) is not one of the set's")

  # Wrong settings are reported.
  bad <- function(positions) {
    cfg$reforecasts[[1]]$positions <- positions
    reforecast_problems(cfg)[["reforecasts$lakes-v1$positions"]]
  }
  expect_match(bad(list(list(z = "deep", z_ref = "depth_m"))), "`z` must be a number")
  expect_match(bad(list(list(z = 1))), "`z_ref` is required")
  expect_match(bad(list(list(z = 1, z_ref = "up"))), "`z_ref` must be depth_m or height_m")
  expect_match(bad(list(list(z = 1, z_ref = "depth_m", site_id = "CCCC"))), "not one of the set's sites")
  no_z <- cfg
  no_z$key_columns <- NULL
  expect_match(reforecast_problems(no_z)[["reforecasts$lakes-v1$positions"]], "no vertical positions")
})


test_that("a baseline added to a built set is run on its frozen packages, nothing else changes", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("score4cast")
  cfg <- reforecast_cfg(references = list("climatology"))
  cfg$target_groups$Lakes$baselines <- c(cfg$target_groups$Lakes$baselines,
                                         list(list(model_id = "mean", method = "mean",
                                                   schedule = "daily", args = list(n_members = 10))))
  dir <- local_reforecast_run(cfg, daily_rows("2021-01-01", 1150))
  suppressMessages(suppressWarnings(build_reforecast(cfg, "lakes-v1")))
  train_path <- output_uri(reforecast_url(cfg, "lakes-v1", "train", as.Date("2024-02-01"), "remote"))
  train_md5 <- tools::md5sum(train_path)
  before <- read_reforecast_scores(cfg, "lakes-v1")
  expect_equal(unique(before$model_id), "climatology")

  cfg$reforecasts[[1]]$references <- list("climatology", "mean")
  later <- Sys.time() + 60
  out <- suppressMessages(build_reforecast(cfg, "lakes-v1", rebuild = TRUE, kinds = "baselines",
                                           now = later))
  expect_equal(out$reference_date, as.Date(c("2024-02-01", "2024-02-08")))
  after <- read_reforecast_scores(cfg, "lakes-v1")
  expect_setequal(unique(after$model_id), c("climatology", "mean"))
  expect_setequal(unique(format(as.Date(after$reference_datetime[after$model_id == "mean"]))),
                  c("2024-02-01", "2024-02-08"))
  # The packages are as they were; climatology was run again (a newer submission, the same scores).
  expect_equal(tools::md5sum(train_path), train_md5)
  summary <- summarize_reforecast(after, reforecast_sets(cfg)[[1]], n_boot = 20)$models
  expect_equal(summary$coverage[summary$model_id == "mean"], 1)
  expect_equal(summary$crps[summary$model_id == "climatology"],
               summarize_reforecast(before, reforecast_sets(cfg)[[1]], n_boot = 20)$models$crps)
})
