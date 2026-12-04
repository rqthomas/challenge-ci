test_that("new scores replace old scores for the same forecast row", {
  dir <- withr::local_tempdir()
  existing <- file.path(dir, "scores.parquet")
  old <- dplyr::bind_rows(
    scored_row(),                                                   # rescored below
    scored_row(site_id = "BBBB"),                                   # kept
    scored_row(site_id = NA, crps = 0.7)                            # NA key, rescored
  )
  duckdbfs::write_dataset(old, existing)
  new <- dplyr::bind_rows(
    scored_row(observation = 11, crps = 0.9),   # revised observation
    scored_row(site_id = NA, crps = 0.8)
  )
  merged <- merge_scores(new, existing) |>
    dplyr::collect() |>
    dplyr::arrange(.data$site_id)
  expect_equal(nrow(merged), 3)
  expect_equal(merged$crps, c(0.9, 0.5, 0.8))
})

test_that("with no existing scores, new scores are de-duplicated", {
  merged <- merge_scores(dplyr::bind_rows(scored_row(), scored_row()), NULL) |>
    dplyr::collect()
  expect_equal(nrow(merged), 1)
})

test_that("score_rows() matches score4cast", {
  skip_if_not_installed("score4cast")
  joined <- example_forecast() |>
    dplyr::mutate(observation = 11)
  scores <- score_rows(joined)
  expect_equal(nrow(scores), nrow(joined) / 2)
  # CRPS of N(10, 1) at 11.
  expected <- scoringRules::crps_norm(11, mean = 10, sd = 1)
  expect_equal(unique(scores$crps), expected)
  expect_true(all(c("logs", "mean", "quantile97.5", "observation") %in% names(scores)))
})

test_that("a new challenge with no scores yet is scored from scratch", {
  skip_if_not_installed("duckdbfs")
  root <- withr::local_tempdir()
  cfg <- local_scoring_store(root)
  conn <- local_duckdb()
  groups <- suppressMessages(prepare_scoring(cfg, since = as.Date("2024-01-01"), conn = conn))
  expect_equal(groups$model_id, "my-model")
  expect_equal(groups$variable, "temperature")
})

test_that("with no bundled forecasts yet there is nothing to score", {
  skip_if_not_installed("duckdbfs")
  root <- withr::local_tempdir()
  cfg <- local_scoring_store(root, with_forecasts = FALSE)
  conn <- local_duckdb()
  groups <- suppressMessages(prepare_scoring(cfg, since = as.Date("2024-01-01"), conn = conn))
  expect_equal(nrow(groups), 0)
})

test_that("score_rows() gives the scores the tools' shared cases expect", {
  skip_if_not_installed("score4cast")
  shared <- test_path("..", "..", "tools", "fixtures", "score_cases.yaml")
  skip_if_not(file.exists(shared), "tools/ is not in the built package")
  for (case in yaml::read_yaml(shared)) {
    # Quantile cases need a score4cast with the quantile family.
    if (case$family == "quantile" && !score4cast_scores_quantiles()) next
    parameters <- unlist(case$parameters)
    joined <- tibble::tibble(
      project_id = "p", site_id = "AAAA", datetime = as.POSIXct("2024-03-02", tz = "UTC"),
      duration = "P1D", variable = "temperature", model_id = "m", family = case$family,
      reference_datetime = as.POSIXct("2024-03-01", tz = "UTC"),
      parameter = if (is.null(names(parameters))) as.character(seq_along(parameters)) else names(parameters),
      prediction = unname(parameters), observation = case$observation
    )
    scored <- score_rows(joined)
    expect_equal(unname(scored$crps), case$crps, tolerance = 1e-9, info = case$name)
    expect_equal(unname(scored$logs), case$logs %||% NA_real_, tolerance = 1e-9, info = case$name)
  }
})

local_targets <- function(cfg, observation = 11) {
  tibble::tibble(
    project_id = cfg$project_id, site_id = c("AAAA", "BBBB"),
    datetime = as.POSIXct("2024-03-02", tz = "UTC"), duration = "P1D",
    variable = "temperature", observation = observation
  )
}

test_that("score_forecast() scores a forecast against targets as the score stage does", {
  skip_if_not_installed("score4cast")
  cfg <- test_config()
  fc <- example_forecast()
  scored <- suppressMessages(score_forecast(fc, local_targets(cfg), cfg))
  expect_equal(nrow(scored), 2)                       # one valid time with an observation, two sites
  expect_equal(unique(scored$crps), scoringRules::crps_norm(11, mean = 10, sd = 1))
  # The same rows through score_rows() on a hand-made join.
  expected <- score_rows(dplyr::inner_join(
    suppressMessages(standardize_forecast(fc, cfg)),
    local_targets(cfg) |> dplyr::select(-"project_id"),
    by = c("site_id", "datetime", "duration", "variable")
  ))
  expect_equal(scored$crps, expected$crps)
})

test_that("score_forecast() drops rows beyond the maximum horizon and rows without observations", {
  skip_if_not_installed("score4cast")
  cfg <- test_config()
  max_horizon <- max(target_variables(cfg)$max_horizon)
  late <- example_forecast() |>
    dplyr::mutate(datetime = .data$reference_datetime + lubridate::days(max_horizon + 5))
  targets <- local_targets(cfg) |>
    dplyr::mutate(datetime = as.POSIXct("2024-03-01", tz = "UTC") + lubridate::days(max_horizon + 5))
  expect_error(suppressMessages(score_forecast(late, targets, cfg)), "No forecast row has an observation")
  expect_error(suppressMessages(score_forecast(example_forecast(), dplyr::select(local_targets(cfg), -"observation"), cfg)),
               "lack column")
})

test_that("summarize_scores() computes skill against a reference on shared forecasts", {
  at <- function(model, site, crps, logs = 1) {
    scored_row(model_id = model, site_id = site, crps = crps, logs = logs)
  }
  scores <- dplyr::bind_rows(
    at("clim", "AAAA", 2), at("clim", "BBBB", 4),
    at("good", "AAAA", 1), at("good", "BBBB", 3),
    at("only-here", "CCCC", 0.5)                      # no reference forecast: not in the skill
  )
  out <- summarize_scores(scores, reference = "clim")
  expect_equal(out$skill[out$model_id == "good"], 1 - 2 / 3)
  expect_equal(out$skill[out$model_id == "clim"], 0)
  expect_true(is.na(out$skill[out$model_id == "only-here"]))
  expect_equal(out$crps[out$model_id == "good"], 2)
  expect_equal(out$n_matched[out$model_id == "good"], 2)
  expect_true(all(is.na(summarize_scores(scores)$skill)))
  by_horizon <- summarize_scores(scores, reference = "clim", by = "horizon")
  expect_true("horizon" %in% names(by_horizon))
})
