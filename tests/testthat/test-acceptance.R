# Phase 1 acceptance (VERA port plan, step 8): template-like challenges with depths, with a
# lat/lon grid, and with no themes, through every stage on local files in a dry run:
# targets -> baselines -> a participant's submission -> bundling -> scoring -> dashboard
# data -> catalog, with the row count checked at each step.

test_that("acceptance: depths through every stage", {
  skip_if_not_installed("score4cast")
  skip_if_not_installed("arrow")
  out <- run_acceptance("depths")
  # Each depth scored against its own target; the 9 m forecast nowhere.
  expect_setequal(unique(out$scores$z), c(1, 5, NA))
})

test_that("acceptance: a lat/lon grid with a point variable through every stage", {
  skip_if_not_installed("score4cast")
  skip_if_not_installed("arrow")
  out <- run_acceptance("grid")
  cells <- dplyr::distinct(out$scores, lat, lon) |> dplyr::filter(!is.na(lat))
  expect_equal(nrow(cells), 9)
  expect_false(any(abs(cells$lon - -79.65) < 1e-9))
})

test_that("acceptance: a challenge with no positions and no themes through every stage", {
  skip_if_not_installed("score4cast")
  skip_if_not_installed("arrow")
  run_acceptance("plain")
})

test_that("acceptance: x/y and i/j configurations and rows pass the checks", {
  cfg <- test_config()
  cfg$key_columns <- c("x", "y")
  cfg$key_column_rules <- list(x = list(crs = "EPSG:32617"))
  cfg$target_groups$Lakes$grid <- list(crs = "EPSG:32617", origin = list(500000, 4200000),
                                       dx = 30, dy = 30, nx = 100, ny = 100)
  expect_equal(sum(config_problems(cfg)$severity == "error"), 0)
  rows <- dplyr::mutate(example_forecast(), x = 500015, y = 4199985)
  expect_equal(sum(validate_forecast(rows, cfg)$severity == "error"), 0)
  cfg <- test_config()
  cfg$key_columns <- c("i", "j")
  cfg$target_groups$Lakes$grid <- list(crs = "EPSG:4326", origin = list(-80, 38), dx = 0.1,
                                       dy = 0.1, nx = 3, ny = 3)
  expect_equal(sum(config_problems(cfg)$severity == "error"), 0)
  rows <- dplyr::mutate(example_forecast(), i = 2, j = 0)
  expect_equal(sum(validate_forecast(rows, cfg)$severity == "error"), 0)
})
