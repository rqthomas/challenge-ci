# Position columns: the built-in rules, a challenge's overrides, and the config checks.

position_errors <- function(cfg) {
  p <- config_problems(cfg)
  p$message[p$severity == "error" & (startsWith(p$key, "key_column") |
                                        startsWith(p$key, "rejected_columns") |
                                        grepl("\\$grid$", p$key))]
}

test_that("the built-in rules cover the standard columns", {
  rules <- builtin_position_rules()
  expect_equal(names(rules), c("z", "z_ref", "lat", "lon", "x", "y", "i", "j"))
  # Every column has a partner that points back to it.
  for (column in names(rules)) {
    expect_equal(rules[[rules[[column]]$pair]]$pair, column, info = column)
  }
  expect_equal(rules$z_ref$values, c("depth_m", "height_m"))
  expect_equal(rules$lat$range, c(-90, 90))
  expect_equal(rules$i$range, c(0, Inf))
  expect_true(all(vapply(rules, function(r) nzchar(r$description), logical(1))))
})

test_that("a challenge's columns come in the standard order, and none by default", {
  expect_equal(position_columns(test_config()), character(0))
  expect_equal(position_columns(list(key_columns = c("z_ref", "z"))), c("z", "z_ref"))
  expect_equal(position_columns(list(key_columns = list("lon", "lat", "nonsense"))),
               c("lat", "lon"))
})

test_that("overrides change digits, values and crs, and crs applies to the pair", {
  cfg <- list(key_columns = c("z", "z_ref", "x", "y"),
              key_column_rules = list(z = list(digits = 2),
                                      z_ref = list(values = list("depth_m")),
                                      x = list(crs = "EPSG:32617")))
  rules <- position_rules(cfg)
  expect_equal(names(rules), c("z", "z_ref", "x", "y"))
  expect_equal(rules$z$digits, 2)
  expect_equal(rules$z_ref$values, "depth_m")
  expect_equal(rules$y$crs, "EPSG:32617")
  expect_equal(position_horizontal_system(cfg), "xy")
  expect_true(is.na(position_horizontal_system(list(key_columns = c("z", "z_ref")))))
})

test_that("a challenge without positions has no position problems", {
  expect_equal(position_errors(test_config()), character(0))
  cfg <- test_config()
  cfg$key_columns <- c("z", "z_ref")
  cfg$rejected_columns <- list(depth_m = "depth_m is the v1 column; use z and z_ref")
  expect_equal(position_errors(cfg), character(0))
})

test_that("unknown, repeated and unpaired columns are errors", {
  cfg <- test_config()
  cfg$key_columns <- c("z", "depth")
  expect_match(position_errors(cfg), "unknown position column: depth", all = FALSE)
  expect_match(position_errors(cfg), "`z` needs `z_ref`", all = FALSE)
  cfg$key_columns <- c("lat", "lon", "lat")
  expect_match(position_errors(cfg), "listed twice: lat", all = FALSE)
})

test_that("two horizontal systems are an error", {
  cfg <- test_config()
  cfg$key_columns <- c("lat", "lon", "i", "j")
  expect_match(position_errors(cfg), "one horizontal system", all = FALSE)
})

test_that("only digits, values and crs can be changed, on the right columns", {
  cfg <- test_config()
  cfg$key_columns <- c("z", "z_ref", "lat", "lon")
  cfg$key_column_rules <- list(
    z = list(digits = 2.5, range = list(0, 10)),
    z_ref = list(digits = 2),
    lat = list(values = list("a"), crs = "EPSG:4326"),
    x = list(digits = 1)
  )
  errors <- position_errors(cfg)
  expect_match(errors, "must be a whole number from 0 to 12", all = FALSE)
  expect_match(errors, "not `range`", all = FALSE)
  expect_match(errors, "only numeric columns are rounded; `z_ref` is character", all = FALSE)
  expect_match(errors, "only text columns have a list of values; `lat` is numeric", all = FALSE)
  expect_match(errors, "only x/y take a crs", all = FALSE)
  expect_match(errors, "is not one of the challenge's `key_columns`", all = FALSE)
})

test_that("x/y need a coordinate reference system", {
  cfg <- test_config()
  cfg$key_columns <- c("x", "y")
  expect_match(position_errors(cfg), "x/y need the coordinate reference system", all = FALSE)
  cfg$key_column_rules <- list(y = list(crs = "EPSG:32617"))   # on either of the pair
  expect_equal(position_errors(cfg), character(0))
})

test_that("a grid is checked: complete, in the right crs, with distinct cell centres", {
  cfg <- test_config()
  cfg$key_columns <- c("lat", "lon")
  good <- list(crs = "EPSG:4326", origin = list(-123.5, 40.5), dx = 0.1, dy = 0.1,
               nx = 30, ny = 30)
  cfg$target_groups$Lakes$grid <- good
  expect_equal(position_errors(cfg), character(0))

  cfg$target_groups$Lakes$grid <- good[c("crs", "dx")]
  expect_match(position_errors(cfg), "needs `origin`, `dy`, `nx`, `ny`", all = FALSE)

  cfg$target_groups$Lakes$grid <- utils::modifyList(good, list(crs = "EPSG:32617"))
  expect_match(position_errors(cfg), "lat/lon must be in EPSG:4326", all = FALSE)

  cfg$target_groups$Lakes$grid <- utils::modifyList(good, list(dx = -1, nx = 2.5))
  expect_match(position_errors(cfg), "`dx` and `dy` must be positive", all = FALSE)
  expect_match(position_errors(cfg), "`nx` and `ny` must be positive whole", all = FALSE)

  # Cells 0.00001 degrees wide are not distinct at the default 4 decimals.
  cfg$target_groups$Lakes$grid <- utils::modifyList(good, list(dx = 0.00001))
  expect_match(position_errors(cfg), "not distinct at 4 decimals; raise `key_column_rules\\$lon\\$digits`",
               all = FALSE)
  cfg$key_column_rules <- list(lon = list(digits = 6))
  expect_equal(position_errors(cfg), character(0))

  # A grid without a horizontal system.
  cfg <- test_config()
  cfg$target_groups$Lakes$grid <- good
  expect_match(position_errors(cfg), "needs a horizontal system", all = FALSE)
})

test_that("i/j without any grid is a warning", {
  cfg <- test_config()
  cfg$key_columns <- c("i", "j")
  p <- config_problems(cfg)
  expect_true(any(p$severity == "warning" & grepl("no target group describes its grid", p$message)))
})

test_that("rejected columns are messages, and cannot refuse a column the format needs", {
  cfg <- test_config()
  cfg$rejected_columns <- list(depth_m = 3)
  expect_match(position_errors(cfg), "must map column names to the message", all = FALSE)
  cfg$rejected_columns <- list(site_id = "no sites please")
  expect_match(position_errors(cfg), "cannot refuse a column the format needs: site_id", all = FALSE)
})

test_that("grid cell centres follow the GDAL convention", {
  expect_equal(grid_centres(-123.5, 0.1, 3, 1), c(-123.45, -123.35, -123.25))
  expect_equal(grid_centres(40.5, 0.1, 2, -1), c(40.45, 40.35))
})

test_that("the position keys are documented", {
  path <- test_path("..", "..", "docs", "configuration.md")
  skip_if_not(file.exists(path), "not running inside the repository")
  doc <- paste(readLines(path), collapse = "\n")
  for (key in c("key_columns", "key_column_rules", "rejected_columns", "grid")) {
    expect_match(doc, paste0("`", key, "`"), fixed = TRUE, info = key)
  }
})

test_that("a config's `y` is the column name, not TRUE (YAML 1.1)", {
  path <- withr::local_tempfile(fileext = ".yaml")
  writeLines(c("key_columns: [x, y]", "key_column_rules: {y: {crs: 'EPSG:32617'}}",
               "flag: yes", "off_flag: no", "letter_n: n"), path)
  read <- read_config_yaml(path)
  expect_equal(unlist(read$key_columns), c("x", "y"))
  expect_equal(names(read$key_column_rules), "y")
  expect_true(read$flag)
  expect_false(read$off_flag)
  expect_equal(read$letter_n, "n")
  expect_equal(position_columns(read), c("x", "y"))
})

# Step 2: the rules applied to forecast and target rows.

z_config <- function() {
  cfg <- test_config()
  cfg$key_columns <- c("z", "z_ref")
  cfg$rejected_columns <- list(depth_m = "depth_m is the v1 column; use z and z_ref")
  cfg
}

errors_of <- function(result) result$problems$message[result$problems$severity == "error"]
warnings_of <- function(result) result$problems$message[result$problems$severity == "warning"]

test_that("missing position columns are added empty, in the standard order", {
  out <- apply_position_rules(example_forecast(), z_config())
  expect_equal(errors_of(out), character(0))
  expect_equal(utils::tail(names(out$data), 2), c("z", "z_ref"))
  expect_true(all(is.na(out$data$z)) && all(is.na(out$data$z_ref)))
  expect_type(out$data$z, "double")
  expect_type(out$data$z_ref, "character")
  # A challenge without positions leaves the rows alone.
  expect_identical(apply_position_rules(example_forecast(), test_config())$data, example_forecast())
})

test_that("z_ref goes with z, in both directions, and must be an allowed value", {
  fc <- example_forecast()
  fc$z <- 1.5
  out <- apply_position_rules(fc, z_config())
  expect_match(errors_of(out), "`z_ref` is required whenever `z` is given \\(12 rows", all = FALSE)

  fc$z <- NA
  fc$z_ref <- "depth_m"
  expect_match(errors_of(apply_position_rules(fc, z_config())), "leave `z_ref` empty when `z` is empty",
               all = FALSE)

  fc$z <- 1.5
  fc$z_ref <- "depth"
  expect_match(errors_of(apply_position_rules(fc, z_config())), "must be depth_m or height_m",
               all = FALSE)

  fc$z_ref <- "height_m"
  expect_equal(errors_of(apply_position_rules(fc, z_config())), character(0))
})

test_that("rejected and unused columns", {
  fc <- example_forecast()
  fc$depth_m <- 1
  fc$lat <- 45
  out <- apply_position_rules(fc, z_config())
  expect_match(errors_of(out), "column `depth_m`: depth_m is the v1 column", all = FALSE)
  expect_match(warnings_of(out), "position column lat not used by this challenge; ignored")
})

test_that("numbers are checked, longitudes wrapped and positions rounded", {
  cfg <- test_config()
  cfg$key_columns <- c("lat", "lon")
  fc <- example_forecast()
  fc$lat <- 45.100000001
  fc$lon <- 275.5            # = -84.5
  out <- apply_position_rules(fc, cfg)
  expect_equal(errors_of(out), character(0))
  expect_equal(unique(out$data$lat), 45.1)
  expect_equal(unique(out$data$lon), -84.5)
  expect_match(warnings_of(out), "above 180 read as west longitude \\(12 rows\\)")

  fc$lat <- 95
  fc$lon <- "east"
  errors <- errors_of(apply_position_rules(fc, cfg))
  expect_match(errors, "`lat` must be from -90 to 90", all = FALSE)
  expect_match(errors, "`lon` must be a number", all = FALSE)

  fc$lat <- c(45, rep(NA, nrow(fc) - 1))
  fc$lon <- -84
  expect_match(errors_of(apply_position_rules(fc, cfg)), "given together or left empty together",
               all = FALSE)

  cfg$key_columns <- c("i", "j")
  fc <- example_forecast()
  fc$i <- 1.5
  fc$j <- -1
  errors <- errors_of(apply_position_rules(fc, cfg))
  expect_match(errors, "`i` must be a whole number", all = FALSE)
  expect_match(errors, "`j` must be from 0 to Inf", all = FALSE)
})

test_that("validate_forecast reports position problems and standardize_forecast applies the rules", {
  fc <- example_forecast()
  fc$z <- 1.50004
  problems <- validate_forecast(fc, z_config())
  expect_match(problems$message[problems$severity == "error"], "`z_ref` is required", all = FALSE)

  fc$z_ref <- "depth_m"
  expect_equal(sum(validate_forecast(fc, z_config())$severity == "error"), 0)
  std <- standardize_forecast(fc, z_config())
  expect_equal(unique(std$z), 1.5)
  expect_equal(unique(std$z_ref), "depth_m")
})

test_that("targets carry positions: order, rounding, duplicates and the regular grid", {
  cfg <- z_config()
  raw <- tibble::tibble(
    site_id = "AAAA", datetime = as.Date("2024-03-01") + c(0, 0, 2, 0),
    variable = c("temperature", "temperature", "temperature", "oxygen"),
    z = c(1.0004, 5, 1, NA), z_ref = c("depth_m", "depth_m", "depth_m", NA),
    observation = c(20, 15, 21, 2)
  )
  targets <- format_targets(raw, cfg, "P1D")
  expect_equal(names(targets), c("project_id", "site_id", "datetime", "duration", "z", "z_ref",
                                 "variable", "observation"))
  expect_equal(sort(unique(stats::na.omit(targets$z))), c(1, 5))
  # Two depths on the same day are not duplicates; the same depth twice is.
  expect_no_error(check_targets(targets, cfg, "Lakes", published = NULL))
  twice <- dplyr::bind_rows(targets, targets[1, ])
  expect_error(check_targets(twice, cfg, "Lakes", published = NULL), "1 duplicated rows")

  bad <- raw
  bad$z_ref[4] <- "depth_m"
  expect_error(format_targets(bad, cfg, "P1D"), "leave `z_ref` empty when `z` is empty")

  grid <- regular_grid(targets, "P1D")
  at_1m <- grid[grid$variable == "temperature" & grid$z %in% 1, ]
  expect_equal(nrow(at_1m), 3)                         # 1 to 3 March, the 2nd missing
  expect_true(is.na(at_1m$observation[2]))
  expect_equal(nrow(grid[grid$variable == "temperature" & grid$z %in% 5, ]), 1)
  expect_equal(nrow(grid[grid$variable == "oxygen", ]), 1)   # no position: its own series
})

test_that("a file over submissions$max_rows is invalid, with the count and the limit", {
  cfg <- test_config()
  cfg$submissions$max_rows <- 5
  path <- file.path(withr::local_tempdir(), "forecast.csv")
  readr::write_csv(example_forecast(), path)
  res <- suppressMessages(process_submission(path, cfg, withr::local_tempdir(),
                                             context = list(route = "repo")))
  expect_equal(res$status, "invalid")
  expect_match(res$reason, "the file has 12 rows; this challenge reads at most 5 per file")
  cfg$submissions$max_rows <- 0
  expect_match(config_problems(cfg)$message, "must be a number of rows, 1 or more", all = FALSE)
})

# Step 3: every stage carries positions.

depth_forecast <- function() {
  fc <- example_forecast()   # normal, sites AAAA and BBBB, 3 days, temperature
  at <- function(z, z_ref) dplyr::mutate(fc, z = z, z_ref = z_ref)
  dplyr::bind_rows(
    at(1, "depth_m"),
    dplyr::mutate(at(5, "depth_m"), prediction = prediction + 100),  # far off: a worse score
    at(9, "depth_m"),                                                # no target here
    dplyr::mutate(at(NA, NA_character_), variable = "oxygen")        # no position
  )
}

test_that("summaries keep each position apart", {
  skip_if_not_installed("score4cast")
  std <- standardize_forecast(depth_forecast(), z_config())
  s <- summarize_submission(std)
  # One summary row per forecast row of the normal family: per site, day, variable, position.
  expect_equal(nrow(s), nrow(std) / 2)
  temps <- s[s$variable == "temperature" & s$site_id == "AAAA" &
               as.Date(s$datetime) == as.Date("2024-03-01"), ]
  expect_setequal(temps$z, c(1, 5, 9))
  expect_equal(temps$mean[temps$z == 5] - temps$mean[temps$z == 1], 100)
})

test_that("scoring joins each position to its own target, missing matching missing", {
  skip_if_not_installed("duckdbfs")
  skip_if_not_installed("score4cast")
  root <- withr::local_tempdir()
  cfg <- local_scoring_store(root, with_forecasts = FALSE)
  cfg$key_columns <- c("z", "z_ref")
  targets <- tibble::tibble(
    project_id = "testcast", site_id = "AAAA", duration = "P1D",
    datetime = as.POSIXct("2024-03-02", tz = "UTC"),
    z = c(1, 5, NA), z_ref = c("depth_m", "depth_m", NA),
    variable = c("temperature", "temperature", "oxygen"), observation = c(10, 10, 7)
  )
  readr::write_csv(targets, cfg$target_groups$Lakes$targets_file)
  fc <- standardize_forecast(depth_forecast(), cfg,
                             pub_datetime = as.POSIXct("2024-03-01 12:00:00", tz = "UTC"))
  dir.create(file.path(root, "forecasts"), recursive = TRUE)
  duckdbfs::write_dataset(fc, file.path(root, "forecasts", "bundled-parquet"),
                          format = "parquet", partitioning = c("project_id", "variable"))
  conn <- local_duckdb()
  groups <- suppressMessages(prepare_scoring(cfg, since = as.Date("2024-01-01"), conn = conn))
  expect_setequal(groups$variable, c("temperature", "oxygen"))
  joined <- open_scratch(cfg, "score_me", conn) |> dplyr::collect()
  # AAAA on 2 March only: temperature at 1 m and 5 m (2 rows each, mu and sigma), oxygen with no
  # position (2 rows); nothing at 9 m, which has no target.
  expect_equal(nrow(joined), 6)
  expect_setequal(unique(joined$z), c(1, 5, NA))

  scores <- score_rows(joined)
  expect_equal(nrow(scores), 3)
  t1 <- scores$crps[scores$variable == "temperature" & scores$z %in% 1]
  t5 <- scores$crps[scores$variable == "temperature" & scores$z %in% 5]
  expect_lt(t1, t5)                          # each depth scored against its own observation
  expect_true(is.na(scores$z[scores$variable == "oxygen"]))
})

test_that("merging scores replaces rows per position, and fills positions into old scores", {
  conn <- local_duckdb()
  dir <- withr::local_tempdir()
  base <- scored_row()
  old <- dplyr::bind_rows(dplyr::mutate(base, z = 1, z_ref = "depth_m", crps = 1),
                          dplyr::mutate(base, z = 5, z_ref = "depth_m", crps = 2))
  old_path <- file.path(dir, "old.parquet")
  arrow::write_parquet(old, old_path)
  new <- dplyr::mutate(base, z = 5, z_ref = "depth_m", crps = 9)
  merged <- dplyr::collect(merge_scores(new, old_path, conn = conn))
  expect_equal(nrow(merged), 2)
  expect_equal(merged$crps[merged$z == 1], 1)   # the other depth is kept
  expect_equal(merged$crps[merged$z == 5], 9)   # this depth is replaced

  # Scores written before the challenge had positions read as position-free rows.
  plain_path <- file.path(dir, "plain.parquet")
  arrow::write_parquet(base, plain_path)
  merged <- dplyr::collect(merge_scores(new, plain_path, conn = conn))
  expect_equal(nrow(merged), 2)
  expect_true(any(is.na(merged$z)))
})

test_that("a bundle and new rows with different columns are stacked by name", {
  dir <- withr::local_tempdir()
  old <- write_rows(dir, "old.parquet")
  new <- write_rows(dir, "new.parquet", pub_datetime = as.POSIXct("2024-03-02 12:00:00", tz = "UTC"),
                    z = 1.5, z_ref = "depth_m")
  out <- read_all(merge_bundle(new, old, file.path(dir, "bundle.parquet")))
  expect_equal(nrow(out), 2)
  expect_equal(sum(is.na(out$z)), 1)
  expect_equal(out$z_ref[!is.na(out$z)], "depth_m")
})

test_that("with_position_columns adds typed empty columns to data frames and lazy tables", {
  cfg <- z_config()
  df <- with_position_columns(tibble::tibble(a = 1), cfg)
  expect_type(df$z, "double")
  expect_type(df$z_ref, "character")
  conn <- local_duckdb()
  lazy <- dplyr::copy_to(conn, tibble::tibble(a = 1), "t_positions")
  out <- dplyr::collect(with_position_columns(lazy, cfg))
  expect_type(out$z, "double")
  expect_type(out$z_ref, "character")
})

test_that("forecast and targets files have one entry per position", {
  now <- as.POSIXct("2024-03-10", tz = "UTC")
  ref <- as.POSIXct("2024-03-05", tz = "UTC")
  v <- list(variable = "temperature", id = "temperature_P1D", duration = "P1D", max_horizon = 30)
  latest <- tidyr::expand_grid(model_id = "m", site_id = "AAAA", variable = "temperature",
                               z = c(1, 5)) |>
    dplyr::mutate(z_ref = "depth_m", reference_datetime = ref, datetime = ref + 86400,
                  mean = z * 10, `quantile02.5` = mean - 1, `quantile97.5` = mean + 1)
  obs <- tibble::tibble(site_id = "AAAA", variable = "temperature", duration = "P1D",
                        datetime = ref - 86400 * 0:1, z = 1, z_ref = "depth_m",
                        observation = c(10, 11))
  scored <- dplyr::mutate(latest[0, ], observation = numeric())
  file <- forecast_json(v, "AAAA", latest, scored, obs, now)
  expect_equal(vapply(file$positions, `[[`, character(1), "key"),
               c("z=1;z_ref=depth_m", "z=5;z_ref=depth_m"))
  expect_equal(vapply(file$positions, `[[`, character(1), "label"), c("1 m deep", "5 m deep"))
  expect_equal(file$positions[[2]]$position, list(z = 5, z_ref = "depth_m"))
  # Each position has its own forecast and observations; the top level is the first's.
  expect_equal(unlist(file$positions[[2]]$sets[[1]]$models$m$m), 50)
  expect_length(unlist(file$positions[[2]]$obs$v), 0)
  expect_equal(file$obs, file$positions[[1]]$obs)

  targets <- targets_json(v, obs, now)
  expect_equal(targets$sites$AAAA$positions[[1]]$key, "z=1;z_ref=depth_m")
  expect_equal(unlist(targets$sites$AAAA$v), c(11, 10))

  # Without position columns the files are as before: no positions list.
  plain <- forecast_json(v, "AAAA", dplyr::select(latest[1, ], -"z", -"z_ref"), dplyr::select(scored, -"z", -"z_ref"),
                         dplyr::select(obs, -"z", -"z_ref"), now)
  expect_null(plain$positions)
  expect_equal(names(plain), c("schema", "variable", "site_id", "obs", "sets", "updated"))
})

test_that("a variable and site with no rows at all still make a file", {
  now <- as.POSIXct("2024-03-10", tz = "UTC")
  v <- list(variable = "temperature", id = "temperature_P1D", duration = "P1D", max_horizon = 30)
  ref <- as.POSIXct("2024-03-05", tz = "UTC")
  latest <- tibble::tibble(model_id = "m", site_id = "AAAA", variable = "temperature", z = 1,
                           z_ref = "depth_m", reference_datetime = ref, datetime = ref + 86400,
                           mean = 1)
  obs <- tibble::tibble(site_id = "AAAA", variable = "temperature", duration = "P1D",
                        datetime = ref, z = 1, z_ref = "depth_m", observation = 1)
  file <- forecast_json(v, "BBBB", latest, latest[0, ], obs, now)
  expect_null(file$positions)
  expect_equal(file$site_id, "BBBB")
  expect_length(unlist(file$obs$v), 0)
})

test_that("a position with no value is labelled, and rows match missing to missing", {
  expect_equal(position_entry(tibble::tibble(z = NA_real_, z_ref = NA_character_))$key, "none")
  expect_equal(position_label(list()), "No position")
  expect_equal(position_label(list(lat = 45.1, lon = -84.2)), "45.1, -84.2")
  expect_equal(position_label(list(i = 3, j = 4)), "cell (3, 4)")
  df <- tibble::tibble(z = c(1, NA), z_ref = c("depth_m", NA))
  expect_equal(nrow(rows_at(df, tibble::tibble(z = NA_real_, z_ref = NA_character_))), 1)
})

test_that("the leaderboard compares a model with the baseline at the same position", {
  conn <- local_duckdb()
  now <- as.POSIXct("2024-03-10", tz = "UTC")
  scores <- tidyr::expand_grid(model_id = c("m", "climatology"), z = c(1, 5)) |>
    dplyr::mutate(variable = "temperature", site_id = "AAAA", z_ref = "depth_m",
                  reference_datetime = as.POSIXct("2024-03-05", tz = "UTC"),
                  datetime = as.POSIXct("2024-03-06", tz = "UTC"),
                  crps = ifelse(model_id == "m", 1, z))   # baseline 1 at 1 m, 5 at 5 m
  lazy <- dplyr::copy_to(conn, scores, "scores_positions")
  baselines <- tibble::tibble(variable = "temperature", duration = "P1D",
                              baseline_model = "climatology")
  rows <- leaderboard_rows(lazy, baselines, now, windows = 30, max_horizon = 35, conn = conn) |>
    dplyr::filter(.data$model_id == "m") |> dplyr::collect()
  expect_equal(nrow(rows), 2)                     # not 4: no cross-depth matches
  expect_equal(sort(rows$crps_base), c(1, 5))
})

test_that("the Data page describes the challenge's position columns", {
  columns <- dataset_columns_for(z_config())
  names_of <- function(name) vapply(columns[[name]], `[`, character(1), 1)
  expect_equal(names_of("targets")[4:7], c("duration", "z", "z_ref", "variable"))
  expect_equal(names_of("forecasts")[6:8], c("site_id", "z", "z_ref"))
  expect_identical(dataset_columns_for(test_config()), dataset_columns)
})

test_that("the Python tools ship the same position rules", {
  copy <- test_path("..", "..", "tools", "python", "src", "challenge_tools", "data",
                    "position_columns.yaml")
  skip_if_not(file.exists(copy), "not running inside the repository")
  expect_identical(readLines(copy), readLines(system.file("extdata", "position_columns.yaml",
                                                           package = "challengeci")))
})

test_that("the engine agrees with the tools on the shared position cases", {
  path <- test_path("..", "..", "tools", "fixtures", "position_cases.yaml")
  skip_if_not(file.exists(path), "tools/ is not in the built package")
  for (case in read_config_yaml(path)) {
    rows <- tibble::as_tibble(lapply(case$rows, function(v) {
      v <- unlist(lapply(v, function(x) if (is.null(x)) NA else x))
      v
    }))
    out <- apply_position_rules(rows, case$config)
    errors <- out$problems$message[out$problems$severity == "error"]
    warnings <- out$problems$message[out$problems$severity == "warning"]
    expect_equal(length(errors), length(case$errors), info = case$name)
    for (e in case$errors) expect_true(any(grepl(e, errors, fixed = TRUE)), info = paste(case$name, e))
    for (w in case$warnings) {
      expect_true(any(grepl(w, warnings, fixed = TRUE)), info = paste(case$name, w))
    }
  }
})
