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
