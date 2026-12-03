# Supporting data: published like targets, but not forecast or scored.

supporting_config <- function() {
  cfg <- test_config()
  cfg$key_columns <- c("z", "z_ref")
  cfg$supporting_data_bucket <- "test-bucket/supporting_data"
  cfg$supporting_data <- list(list(name = "hourly-insitu", duration = "PT1H",
                                   description = "Hourly temperature profiles."))
  cfg
}

hourly_rows <- function() {
  tibble::tibble(
    site_id = "AAAA",
    datetime = as.POSIXct("2024-03-01", tz = "UTC") + 3600 * c(0, 0, 1),
    variable = "Temp_C_mean",                      # not a configured variable
    z = c(1.0004, 5, 1), z_ref = "depth_m", observation = c(10, 8, 11)
  )
}

test_that("supporting data are written like targets, without the configured-variable check", {
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = withr::local_tempdir())
  cfg <- supporting_config()
  dest <- suppressMessages(write_supporting_data(hourly_rows(), cfg, "hourly-insitu", "PT1H"))
  expect_match(dest, "supporting_data/project_id=testcast/duration=PT1H/hourly-insitu.parquet",
               fixed = TRUE)
  files <- list.files(dry_run_dir(), recursive = TRUE, full.names = TRUE)
  parquet <- files[grepl("hourly-insitu\\.parquet$", files)]
  expect_length(parquet, 1)
  expect_length(files[grepl("hourly-insitu\\.csv$", files)], 1)
  out <- arrow::read_parquet(parquet)
  expect_equal(names(out), c("project_id", "site_id", "datetime", "duration", "z", "z_ref",
                             "variable", "observation"))
  expect_equal(out$z, c(1, 1, 5))                  # rounded, sorted by position then time
  expect_equal(unique(out$duration), "PT1H")
})

test_that("supporting data follow the position rules and refuse duplicates", {
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = withr::local_tempdir())
  cfg <- supporting_config()
  bad <- hourly_rows()
  bad$z_ref[1] <- NA
  expect_error(write_supporting_data(bad, cfg, "hourly-insitu", "PT1H"), "z_ref` is required")
  twice <- dplyr::bind_rows(hourly_rows(), hourly_rows()[1, ])
  expect_error(write_supporting_data(twice, cfg, "hourly-insitu", "PT1H"), "1 duplicated row")
  expect_error(write_supporting_data(hourly_rows(), cfg, "hourly insitu", "PT1H"), "letters, digits")
  expect_error(write_supporting_data(hourly_rows(), cfg, "x", "hourly"), "ISO 8601")
})

test_that("the supporting_data list is checked", {
  cfg <- supporting_config()
  messages <- function(cfg) {
    p <- config_problems(cfg)
    p$message[p$key == "supporting_data"]
  }
  expect_equal(messages(cfg), character(0))
  cfg$supporting_data <- list(list(name = "a b", duration = "hourly", description = 3))
  m <- messages(cfg)
  expect_match(m, "`name` must be", all = FALSE)
  expect_match(m, "`duration` must be", all = FALSE)
  expect_match(m, "`description` must be a single string", all = FALSE)
  cfg <- supporting_config()
  cfg$supporting_data_bucket <- NULL
  expect_match(messages(cfg), "needs `supporting_data_bucket`", all = FALSE)
})

test_that("the Data page lists each supporting file with the targets' columns", {
  cfg <- supporting_config()
  cfg$endpoint <- "store.example.org"
  datasets <- dashboard_datasets(cfg, tibble::tibble(group = "Lakes"))
  entry <- purrr::keep(datasets, \(d) d$id == "supporting-hourly-insitu")[[1]]
  expect_match(entry$urls[[1]], "duration=PT1H/hourly-insitu.parquet", fixed = TRUE)
  expect_match(entry$about, "Hourly temperature profiles. Not forecast or scored")
  expect_true("z" %in% vapply(entry$columns, `[[`, character(1), "name"))
})

test_that("the GEFS datasets are described with the weather stage's columns", {
  cfg <- supporting_config()
  cfg$endpoint <- "store.example.org"
  cfg$supporting_data <- list(list(name = "gefs-analysis", duration = "PT1H",
                                   partition = "year", columns = "weather"))
  datasets <- dashboard_datasets(cfg, tibble::tibble(group = "Lakes"))
  entry <- purrr::keep(datasets, \(d) d$id == "supporting-gefs-analysis")[[1]]
  names <- vapply(entry$columns, `[[`, character(1), "name")
  expect_setequal(names, c("site_id", "latitude", "longitude", "reference_datetime", "datetime",
                           "family", "parameter", "variable", "prediction"))
})

test_that("a partitioned dataset is written one file per partition, and read back", {
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = withr::local_tempdir())
  cfg <- test_config()
  cfg$supporting_data_bucket <- "test-bucket/supporting"
  fc <- tidyr::expand_grid(site_id = c("bvre", "fcre"), parameter = 0:1,
                           reference_datetime = as.POSIXct(c("2026-12-01", "2026-12-02"), tz = "UTC"),
                           hour = 1:3, variable = "temperature_2m") |>
    dplyr::mutate(datetime = reference_datetime + hour * 3600, family = "ensemble", prediction = hour) |>
    dplyr::select(-"hour")
  files <- write_supporting_partitions(fc, cfg, "gefs-forecast", "PT1H", "reference_date")
  expect_length(files, 2)
  expect_match(files[1], "duration=PT1H/gefs-forecast/reference_date=2026-12-01/part-0.parquet$")
  back <- read_supporting_partition(cfg, "gefs-forecast", "PT1H", "reference_date", "2026-12-01")
  expect_equal(nrow(back), 12)
  expect_equal(back$site_id[1:6], rep("bvre", 6))       # sorted by site first
  # A partition that is neither written locally nor in the store.
  local_mocked_bindings(remote_connect = function(...) invisible(), remote_exists = function(...) FALSE)
  expect_null(read_supporting_partition(cfg, "gefs-forecast", "PT1H", "reference_date", "2026-12-09"))
  expect_match(supporting_data_url(cfg, "gefs-forecast", "PT1H", partition = "reference_date"),
               "gefs-forecast/$")
  # By year, from datetime.
  obs <- tibble::tibble(site_id = "fcre", variable = "temperature_2m", observation = 1:2,
                        datetime = as.POSIXct(c("2025-12-31 23:00", "2026-01-01 00:00"), tz = "UTC"))
  expect_length(write_supporting_partitions(obs, cfg, "gefs-analysis", "PT1H", "year"), 2)
  expect_error(write_supporting_partitions(obs, cfg, "x", "PT1H", "reference_date"), "reference_datetime")
})

test_that("partition and columns are checked in the config", {
  cfg <- test_config()
  cfg$supporting_data_bucket <- "b/s"
  cfg$supporting_data <- list(list(name = "a", duration = "PT1H", partition = "month", columns = "x"))
  p <- supporting_data_problems(cfg)
  expect_true(any(grepl("partition", p)) && any(grepl("columns", p)))
  cfg$supporting_data <- list(list(name = "a", duration = "PT1H", partition = "year", columns = "weather"))
  expect_length(supporting_data_problems(cfg), 0)
})
