# A config with the targets laid out as recommended: the native parquet under
# `targets_bucket`, the CSV copy in a folder of its own.
layout_cfg <- function() {
  cfg <- test_config()
  group <- cfg$target_groups$Lakes
  group$targets_file <- paste0("https://s3.example.org/test-bucket/challenges/targets-csv/",
                               "project_id=testcast/duration=P1D/lakes-targets.csv")
  group$targets_parquet_file <- paste0("https://s3.example.org/test-bucket/challenges/targets/",
                                       "project_id=testcast/duration=P1D/lakes-targets.parquet")
  cfg$target_groups$Lakes <- group
  cfg
}
tree <- "main/test-bucket/challenges"
leaf <- "project_id=testcast/duration=P1D"

targets_fixture <- function(n_sites = 2, days = 3) {
  tidyr::expand_grid(site_id = c("AAAA", "BBBB", "CCCC")[seq_len(n_sites)],
                     datetime = as.Date("2024-03-01") + 0:(days - 1),
                     variable = c("temperature", "oxygen")) |>
    dplyr::mutate(observation = 1)
}

test_that("targets_object() turns the targets URLs into store paths", {
  cfg <- test_config()
  # The native file is the parquet named from the CSV's address.
  expect_equal(targets_object(cfg, "Lakes"), "main/test-bucket/lakes-targets.parquet")
  expect_equal(targets_object(cfg, "Lakes", format = "csv"), "main/test-bucket/lakes-targets.csv.gz")
  expect_equal(targets_url(cfg, "Lakes", "csv"), cfg$target_groups$Lakes$targets_file)
  cfg$target_groups$Lakes$targets_file <- "https://s3.example.org/test-bucket/lakes-targets.csv"
  expect_equal(targets_url(cfg, "Lakes"), "https://s3.example.org/test-bucket/lakes-targets.parquet")
  # The native file can be named separately.
  cfg$target_groups$Lakes$targets_parquet_file <- "https://s3.example.org/test-bucket/native/lakes.parquet"
  expect_equal(targets_object(cfg, "Lakes"), "main/test-bucket/native/lakes.parquet")
  # The grid and the snapshots have folder trees of their own, named from targets_bucket.
  cfg <- layout_cfg()
  expect_equal(targets_object(cfg, "Lakes"), file.path(tree, "targets", leaf, "lakes-targets.parquet"))
  expect_equal(targets_object(cfg, "Lakes", format = "csv"),
               file.path(tree, "targets-csv", leaf, "lakes-targets.csv"))
  expect_equal(targets_object(cfg, "Lakes", format = "grid"),
               file.path(tree, "targets-grid", leaf, "lakes-targets-grid.parquet"))
  expect_equal(snapshot_url(cfg, "Lakes", "2026-11-30"),
               paste0("https://s3.example.org/test-bucket/challenges/targets-snapshots/", leaf,
                      "/pub_date=2026-11-30/lakes-targets.parquet"))
  # ... so the native file must be under targets_bucket for them.
  expect_error(targets_url(test_config(), "Lakes", "grid"), "must be under")
  cfg$target_groups$Lakes$targets_file <- "https://elsewhere.org/x.csv"
  expect_error(targets_object(cfg, "Lakes", format = "csv"), "must be a URL starting")
  cfg$target_groups$Lakes$targets_parquet_file <- NULL
  expect_error(targets_object(cfg, "Lakes"), "must be a URL starting")
  expect_null(targets_url(list(target_groups = list(G = list(variable = "x"))), "G"))
})

test_that("format_targets() gives the standard columns and types", {
  raw <- targets_fixture() |> dplyr::mutate(observation = c(NaN, rep(2, 11)))
  out <- format_targets(raw, test_config(), "P1D")
  expect_named(out, c("project_id", "site_id", "datetime", "duration", "variable", "observation"))
  expect_s3_class(out$datetime, "POSIXct")
  expect_equal(unique(out$project_id), "testcast")
  expect_equal(sum(is.na(out$observation)), 1)
  expect_false(any(is.nan(out$observation)))
  expect_error(format_targets(dplyr::select(raw, -"site_id"), test_config(), "P1D"), "site_id")
})

test_that("check_targets() passes good targets", {
  cfg <- test_config()
  new <- format_targets(targets_fixture(days = 4), cfg, "P1D")
  old <- format_targets(targets_fixture(days = 3), cfg, "P1D")
  expect_message(out <- check_targets(new, cfg, "Lakes", published = old), "published")
  expect_identical(out, new)
  # Nothing published yet.
  expect_silent(check_targets(new, cfg, "Lakes", published = NULL))
})

test_that("check_targets() stops bad targets from replacing good ones", {
  cfg <- test_config()
  old <- format_targets(targets_fixture(n_sites = 2, days = 10), cfg, "P1D")
  fails <- function(new, pattern) {
    expect_error(suppressMessages(check_targets(new, cfg, "Lakes", published = old)), pattern)
  }
  fails(format_targets(targets_fixture(n_sites = 2, days = 5), cfg, "P1D"), "fewer than 95%")
  fails(format_targets(targets_fixture(n_sites = 1, days = 20), cfg, "P1D"), "sites missing: BBBB")
  fails(dplyr::filter(old, variable == "oxygen") |>
          dplyr::bind_rows(dplyr::mutate(dplyr::filter(old, variable == "oxygen"),
                                         datetime = datetime + 86400 * 30)),
        "variables missing: temperature")
  fails(dplyr::bind_rows(old, old[1, ]), "1 duplicated")
  fails(dplyr::mutate(old, variable = dplyr::if_else(variable == "oxygen", "salinity", variable)),
        "not in the config: salinity")
  fails(dplyr::select(old, -"duration"), "standard")
  fails(dplyr::mutate(old, datetime = datetime + 3600 * 13), "not at 00:00 UTC")
})

test_that("write_targets() writes the native parquet and a CSV of the same rows", {
  dir <- withr::local_tempdir()
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = dir)
  cfg <- test_config()
  cfg$target_groups$Lakes$targets_file <- "https://s3.example.org/test-bucket/lakes-targets.csv"
  targets <- format_targets(targets_fixture(), cfg, "P1D") |>
    dplyr::mutate(observation = dplyr::if_else(dplyr::row_number() == 2, NA_real_, observation))
  expect_message(write_targets(targets, cfg, "Lakes"), "DRY RUN")

  native <- read_targets_data(file.path(dir, "main/test-bucket/lakes-targets.parquet"))
  expect_equal(nrow(native), nrow(targets))
  expect_named(native, names(targets))
  expect_s3_class(native$datetime, "POSIXct")
  expect_type(native$observation, "double")
  expect_equal(sum(is.na(native$observation)), 1)
  # Sorted by variable, site and time.
  expect_equal(native[order(native$variable, native$site_id, native$datetime), ]$datetime,
               native$datetime)

  # The CSV is plain text, readable as it is, with the same rows.
  csv <- file.path(dir, "main/test-bucket/lakes-targets.csv")
  expect_match(readLines(csv, 1), "project_id,site_id,datetime")
  expect_equal(nrow(readr::read_csv(csv, show_col_types = FALSE)), nrow(targets))
  # No grid and no snapshot unless asked for.
  expect_false(file.exists(file.path(dir, "main/test-bucket/lakes-targets-grid.parquet")))
  expect_false(dir.exists(file.path(dir, "main/test-bucket/snapshots")))
})

test_that("the parquet says what it is in its file metadata", {
  dir <- withr::local_tempdir()
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = dir)
  cfg <- test_config()
  suppressMessages(write_targets(format_targets(targets_fixture(), cfg, "P1D"), cfg, "Lakes"))
  conn <- local_duckdb()
  meta <- DBI::dbGetQuery(conn, paste0(
    "SELECT key::VARCHAR AS key, value::VARCHAR AS value FROM parquet_kv_metadata('",
    file.path(dir, "main/test-bucket/lakes-targets.parquet"), "')"))
  value <- function(key) meta$value[meta$key == key]
  expect_equal(value("challenge"), "testcast")
  expect_equal(value("group"), "Lakes")
  expect_equal(value("duration"), "P1D")
  expect_equal(value("regular_grid"), "false")
  expect_match(value("variables"), "temperature")
})

test_that("a .csv.gz targets_file is still written gzipped", {
  dir <- withr::local_tempdir()
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = dir)
  cfg <- test_config()
  suppressMessages(write_targets(format_targets(targets_fixture(), cfg, "P1D"), cfg, "Lakes"))
  gz <- file.path(dir, "main/test-bucket/lakes-targets.csv.gz")
  expect_equal(readBin(gz, "raw", 2), as.raw(c(0x1f, 0x8b)))
})

test_that("duration_seconds() understands durations of a fixed length", {
  expect_equal(duration_seconds("P1D"), 86400)
  expect_equal(duration_seconds("P1W"), 604800)
  expect_equal(duration_seconds("PT1H"), 3600)
  expect_equal(duration_seconds("PT30M"), 1800)
  expect_equal(duration_seconds("P1DT12H"), 129600)
  for (bad in c("P1M", "P1Y", "daily", "P", "PT")) {
    expect_error(duration_seconds(bad), "weeks, days, hours")
  }
})

test_that("regular_grid() gives every series a row for each step of its span", {
  cfg <- test_config()
  day <- function(...) as.POSIXct("2024-03-01", tz = "UTC") + 86400 * c(...)
  targets <- tibble::tibble(
    project_id = "testcast", duration = "P1D",
    site_id = c("A", "A", "A", "B", "B"),
    variable = "temperature",
    datetime = c(day(0, 1, 4), day(2, 3)),
    observation = c(1, NA, 3, 4, 5)
  )
  grid <- regular_grid(targets, "P1D")
  expect_named(grid, c("project_id", "site_id", "datetime", "duration", "variable", "observation"))
  # A runs 1 to 5 March (the gap is filled), B 3 to 4 March (no padding to the end).
  expect_equal(nrow(grid), 5 + 2)
  a <- grid[grid$site_id == "A", ]
  expect_equal(a$datetime, day(0:4))
  expect_equal(a$observation, c(1, NA, NA, NA, 3))
  expect_equal(grid$project_id, rep("testcast", 7))
  expect_equal(unique(grid$duration), "P1D")
  # Weekly series step by a week.
  weekly <- regular_grid(dplyr::mutate(targets[c(1, 3), ], datetime = day(0, 14), duration = "P1W"),
                         "P1W")
  expect_equal(weekly$datetime, day(0, 7, 14))
})

test_that("targets$regular_grid also writes the grid, in a tree of its own", {
  dir <- withr::local_tempdir()
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = dir)
  cfg <- layout_cfg()
  cfg$targets$regular_grid <- TRUE
  targets <- format_targets(targets_fixture(), cfg, "P1D") |>
    dplyr::filter(!(site_id == "AAAA" & variable == "oxygen" & datetime == as.Date("2024-03-02")))
  suppressMessages(write_targets(targets, cfg, "Lakes"))
  grid <- read_targets_data(file.path(dir, tree, "targets-grid", leaf, "lakes-targets-grid.parquet"))
  expect_equal(nrow(grid), nrow(targets) + 1)
  expect_equal(sum(is.na(grid$observation)), 1)
})

test_that("a folder of native targets holds nothing else, whatever is switched on", {
  dir <- withr::local_tempdir()
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = dir)
  testthat::local_mocked_bindings(
    remote_connect = function(...) invisible(NULL),
    remote_files = function(path) tibble::tibble(path = character())
  )
  cfg <- layout_cfg()
  cfg$targets <- list(regular_grid = TRUE, snapshots = list(every = "daily"))
  targets <- format_targets(targets_fixture(), cfg, "P1D")
  suppressMessages(write_targets(targets, cfg, "Lakes",
                                 today = as.POSIXct("2026-11-30 03:00", tz = "UTC")))
  files <- function(folder) list.files(file.path(dir, tree, folder), recursive = TRUE)
  expect_equal(files("targets"), file.path(leaf, "lakes-targets.parquet"))
  expect_equal(files("targets-csv"), file.path(leaf, "lakes-targets.csv"))
  expect_equal(files("targets-grid"), file.path(leaf, "lakes-targets-grid.parquet"))
  expect_equal(files("targets-snapshots"),
               file.path(leaf, "pub_date=2026-11-30", "lakes-targets.parquet"))

  # So reading a tree as a dataset gives each file's rows once.
  conn <- local_duckdb()
  read_tree <- function(folder) {
    duckdbfs::open_dataset(file.path(dir, tree, folder, "**", "*.parquet"), format = "parquet",
                           conn = conn, recursive = FALSE) |>
      dplyr::collect()
  }
  expect_equal(nrow(read_tree("targets")), nrow(targets))
  # The snapshots, opened as a tree, carry their date as the `pub_date` partition.
  snaps <- duckdbfs::open_dataset(file.path(dir, tree, "targets-snapshots"), format = "parquet",
                                  conn = conn) |>
    dplyr::collect()
  expect_equal(nrow(snaps), nrow(targets))
  expect_equal(as.character(unique(snaps$pub_date)), "2026-11-30")
})

test_that("a snapshot is due once per day, week or month", {
  expect_equal(snapshot_period("2026-11-30", "daily"), "2026-11-30")
  # Weeks start on Monday: 30 Nov 2026 is a Monday, 29 Nov a Sunday.
  expect_equal(snapshot_period(c("2026-11-30", "2026-12-06", "2026-11-29"), "weekly"),
               c("2026-11-30", "2026-11-30", "2026-11-23"))
  expect_equal(snapshot_period(c("2026-11-30", "2026-12-01"), "monthly"), c("2026-11", "2026-12"))
  expect_equal(snapshot_period(as.Date(character()), "weekly"), character())
  expect_error(snapshot_period("2026-11-30", "yearly"), "Unknown")
})

# `existing`: the dates of the snapshots already in the store.
snapshot_fixture <- function(existing = character(), every = "weekly", env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = dir, .local_envir = env)
  cfg <- layout_cfg()
  cfg$targets$snapshots$every <- every
  listed <- NULL
  testthat::local_mocked_bindings(
    remote_connect = function(...) invisible(NULL),
    remote_files = function(path) {
      listed <<- path
      # One group's file per date, and another group's, which is not counted.
      tibble::tibble(path = c(
        file.path(path, paste0("pub_date=", existing), "lakes-targets.parquet"),
        file.path(path, paste0("pub_date=", existing), "other-targets.parquet")))
    },
    .env = env
  )
  list(dir = dir, cfg = cfg, listed = function() listed,
       snapshots = function() {
         list.files(file.path(dir, tree, "targets-snapshots"), recursive = TRUE)
       })
}

test_that("targets$snapshots keeps a dated copy of the native file in snapshots/", {
  fx <- snapshot_fixture()
  targets <- format_targets(targets_fixture(), fx$cfg, "P1D")
  now <- as.POSIXct("2026-11-30 03:30:00", tz = "UTC")
  suppressMessages(write_targets(targets, fx$cfg, "Lakes", today = now))
  copy <- file.path(fx$dir, tree, "targets-snapshots", leaf, "pub_date=2026-11-30",
                    "lakes-targets.parquet")
  expect_true(file.exists(copy))
  # It is the native file as it was.
  # (read by its path, it also carries its `pub_date` partition.)
  expect_equal(dplyr::select(read_targets_data(copy), -"pub_date"),
               read_targets_data(file.path(fx$dir, tree, "targets", leaf, "lakes-targets.parquet")))
  # The listing looked at this group's series in the snapshot tree.
  expect_equal(fx$listed(), file.path("main_public/test-bucket/challenges/targets-snapshots", leaf, ""))
})

test_that("a period that has a snapshot gets no second one, a new period does", {
  fx <- snapshot_fixture(existing = "2026-11-26")    # a Thursday
  targets <- format_targets(targets_fixture(), fx$cfg, "P1D")
  snapshots <- fx$snapshots
  # The same week (Mon 23 to Sun 29 Nov): none.
  suppressMessages(write_targets(targets, fx$cfg, "Lakes",
                                 today = as.POSIXct("2026-11-28 12:00:00", tz = "UTC")))
  expect_length(snapshots(), 0)
  # The next week: one, named for the day of the run, however late in the week.
  suppressMessages(write_targets(targets, fx$cfg, "Lakes",
                                 today = as.POSIXct("2026-12-03 12:00:00", tz = "UTC")))
  expect_equal(snapshots(), file.path(leaf, "pub_date=2026-12-03", "lakes-targets.parquet"))
  # Daily: every day has its own.
  fx <- snapshot_fixture(existing = "2026-11-26", every = "daily")
  suppressMessages(write_targets(format_targets(targets_fixture(), fx$cfg, "P1D"), fx$cfg, "Lakes",
                                 today = as.POSIXct("2026-11-27 00:10:00", tz = "UTC")))
  expect_equal(fx$snapshots(), file.path(leaf, "pub_date=2026-11-27", "lakes-targets.parquet"))
})

test_that("the targets settings are checked", {
  cfg <- test_config()
  errors <- function(key, value) {
    cfg$targets <- if (key == "regular_grid") list(regular_grid = value) else {
      list(snapshots = list(every = value))
    }
    p <- config_problems(cfg)
    p$message[p$severity == "error" & grepl("^targets", p$key)]
  }
  expect_length(errors("regular_grid", TRUE), 0)
  expect_length(errors("every", "monthly"), 0)
  expect_match(errors("regular_grid", "yes"), "true or false")
  expect_match(errors("every", "hourly"), "weekly")
  expect_equal(config_defaults()$targets, list(regular_grid = FALSE, snapshots = list(every = "none")))
})

test_that("targets_files() reads an earlier dry run's targets in a dry run", {
  testthat::local_mocked_bindings(published_format = function(cfg, group) "parquet")
  cfg <- test_config()
  native <- targets_url(cfg, "Lakes")
  dir <- withr::local_tempdir()
  withr::local_envvar(DRY_RUN = "false", DRY_RUN_DIR = dir)
  expect_equal(targets_files(cfg), native)

  withr::local_envvar(DRY_RUN = "true")
  expect_equal(targets_files(cfg), native)  # nothing written yet
  local <- file.path(dir, "main/test-bucket/lakes-targets.parquet")
  dir.create(dirname(local), recursive = TRUE)
  file.create(local)
  expect_message(files <- targets_files(cfg), "DRY RUN")
  expect_equal(files, local)
})

private_cfg <- function() {
  cfg <- test_config()
  cfg$public_read <- FALSE
  cfg$target_groups$Lakes$targets_file <- "https://s3.example.org/test-bucket/lakes-targets.csv.gz"
  cfg
}

test_that("reads are anonymous unless public_read is false", {
  expect_true(anonymous_reads(test_config()))
  expect_true(anonymous_reads(list(public_read = TRUE)))
  expect_false(anonymous_reads(list(public_read = FALSE)))
  expect_error(validate_config(utils::modifyList(test_config(), list(public_read = "no"))),
               "public_read")
})

test_that("a public store's targets are read by URL, a private store's are downloaded", {
  published <- "parquet"
  testthat::local_mocked_bindings(published_format = function(cfg, group) published)
  cfg <- test_config()
  url <- "https://s3.example.org/test-bucket/lakes-targets.csv.gz"
  expect_equal(targets_files(cfg, url), "https://s3.example.org/test-bucket/lakes-targets.parquet")
  # A group that has not published its parquet yet is read from its CSV.
  published <- "csv"
  expect_equal(targets_files(cfg, url), url)

  downloaded <- NULL
  testthat::local_mocked_bindings(download_targets = function(cfg, object) {
    downloaded <<- object
    "/tmp/local-targets"
  })
  published <- "parquet"
  expect_equal(targets_files(private_cfg(), url), "/tmp/local-targets")
  expect_equal(downloaded, "main/test-bucket/lakes-targets.parquet")
  # A file outside the store is read as it is.
  expect_equal(targets_files(private_cfg(), "elsewhere/targets.csv"), "elsewhere/targets.csv")
})

test_that("download_targets() copies the object to a local file", {
  copied <- NULL
  testthat::local_mocked_bindings(
    remote_connect = function(...) invisible(NULL),
    remote_download = function(path, dest) {
      copied <<- list(path, dest)
      writeLines("site_id", dest)
    }
  )
  path <- download_targets(private_cfg(), "main/test-bucket/lakes-targets.csv.gz")
  expect_equal(basename(path), "lakes-targets.csv.gz")
  expect_equal(copied[[1]], "main/test-bucket/lakes-targets.csv.gz")
  expect_equal(copied[[2]], path)
  expect_equal(readLines(path), "site_id")
})

test_that("read_targets_data() reads parquet and CSV and stacks them", {
  dir <- withr::local_tempdir()
  one <- tibble::tibble(site_id = "A", datetime = as.POSIXct("2024-03-01", tz = "UTC"), observation = 1)
  csv <- file.path(dir, "a.csv")
  readr::write_csv(one, csv)
  parquet <- file.path(dir, "b.parquet")
  conn <- local_duckdb()
  duckdb::duckdb_register(conn, "one", dplyr::mutate(one, site_id = "B"))
  DBI::dbExecute(conn, paste0("COPY one TO '", parquet, "' (FORMAT parquet)"))
  out <- read_targets_data(c(csv, parquet))
  expect_equal(out$site_id, c("A", "B"))
  expect_s3_class(out$datetime, "POSIXct")
  expect_named(read_targets_data(c(csv, parquet), c("site_id", "observation")),
               c("site_id", "observation"))
})

test_that("the published targets are the parquet, or the CSV until there is one", {
  local <- withr::local_tempfile(fileext = ".csv")
  readr::write_csv(tibble::tibble(site_id = "A", observation = 1), local)
  asked <- character()
  testthat::local_mocked_bindings(
    remote_connect = function(...) invisible(NULL),
    remote_exists = function(path) {
      asked <<- c(asked, basename(path))
      grepl("csv", path)
    },
    download_targets = function(cfg, object) local
  )
  published <- read_published_targets(private_cfg(), "Lakes")
  expect_equal(asked, c("lakes-targets.parquet", "lakes-targets.csv.gz"))
  expect_equal(published$site_id, "A")
  testthat::local_mocked_bindings(remote_exists = function(path) FALSE)
  expect_null(read_published_targets(private_cfg(), "Lakes"))
})

test_that("the published targets of a private store are downloaded, not fetched by URL", {
  local <- withr::local_tempfile(fileext = ".csv")
  readr::write_csv(tibble::tibble(site_id = "A", observation = 1), local)
  seen <- NULL
  testthat::local_mocked_bindings(
    remote_connect = function(cfg, store, alias = store, anonymous = FALSE) {
      seen <<- list(alias = alias, anonymous = anonymous)
    },
    remote_exists = function(path) TRUE,
    download_targets = function(cfg, object) local
  )
  published <- read_published_targets(private_cfg(), "Lakes")
  expect_equal(published$site_id, "A")
  # The alias is connected with the key.
  expect_false(seen$anonymous)
})

test_that("a store without a key is read anonymously only when it is public", {
  withr::local_envvar(S3_ACCESS_KEY_ID = "", S3_SECRET_ACCESS_KEY = "")
  expect_true(read_anonymously_without_key(test_config()))
  expect_false(read_anonymously_without_key(private_cfg()))
  withr::local_envvar(S3_ACCESS_KEY_ID = "k", S3_SECRET_ACCESS_KEY = "s")
  expect_false(read_anonymously_without_key(test_config()))
})
