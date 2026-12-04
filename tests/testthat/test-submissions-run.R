# The whole submissions stage, with the stores and git mocked: two challenges
# read the same repository file, a bucket model and a repository model submit in
# the same run.

run_cfg <- function(project_id = "testcast") {
  cfg <- github_cfg()
  registry <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
  writeLines(c("repo,location,registered", "alice/forecasts,repo,", "bob/bucketmodel,bucket,"),
             registry)
  cfg$submissions$repos$registry <- registry
  cfg$github_repo <- "owner/challenge"
  if (project_id != "testcast") {
    # A second challenge: lakes B and C only, with its own buckets.
    cfg$project_id <- project_id
    cfg$target_groups$Lakes$sites_column <- "has_birds"
    cfg$target_groups$Birds <- NULL
    cfg$forecasts_bucket <- "test-bucket/other/forecasts"
    cfg$summaries_bucket <- "test-bucket/other/forecasts"
    cfg$processed_submissions <- "test-bucket/other/metadata/processed_submissions.csv"
  }
  cfg
}

# alice's repository serves both challenges from one file; bob's only describes
# a model that submits to the bucket.
mock_run <- function(env = parent.frame()) {
  alice_yaml <- paste0("- challenge: testcast\n  models: [{model_id: alice-model}]\n",
                       "- challenge: othercast\n  models: [{model_id: alice-model}]\n")
  bob_yaml <- paste0("- challenge: testcast\n  models: [{model_id: bucket-model}]\n",
                     "- challenge: othercast\n  models: [{model_id: bucket-model}]\n")
  three_sites <- function(model_id, old = FALSE) {
    fc <- example_forecast()
    site_c <- fc[fc$site_id == "BBBB", ]
    site_c$site_id <- "CCCC"
    fc <- dplyr::bind_rows(fc, site_c)
    fc$model_id <- model_id
    # No project_id label: the file is meant for every challenge that lists it.
    fc$project_id <- NULL
    if (old) fc <- dplyr::select(fc, -"model_id", -"duration")
    fc
  }
  deleted <- character()
  testthat::local_mocked_bindings(
    remote_connect = function(...) invisible(),
    remote_exists = function(...) FALSE,
    remote_files = function(path) {
      tibble::tibble(key = c("lakes-2024-03-01-bucket-model.csv", "lakes-2024-03-01-stranger.csv",
                             "lakes-2024-03-01-alice-model.csv"))
    },
    remote_download = function(remote, local) {
      id <- sub("^lakes-2024-03-01-(.*)\\.csv$", "\\1", basename(remote))
      readr::write_csv(three_sites(id, old = TRUE), local)
    },
    remove_remote = function(path) deleted <<- c(deleted, basename(path)),
    git_open = function(url, timeout = 120) {
      list(dir = NULL, branch = "main", commit = if (grepl("alice", url)) "alice" else "bob")
    },
    git_tree = function(handle) {
      if (handle$commit == "alice") {
        tibble::tibble(path = c("challenge-model.yaml", "forecasts/anything-you-like.csv"),
                       type = "blob", sha = c("sha-yaml", "sha-forecast"), size = NA_real_)
      } else {
        tibble::tibble(path = "challenge-model.yaml", type = "blob", sha = "sha-yaml",
                       size = NA_real_)
      }
    },
    git_text = function(handle, sha, max_bytes = 1e6) {
      if (handle$commit == "alice") alice_yaml else bob_yaml
    },
    git_blob = function(handle, sha, dest, timeout = 300, max_bytes = Inf) {
      readr::write_csv(three_sites("alice-model"), dest)
    },
    .env = env
  )
  function() deleted
}

stored_sites <- function(forecasts_bucket) {
  files <- list.files(dry_run_dir(), "\\.parquet$", recursive = TRUE, full.names = TRUE)
  files <- files[grepl(paste0(forecasts_bucket, "/parquet/"), files, fixed = TRUE)]
  by_model <- lapply(files, function(f) {
    d <- as.data.frame(arrow::read_parquet(f))
    # The model is in the partition path, not in the file.
    model <- sub("^.*model_id=([^/]+)/.*$", "\\1", f)
    paste(model, paste(sort(unique(d$site_id)), collapse = ","))
  })
  sort(unlist(by_model))
}

test_that("one file serves two challenges, each keeping its own sites", {
  skip_if_not_installed("score4cast")
  skip_if_not_installed("arrow")
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = withr::local_tempdir())
  deleted <- mock_run()

  res_a <- suppressMessages(run_submissions(run_cfg("testcast")))
  res_b <- suppressMessages(run_submissions(run_cfg("othercast")))

  # alice's repository file: sites A and B for testcast, B and C for othercast.
  for (res in list(res_a, res_b)) {
    mine <- res[res$model_id == "alice-model" & res$status == "processed", ]
    expect_equal(nrow(mine), 1)
    expect_equal(c(mine$rows_kept, mine$rows_dropped), c(12, 6))
    expect_match(mine$warnings, "dropped 6 rows")
    expect_equal(mine$source, "github.com/alice/forecasts")
  }
  expect_true("alice-model AAAA,BBBB" %in% stored_sites("test-bucket/challenges/forecasts"))
  expect_true("alice-model BBBB,CCCC" %in% stored_sites("test-bucket/other/forecasts"))
})

test_that("bucket and repository models are handled in the same run", {
  skip_if_not_installed("score4cast")
  skip_if_not_installed("arrow")
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = withr::local_tempdir())
  deleted <- mock_run()
  res <- suppressMessages(run_submissions(run_cfg()))

  status <- function(key) res$status[!is.na(res$key) & res$key == key]
  # The registered bucket model, in the old format, is accepted while lenient.
  expect_equal(status("lakes-2024-03-01-bucket-model.csv"), "processed")
  # The model nobody registered is processed with a note to register.
  expect_equal(status("lakes-2024-03-01-stranger.csv"), "processed")
  expect_match(res$warnings[!is.na(res$key) & res$key == "lakes-2024-03-01-stranger.csv"],
               "not registered")
  # The model registered for a repository may not use the bucket.
  expect_equal(status("lakes-2024-03-01-alice-model.csv"), "skipped")
  expect_match(res$reason[!is.na(res$key) & res$key == "lakes-2024-03-01-alice-model.csv"],
               "github.com/alice/forecasts, not the bucket")
  # Both repositories are reported.
  expect_equal(sum(res$status == "registered"), 2)
  # The processed bucket files were deleted, once the record was written.
  expect_setequal(deleted(), c("lakes-2024-03-01-bucket-model.csv",
                               "lakes-2024-03-01-stranger.csv"))
})

test_that("from strict_from, unregistered models and old-format files are refused", {
  skip_if_not_installed("score4cast")
  skip_if_not_installed("arrow")
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = withr::local_tempdir())
  mock_run()
  cfg <- run_cfg()
  cfg$submissions$bucket$strict_from <- "2020-01-01"
  res <- suppressMessages(run_submissions(cfg))

  row <- function(key) res[!is.na(res$key) & res$key == key, ]
  expect_equal(row("lakes-2024-03-01-stranger.csv")$status, "skipped")
  expect_match(row("lakes-2024-03-01-stranger.csv")$reason, "not registered")
  # The registered bucket model's old-format file is now invalid.
  expect_equal(row("lakes-2024-03-01-bucket-model.csv")$status, "invalid")
  expect_match(row("lakes-2024-03-01-bucket-model.csv")$reason, "duration")
  # The repository file is unaffected.
  expect_equal(res$status[res$model_id %in% "alice-model" & !is.na(res$rows_kept)], "processed")
})

test_that("the bucket waits when the registry cannot be read", {
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = withr::local_tempdir())
  mock_run()
  cfg <- run_cfg()
  cfg$submissions$repos$registry <- "no-such-registry.csv"
  expect_error(suppressMessages(run_submissions(cfg)), "registry")
})

test_that("bucket files can have any name; their model is checked once read", {
  skip_if_not_installed("score4cast")
  skip_if_not_installed("arrow")
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = withr::local_tempdir())
  deleted <- mock_run()
  # Freely named files, in the current format: the model is in the file only.
  testthat::local_mocked_bindings(
    remote_files = function(path) {
      tibble::tibble(key = c("forecast.csv", "from-alice.csv"), etag = c("e1", "e2"))
    },
    remote_download = function(remote, local) {
      fc <- example_forecast()
      fc$model_id <- if (basename(remote) == "forecast.csv") "bucket-model" else "alice-model"
      readr::write_csv(fc, local)
    }
  )
  res <- suppressMessages(run_submissions(run_cfg()))
  row <- function(key) res[!is.na(res$key) & res$key == key, ]

  expect_equal(row("forecast.csv")$status, "processed")
  expect_equal(row("forecast.csv")$model_id, "bucket-model")
  expect_equal(row("forecast.csv")$sha, "e1")                       # the ETag
  # alice's model is registered for her repository: refused once read, and not
  # recorded or archived, so registering it for the bucket would let it through.
  expect_equal(row("from-alice.csv")$status, "skipped")
  expect_match(row("from-alice.csv")$reason, "github.com/alice/forecasts, not the bucket")
  expect_equal(deleted(), "forecast.csv")

  record_file <- list.files(dry_run_dir(), "^processed_submissions\\.csv$", recursive = TRUE,
                            full.names = TRUE)
  record <- readr::read_csv(record_file, col_types = readr::cols(.default = "c"))
  bucket_rows <- record[!grepl("/", record$key), ]
  expect_equal(bucket_rows$key, "forecast.csv")
  expect_equal(bucket_rows$sha, "e1")
  raw <- list.files(dry_run_dir(), recursive = TRUE)
  raw <- raw[grepl("/raw/", raw)]
  expect_true(any(grepl("forecast\\.csv$", raw)))
  expect_false(any(grepl("from-alice", raw)))
})

test_that("with anonymous_access false, bucket files are read and deleted with the key", {
  skip_if_not_installed("score4cast")
  skip_if_not_installed("arrow")
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = withr::local_tempdir())
  mock_run()
  seen <- character()
  anonymous <- logical()
  testthat::local_mocked_bindings(
    remote_connect = function(cfg, store, alias = NULL, anonymous = FALSE, ...) {
      anonymous <<- c(anonymous, isTRUE(anonymous))
      invisible()
    },
    remote_files = function(path) tibble::tibble(key = "forecast.csv", etag = "e1"),
    remote_download = function(remote, local) {
      seen <<- c(seen, remote)
      fc <- example_forecast()
      fc$model_id <- "bucket-model"
      readr::write_csv(fc, local)
    },
    remove_remote = function(path) seen <<- c(seen, path)
  )
  cfg <- run_cfg()
  cfg$submissions$bucket$anonymous_access <- FALSE
  res <- suppressMessages(run_submissions(cfg))
  expect_equal(res$status[res$key %in% "forecast.csv"], "processed")
  expect_true(all(startsWith(seen, "submissions/")))             # the key's alias, read and delete
  expect_false(any(startsWith(seen, "submissions_public/")))
  expect_length(seen, 2)
  expect_false(any(anonymous))
})

test_that("a bucket that is not public cannot be chosen in a registration issue", {
  cfg <- run_cfg()
  cfg$submissions$bucket$public <- FALSE
  reply <- check_registration(cfg, "github.com/alice/forecasts", location = "bucket")
  expect_equal(reply$status, "invalid")
  expect_match(reply$message, "registered repositories only")
})

test_that("the bucket flags must be true or false", {
  cfg <- test_config()
  cfg$submissions$bucket$public <- "no"
  cfg$submissions$bucket$anonymous_access <- 1
  p <- config_problems(cfg)
  expect_setequal(p$key[grepl("submissions\\$bucket", p$key)],
                  c("submissions$bucket$public", "submissions$bucket$anonymous_access"))
})

test_that("a bucket file under reforecasts/<id>/ is a reforecast of that set", {
  skip_if_not_installed("score4cast")
  skip_if_not_installed("arrow")
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = withr::local_tempdir())
  deleted <- mock_run()
  cfg <- run_cfg()
  cfg$target_groups$Lakes$group_vars$temperature$latency_days <- 1
  # Real time takes nothing this old; a reforecast is for a past date by design.
  cfg$submissions$min_reference_date <- "2025-01-01"
  cfg$reforecasts <- list(list(id = "lakes-v1", group = "Lakes", variables = list("temperature"),
                               sites = list("AAAA"), reference_dates = list("2024-03-01"),
                               horizon = 5, references = list()))
  # The set's eval file for the reference date, as the reforecast stage writes it.
  eval_rows <- tibble::tibble(project_id = "testcast", site_id = "AAAA",
                              datetime = as.POSIXct("2024-03-01", tz = "UTC") + 86400 * 0:5,
                              duration = "P1D", variable = "temperature", observation = 11)
  eval_path <- output_uri(reforecast_url(cfg, "lakes-v1", "eval", as.Date("2024-03-01"), "remote"))
  arrow::write_parquet(eval_rows, eval_path)
  key <- "reforecasts/lakes-v1/lakes-2024-03-01-bucket-model.csv"
  testthat::local_mocked_bindings(
    remote_files = function(path) tibble::tibble(key = key, etag = "e9"),
    remote_download = function(remote, local) {
      readr::write_csv(dplyr::mutate(example_forecast(), model_id = "bucket-model",
                                     reforecast_id = "lakes-v1"), local)
    }
  )
  res <- suppressMessages(run_submissions(cfg))
  row <- res[!is.na(res$key) & res$key == key, ]
  expect_equal(row$status, "processed")
  expect_equal(row$stream, "reforecast")
  expect_match(row$reason, "scored")
  scores <- read_reforecast_scores(cfg, "lakes-v1")
  expect_equal(unique(scores$model_id), "bucket-model")
  expect_true(all(scores$site_id == "AAAA"))
  # Nothing reached the real-time trees, and the file left the bucket once recorded.
  stored <- list.files(dry_run_dir(), "\\.parquet$", recursive = TRUE)
  expect_false(any(grepl("/forecasts/parquet/", stored, fixed = TRUE)))
  expect_equal(deleted(), basename(key))
  expect_equal(reforecast_key(c(key, "lakes-2024-03-01-m.csv", "reforecasts/x.csv")),
               c("lakes-v1", NA, NA))
})

test_that("the results are published with each batch, not only at the end of the run", {
  published <- list()
  local_mocked_bindings(
    write_manifest = function(...) invisible(),
    write_submission_results = function(cfg, results) published[[length(published) + 1]] <<- results
  )
  state <- new.env()
  state$pending <- 1L
  state$units <- list(dirty = FALSE)
  state$record <- NULL
  state$delete_queue <- character()
  state$results <- list(results_row("reforecasts/s/a-2024-01-07-m.parquet", "m", "bucket", "e1",
                                    "processed", "ok", stream = "reforecast"))
  flush_state(list(), state)
  expect_length(published, 1)
  expect_equal(published[[1]]$file, "reforecasts/s/a-2024-01-07-m.parquet")
  expect_length(state$results, 0)                 # not published twice
  flush_state(list(), state)
  expect_length(published, 1)
})

test_that("a run past its time budget leaves the remaining files for the next run", {
  skip_if_not_installed("score4cast")
  skip_if_not_installed("arrow")
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = withr::local_tempdir())
  deleted <- mock_run()
  cfg <- run_cfg()
  cfg$submissions$time_budget_minutes <- 1e-9        # used up before the first file
  incomplete <- NULL
  local_mocked_bindings(update_repo_state = function(cfg, registry, incomplete_repos, rows) {
    incomplete <<- incomplete_repos
  })
  res <- suppressMessages(run_submissions(cfg))
  # Nothing processed, nothing deleted: the files are still there for the next run.
  expect_false(any(res$status == "processed", na.rm = TRUE))
  expect_length(deleted(), 0)
  # The repository with a file left is not recorded as read.
  expect_true("github.com/alice/forecasts" %in% incomplete)
  problems <- function(cfg) {
    p <- config_problems(cfg)
    p[grepl("time_budget_minutes", paste(p$key, p$message)), ]
  }
  expect_equal(nrow(problems(cfg)), 0)
  cfg$submissions$time_budget_minutes <- "soon"
  expect_equal(nrow(problems(cfg)), 1)
})
