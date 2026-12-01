# The acceptance run of test-acceptance.R, also used by dev/render_acceptance_dashboard.R.

acceptance_ref <- as.Date("2024-03-01")
acceptance_now <- as.POSIXct("2024-03-12", tz = "UTC")

# The positions of temperature in each variant (oxygen never has one), and one more position
# that the participant forecasts but has no target (it must never be scored).
acceptance_variant <- function(name) {
  cfg <- test_config()
  if (name == "depths") {
    cfg$key_columns <- c("z", "z_ref")
    temp <- tibble::tibble(z = c(1, 5), z_ref = "depth_m")
    extra <- tibble::tibble(z = 9, z_ref = "depth_m")
  } else if (name == "grid") {
    cfg$key_columns <- c("lat", "lon")
    cfg$target_groups$Lakes$grid <- list(crs = "EPSG:4326", origin = list(-80, 38), dx = 0.1,
                                         dy = 0.1, nx = 3, ny = 3)
    temp <- tidyr::expand_grid(lat = grid_centres(38, 0.1, 3, -1),
                               lon = grid_centres(-80, 0.1, 3, 1))
    extra <- tibble::tibble(lat = 37.95, lon = -79.65)
  } else {
    cfg$target_groups$Lakes$theme <- NULL
    temp <- tibble::tibble(.none = 1)
    extra <- NULL
  }
  list(name = name, cfg = cfg, temp = temp, extra = extra)
}

# Daily targets for two sites since 2021 (the climatology needs several years): temperature at
# each position, oxygen at none.
acceptance_targets <- function(v) {
  dates <- seq(as.Date("2021-01-01"), acceptance_ref + 10, by = "day")
  temp <- tidyr::expand_grid(site_id = c("AAAA", "BBBB"), datetime = dates, v$temp) |>
    dplyr::mutate(variable = "temperature",
                  observation = lubridate::yday(datetime) / 10 + lubridate::year(datetime) - 2020)
  oxygen <- tidyr::expand_grid(site_id = c("AAAA", "BBBB"), datetime = dates) |>
    dplyr::mutate(variable = "oxygen", observation = 8)
  oxygen$observation <- oxygen$observation + lubridate::year(oxygen$datetime) - 2020
  dplyr::bind_rows(temp, oxygen) |>
    dplyr::select(-dplyr::any_of(".none")) |>
    dplyr::mutate(datetime = as.POSIXct(datetime, tz = "UTC"))
}

# A participant's normal forecast, 5 days ahead, at every target position plus `extra`.
acceptance_forecast <- function(v) {
  positions <- dplyr::bind_rows(v$temp, v$extra) |> dplyr::select(-dplyr::any_of(".none"))
  days <- acceptance_ref + 1:5
  temp <- tidyr::expand_grid(site_id = c("AAAA", "BBBB"), datetime = days, positions,
                             parameter = c("mu", "sigma")) |>
    dplyr::mutate(variable = "temperature")
  oxygen <- tidyr::expand_grid(site_id = c("AAAA", "BBBB"), datetime = days,
                               parameter = c("mu", "sigma")) |>
    dplyr::mutate(variable = "oxygen")
  dplyr::bind_rows(temp, oxygen) |>
    dplyr::mutate(model_id = "m1", reference_datetime = as.POSIXct(acceptance_ref, tz = "UTC"),
                  datetime = as.POSIXct(datetime, tz = "UTC"), duration = "P1D",
                  family = "normal", prediction = ifelse(parameter == "mu", 6, 1))
}

run_acceptance <- function(name, keep_dir = NULL) {
  v <- acceptance_variant(name)
  cfg <- v$cfg
  n_temp <- nrow(v$temp)                     # target positions of temperature
  n_extra <- if (is.null(v$extra)) 0 else nrow(v$extra)
  root <- withr::local_tempdir(.local_envir = parent.frame())
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = file.path(root, "dry"),
                      .local_envir = parent.frame())
  expect_equal(nrow(config_problems(cfg)[config_problems(cfg)$severity == "error", ]), 0,
               info = name)

  # 1. Targets: formatted, checked and written (parquet and CSV), read back.
  raw <- acceptance_targets(v)
  targets <- format_targets(dplyr::filter(raw, variable %in% c("temperature", "oxygen")), cfg,
                            "P1D")
  expect_equal(nrow(targets), nrow(raw), info = name)
  check_targets(targets, cfg, "Lakes", published = NULL)
  suppressMessages(write_targets(targets, cfg, "Lakes"))
  written <- list.files(file.path(root, "dry"), "\\.parquet$", recursive = TRUE, full.names = TRUE)
  native <- arrow::read_parquet(written[grepl("targets", written)][1])
  expect_equal(nrow(native), nrow(targets), info = name)
  expect_equal(names(native), targets_columns(cfg), info = name)
  series <- 2 * (n_temp + 1)                 # sites x (temperature positions + oxygen)

  # 2. Baseline: climatology per site, variable and position.
  history <- dplyr::filter(targets, datetime < as.POSIXct(acceptance_ref, tz = "UTC"))
  vars <- dplyr::filter(target_variables(cfg), group == "Lakes")
  base <- run_baseline(list(model_id = "climatology", method = "climatology",
                            args = list(horizon = 5)),
                       history, vars, cfg, today = acceptance_ref)
  expect_equal(nrow(base), series * 5 * 2, info = name)
  expect_equal(sum(validate_forecast(base, cfg)$severity == "error"), 0, info = name)

  # 3. The participant's file through the submissions stage's processing.
  fc <- acceptance_forecast(v)
  file <- file.path(root, "forecast.parquet")
  arrow::write_parquet(fc, file)
  out <- file.path(root, "processed")
  res <- suppressMessages(process_submission(
    file, cfg, out, pub_datetime = as.POSIXct("2024-03-01 12:00:00", tz = "UTC"),
    context = list(route = "repo", allowed = "m1")))
  expect_equal(res$status, "processed", info = name)
  expect_equal(res$rows_kept, nrow(fc), info = name)
  stored <- duckdbfs::open_dataset(file.path(out, "parquet"), recursive = TRUE) |> dplyr::collect()
  expect_equal(nrow(stored), nrow(fc), info = name)
  summaries <- duckdbfs::open_dataset(file.path(out, "summaries"), recursive = TRUE) |>
    dplyr::collect()
  expect_equal(nrow(summaries), nrow(fc) / 2, info = name)    # one per row of mu and sigma

  # 4. Bundling, one model at a time as the stage does: the participant's files, the baseline's.
  base_std <- standardize_forecast(base, cfg, pub_datetime = as.POSIXct("2024-03-01 06:00:00",
                                                                        tz = "UTC"))
  base_file <- file.path(root, "baseline.parquet")
  arrow::write_parquet(base_std, base_file)
  one_bundle <- function(files, to) {
    duckdbfs::open_dataset(merge_bundle(files, NULL, file.path(root, to)), recursive = FALSE) |>
      dplyr::collect()
  }
  bundled_m1 <- one_bundle(list.files(file.path(out, "parquet"), recursive = TRUE,
                                      full.names = TRUE), "m1.parquet")
  bundled_base <- one_bundle(base_file, "climatology.parquet")
  expect_equal(nrow(bundled_m1), nrow(fc), info = name)
  expect_equal(nrow(bundled_base), nrow(base), info = name)
  bundled <- dplyr::bind_rows(bundled_m1, bundled_base)

  # 5. Scoring: every row with a target is joined to it, missing positions to missing.
  store <- file.path(root, "store")
  dir.create(file.path(store, "forecasts"), recursive = TRUE)
  duckdbfs::write_dataset(bundled, file.path(store, "forecasts", "bundled-parquet"),
                          format = "parquet", partitioning = c("project_id", "variable"))
  cfg$target_groups$Lakes$targets_file <- file.path(store, "targets.csv")
  readr::write_csv(targets, cfg$target_groups$Lakes$targets_file)
  testthat::local_mocked_bindings(
    bucket_uri = function(cfg, key, ..., scheme = "s3", alias = NULL) {
      kind <- switch(key, forecasts_bucket = "forecasts", scores_bucket = "scores",
                     scratch = "scratch", key)
      path <- paste(c(store, kind, ...), collapse = "/")
      if (basename(path) == "bundled-parquet") paste0(path, "/**") else path
    },
    duckdb_connect = function(...) invisible(NULL)
  )
  conn <- local_duckdb()
  groups <- suppressMessages(prepare_scoring(cfg, since = as.Date("2024-01-01"), conn = conn))
  joined <- open_scratch(cfg, "score_me", conn) |> dplyr::collect()
  # Both models, every site and target position, five days, two parameters (the extra
  # position, without a target, is not there).
  expect_equal(nrow(joined), 2 * series * 5 * 2, info = name)
  scores <- score_rows(joined)
  expect_equal(nrow(scores), 2 * series * 5, info = name)
  expect_setequal(groups$model_id, c("m1", "climatology"))

  # 6. Dashboard data: per position for the positioned variants.
  dash <- file.path(root, "dashboard")
  scored <- scores |> dplyr::mutate(reference_datetime = as.POSIXct(reference_datetime, tz = "UTC"))
  base_summ <- summarize_submission(base_std)
  all_summ <- dplyr::bind_rows(summaries |> dplyr::mutate(model_id = "m1"),
                               base_summ |> dplyr::mutate(model_id = "climatology"))
  obs <- dplyr::filter(targets, !is.na(observation))
  cfg$target_groups$Lakes$focal_sites <- c("AAAA", "BBBB")
  write_dashboard_data(
    cfg, dash, acceptance_now,
    inputs = list(P1D = list(summaries = lazy_table(all_summ), scores = lazy_table(scored)),
                  P1W = list(summaries = NULL, scores = NULL)),
    observations = obs, registered = tibble::tibble(model_id = "m1", long_name = "M1",
                                                    description = "x", model_type = "Empirical",
                                                    baseline = FALSE),
    stats = list(n_forecasts = 1), variables = dashboard_test_variables(cfg))
  temp_file <- jsonlite::read_json(file.path(dash, "forecasts", "temperature_P1D__AAAA.json"))
  oxygen_file <- jsonlite::read_json(file.path(dash, "forecasts", "oxygen_P1D__AAAA.json"))
  if (name == "plain") {
    expect_null(temp_file$positions)
  } else {
    # The target positions and the extra one (forecast but not observed).
    expect_length(temp_file$positions, n_temp + n_extra)
    expect_equal(oxygen_file$positions[[1]]$key, "none")
  }
  board <- jsonlite::read_json(file.path(dash, "leaderboard", "temperature_P1D.json"))
  expect_setequal(names(board$models), c("m1", "climatology"))
  meta <- jsonlite::read_json(file.path(dash, "meta.json"))
  expect_equal(length(meta$themes), if (name == "plain") 0 else 2, info = name)

  # 7. Catalog: a section per theme, or the variables directly with no themes.
  inventory <- bundled |>
    dplyr::summarise(first = min(datetime), last = max(datetime),
                     last_reference = max(reference_datetime), last_pub = max(pub_datetime),
                     .by = c("model_id", "variable", "duration", "site_id"))
  cat_out <- file.path(root, "catalog")
  cfg$challenge_long_name <- "Acceptance"
  cfg$challenge_url <- "https://example.org/c"
  cfg$catalog_config <- list(catalog_path = "c", catalog_repo = "org/c",
                             host_url = "https://example.org", host_name = "Host")
  metadata <- tibble::tibble(variable = c("temperature", "oxygen", "richness"),
                             duration = c("P1D", "P1D", "P1W"),
                             long_name = c("Water_temperature", "Dissolved_oxygen", "Richness"),
                             description = "a variable")
  build_root_catalog(cfg, cat_out)
  sections <- build_model_collection(
    "forecasts", cfg, list(summaries = inventory, scores = inventory), read_sites(cfg),
    tibble::tibble(model_id = "m1", code_url = NA_character_, public_contact = "No",
                   contact_name = NA_character_, description = "x"),
    catalog_variables(cfg, metadata), cat_out,
    schema = tibble::tibble(name = names(bundled), type = as.list(rep("string", ncol(bundled)))))
  top <- jsonlite::read_json(file.path(cat_out, "forecasts", "collection.json"))
  children <- vapply(Filter(function(l) l$rel == "child", top$links), `[[`, "", "href")
  if (name == "plain") {
    expect_setequal(children, c("Daily_Water_temperature/collection.json",
                                "Daily_Dissolved_oxygen/collection.json"))
  } else {
    expect_equal(children, "Lakes/collection.json")
  }
  described <- vapply(top$`table:columns`, `[[`, "", "name")
  expect_true(all(position_columns(cfg) %in% described), info = name)
  # Keep what a dashboard render needs: the data, the config and the targets it reads.
  if (!is.null(keep_dir)) {
    dir.create(keep_dir, recursive = TRUE, showWarnings = FALSE)
    file.copy(dash, keep_dir, recursive = TRUE)
    file.copy(cfg$target_groups$Lakes$targets_file, file.path(keep_dir, "targets.csv"))
    file.copy(cfg$sites$metadata_url, file.path(keep_dir, "sites.csv"))
  }
  invisible(list(scores = scores, joined = joined, cfg = cfg))
}

