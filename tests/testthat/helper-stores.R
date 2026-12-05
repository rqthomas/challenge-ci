# Helpers shared by the bundling, scoring and position tests.

# Write a parquet file of forecast rows and return its path.
write_rows <- function(dir, name, ...) {
  defaults <- list(
    site_id = "AAAA",
    datetime = as.POSIXct("2024-03-02", tz = "UTC"),
    parameter = "mu",
    prediction = 1,
    family = "normal",
    model_id = "m",
    reference_datetime = as.POSIXct("2024-03-01", tz = "UTC"),
    pub_datetime = as.POSIXct("2024-03-01 12:00:00", tz = "UTC")
  )
  rows <- tibble::as_tibble(utils::modifyList(defaults, list(...)))
  path <- file.path(dir, name)
  duckdbfs::write_dataset(rows, path)
  path
}

read_all <- function(path) {
  duckdbfs::open_dataset(path, recursive = FALSE) |> dplyr::collect()
}

scored_row <- function(...) {
  defaults <- list(
    project_id = "p", site_id = "AAAA",
    datetime = as.POSIXct("2024-03-02", tz = "UTC"),
    duration = "P1D", variable = "temperature", model_id = "m", family = "normal",
    reference_datetime = as.POSIXct("2024-03-01", tz = "UTC"),
    pub_datetime = as.POSIXct("2024-03-01 12:00:00", tz = "UTC"),
    observation = 10, crps = 0.5
  )
  # modifyList() drops NULLs but keeps NA, which the tests need.
  tibble::as_tibble(utils::modifyList(defaults, list(...)))
}

# A local stand-in for the buckets: bundled forecasts (and scores) under `root`,
# and targets in a local file. Returns the config.
local_scoring_store <- function(root, with_forecasts = TRUE, env = parent.frame()) {
  withr::local_envvar(DRY_RUN = "true", DRY_RUN_DIR = file.path(root, "dry"), .local_envir = env)
  cfg <- test_config()
  targets <- tibble::tibble(
    project_id = "testcast", site_id = "AAAA", duration = "P1D", variable = "temperature",
    datetime = as.POSIXct(c("2024-03-02", "2024-03-03"), tz = "UTC"), observation = c(10, 11)
  )
  cfg$target_groups$Lakes$targets_file <- file.path(root, "targets.csv")
  readr::write_csv(targets, cfg$target_groups$Lakes$targets_file)

  if (with_forecasts) {
    fc <- example_forecast()
    fc$pub_datetime <- as.POSIXct("2024-03-01 12:00:00", tz = "UTC")
    dir.create(file.path(root, "forecasts"), recursive = TRUE)
    duckdbfs::write_dataset(fc, file.path(root, "forecasts", "bundled-parquet"),
                            format = "parquet", partitioning = c("project_id", "variable"))
  }
  testthat::local_mocked_bindings(
    bucket_uri = function(cfg, key, ..., scheme = "s3", alias = NULL) {
      base <- switch(key, forecasts_bucket = "forecasts", scores_bucket = "scores",
                     scratch = "scratch")
      path <- paste(c(root, base, ...), collapse = "/")
      # duckdbfs adds the glob to a remote folder itself; a local folder needs it.
      if (basename(path) == "bundled-parquet") paste0(path, "/**") else path
    },
    duckdb_connect = function(...) invisible(NULL),
    .env = env
  )
  cfg
}


# A local parquet file as a data frame, read with the engine's duckdb (no extra package); its
# folder names (e.g. reference_date=...) are not read as columns.
read_parquet_file <- function(path) {
  conn <- local_duckdb()
  DBI::dbGetQuery(conn, paste0("SELECT * FROM read_parquet(", DBI::dbQuoteString(conn, path),
                               ", hive_partitioning = false)"))
}
