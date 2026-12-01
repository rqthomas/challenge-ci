# How large a forecast the engine handles (VERA port plan, Phase 1 step 8): time and peak
# memory of each stage on a synthetic lat/lon grid forecast of n rows, to set the default of
# submissions$max_rows. One stage and one size per process, so memory does not accumulate:
#
#   Rscript dev/size_measurements.R <stage> <rows> <work folder>
#   stage: intake (process_submission: read, validate, standardize, summarise, write),
#          scoring (score_rows: score4cast in memory), baselines (climatology at every cell)
#
# dev/run_size_measurements.sh runs them all under /usr/bin/time and tabulates the results.
args <- commandArgs(trailingOnly = TRUE)
stage <- args[1]
n <- as.numeric(args[2])
work <- args[3]
suppressMessages(devtools::load_all(quiet = TRUE))
members <- 31
days <- 35
cells <- max(1, round(n / (members * days)))
side <- ceiling(sqrt(cells))
grid <- tidyr::expand_grid(lat = grid_centres(38, 0.01, side, -1),
                           lon = grid_centres(-80, 0.01, side, 1))[seq_len(cells), ]
ref <- as.Date("2024-03-01")
cfg <- read_config("tests/testthat/fixtures/minimal_config.yaml", validate = FALSE)
cfg$sites$metadata_url <- "tests/testthat/fixtures/sites.csv"
cfg$key_columns <- c("lat", "lon")
cfg$key_column_rules <- list(lat = list(digits = 3), lon = list(digits = 3))
cfg$submissions$max_rows <- Inf

forecast <- function() {
  tidyr::expand_grid(grid, datetime = as.POSIXct(ref + seq_len(days), tz = "UTC"),
                     parameter = as.character(seq_len(members))) |>
    dplyr::mutate(site_id = "AAAA", variable = "temperature", duration = "P1D",
                  model_id = "big", reference_datetime = as.POSIXct(ref, tz = "UTC"),
                  family = "ensemble", prediction = stats::rnorm(dplyr::n(), 20, 2))
}

start <- Sys.time()
rows <- NA
if (stage == "intake") {
  file <- file.path(work, paste0("forecast_", n, ".parquet"))
  if (!file.exists(file)) arrow::write_parquet(forecast(), file)
  start <- Sys.time()
  res <- suppressMessages(process_submission(file, cfg, file.path(work, paste0("out_", n)),
                                             context = list(route = "repo")))
  stopifnot(res$status == "processed")
  rows <- res$rows_kept
} else if (stage == "scoring") {
  joined <- forecast() |>
    dplyr::mutate(project_id = "testcast", family = "sample", pub_datetime = Sys.time(),
                  observation = 20)
  start <- Sys.time()
  rows <- nrow(score_rows(joined))
} else if (stage == "baselines") {
  dates <- seq(ref - 3 * 365, ref - 1, by = "day")
  targets <- tidyr::expand_grid(grid, datetime = as.POSIXct(dates, tz = "UTC")) |>
    dplyr::mutate(site_id = "AAAA", variable = "temperature",
                  observation = lubridate::yday(datetime) / 10 + stats::rnorm(dplyr::n()))
  vars <- dplyr::filter(target_variables(cfg), group == "Lakes", variable == "temperature")
  start <- Sys.time()
  rows <- nrow(run_baseline(list(model_id = "climatology", method = "climatology",
                                 args = list(horizon = days)), targets, vars, cfg, today = ref))
}
elapsed <- as.numeric(difftime(Sys.time(), start, units = "secs"))
cat(sprintf("RESULT stage=%s n=%.0f cells=%d rows_out=%s seconds=%.1f\n", stage, n, cells,
            format(rows), elapsed))
