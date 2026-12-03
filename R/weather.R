# The `weather` stage: NOAA GEFS from dynamical.org at the challenge's sites, made hourly and
# published as two partitioned supporting datasets (see the config's `weather` block):
#
#   <supporting_data_bucket>/project_id=<id>/duration=PT1H/
#     gefs-forecast/reference_date=<D>/part-0.parquet
#       each daily 00 UTC run of the 35-day forecast: 31 members, hourly, EFI long format;
#     gefs-analysis/year=<YYYY>/part-0.parquet
#       the analysis (the model's estimate of past weather), hourly, one file a year.
#
# The download and the hourly values come from the tools' reader (`challenge weather ... --hourly`,
# tools/python), which the engine image includes; see its help for how hourly values are made.

weather_defaults <- list(
  forecast_name = "gefs-forecast",
  analysis_name = "gefs-analysis",
  variables = c("temperature_2m", "relative_humidity_2m", "pressure_surface",
                "precipitation_surface",
                "downward_short_wave_radiation_flux_surface",
                "downward_long_wave_radiation_flux_surface", "total_cloud_cover_atmosphere",
                "wind_u_10m", "wind_v_10m"),
  horizon = 35,
  forecast_start = "2020-10-01",
  analysis_start = "2015-01-01",
  catch_up_days = 7,
  overlap_days = 7,
  fill_gap_hours = 12
)

#' The settings of the `weather` stage
#'
#' The config's `weather` block, with defaults: `sites` (site ids, required), `variables` (GEFS
#' names; default the nine of gefs4cast with long-wave, cloud cover and both wind components),
#' `forecast_name` and `analysis_name` (the supporting datasets, `gefs-forecast` and
#' `gefs-analysis`), `horizon` (days, 35), `forecast_start` and `analysis_start` (the earliest
#' dates a backfill goes to), `catch_up_days` (how many recent runs a daily run fills in if they
#' are missing, 7), `overlap_days` (how many days of the analysis are read again each day, 7) and
#' `fill_gap_hours` (gaps in the analysis up to this long, which the dataset itself has, are
#' filled by interpolating in time; 12, 0 for none).
#'
#' `variables` are dynamical.org's names; the published files use FLARE's gefs4cast names and
#' units: `air_temperature` (K), `relative_humidity` (0-1), `air_pressure` (Pa),
#' `precipitation_flux` (kg m-2 s-1), `surface_downwelling_shortwave_flux_in_air` and
#' `surface_downwelling_longwave_flux_in_air` (W m-2), `cloud_area_fraction` (0-1),
#' `eastward_wind` and `northward_wind` (m s-1; gefs4cast's files have these two swapped). Any
#' other variable keeps its dynamical.org name and units.
#'
#' @inheritParams config_get
#' @return A list.
#' @export
weather_settings <- function(cfg) {
  settings <- weather_defaults
  given <- cfg$weather %||% list()
  settings[names(given)] <- given
  settings$sites <- as.character(unlist(settings$sites))
  settings$variables <- as.character(unlist(settings$variables))
  settings
}

# The problems with the `weather` block, for config_problems().
weather_problems <- function(cfg) {
  if (is.null(cfg$weather)) return(character())
  s <- weather_settings(cfg)
  problems <- character()
  if (length(s$sites) == 0) problems <- c(problems, "`sites` must list the site ids to download")
  if (!rlang::is_string(cfg$supporting_data_bucket)) {
    problems <- c(problems, "needs `supporting_data_bucket`, where the datasets are published")
  }
  for (key in c("forecast_start", "analysis_start")) {
    if (is.na(suppressWarnings(as.Date(as.character(s[[key]]), format = "%Y-%m-%d")))) {
      problems <- c(problems, paste0("`", key, "` must be a date, YYYY-MM-DD"))
    }
  }
  for (key in c("horizon", "catch_up_days", "overlap_days")) {
    v <- s[[key]]
    if (!(is.numeric(v) && length(v) == 1 && v >= 1 && v == round(v))) {
      problems <- c(problems, paste0("`", key, "` must be a whole number, 1 or more"))
    }
  }
  v <- s$fill_gap_hours
  if (!(is.numeric(v) && length(v) == 1 && v >= 0 && v == round(v))) {
    problems <- c(problems, "`fill_gap_hours` must be a whole number, 0 or more")
  }
  problems
}

# The sites to download, with their coordinates.
weather_sites <- function(cfg, settings) {
  sites <- read_sites(cfg)
  missing <- setdiff(settings$sites, sites$site_id)
  if (length(missing) > 0) {
    cli::cli_abort("weather: {.val {missing}} {?is/are} not in the site list.")
  }
  sites <- sites[sites$site_id %in% settings$sites, c("site_id", "latitude", "longitude")]
  as.data.frame(sites)
}

# Run the tools' reader: `challenge weather <mode> ... --hourly`. NULL when the forecast run is not
# complete yet (exit status 75).
gefs_hourly <- function(mode, sites, date, extra, variables) {
  python <- Sys.getenv("PYTHON", "python3")
  folder <- tempfile("weather")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))
  site_file <- file.path(folder, "sites.csv")
  out <- file.path(folder, "out.csv")
  utils::write.csv(sites, site_file, row.names = FALSE)
  status <- suppressWarnings(system2(python, c("-m", "challenge_tools", "weather", mode,
                                               shQuote(site_file), shQuote(out),
                                               "--date", format(date), "--hourly", extra,
                                               "--variables", variables)))
  if (identical(as.integer(status), 75L)) return(NULL)
  if (!identical(as.integer(status), 0L) || !file.exists(out)) {
    cli::cli_abort("{.code challenge weather {mode} --hourly} failed (status {status}).")
  }
  types <- list(site_id = "c", datetime = "T", .default = "d")
  if (mode == "forecast") types$init_date <- "c"
  readr::read_csv(out, show_col_types = FALSE, progress = FALSE,
                  col_types = do.call(readr::cols, types))
}

# Published names and units, as FLARE's gefs4cast stage files (CF standard names, temperature in
# K, fractions 0-1), but with the wind components the right way round (gefs4cast swaps them).
# GEFS name = c(published name, scale, offset): published = value * scale + offset. A configured
# variable not listed keeps its dynamical.org name and units.
weather_published <- list(
  temperature_2m = list("air_temperature", 1, 273.15),
  relative_humidity_2m = list("relative_humidity", 0.01, 0),
  pressure_surface = list("air_pressure", 1, 0),
  precipitation_surface = list("precipitation_flux", 1, 0),
  downward_short_wave_radiation_flux_surface =
    list("surface_downwelling_shortwave_flux_in_air", 1, 0),
  downward_long_wave_radiation_flux_surface =
    list("surface_downwelling_longwave_flux_in_air", 1, 0),
  total_cloud_cover_atmosphere = list("cloud_area_fraction", 0.01, 0),
  wind_u_10m = list("eastward_wind", 1, 0),
  wind_v_10m = list("northward_wind", 1, 0)
)

# The published names of GEFS variables.
published_names <- function(variables) {
  known <- variables %in% names(weather_published)
  variables[known] <- vapply(weather_published[variables[known]], `[[`, "", 1)
  variables
}

# Wide hourly rows (one column per GEFS variable) to the EFI long format, in the published names
# and units (weather_published).
weather_long <- function(wide, variables, reference = NULL) {
  long <- tidyr::pivot_longer(wide, dplyr::all_of(variables), names_to = "variable",
                              values_to = "prediction")
  long <- dplyr::filter(long, !is.na(.data$prediction))
  known <- long$variable %in% names(weather_published)
  spec <- weather_published[long$variable[known]]
  long$prediction[known] <- long$prediction[known] * vapply(spec, `[[`, 0, 2) +
    vapply(spec, `[[`, 0, 3)
  long$variable[known] <- vapply(spec, `[[`, "", 1)
  out <- tibble::tibble(
    site_id = long$site_id,
    latitude = long$latitude,
    longitude = long$longitude,
    reference_datetime = if (!is.null(reference)) reference else as.POSIXct(NA, tz = "UTC"),
    datetime = lubridate::with_tz(long$datetime, "UTC"),
    family = "ensemble",
    parameter = as.numeric(if ("ensemble_member" %in% names(long)) long$ensemble_member else 0),
    variable = long$variable,
    prediction = long$prediction
  )
  if (is.null(reference)) out$reference_datetime <- NULL
  out
}

# Whether a partition is already published (or, in a dry run, written locally).
weather_partition_exists <- function(cfg, name, partition, value) {
  dest <- supporting_data_url(cfg, name, "PT1H", scheme = "remote", partition = partition,
                              value = value)
  if (file.exists(output_uri(dest))) return(TRUE)
  remote_connect(cfg, "main", anonymous = read_anonymously_without_key(cfg))
  remote_exists(dest)
}

#' Publish GEFS forecast runs as hourly supporting data
#'
#' For each run date (00 UTC run) not published yet, downloads the 35-day forecast at the sites
#' from dynamical.org, makes it hourly and writes it as one partition of the `forecast_name`
#' supporting dataset ([write_supporting_partitions()]). Like gefs4cast's stage 2, each run starts
#' at hour 0 (the run's time: instant variables' values then, averages from the first step) and
#' has 841 hours. A run that is not complete in the dataset
#' yet (it completes at about 06:45 UTC the next day) is skipped with a message.
#'
#' @inheritParams config_get
#' @param runs Run dates. Default: the `catch_up_days` days up to yesterday.
#' @param overwrite Write runs that are already published again.
#' @return The run dates written, invisibly.
#' @export
publish_gefs_forecasts <- function(cfg, runs = NULL, overwrite = FALSE) {
  s <- weather_settings(cfg)
  sites <- weather_sites(cfg, s)
  yesterday <- Sys.Date() - 1
  runs <- runs %||% seq(yesterday - s$catch_up_days + 1, yesterday, by = "day")
  runs <- runs[runs >= as.Date(s$forecast_start)]
  written <- as.Date(character())
  for (run in as.list(runs)) {
    run <- as.Date(run)
    published <- weather_partition_exists(cfg, s$forecast_name, "reference_date", format(run))
    if (!overwrite && published) next
    wide <- gefs_hourly("forecast", sites, run,
                        c("--horizon", s$horizon, "--max-back", 0, "--with-start"), s$variables)
    if (is.null(wide)) {
      log_step("GEFS run of {run} is not complete yet; skipped")
      next
    }
    reference <- as.POSIXct(format(run), tz = "UTC")
    write_supporting_partitions(weather_long(wide, s$variables, reference), cfg, s$forecast_name,
                                "PT1H", "reference_date")
    written <- c(written, run)
  }
  invisible(written)
}

#' Publish the GEFS analysis as hourly supporting data
#'
#' Updates the year partitions of the `analysis_name` supporting dataset. Without `from`, the
#' current year's partition is read, the analysis from `overlap_days` before its last hour up to
#' yesterday is downloaded (values at the newest end of the dataset can still change), and the
#' merged year is written back; rows from before 1 January go to the previous year's partition.
#' With `from` and `to` (a backfill), each year in the range is downloaded whole and rewritten.
#' Every partition written is checked for missing hours.
#'
#' @inheritParams publish_gefs_forecasts
#' @param from,to A date range to rebuild (whole years).
#' @return The years written, invisibly.
#' @export
publish_gefs_analysis <- function(cfg, from = NULL, to = NULL) {
  s <- weather_settings(cfg)
  sites <- weather_sites(cfg, s)
  yesterday <- Sys.Date() - 1
  if (!is.null(from)) {
    from <- max(as.Date(from), as.Date(s$analysis_start))
    to <- min(as.Date(to %||% yesterday), yesterday)
    years <- seq(as.integer(format(from, "%Y")), as.integer(format(to, "%Y")))
    for (year in years) {
      start <- max(as.Date(paste0(year, "-01-01")), from)
      end <- min(as.Date(paste0(year, "-12-31")), to)
      days <- as.numeric(end - start) + 1
      wide <- gefs_hourly("history", sites, end, c("--days", days), s$variables)
      merge_analysis_year(cfg, s, year, weather_long(wide, s$variables))
    }
    return(invisible(years))
  }
  year <- as.integer(format(yesterday, "%Y"))
  current <- read_supporting_partition(cfg, s$analysis_name, "PT1H", "year", year)
  last <- if (is.null(current) || nrow(current) == 0) {
    as.Date(paste0(year, "-01-01")) - 1
  } else {
    # The earliest of the sites' last hours (tapply() drops the time class: keep seconds).
    newest <- tapply(as.numeric(lubridate::as_datetime(current$datetime)), current$site_id, max)
    as.Date(lubridate::as_datetime(min(newest)))
  }
  start <- max(last - s$overlap_days, as.Date(s$analysis_start))
  wide <- gefs_hourly("history", sites, yesterday, c("--days", as.numeric(yesterday - start) + 1),
                      s$variables)
  rows <- weather_long(wide, s$variables)
  in_year <- format(rows$datetime, "%Y", tz = "UTC")
  years <- sort(unique(as.integer(in_year)))
  for (y in years) {
    merge_analysis_year(cfg, s, y, rows[in_year == as.character(y), ],
                        current = if (y == year) current)
  }
  invisible(years)
}

# Merge new rows into a year's partition (new rows win for the same site, time and variable),
# check it for missing hours, and write it back.
merge_analysis_year <- function(cfg, s, year, rows, current = NULL) {
  current <- current %||% read_supporting_partition(cfg, s$analysis_name, "PT1H", "year", year)
  rows <- rows[format(rows$datetime, "%Y", tz = "UTC") == as.character(year), ]
  if (!is.null(current) && nrow(current) > 0) {
    # Rows of variables no longer configured or published under another name are dropped.
    current <- current[current$variable %in% published_names(s$variables), ]
    current$datetime <- lubridate::with_tz(lubridate::as_datetime(current$datetime), "UTC")
    keep <- dplyr::anti_join(current, rows, by = c("site_id", "datetime", "variable"))
    rows <- dplyr::bind_rows(keep, rows)
  }
  rows <- fill_analysis_gaps(rows, s$fill_gap_hours)
  # A variable the dataset does not have for the year (relative humidity before 2020) is left out.
  absent <- setdiff(published_names(s$variables), rows$variable)
  if (length(absent) > 0) {
    cli::cli_warn("The GEFS analysis has no {.val {absent}} in {year}; left out.")
  }
  gaps <- analysis_gaps(rows)
  if (length(gaps) > 0) {
    cli::cli_abort(c("The GEFS analysis for {year} has missing hours:", gaps))
  }
  write_supporting_partitions(rows, cfg, s$analysis_name, "PT1H", "year")
}

# Fill short gaps in the analysis by interpolating in time, per site and variable. The dataset
# itself has some (for example no radiation or cloud cover at 03 and 06 UTC on a few days of
# 2019); longer ones are left for analysis_gaps() to report.
fill_analysis_gaps <- function(rows, max_hours) {
  if (nrow(rows) == 0 || max_hours < 1) return(rows)
  added <- list()
  for (part in split(rows, list(rows$site_id, rows$variable), drop = TRUE)) {
    part <- part[order(part$datetime), ]
    hours <- seq(min(part$datetime), max(part$datetime), by = "hour")
    missing <- hours[!as.numeric(hours) %in% as.numeric(part$datetime)]
    if (length(missing) == 0) next
    # Runs of consecutive missing hours; the short ones are filled.
    runs <- split(missing, cumsum(c(1, diff(as.numeric(missing)) != 3600)))
    runs <- runs[lengths(runs) <= max_hours]
    if (length(runs) == 0) next
    for (r in runs) {
      when <- format(min(r), "%Y-%m-%d %H:%M", tz = "UTC")
      what <- paste(part$site_id[1], part$variable[1])
      log_step("{what}: {length(r)} missing hour{?s} from {when} UTC filled by interpolation")
    }
    fill <- do.call(c, unname(runs))
    new <- part[rep(1, length(fill)), ]
    new$datetime <- fill
    new$prediction <- stats::approx(as.numeric(part$datetime), part$prediction,
                                    xout = as.numeric(fill))$y
    added[[length(added) + 1]] <- new
  }
  if (length(added) == 0) return(rows)
  rows <- dplyr::bind_rows(rows, added)
  rows[order(rows$site_id, rows$variable, rows$datetime), ]
}

# Missing hours per site and variable, between a year's first and last hour.
analysis_gaps <- function(rows) {
  if (nrow(rows) == 0) return(character())
  out <- character()
  for (part in split(rows, list(rows$site_id, rows$variable), drop = TRUE)) {
    hours <- seq(min(part$datetime), max(part$datetime), by = "hour")
    n_missing <- length(setdiff(as.numeric(hours), as.numeric(part$datetime)))
    if (n_missing > 0) {
      label <- paste0(part$site_id[1], " ", part$variable[1], ": ", n_missing, " hour(s)")
      out <- c(out, "x" = label)
    }
  }
  out
}

#' The `weather` stage
#'
#' Publishes the GEFS forecast runs not yet published (up to yesterday's, the newest complete one)
#' and brings the analysis up to date. With `from` and `to`, a backfill: every forecast run and the
#' analysis years in the range.
#'
#' @inheritParams publish_gefs_analysis
#' @param kind Which product: `"both"` (the default), `"forecast"` or `"analysis"`. A long backfill
#'   runs them separately: the analysis is quick (seconds a year), the forecast runs take about
#'   15 s each, so the workflow splits them into chunks of months (see `_weather.yaml`).
#' @export
run_weather <- function(cfg, from = NULL, to = NULL, kind = c("both", "forecast", "analysis")) {
  kind <- match.arg(kind)
  if (is.null(cfg$weather)) cli::cli_abort("The config has no {.field weather} block.")
  problems <- weather_problems(cfg)
  if (length(problems) > 0) cli::cli_abort(c("The {.field weather} block has problems:", problems))
  kinds <- if (kind == "both") c("forecast", "analysis") else kind
  runs <- if (!is.null(from)) seq(as.Date(from), as.Date(to %||% (Sys.Date() - 1)), by = "day")
  run_each(kinds, function(k) {
    if (k == "forecast") {
      publish_gefs_forecasts(cfg, runs)
    } else {
      publish_gefs_analysis(cfg, from, to)
    }
  }, "Weather")
}
