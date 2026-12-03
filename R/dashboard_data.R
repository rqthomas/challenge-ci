# The data the dashboard pages read: small public JSON files written by
# stage_dashboard_data() (R/dashboard.R). This file builds them. The format is
# the dashboard's data contract, described in docs/dashboard-data.md; the pages
# (inst/dashboard/js/) read only these files, never a bucket, so a private
# challenge never puts a key in the browser.

# Version of the contract; the pages refuse data with a different one.
dashboard_data_schema <- 1L

# A name safe to use in a file name or URL.
dashboard_slug <- function(x) gsub("[^A-Za-z0-9_.-]", "_", x)

# The id of a variable on the dashboard: its name and duration, so two
# durations of one variable stay apart.
dashboard_variable_id <- function(variable, duration) {
  dashboard_slug(paste0(variable, "_", duration))
}

#' Windows of the leaderboard, in days
#'
#' Daily and shorter variables are compared over the last 7, 30 and 90 days;
#' weekly and longer ones over the last 90, 180 and 365, since they are
#' observed slowly. The middle window is the one the leaderboard opens on and
#' the one the horizon curves use.
#'
#' @param duration ISO 8601 duration, e.g. `"P1D"`.
#' @return Three numbers of days.
#' @export
#' @examples
#' dashboard_windows("P1D")
#' dashboard_windows("P1W")
dashboard_windows <- function(duration) {
  if (dashboard_lookback_days(duration) >= 365) c(90, 180, 365) else c(7, 30, 90)
}

#' The baseline each variable's skill is measured against
#'
#' Skill compares a model with a baseline on the same sites and days: one
#' minus the ratio of their summed CRPS. The baseline is the group's
#' `climatology` baseline for a variable shorter than a week and its
#' `weekly_climatology` for a longer one, unless `dashboard$skill_baseline`
#' names a model id to use for every variable. A variable with no such
#' baseline has no skill, and its leaderboard ranks by CRPS.
#'
#' @inheritParams config_get
#' @return A tibble with `variable`, `duration` and `baseline_model`
#'   (`NA` when there is none).
#' @export
skill_baselines <- function(cfg) {
  override <- dashboard_settings(cfg)$skill_baseline
  vars <- target_variables(cfg)
  baseline_for <- function(group, variable, duration) {
    if (!is.null(override)) return(as.character(override))
    long <- dashboard_lookback_days(duration) >= 365
    wanted <- if (long) "weekly_climatology" else "climatology"
    for (b in cfg$target_groups[[group]]$baselines) {
      listed <- b$args$variables
      if (identical(b$method, wanted) && (is.null(listed) || variable %in% listed)) {
        return(as.character(b$model_id))
      }
    }
    NA_character_
  }
  vars$baseline_model <- purrr::pmap_chr(vars[c("group", "variable", "duration")],
                                         baseline_for)
  vars[c("variable", "duration", "baseline_model")]
}

# One day's rows of CRPS for every model, with the baseline's CRPS on the same
# forecast (site, reference time and valid time) where there is one. `scores`
# is a lazy duckdb table of scores; `baselines` is the tibble from
# skill_baselines(). Only the rows used by the leaderboards are kept, as a
# table in the connection, so the aggregations below scan the bucket once.
leaderboard_rows <- function(scores, baselines, now, windows, max_horizon,
                             conn = duckdbfs::cached_connection()) {
  since <- now - lubridate::days(max(windows))
  variables <- unique(baselines$variable)
  with_baseline <- dplyr::filter(baselines, !is.na(.data$baseline_model))
  # The baseline's forecast at the same position (depth, grid cell) as the model's.
  positions <- present_positions(scores)
  rows <- scores |>
    dplyr::filter(.data$reference_datetime >= !!since, !is.na(.data$crps),
                  .data$variable %in% !!variables) |>
    dplyr::mutate(horizon = date_diff("day", as.POSIXct(reference_datetime),
                                      as.POSIXct(datetime)),
                  date = as.Date(as.POSIXct(reference_datetime))) |>
    dplyr::filter(.data$horizon > 0, .data$horizon <= !!max_horizon) |>
    dplyr::select("variable", "model_id", "site_id", dplyr::all_of(positions),
                  "reference_datetime", "datetime", "horizon", "date", "crps")
  if (nrow(with_baseline) == 0) {
    return(rows |> dplyr::mutate(crps_base = NA_real_, matched = FALSE) |> dplyr::compute())
  }
  # The baseline model can differ by variable, so it is a small table joined in.
  map_name <- paste0("baseline_map_", as.integer(stats::runif(1, 1, 1e9)))
  dplyr::copy_to(conn, with_baseline[c("variable", "baseline_model")], map_name,
                 overwrite = TRUE, temporary = TRUE)
  base <- dplyr::tbl(conn, map_name) |>
    dplyr::inner_join(rows, by = "variable") |>
    dplyr::filter(.data$model_id == .data$baseline_model) |>
    dplyr::select("variable", "site_id", dplyr::all_of(positions), "reference_datetime",
                  "datetime", crps_base = "crps")
  rows |>
    dplyr::left_join(base, by = c("variable", "site_id", positions, "reference_datetime",
                                  "datetime"), na_matches = "na") |>
    dplyr::mutate(matched = !is.na(.data$crps_base)) |>
    dplyr::compute()
}

# Sums that make a skill: all rows and rows that have a baseline. Means and
# ratios are taken afterwards, from sums, so groups combine without bias.
sum_scores <- function(rows, ...) {
  rows |>
    dplyr::summarise(
      n = dplyr::n(),
      nd = dplyr::n_distinct(.data$date),
      crps_sum = sum(.data$crps, na.rm = TRUE),
      n_matched = sum(dplyr::if_else(.data$matched, 1, 0), na.rm = TRUE),
      crps_matched = sum(dplyr::if_else(.data$matched, .data$crps, 0), na.rm = TRUE),
      base_matched = sum(dplyr::if_else(.data$matched, .data$crps_base, 0), na.rm = TRUE),
      .by = c("variable", "model_id", ...)
    ) |>
    dplyr::collect() |>
    dplyr::mutate(dplyr::across(c("n", "nd", "n_matched"), as.numeric))
}

# The aggregations the leaderboard pages show, from leaderboard_rows(): by
# window, by horizon (within the middle window), by reference date, and, for each
# of the toggle's `horizons` (days), by window at that horizon alone.
leaderboard_cells <- function(rows, now, windows, horizons = numeric()) {
  by_window <- purrr::map(windows, function(w) {
    since <- as.Date(now) - w
    rows |>
      dplyr::filter(.data$date >= !!since) |>
      sum_scores() |>
      dplyr::mutate(window = w)
  }) |>
    purrr::list_rbind()
  by_window_horizon <- purrr::map(horizons, function(hz) {
    purrr::map(windows, function(w) {
      since <- as.Date(now) - w
      rows |>
        dplyr::filter(.data$date >= !!since, .data$horizon == !!hz) |>
        sum_scores() |>
        dplyr::mutate(window = w, at_horizon = hz)
    }) |>
      purrr::list_rbind()
  }) |>
    purrr::list_rbind()
  middle <- as.Date(now) - windows[2]
  list(
    window = by_window,
    window_horizon = by_window_horizon,
    horizon = rows |>
      dplyr::filter(.data$date >= !!middle) |>
      sum_scores("horizon") |>
      dplyr::mutate(horizon = as.numeric(.data$horizon)),
    date = sum_scores(rows, "date") |> dplyr::mutate(date = as.Date(.data$date))
  )
}

# Skill = 1 - CRPS_forecast / CRPS_climatology (the baseline), where each CRPS is
# the mean over the forecasts both made, and the plain mean CRPS, from the sums
# of sum_scores(). NA where there is no baseline. Both means are over the same
# n_matched forecasts, so this is also one minus the ratio of the sums.
cell_skill <- function(cells) {
  if (nrow(cells) == 0) return(cells)
  mean_forecast <- cells$crps_matched / cells$n_matched
  mean_baseline <- cells$base_matched / cells$n_matched
  dplyr::mutate(
    cells,
    skill = dplyr::if_else(.data$n_matched > 0 & .data$base_matched > 0,
                           1 - mean_forecast / mean_baseline, NA_real_),
    crps = .data$crps_sum / .data$n
  )
}

# JSON-ready numbers: rounded, with NA written as null. `jarr()` keeps an
# array an array when it has one element (jsonlite would unbox it).
jnum <- function(x, digits = 4) signif(as.numeric(x), digits)
jarr <- function(x, digits = NULL) {
  as.list(if (is.null(digits)) x else jnum(x, digits))
}

# The leaderboard file of one variable (see docs/dashboard-data.md).
leaderboard_json <- function(variable_row, cells, windows, baseline, now, excluded = character(),
                             horizons = numeric()) {
  keep <- function(df) {
    dplyr::filter(df, .data$variable == variable_row$variable,
                  !.data$model_id %in% excluded) |> cell_skill()
  }
  w <- keep(cells$window)
  h <- keep(cells$horizon)
  t <- keep(cells$date)
  # No horizons configured: an empty table with no columns, nothing to filter.
  wh <- tibble::tibble()
  if (nrow(cells$window_horizon %||% wh) > 0) wh <- keep(cells$window_horizon)
  models <- sort(unique(w$model_id))
  per_model <- purrr::map(rlang::set_names(models), function(m) {
    mw <- w[w$model_id == m, ]
    mh <- h[h$model_id == m, ] |> dplyr::arrange(.data$horizon)
    mt <- t[t$model_id == m, ] |> dplyr::arrange(.data$date)
    window_cells <- function(rows) {
      purrr::map(rlang::set_names(as.character(windows)), function(d) {
        r <- rows[rows$window == as.numeric(d), ]
        if (nrow(r) == 0) return(NULL)
        list(skill = jnum(r$skill), crps = jnum(r$crps), n = r$n, dates = r$nd)
      }) |> purrr::compact()
    }
    # The same cells for each horizon of the toggle, where the model forecast at it.
    at_horizons <- purrr::map(rlang::set_names(as.character(horizons)), function(hz) {
      if (nrow(wh) == 0) return(NULL)
      window_cells(wh[wh$model_id == m & wh$at_horizon == as.numeric(hz), ])
    }) |> purrr::compact()
    list(
      w = window_cells(mw),
      wh = if (length(at_horizons) > 0) at_horizons,
      h = list(h = jarr(mh$horizon), skill = jarr(mh$skill, 4), crps = jarr(mh$crps, 4)),
      t = list(d = jarr(format(mt$date)), skill = jarr(mt$skill, 4), crps = jarr(mt$crps, 4))
    )
  })
  list(schema = dashboard_data_schema, variable = variable_row$id,
       baseline = if (is.na(baseline)) NULL else baseline,
       windows = jarr(windows), horizons = jarr(horizons), updated = format_utc(now),
       models = per_model)
}

format_utc <- function(x) format(as.POSIXct(x, tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

# The observations at every group's focal sites, all of their history: what the
# targets page plots, and (the recent part) what the forecast charts show.
focal_observations <- function(cfg) {
  read_targets_data(targets_files(cfg),
                    c("site_id", "datetime", "variable", "duration",
                      names(builtin_position_rules()), "observation")) |>
    dplyr::filter(!is.na(.data$observation)) |>
    dplyr::semi_join(focal_site_table(cfg), by = c("variable", "site_id"))
}

# Times as ISO strings: just the date when every time is midnight UTC (daily
# and longer targets), which halves the file.
format_times <- function(x) {
  x <- as.POSIXct(x, tz = "UTC")
  if (length(x) > 0 && all(format(x, "%H:%M:%S", tz = "UTC") == "00:00:00")) {
    format(x, "%Y-%m-%d", tz = "UTC")
  } else {
    format_utc(x)
  }
}

# The targets file of one variable (see docs/dashboard-data.md): every focal
# site's observations, thinned to a few thousand points.
targets_json <- function(variable_row, observations, now, max_points = 4000) {
  obs <- dplyr::filter(observations, .data$variable == variable_row$variable)
  if ("duration" %in% names(obs)) obs <- dplyr::filter(obs, .data$duration == variable_row$duration)
  series <- function(rows) {
    rows <- dplyr::arrange(rows, .data$datetime)
    rows <- rows[thin_index(nrow(rows), max_points), ]
    list(t = jarr(format_times(rows$datetime)), v = jarr(rows$observation, 5))
  }
  positions <- present_positions(obs)
  sites <- purrr::map(split(obs, obs$site_id), function(site) {
    if (length(positions) == 0) return(series(site))
    # Each position (depth, grid cell) is its own series; the first is also the site's.
    entries <- purrr::map(position_rows(list(site), positions), function(pos) {
      c(position_entry(pos), series(rows_at(site, pos)))
    })
    c(entries[[1]][c("t", "v")], list(positions = entries))
  })
  list(schema = dashboard_data_schema, variable = variable_row$id,
       sites = if (length(sites) > 0) sites else structure(list(), names = character()),
       updated = format_utc(now))
}

# Keeps at most `n` evenly spaced elements of an index 1..len.
thin_index <- function(len, n = 400) {
  if (len <= n) return(seq_len(len))
  unique(round(seq(1, len, length.out = n)))
}

# One forecast of the forecast explorer: per model, the points of its mean and
# interval as offsets from the reference time (days).
forecast_set <- function(df, id) {
  if (nrow(df) == 0) return(NULL)
  reference <- max(df$reference_datetime)
  df <- dplyr::filter(df, .data$reference_datetime == reference) |>
    dplyr::arrange(.data$model_id, .data$datetime)
  models <- purrr::map(split(df, df$model_id), function(m) {
    i <- thin_index(nrow(m))
    m <- m[i, ]
    list(d = jarr(as.numeric(difftime(m$datetime, reference, units = "days")), 5),
         m = jarr(m$mean, 4), l = jarr(m$`quantile02.5`, 4), u = jarr(m$`quantile97.5`, 4))
  })
  list(id = id, reference = format_utc(reference), models = models)
}

# The forecast file of one variable and site (see docs/dashboard-data.md). With
# position columns (depths, grid cells), the file also lists `positions`, each
# with its own observations and forecasts; the top-level ones are the first's.
forecast_json <- function(variable_row, site_id, latest, scored, observations, now,
                          earlier = NULL, earlier_days = NA) {
  variable <- variable_row$variable
  rows <- function(df) {
    if (is.null(df)) return(NULL)
    dplyr::filter(df, .data$variable == !!variable, .data$site_id == !!site_id)
  }
  tables <- list(latest = rows(latest), scored = rows(scored), observations = rows(observations),
                 earlier = rows(earlier))
  positions <- unique(unlist(lapply(purrr::compact(tables), present_positions)))
  head <- list(schema = dashboard_data_schema, variable = variable_row$id, site_id = site_id)
  # Tables with the position columns but no rows for this variable and site (a pair nobody has
  # observed or forecast yet) have no positions either.
  found <- if (length(positions) > 0) position_rows(purrr::compact(tables), positions) else list()
  if (length(found) == 0) {
    payload <- forecast_payload(variable_row, tables, now, earlier_days)
    return(c(head, payload, list(updated = format_utc(now))))
  }
  entries <- purrr::map(found, function(pos) {
    at <- purrr::map(tables, function(df) if (is.null(df)) NULL else rows_at(df, pos))
    c(position_entry(pos), forecast_payload(variable_row, at, now, earlier_days))
  })
  c(head, entries[[1]][c("obs", "sets")], list(positions = entries, updated = format_utc(now)))
}

# The observations and the forecast sets of one variable and site (and position):
# `tables` holds its rows of `latest`, `scored`, `observations` and `earlier`.
forecast_payload <- function(variable_row, tables, now, earlier_days = NA) {
  # The observations reach back over the earlier forecast and its whole horizon.
  reach <- if (is.na(earlier_days)) 0 else earlier_days + (variable_row$max_horizon %||% 0) + 30
  recent <- as.Date(now) - max(120, reach)
  obs <- tables$observations |>
    dplyr::filter(as.Date(.data$datetime) >= recent) |>
    dplyr::arrange(.data$datetime)
  if ("duration" %in% names(obs)) obs <- dplyr::filter(obs, .data$duration == variable_row$duration)
  sets <- purrr::compact(list(forecast_set(tables$latest, "latest"),
                              forecast_set(tables$scored, "scored")))
  # The forecast from `earlier_days` ago, when there is one that is not already offered (for a
  # daily variable the scored forecast is usually that very forecast, which the earlier one,
  # with all of its models, replaces).
  if (!is.null(tables$earlier)) {
    made <- forecast_set(tables$earlier, "earlier")
    latest_reference <- purrr::map_chr(purrr::keep(sets, \(s) s$id == "latest"), "reference")
    if (!is.null(made) && !made$reference %in% latest_reference) {
      made$days <- earlier_days
      sets <- purrr::keep(sets, \(s) s$id == "latest" || s$reference != made$reference)
      sets <- c(sets, list(made))
    }
  }
  sets <- sets[order(match(purrr::map_chr(sets, "id"), c("latest", "earlier", "scored")))]
  list(obs = list(t = jarr(format_utc(obs$datetime)), v = jarr(obs$observation, 5)),
       sets = sets)
}

# Positions --------------------------------------------------------------------

# The distinct positions in some tables, as one-row tibbles, in order (each
# column ascending, rows with no position last).
position_rows <- function(tables, positions) {
  types <- builtin_position_rules()
  found <- purrr::map(tables, function(df) {
    for (column in setdiff(positions, names(df))) df[[column]] <- NA
    # An empty or all-missing column can arrive as logical: give each its type.
    for (column in positions) {
      df[[column]] <- if (types[[column]]$type == "character") {
        as.character(df[[column]])
      } else {
        as.numeric(df[[column]])
      }
    }
    dplyr::distinct(df[positions])
  }) |>
    purrr::list_rbind() |>
    dplyr::distinct() |>
    dplyr::arrange(dplyr::across(dplyr::everything()))
  purrr::map(seq_len(nrow(found)), \(i) found[i, ])
}

# The rows of `df` at one position; a missing value matches a missing value.
rows_at <- function(df, pos) {
  keep <- rep(TRUE, nrow(df))
  for (column in names(pos)) {
    value <- pos[[column]]
    have <- if (column %in% names(df)) df[[column]] else rep(NA, nrow(df))
    keep <- keep & (if (is.na(value)) is.na(have) else (!is.na(have) & have == value))
  }
  df[keep, ]
}

# A position as the data contract has it: `key` (stable, for links and saved
# choices), `label` (for people) and `position` (the values, by column name;
# empty for rows with no position).
position_entry <- function(pos) {
  given <- purrr::keep(as.list(pos), \(v) !is.na(v))
  key <- if (length(given) == 0) "none" else
    paste(names(given), unlist(lapply(given, as.character)), sep = "=", collapse = ";")
  list(key = key, label = position_label(given),
       position = if (length(given) == 0) structure(list(), names = character()) else given)
}

# A short description of a position, from its values by column name.
position_label <- function(given) {
  if (length(given) == 0) return("No position")
  parts <- character()
  if (!is.null(given$z)) {
    ref <- given$z_ref %||% ""
    parts <- c(parts, switch(ref,
      depth_m = paste(format(given$z), "m deep"),
      height_m = paste(format(given$z), "m above the bottom"),
      paste0("z ", format(given$z), if (nzchar(ref)) paste0(" (", ref, ")"))
    ))
  }
  if (!is.null(given$lat)) parts <- c(parts, paste0(format(given$lat), ", ", format(given$lon)))
  if (!is.null(given$x)) parts <- c(parts, paste0("x ", format(given$x), ", y ", format(given$y)))
  if (!is.null(given$i)) parts <- c(parts, paste0("cell (", given$i, ", ", given$j, ")"))
  paste(parts, collapse = "; ")
}

# The registration answers worth showing on a model's page.
model_answer_columns <- c("dynamic", "ic_uncertainty", "has_parameters", "parameter_uncertainty",
                          "assimilation", "uses_drivers", "driver_uncertainty",
                          "process_uncertainty", "obs_uncertainty", "structural_uncertainty",
                          "training_period", "inputs", "trained_on_forecast_sites",
                          "pretrained_model", "weights_url", "uses_other_forecasts")

# The file of one model (see docs/dashboard-data.md): its registration, and the
# variables it has scores for.
model_json <- function(model_id, registered, variable_ids, own = list()) {
  row <- registered[registered$model_id == model_id, ]
  row <- if (nrow(row) > 0) row[1, ] else NULL
  value <- function(col) {
    if (is.null(row) || !col %in% names(row)) return(NULL)
    v <- row[[col]]
    if (is.na(v) || !nzchar(v)) NULL else as.character(v)
  }
  # `own`: the challenge's own questions (key = question text), shown beside the EFI ones.
  answer_keys <- c(model_answer_columns, names(own))
  answers <- purrr::map(rlang::set_names(answer_keys), value) |> purrr::compact()
  public <- identical(tolower(value("public_contact") %||% ""), "yes")
  # A model described in a repository has the repository owner's user name, which is public
  # whatever the submitter chose about their name and email.
  username <- repo_username(value("repo") %||% NA_character_)
  purrr::compact(list(
    schema = dashboard_data_schema,
    model_id = model_id,
    registered = !is.null(row),
    baseline = isTRUE(row$baseline),
    long_name = value("long_name") %||% model_id,
    description = value("description"),
    model_type = if (!is.null(row)) model_type_label(row$model_type) else "Not described",
    code_url = value("code_url"),
    contact_name = if (public) value("contact_name"),
    contact_username = if (!is.na(username)) username,
    contact_url = if (!is.na(username)) repo_profile_url(value("repo")),
    answers = if (length(answers) > 0) answers,
    labels = if (length(own) > 0) as.list(own),
    variables = as.list(variable_ids)
  ))
}

# The index of models: what the leaderboards need to label and filter them.
models_index_json <- function(registered, scored_models, variable_ids_by_model) {
  ids <- sort(union(registered$model_id, scored_models))
  list(schema = dashboard_data_schema, models = purrr::map(ids, function(id) {
    row <- registered[registered$model_id == id, ]
    list(model_id = id,
         long_name = if (nrow(row) > 0 && !is.na(row$long_name[1])) row$long_name[1] else id,
         model_type = if (nrow(row) > 0) model_type_label(row$model_type[1]) else "Not described",
         baseline = nrow(row) > 0 && isTRUE(row$baseline[1]),
         variables = as.list(variable_ids_by_model[[id]] %||% character()))
  }))
}

# What the dashboard says about each dataset's columns.
dataset_columns <- list(
  targets = list(
    c("project_id", "text", "The challenge id"),
    c("site_id", "text", "Site code (see Sites)"),
    c("datetime", "datetime", "The time observed, UTC"),
    c("duration", "text", "Time step as an ISO 8601 duration, e.g. P1D for a day"),
    c("variable", "text", "The variable observed"),
    c("observation", "number", "The observed value")
  ),
  forecasts = list(
    c("project_id", "text", "The challenge id"),
    c("model_id", "text", "The model that made the forecast"),
    c("reference_datetime", "datetime", "When the forecast starts"),
    c("datetime", "datetime", "The time being forecast"),
    c("duration", "text", "Time step of the forecast"),
    c("site_id", "text", "Site code"),
    c("variable", "text", "The variable forecast"),
    c("family", "text", "ensemble, sample, or a distribution such as normal"),
    c("parameter", "text", "Ensemble member number, or the distribution's parameter (mu, sigma)"),
    c("prediction", "number", "The forecast value"),
    c("pub_datetime", "datetime",
      "When the forecast was published: processed (or, if the challenge chooses, committed)")
  ),
  # The `weather` stage's GEFS supporting data (weather_long()).
  weather = list(
    c("site_id", "text", "Site code"),
    c("latitude", "number", "Latitude of the GEFS grid cell used, degrees north"),
    c("longitude", "number", "Longitude of the GEFS grid cell used, degrees east"),
    c("reference_datetime", "datetime",
      "When the forecast run starts, UTC (forecasts only; the analysis has none)"),
    c("datetime", "datetime", "The hour, UTC; averages are over the hour ending here"),
    c("family", "text", "ensemble"),
    c("parameter", "number", "Ensemble member, 0 to 30 (0 in the analysis)"),
    c("variable", "text", "The weather variable, with its units in the description"),
    c("prediction", "number", "The value")
  ),
  summaries = list(
    c("model_id", "text", "The model that made the forecast"),
    c("reference_datetime", "datetime", "When the forecast starts"),
    c("datetime", "datetime", "The time being forecast"),
    c("site_id", "text", "Site code"),
    c("variable", "text", "The variable forecast"),
    c("mean", "number", "Mean of the forecast distribution"),
    c("median", "number", "Median"),
    c("sd", "number", "Standard deviation"),
    c("quantile02.5", "number", "Lower end of the 95% interval"),
    c("quantile97.5", "number", "Upper end of the 95% interval")
  ),
  scores = list(
    c("model_id", "text", "The model that made the forecast"),
    c("reference_datetime", "datetime", "When the forecast starts"),
    c("datetime", "datetime", "The time scored"),
    c("site_id", "text", "Site code"),
    c("variable", "text", "The variable forecast"),
    c("observation", "number", "The observed value"),
    c("crps", "number", "Continuous ranked probability score; lower is better"),
    c("logs", "number", "Logarithmic score; lower is better")
  ),
  results = list(
    c("file", "text", "The file's path in the model's repository"),
    c("model_id", "text", "The model named in the file"),
    c("status", "text", "processed, invalid, skipped, unreadable or failed"),
    c("reason", "text", "Why a file was refused, when it was"),
    c("first_seen", "datetime", "When the challenge first saw this outcome")
  )
)

# dataset_columns with the challenge's position columns: after `duration` in the
# targets, after `site_id` in the forecasts, summaries and scores.
dataset_columns_for <- function(cfg) {
  rules <- position_rules(cfg)
  if (length(rules) == 0) return(dataset_columns)
  rows <- purrr::imap(rules, function(rule, column) {
    c(column, if (rule$type == "character") "text" else "number", rule$description)
  })
  insert_after <- function(list_of, after) {
    at <- which(vapply(list_of, `[`, character(1), 1) == after)
    if (length(at) == 0) return(list_of)
    append(list_of, unname(rows), after = at)
  }
  out <- dataset_columns
  out$targets <- insert_after(out$targets, "duration")
  for (name in c("forecasts", "summaries", "scores")) {
    out[[name]] <- insert_after(out[[name]], "site_id")
  }
  out
}

# The datasets the Data page describes, with where each can be read.
dashboard_datasets <- function(cfg, variables, publish_results = TRUE) {
  project <- paste0("project_id=", cfg$project_id)
  url <- function(key, ...) {
    tryCatch(bucket_uri(cfg, key, ..., scheme = "https"), error = function(e) NA_character_)
  }
  described <- dataset_columns_for(cfg)
  columns <- function(name) {
    purrr::map(described[[name]], \(c) list(name = c[1], type = c[2], text = c[3]))
  }
  dataset <- function(id, name, about, format, urls, public = FALSE) {
    list(id = id, name = name, about = about, format = format, urls = as.list(urls),
         public = public, columns = columns(id))
  }
  datasets <- list(
    dataset("targets", "Targets",
            paste("The observations to forecast. Forecasts are scored against them. The file is",
                  "parquet, with a plain CSV copy of the same rows beside it, named like it",
                  "but ending in .csv."),
            "Parquet file",
            unique(stats::na.omit(purrr::map_chr(unique(variables$group), function(g) {
              targets_url(cfg, g, "parquet") %||% NA_character_
            })))),
    dataset("forecasts", "Forecasts",
            paste("Every forecast that passed validation, from every model and baseline,",
                  "partitioned by duration, model and date."),
            "Parquet, partitioned", url("forecasts_bucket", "bundled-parquet", project)),
    dataset("summaries", "Forecast summaries",
            "The mean, median, standard deviation and 95% interval of every forecast.",
            "Parquet, partitioned", url("summaries_bucket", "bundled-summaries", project)),
    dataset("scores", "Scores",
            paste("One score per model, site, forecast time and lead time, computed once the",
                  "observation is available. The leaderboards are built from them."),
            "Parquet, partitioned", url("scores_bucket", "bundled-parquet", project))
  )
  # Observations published but not forecast (the config's `supporting_data`).
  for (entry in cfg[["supporting_data"]]) {
    partition <- entry$partition
    layout <- if (is.null(partition)) {
      "Parquet, with a CSV copy beside it."
    } else {
      paste0("Parquet, one file per ", gsub("_", " ", partition), " in folders named ", partition,
             "=<value>: open the folder as a dataset (arrow or duckdb).")
    }
    about <- paste0(entry$description %||% "Observations published for participants.",
                    " Not forecast or scored. ", layout)
    format <- if (is.null(partition)) {
      paste0("Parquet file (", entry$duration, ")")
    } else {
      paste0("Parquet, partitioned by ", partition, " (", entry$duration, ")")
    }
    supporting <- dataset(paste0("supporting-", entry$name),
                          paste0("Supporting data: ", entry$name), about, format,
                          supporting_data_url(cfg, entry$name, entry$duration, "parquet",
                                              partition = partition))
    supporting$columns <- columns(entry$columns %||% "targets")
    datasets <- c(datasets, list(supporting))
  }
  if (publish_results) {
    results <- dataset("results", "Submission results",
                       paste("What the challenge did with each file it read: processed, or",
                             "invalid with the reason. \"Check my submissions\" reads this."),
                       "JSON, one file per model", "data/results/<model_id>.json", public = TRUE)
    datasets <- c(datasets, list(results))
  }
  # The data are open to read when the bucket is public (the results list is
  # published on the site either way).
  purrr::map(datasets, function(d) {
    if (!isTRUE(d$public)) d$public <- !isFALSE(cfg$public_read)
    d
  })
}

# The ids of the variables a list of references names, in the list's order. A reference is a
# variable's id (`Temp_C_mean_P1D`) or its name (`Temp_C_mean`, which stands for every duration
# the variable has). Unknown references are left out (config_problems() reports them).
resolve_variable_refs <- function(vars, refs) {
  refs <- as.character(unlist(refs))
  ids <- unlist(lapply(refs, function(r) vars$id[vars$id == r | vars$variable == r]))
  unique(as.character(ids))
}

# Everything the pages need to know about the challenge (see
# docs/dashboard-data.md): names, links, variables, sites, groups, datasets,
# access and headline numbers.
dashboard_meta <- function(cfg, variables, baselines, stats, now, publish_results = TRUE) {
  settings <- dashboard_settings(cfg)
  github_on <- !is.null(cfg$submissions$repos$registry)
  sites <- dashboard_sites(cfg)
  group_names <- names(cfg$target_groups)
  vars <- dplyr::left_join(variables, baselines, by = c("variable", "duration"))
  # Themes organise the variables on the pages; a challenge may have none.
  themes <- variable_themes(cfg)
  theme_of <- target_variables(cfg)[c("variable", "duration", "theme")]
  vars <- dplyr::left_join(dplyr::select(vars, -dplyr::any_of("theme")), theme_of,
                           by = c("variable", "duration"))
  vars$theme_title <- themes$title[match(vars$theme, themes$theme)]
  # Variables the menus put first, in the configured order, and the one shown first.
  priority <- resolve_variable_refs(vars, settings$priority_variables)
  vars$priority <- match(vars$id, priority)
  default_id <- resolve_variable_refs(vars, settings$default_variable)[1]
  if (is.na(default_id)) default_id <- priority[1]
  list(
    schema = dashboard_data_schema,
    updated = format_utc(now),
    challenge = purrr::compact(list(
      id = cfg$project_id,
      name = settings$title %||% cfg$challenge_long_name,
      url = cfg$challenge_url,
      repo = cfg$github_repo,
      tagline = settings$tagline,
      contact_email = settings$contact_email,
      registration_form_url = settings$registration_form_url,
      example_submission_repo = settings$example_submission_repo,
      key_request_url = settings$key_request_url,
      github_submissions = github_on,
      issue_registration = isTRUE(cfg$submissions$repos$issue_registration),
      catalog_url = stac_browser_url(cfg),
      citation = dashboard_citations(cfg)[1],
      citations = jarr(dashboard_citations(cfg))
    )),
    access = purrr::compact(list(
      public_read = !isFALSE(cfg$public_read),
      endpoint = cfg$endpoint,
      results_published = publish_results
    )),
    stats = stats,
    variables = purrr::map(seq_len(nrow(vars)), function(i) {
      v <- vars[i, ]
      purrr::compact(list(
        id = v$id, variable = v$variable, duration = v$duration, group = v$group,
        theme = if (is.na(v$theme)) NULL else v$theme,
        theme_title = if (is.na(v$theme_title)) NULL else v$theme_title,
        priority = if (is.na(v$priority)) NULL else v$priority,
        long_name = v$long_name, description = v$description, label = v$label,
        max_horizon = v$max_horizon,
        baseline = if (is.na(v$baseline_model)) NULL else v$baseline_model,
        windows = as.list(dashboard_windows(v$duration))
      ))
    }),
    sites = purrr::map(seq_len(nrow(sites)), function(i) {
      s <- sites[i, ]
      member <- group_names[vapply(group_names, function(g) isTRUE(s[[g]]), logical(1))]
      list(site_id = s$site_id, site_name = s$site_name, latitude = s$latitude,
           longitude = s$longitude, groups = as.list(member))
    }),
    themes = purrr::map(seq_len(nrow(themes)), function(i) {
      purrr::compact(list(name = themes$theme[i], title = themes$title[i],
                          thumbnail = if (is.na(themes$thumbnail_link[i])) NULL else
                            themes$thumbnail_link[i]))
    }),
    groups = purrr::imap(cfg$target_groups, function(g, name) {
      focal <- as.character(unlist(g$focal_sites))
      list(name = name, theme = g$theme, focal_sites = as.list(focal),
           plot_sites = as.list(utils::head(focal, settings$n_plot_sites)))
    }) |> unname(),
    datasets = dashboard_datasets(cfg, variables, publish_results),
    default_variable = if (is.na(default_id)) NULL else default_id,
    menu_max_variables = settings$menu_max_variables,
    leaderboard_max_horizon = settings$leaderboard_max_horizon,
    min_forecasts = settings$min_forecasts,
    settle_days = settings$settle_days,
    horizons = as.list(dashboard_horizons(cfg))
  )
}

# Published outcomes of every file, per model (see write_submission_results()).
# `rows` keeps the most recent per model; the index maps repositories to the
# models they submit. Returns (invisibly) the outcomes of all models as one
# table, which the activity feed is made from (see activity_json()).
stage_results <- function(cfg, out_dir, keep = 50) {
  dir.create(file.path(out_dir, "results"), recursive = TRUE, showWarnings = FALSE)
  folder <- bucket_uri(cfg, "forecasts_bucket", "submission_results", scheme = "remote")
  # The results are optional: a challenge that has published none has no folder,
  # and a failure must not stop the dashboard, but it must not pass unnoticed.
  # remote_files() gives a tibble; `key` is the file name inside the folder.
  listing <- tryCatch(remote_files(folder), error = function(e) {
    cli::cli_warn("Could not list the published submission results: {conditionMessage(e)}")
    NULL
  })
  files <- as.character(listing$key)
  files <- files[grepl("\\.csv$", files)]
  index <- list()
  events <- list()
  for (f in files) {
    name <- sub("\\.csv$", "", basename(f))
    rows <- tryCatch(read_published_results(paste0(folder, "/", basename(f))), error = function(e) {
      cli::cli_warn("Could not read the results in {.file {basename(f)}}: {conditionMessage(e)}")
      NULL
    })
    if (is.null(rows) || nrow(rows) == 0) next
    rows <- rows |>
      dplyr::arrange(dplyr::desc(.data$first_seen)) |>
      utils::head(keep)
    fields <- intersect(c("file", "status", "reason", "warnings", "first_seen", "source"),
                        names(rows))
    out <- purrr::pmap(rows[fields], function(...) {
      purrr::map(list(...), \(v) if (is.na(v)) NULL else v) |> purrr::compact()
    })
    jsonlite::write_json(list(schema = dashboard_data_schema, name = name, rows = out),
                         file.path(out_dir, "results", paste0(dashboard_slug(name), ".json")),
                         auto_unbox = TRUE)
    events[[name]] <- rows[intersect(event_columns, names(rows))]
    index[[name]] <- list(sources = as.list(unique(stats::na.omit(rows$source))),
                          last = rows$first_seen[1],
                          models = as.list(unique(stats::na.omit(rows$model_id))))
  }
  jsonlite::write_json(list(schema = dashboard_data_schema, results = index),
                       file.path(out_dir, "results", "index.json"), auto_unbox = TRUE)
  invisible(dplyr::bind_rows(c(list(empty_events()), events)))
}

event_columns <- c("model_id", "file", "status", "reason", "first_seen", "source")

empty_events <- function() {
  tibble::as_tibble(rlang::set_names(rep(list(character()), length(event_columns)), event_columns))
}

# Outcomes that are news to other participants: a file was read, or refused, or a
# repository joined. A file that was only skipped is not.
activity_statuses <- c("processed", "invalid", "failed", "unreadable", "registered",
                       "registration_invalid")

#' The recent activity feed
#'
#' What the Overview page lists under "Recent activity": the newest outcomes of
#' submitted files (from the published submission results) and the latest
#' forecast date that has been scored. The challenge's own baseline models are
#' left out, since they submit every day.
#'
#' @param submissions Outcomes of submitted files, as from `stage_results()`:
#'   `model_id`, `file`, `status`, `reason`, `first_seen` and `source`.
#' @param registered Registered models (see [read_registered_models()]).
#' @param last_scored The latest reference date that has scores, or `NULL`.
#' @param now Build time.
#' @param n Number of events kept.
#' @return A list for the `activity.json` file.
#' @noRd
activity_json <- function(submissions, registered, last_scored, now, n = 15) {
  baselines <- registered$model_id[registered$baseline %in% TRUE]
  for (column in setdiff(event_columns, names(submissions))) submissions[[column]] <- NA_character_
  submitted <- submissions[event_columns] |>
    dplyr::filter(.data$status %in% activity_statuses, !is.na(.data$first_seen),
                  !.data$source %in% "baseline", !.data$model_id %in% baselines) |>
    dplyr::arrange(dplyr::desc(.data$first_seen)) |>
    utils::head(n)
  events <- purrr::pmap(submitted, function(model_id, file, status, reason, first_seen, source) {
    purrr::compact(list(
      type = "submission", time = first_seen, status = status,
      model_id = if (is.na(model_id)) NULL else model_id, file = file,
      reason = if (is.na(reason)) NULL else substr(reason, 1, 160),
      source = if (is.na(source)) NULL else source
    ))
  })
  if (!is.null(last_scored) && is.finite(as.numeric(last_scored))) {
    scored <- list(type = "scored", date = format(as.Date(last_scored)),
                   time = format_utc(as.POSIXct(as.Date(last_scored), tz = "UTC")))
    events <- c(events, list(scored))
  }
  times <- vapply(events, function(e) e$time, character(1))
  list(schema = dashboard_data_schema, updated = format_utc(now),
       events = unname(events[order(times, decreasing = TRUE)]))
}

write_dashboard_json <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(x, path, auto_unbox = TRUE, null = "null", na = "null",
                       digits = NA)
}
