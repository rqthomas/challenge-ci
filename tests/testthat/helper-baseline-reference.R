# The mean baseline as it was in v0.1.0 (log(observation + 1), bootstrapped), kept as the
# reference for the regression test: with transform log1p the general mean must match it.
baseline_mean_v0_1 <- function(targets, reference_date, horizon, n_members = 500) {
  rlang::check_installed(c("fable", "fabletools", "tsibble"))
  data <- targets |>
    dplyr::filter(!is.na(.data$observation)) |>
    dplyr::transmute(.data$site_id, .data$variable,
                     datetime = as.Date(.data$datetime), .data$observation)
  # An empty row at the reference date makes every series end there, so the
  # simulated weeks start the week after it.
  ends <- data |>
    dplyr::distinct(.data$site_id, .data$variable) |>
    dplyr::mutate(datetime = reference_date, observation = NA_real_)
  ts <- dplyr::bind_rows(dplyr::filter(data, .data$datetime < reference_date), ends) |>
    tsibble::as_tsibble(key = c("site_id", "variable"), index = "datetime")

  ts |>
    fabletools::model(mean = fable::MEAN(log(observation + 1))) |>
    # A time span, not a number of steps: fable converts it with each series'
    # own interval, as the original model's h = "1 year" did.
    fabletools::generate(h = paste(horizon, "days"), bootstrap = TRUE, times = n_members) |>
    tibble::as_tibble() |>
    dplyr::transmute(.data$site_id, .data$variable,
                     datetime = .data$datetime, family = "ensemble",
                     parameter = as.character(.data$.rep), prediction = .data$.sim)
}

#' The baseline methods a config can name
#'
