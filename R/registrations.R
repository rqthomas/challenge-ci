# Model registrations and variable descriptions, and the model metadata JSON
# built from the registrations. The variables' descriptions come from the config
# (`group_vars`), and the models' from the repositories' challenge-model.yaml; a
# challenge may also keep either in a Google Sheet. The sheets are public, so they
# are read as CSV exports: no Google login and no googlesheets4/gsheet dependency.

#' Read a public Google Sheet
#'
#' @param url The sheet's address as shown in a browser
#'   (`https://docs.google.com/spreadsheets/d/<id>/edit...`).
#' @return The first tab as a tibble, with the sheet's column names.
#' @export
read_google_sheet <- function(url) {
  id <- regmatches(url, regexpr("(?<=/spreadsheets/d/)[^/]+", url, perl = TRUE))
  if (length(id) == 0) cli::cli_abort("{.url {url}} is not a Google Sheets address.")
  csv <- paste0("https://docs.google.com/spreadsheets/d/", id, "/export?format=csv")
  with_retry(readr::read_csv(csv, show_col_types = FALSE, progress = FALSE,
                             col_types = readr::cols(.default = "c")))
}

#' Column names in the model registration form
#'
#' Maps the short names used in this package to the questions in the EFI
#' model registration form. A challenge whose form words a question
#' differently overrides it in `catalog_config$registration_columns`, e.g.
#' `long_name: "Name of the model"`.
#'
#' @inheritParams config_get
#' @return A named character vector: short name = form question.
#' @export
registration_columns <- function(cfg = list()) {
  defaults <- c(
    model_id = "model_id",
    project_id = "What forecasting challenge are you registering for?",
    long_name = "Long name of the model",
    description = "Describe your modeling approach in your own words.",
    code_url = "Web link to model code",
    contact_name = "Contact name",
    public_contact = "Can we publicly list your name and email as part of the model metadata?",
    model_type = "Which category best matches your modeling approach?",
    dynamic = paste("Is your forecast model dynamic? (i.e. is tomorrow\u2019s forecast",
                    "dependent on today\u2019s forecast)?"),
    ic_uncertainty = "Do your forecasts include uncertainty from initial conditions?",
    has_parameters = "Does your model include parameters?",
    parameter_uncertainty = "Does your forecast include uncertainty from the model parameters?",
    assimilation = paste("Do you update your initial conditions or parameters between",
                         "forecast submissions using newly available data (i.e., data",
                         "assimilation)?"),
    assimilation_method = paste("What method did you use if you updated your initial",
                                "conditions or parameters using data assimilation?"),
    uses_drivers = "Does the forecast use drivers?",
    driver_uncertainty = paste("Does your forecast include uncertainty from drivers",
                               "(i.e., ensemble weather forecasts)?"),
    process_uncertainty = paste("Does your forecast include uncertainty from the model",
                                "(process uncertainty)?"),
    obs_uncertainty = "Does your forecast include uncertainty from measurement noise?",
    structural_uncertainty = "Does your forecast include uncertainty from using different models?",
    random_effects_uncertainty = paste("Does your forecast include uncertainty from parameter",
                                       "random effects?"),
    training_period = "What period of data was the model trained or fitted on?",
    inputs = "What data does the model use as inputs?",
    trained_on_forecast_sites = "Was the model trained on data from the sites it forecasts?",
    pretrained_model = "Does the forecast build on a pretrained model? Name it and its version.",
    weights_url = "Web link to the trained model weights or model card",
    uses_other_forecasts = "Does the model use other models' published forecasts as inputs?"
  )
  overrides <- unlist(cfg$catalog_config$registration_columns)
  defaults[names(overrides)] <- overrides
  # A question of the challenge's own (a key of `model_questions` that is not an EFI one).
  own <- setdiff(names(cfg[["model_questions"]]), names(defaults))
  for (key in own) {
    defaults[[key]] <- cfg[["model_questions"]][[key]]$question %||% key
  }
  defaults
}

#' Models registered for this challenge
#'
#' Two sources are combined. The registration sheet
#' (`model_metadata_gsheet`, see [read_sheet_models()]) lists the models
#' registered through the form. When the challenge reads git repositories
#' (`submissions$repos$registry`), each repository's `challenge-model.yaml`
#' describes the models it submits (see [read_repo_models()]). A model in
#' both takes its answers from the file, field by field, falling back to the
#' sheet for a question the file leaves out; a model only in the file is
#' registered by it, so participants with a repository need not fill in the form.
#'
#' The challenge's own baseline models (`target_groups$<group>$baselines`) are
#' registered automatically unless they are registered already, so they appear in
#' the catalog and the dashboard's model types; see [baseline_registrations()].
#' The `baseline` column says which models were added this way.
#'
#' @inheritParams config_get
#' @param sheet The registration sheet, if already read. `NULL` reads it.
#' @param github The repositories' models from [read_repo_models()], if already
#'   read. `NULL` reads them (only when the challenge reads repositories).
#' @return A tibble with the short column names of [registration_columns()]
#'   (questions missing from the sheet are `NA` columns) and `baseline`, `TRUE`
#'   for a baseline registered automatically.
#' @export
read_registered_models <- function(cfg, sheet = NULL, github = NULL) {
  models <- read_sheet_models(cfg, sheet)
  if (repos_enabled(cfg) || !is.null(github)) {
    github <- github %||% read_repo_models(cfg)
    models <- merge_github_models(models, github, cfg)
  }
  add_baseline_models(models, cfg)
}

#' Registrations for the challenge's baseline models
#'
#' The baselines a challenge runs itself (`target_groups$<group>$baselines`) are
#' models too, but nobody registers them through the form. This describes each
#' one from its `method`, so it shows up in the catalog, in the model metadata
#' and in the dashboard's plot of model types. A baseline entry may give its own
#' `long_name`, `description` or `model_type` to replace the defaults, which
#' are an empirical model with a one-line description of the method.
#'
#' @inheritParams config_get
#' @return A tibble with the columns of [registration_columns()], one row per
#'   baseline model id (the first group that lists it), none if the config has no
#'   baselines.
#' @export
baseline_registrations <- function(cfg) {
  columns <- names(registration_columns(cfg))
  entries <- unlist(purrr::map(cfg$target_groups, "baselines"), recursive = FALSE)
  rows <- purrr::map(entries, function(b) {
    info <- baseline_descriptions[[b$method %||% ""]]
    row <- rlang::set_names(rep(list(NA_character_), length(columns)), columns)
    row$project_id <- cfg$project_id
    row$model_id <- b$model_id
    row$long_name <- b$long_name %||% info$long_name %||% b$model_id
    row$description <- b$description %||% info$description %||%
      paste("Baseline model", b$model_id)
    row$model_type <- b$model_type %||% "Empirical"
    row$code_url <- "https://github.com/eco4cast/challenge-ci/blob/main/R/baselines.R"
    row$contact_name <- cfg$challenge_long_name %||% cfg$project_id
    row$public_contact <- "Yes"
    row$uses_drivers <- "No"
    tibble::as_tibble(row)
  })
  baselines <- dplyr::bind_rows(rows)
  if (nrow(baselines) == 0) {
    empty <- rep(list(character()), length(columns))
    return(tibble::as_tibble(rlang::set_names(empty, columns)))
  }
  example <- cfg$example_model_id %||% "example"
  baselines <- baselines[!grepl(example, baselines$model_id, fixed = TRUE), ]
  baselines[!duplicated(baselines$model_id), ]
}

baseline_descriptions <- list(
  climatology = list(
    long_name = "Climatology",
    description = paste(
      "For each site, variable and day, a normal distribution with the mean and",
      "standard deviation of all past observations on that day of the year."
    )
  ),
  weekly_climatology = list(
    long_name = "Weekly climatology",
    description = paste(
      "For each site, variable and week, an ensemble drawn around the historical",
      "mean and standard deviation of that week of the year."
    )
  ),
  persistence_rw = list(
    long_name = "Persistence (random walk)",
    description = paste(
      "A random walk fitted to each site and variable and started at the last",
      "observation; the ensemble spreads as the horizon grows."
    )
  ),
  mean = list(
    long_name = "Historical mean",
    description = paste(
      "The mean of all past observations at each site and variable, with",
      "bootstrapped uncertainty, for every week of the forecast."
    )
  )
)

# Registered models plus the baselines nobody registered, which are marked.
add_baseline_models <- function(models, cfg) {
  baselines <- baseline_registrations(cfg)
  baselines <- baselines[!baselines$model_id %in% models$model_id, ]
  models$baseline <- rep(FALSE, nrow(models))
  baselines$baseline <- rep(TRUE, nrow(baselines))
  dplyr::arrange(dplyr::bind_rows(models, baselines), .data$model_id)
}

#' Models registered through the registration form
#'
#' Reads the registration sheet (`model_metadata_gsheet`), keeps this
#' challenge's rows, drops example models (ids containing `example_model_id`,
#' default `"example"`) and keeps one row per model: the most complete one,
#' and the earliest of those if several are equally complete (later rows with
#' the same id are usually accidental re-registrations). A challenge that reads
#' git repositories may leave `model_metadata_gsheet` out, and then has no
#' sheet models.
#'
#' @inheritParams read_registered_models
#' @return A tibble with the short column names of [registration_columns()].
#' @export
read_sheet_models <- function(cfg, sheet = NULL) {
  columns <- registration_columns(cfg)
  if (is.null(sheet) && is.null(cfg$model_metadata_gsheet) && repos_enabled(cfg)) {
    sheet <- tibble::as_tibble(rlang::set_names(rep(list(character()), length(columns)),
                                                columns))
  }
  sheet <- sheet %||% read_google_sheet(config_get(cfg, "model_metadata_gsheet"))
  for (col in setdiff(columns, names(sheet))) sheet[[col]] <- NA_character_
  example <- cfg$example_model_id %||% "example"
  sheet |>
    dplyr::select(dplyr::all_of(columns)) |>
    dplyr::mutate(.filled = rowSums(!is.na(dplyr::pick(dplyr::everything()))),
                  .row = dplyr::row_number()) |>
    dplyr::filter(.data$project_id == cfg$project_id, !is.na(.data$model_id),
                  !grepl(example, .data$model_id, fixed = TRUE)) |>
    dplyr::arrange(dplyr::desc(.data$.filled), .data$.row) |>
    dplyr::distinct(.data$model_id, .keep_all = TRUE) |>
    dplyr::arrange(.data$model_id) |>
    dplyr::select(-".filled", -".row")
}

# Models from the form, updated with and extended by the models described in
# git repositories: for a model in both, the file's answers win where given.
merge_github_models <- function(sheet_models, github_models, cfg) {
  columns <- setdiff(names(sheet_models), "model_id")
  # The example-model rule (`example_model_id`) is for the registration form, where
  # test models are filed; a model described in a repository's challenge-model.yaml
  # is registered on purpose, so it is kept whatever its id.
  both <- match(sheet_models$model_id, github_models$model_id)
  for (col in columns) {
    sheet_models[[col]] <- dplyr::coalesce(github_models[[col]][both], sheet_models[[col]])
  }
  # The repository a model is described in, whose owner is the model's public user name.
  sheet_models$repo <- if ("repo" %in% names(github_models)) {
    github_models$repo[both]
  } else {
    rep(NA_character_, nrow(sheet_models))
  }
  new <- github_models[!github_models$model_id %in% sheet_models$model_id, names(sheet_models)]
  dplyr::arrange(dplyr::bind_rows(sheet_models, new), .data$model_id)
}

#' Long names and descriptions of the challenge's variables
#'
#' The challenge's variables with what the dashboard and the catalog say about
#' each. They come from the config: the `group_vars` entry of each variable in
#' its target group gives `long_name`, `description` and `latency` (a text such
#' as `"~ 3 days"`, the time between an observation and its appearance in the
#' targets), and the horizon is its `max_horizon`. A challenge needs no
#' spreadsheet. If `target_metadata_gsheet` is set, a Google Sheet of the same
#' (one row per variable and duration) fills in what the config leaves out; the
#' config wins where both say something.
#'
#' @inheritParams config_get
#' @return A tibble with one row per variable and duration and columns
#'   `variable`, `duration`, `long_name`, `description`, `horizon` and
#'   `latency` (text, `NA` where nothing says), plus any other columns of the
#'   sheet (such as `class`).
#' @export
read_variable_metadata <- function(cfg) {
  configured <- config_variable_metadata(cfg)
  if (is.null(cfg$target_metadata_gsheet)) return(configured)
  sheet <- sheet_variable_metadata(cfg)
  columns <- c("long_name", "description", "horizon", "latency")
  for (column in setdiff(columns, names(sheet))) sheet[[column]] <- NA_character_
  merged <- dplyr::full_join(configured, sheet, by = c("variable", "duration"),
                             suffix = c(".config", ".sheet"))
  for (column in columns) {
    merged[[column]] <- dplyr::coalesce(merged[[paste0(column, ".config")]],
                                        merged[[paste0(column, ".sheet")]])
  }
  merged |>
    dplyr::select(-dplyr::ends_with(c(".config", ".sheet"))) |>
    dplyr::relocate(dplyr::all_of(c("long_name", "variable", "description", "duration",
                                    "horizon", "latency")))
}

# The metadata the config gives: `long_name`, `description` and `latency` from the
# variable's `group_vars` entry, the horizon from `max_horizon`.
config_variable_metadata <- function(cfg) {
  vars <- target_variables(cfg)
  info <- function(field) {
    purrr::map_chr(seq_len(nrow(vars)), function(i) {
      as.character(purrr::pluck(cfg$target_groups, vars$group[i], "group_vars",
                                vars$variable[i], field, .default = NA))
    })
  }
  tibble::tibble(
    long_name = info("long_name"), variable = vars$variable, description = info("description"),
    duration = vars$duration, horizon = horizon_text(vars$max_horizon), latency = info("latency")
  )
}

# "30 days", "1 day", "1 year": a horizon in days as words.
horizon_text <- function(days) {
  years <- days > 0 & days %% 365 == 0
  n <- ifelse(years, days / 365, days)
  unit <- ifelse(years, "year", "day")
  paste(n, ifelse(n == 1, unit, paste0(unit, "s")))
}

# The Google Sheet of variable descriptions (`target_metadata_gsheet`), with its
# columns named as the config maps them (`catalog_config$variable_metadata_columns`)
# and a `Latency` or `Horizon` column as `latency` and `horizon`.
sheet_variable_metadata <- function(cfg) {
  columns <- c(long_name = "Variable name", variable = "\"official\" targets name",
               description = "Description", duration = "duration")
  overrides <- unlist(cfg$catalog_config$variable_metadata_columns)
  columns[names(overrides)] <- overrides
  sheet <- read_google_sheet(config_get(cfg, "target_metadata_gsheet"))
  missing <- setdiff(columns, names(sheet))
  if (length(missing) > 0) {
    cli::cli_abort(c(
      "The target metadata sheet has no column{?s} {.field {missing}}.",
      "i" = "Map its columns in {.field catalog_config$variable_metadata_columns}."
    ))
  }
  sheet <- dplyr::rename(sheet, dplyr::all_of(columns))
  for (word in c("latency", "horizon")) {
    names(sheet)[tolower(names(sheet)) == word] <- word
  }
  sheet |>
    dplyr::filter(!is.na(.data$variable)) |>
    dplyr::distinct(.data$variable, .data$duration, .keep_all = TRUE)
}

#' Metadata record for one registered model
#'
#' Turns the uncertainty questions of a registration into the EFI model
#' metadata structure. Models registered without answers get `"Unknown"` for
#' every source of uncertainty, so every registered model has a record.
#'
#' The key `progagates` (sic) is kept because published records use it.
#'
#' @param reg One row of [read_registered_models()].
#' @return A nested list, written as JSON by [write_model_metadata()].
#' @export
model_metadata <- function(reg) {
  reg <- as.list(reg)
  answer <- function(field) tolower(trimws(reg[[field]] %||% NA_character_))
  is_yes <- function(field) answer(field) %in% "yes"
  propagates <- list(type = "Infer from family column in archived forecasts")
  # One source of uncertainty: present/data_driven from the answer, and
  # whether it is propagated. Answers "Yes", "Yes and ... estimated from data"
  # and "Yes and ... not estimated from data".
  source_from <- function(field, yes_data_driven = TRUE, if_no = list(present = FALSE)) {
    a <- answer(field)
    if (is.na(a)) return(list(present = "Unknown"))
    if (a == "no") return(if_no)
    if (startsWith(a, "yes")) {
      data_driven <- yes_data_driven
      if (grepl("estimated", a, fixed = TRUE)) {
        data_driven <- !grepl("not estimated", a, fixed = TRUE)
      }
      return(list(present = TRUE, data_driven = data_driven, progagates = propagates))
    }
    list(present = "Unknown")
  }

  md <- list(
    creator = list(individual_name = "Pending", electronicMailAddress = "Pending",
                   organizationName = "Pending"),
    model_id = reg$model_id,
    model_description = list(
      intellectualRights = "https://creativecommons.org/licenses/by/4.0/",
      name = reg$long_name,
      type = reg$model_type,
      repository = reg$code_url
    )
  )
  if (is.na(reg$model_type)) {
    unknown <- list(present = "Unknown")
    md$uncertainty <- list(initial_conditions = unknown, drivers = unknown,
                           process_error = unknown, obs_error = unknown,
                           structural_error = unknown, random_effects = unknown)
    return(md)
  }

  u <- list()
  # A dynamic model carries its initial conditions forward even when the
  # forecast does not sample their uncertainty.
  ic_if_no <- list(present = FALSE)
  if (is_yes("dynamic")) ic_if_no <- list(present = TRUE, data_driven = FALSE)
  u$initial_conditions <- source_from("ic_uncertainty", if_no = ic_if_no)
  assimilated <- answer("assimilation")
  if (assimilated %in% c("initial conditions", "both initial conditions and parameters")) {
    u$initial_conditions$assimilation <- list(type = reg$assimilation_method)
  }

  has_parameters <- answer("has_parameters")
  if (!is.na(has_parameters) && startsWith(has_parameters, "yes")) {
    u$parameters <- list(
      present = TRUE,
      data_driven = grepl("at least one is estimated", has_parameters, fixed = TRUE)
    )
    if (is_yes("parameter_uncertainty")) u$parameters$progagates <- propagates
    if (assimilated %in% c("parameters", "parameter", "both initial conditions and parameters")) {
      u$parameters$assimilation <- list(type = reg$assimilation_method)
    }
  }

  # Drivers without driver uncertainty are still data.
  drivers_if_no <- list(present = FALSE)
  if (is_yes("uses_drivers")) drivers_if_no <- list(present = TRUE, data_driven = TRUE)
  u$drivers <- source_from("driver_uncertainty", if_no = drivers_if_no)
  u$process_error <- source_from("process_uncertainty")
  u$obs_error <- source_from("obs_uncertainty")
  u$structural_error <- source_from("structural_uncertainty", yes_data_driven = FALSE)
  u$random_effects <- source_from("random_effects_uncertainty")
  md$uncertainty <- u
  md
}

#' Publish a metadata record for every registered model
#'
#' Writes `<model_id>.json` for each model and mirrors them to the
#' `model_metadata_bucket`. The mirror only uploads files that changed.
#'
#' The bucket is keyed by model id alone and may be shared with other
#' challenges, so a model registered without answers (an all-`"Unknown"`
#' record) is only written when no record exists yet: it never replaces a
#' record another challenge wrote from a complete registration.
#'
#' @inheritParams config_get
#' @param registered Output of [read_registered_models()].
#' @return The number of records written, invisibly.
#' @export
write_model_metadata <- function(cfg, registered = read_registered_models(cfg)) {
  remote_connect(cfg, "main", anonymous = read_anonymously_without_key(cfg))
  dest <- bucket_uri(cfg, "model_metadata_bucket", scheme = "remote")
  existing <- sub("\\.json$", "", remote_files(dest)$key)
  # An answered registration always replaces the record; an unanswered one, or a
  # baseline that was registered automatically, only fills a gap.
  baseline <- registered$baseline %||% rep(FALSE, nrow(registered))
  keep <- (!is.na(registered$model_type) & !baseline) | !registered$model_id %in% existing
  registered <- registered[keep, ]

  dir <- tempfile("model_metadata")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  purrr::walk(seq_len(nrow(registered)), function(i) {
    reg <- registered[i, ]
    # No auto_unbox: published records hold every value in an array.
    jsonlite::write_json(model_metadata(reg), file.path(dir, paste0(reg$model_id, ".json")),
                         pretty = TRUE)
  })
  upload_dir(dir, dest)
  log_step("Model metadata: {nrow(registered)} records written, ",
           "{sum(!keep)} unanswered registrations left as they are")
  invisible(nrow(registered))
}
