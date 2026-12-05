# Reading, validating and querying challenge_configuration.yaml.
#
# The config file is also read by tools outside this repo (for example the
# neon4cast package reads it from GitHub main), so new settings are always
# added as new keys. Existing keys keep their names and meanings.

# Read a config-like YAML file. R's yaml package follows YAML 1.1, where a bare
# `y` or `n` is a boolean, so `key_columns: [x, y]` would read as `[x, TRUE]`.
# These stay text here, as they do in Python's PyYAML (which the tools use);
# `yes`, `no`, `true` and `false` are still booleans.
read_config_yaml <- function(path) {
  keep_letter <- function(letters, value) {
    force(value)
    function(x) if (x %in% letters) x else value
  }
  yaml::read_yaml(path, handlers = list(
    "bool#yes" = keep_letter(c("y", "Y"), TRUE),
    "bool#no" = keep_letter(c("n", "N"), FALSE)
  ))
}

#' Path to the challenge configuration file
#'
#' Uses the environment variable `CHALLENGE_CONFIG` when it is set and
#' `challenge_configuration.yaml` otherwise. The default path is relative to
#' the working directory, which in CI is the repository root.
#'
#' @return A file path (character scalar).
#' @export
#' @examples
#' config_path()
config_path <- function() {
  Sys.getenv("CHALLENGE_CONFIG", "challenge_configuration.yaml")
}

#' Read the challenge configuration
#'
#' Reads the YAML file, adds defaults for optional settings (see
#' [config_defaults()]) and, by default, checks it with [validate_config()].
#'
#' @param path Path to the config file. Defaults to [config_path()].
#' @param validate If `TRUE` (the default), stop when the config has errors
#'   and warn about inconsistencies.
#' @return The configuration as a nested list.
#' @export
#' @examples
#' \dontrun{
#' cfg <- read_config()
#' cfg$project_id
#' }
read_config <- function(path = config_path(), validate = TRUE) {
  if (!file.exists(path)) {
    cli::cli_abort(c(
      "Config file {.path {path}} does not exist.",
      "i" = "Run from the repository root or set {.envvar CHALLENGE_CONFIG}."
    ))
  }
  user <- read_config_yaml(path)
  # `submissions$github` is the old name of `submissions$repos`.
  if (!is.null(user$submissions$github)) {
    user$submissions$repos <- utils::modifyList(user$submissions$github,
                                                user$submissions$repos %||% list())
    user$submissions$github <- NULL
  }
  cfg <- resolve_target_groups(utils::modifyList(config_defaults(), user))
  # Defaults that depend on other settings.
  cfg$summaries_bucket <- cfg$summaries_bucket %||% cfg$forecasts_bucket
  if (validate) validate_config(cfg)
  # Remembered so that steps run in another process (the dashboard pages)
  # read the same file.
  attr(cfg, "path") <- normalizePath(path)
  cfg
}

#' Defaults for optional config settings
#'
#' These apply only where `challenge_configuration.yaml` leaves a setting out.
#' Values in the file always win.
#'
#' * `public_read`: the main store's buckets can be read without a key, as the
#'   engine's reads of them assume. `false` makes every read use the key.
#' * `credentials`: for each store, the *names* of the environment variables
#'   holding its access key and secret. These are the GitHub secret names the
#'   workflows already use. The secrets themselves never go in the config.
#' * `submissions`: the bucket is read (`use_bucket`) and its processed files
#'   are deleted (`bucket$delete_processed`), baseline forecasts go
#'   through it (`baselines_destination`), published results keep
#'   200 rows per model, and contributors' git repositories are read with files up to
#'   100 MB, at most 100 new files per repository per run, only from
#'   github.com, gitlab.com, bitbucket.org, codeberg.org and huggingface.co, and registered by
#'   hand unless `issue_registration` is on. The repository source
#'   itself is off until `submissions$repos$registry` is set. (The old name of
#'   `submissions$repos` is `submissions$github`; it is still read.)
#' * `sites$columns`: how columns in the site metadata file map to the
#'   standard names used by [read_sites()]. The names are standard, the values
#'   are the file's columns. The defaults match the NEON site metadata file.
#'
#' @return A nested list with the same shape as the config.
#' @export
config_defaults <- function() {
  list(
    public_read = TRUE,
    credentials = list(
      main = list(key_env = "S3_ACCESS_KEY_ID", secret_env = "S3_SECRET_ACCESS_KEY"),
      submissions = list(key_env = "AWS_ACCESS_KEY_SUBMISSIONS",
                         secret_env = "AWS_SECRET_ACCESS_KEY_SUBMISSIONS"),
      scratch = list(key_env = "EFI_NRP_KEY", secret_env = "EFI_NRP_SECRET")
    ),
    targets = list(regular_grid = FALSE, snapshots = list(every = "none")),
    submissions = list(
      use_bucket = TRUE,
      baselines_destination = "submissions_bucket",
      results_max_rows = 200,
      # Stop taking new files after this many minutes, well inside the job's 60-minute limit, so
      # a large burst (a reforecast set, a backfill) ends cleanly and the next run goes on.
      time_budget_minutes = 45,
      # From the size measurements (dev/size_measurements.R): 5 million rows take about
      # 6.6 GB at intake, within a 16 GB GitHub runner; 10 million take 10.7 GB.
      max_rows = 5e6,
      # Quantile forecasts: at least nine levels (0.1 to 0.9 by 0.1 is the smallest common
      # set), one of them the median.
      quantiles = list(min_levels = 9, required_levels = 0.5),
      bucket = list(delete_processed = TRUE, anonymous_access = TRUE, public = TRUE),
      repos = list(max_file_mb = 100, max_files_per_repo = 100,
                   issue_registration = FALSE, pub_datetime = "processed",
                   allowed_hosts = c("github.com", "gitlab.com", "bitbucket.org",
                                     "codeberg.org", "huggingface.co"))
    ),
    sites = list(
      columns = list(site_id = "field_site_id",
                     site_name = "field_site_name",
                     latitude = "latitude",
                     longitude = "longitude")
    )
  )
}

#' Get a config value, with a clear error if it is missing
#'
#' @param cfg Configuration from [read_config()].
#' @param ... Keys giving the path to the value, e.g.
#'   `"catalog_config", "catalog_path"`.
#' @param default Value to return when the key is missing. With no default, a
#'   missing key is an error that names the key.
#' @return The value at that path.
#' @export
#' @examples
#' cfg <- list(scratch = list(bucket = "efi-scores/tmp"))
#' config_get(cfg, "scratch", "bucket")
#' config_get(cfg, "scratch", "endpoint", default = NULL)
config_get <- function(cfg, ..., default) {
  keys <- c(...)
  value <- purrr::pluck(cfg, !!!keys)
  if (is.null(value)) {
    if (!missing(default)) return(default)
    cli::cli_abort(
      "Setting {.field {paste(keys, collapse = '$')}} is missing from the challenge configuration."
    )
  }
  value
}

#' Settings for one target group
#'
#' @inheritParams config_get
#' @param group Name of a target group, e.g. `"Aquatics"`.
#' @return The group's settings as a list.
#' @export
group_config <- function(cfg, group) {
  groups <- names(cfg$target_groups)
  if (!rlang::is_string(group) || !group %in% groups) {
    cli::cli_abort(c(
      "{.val {group}} is not a target group.",
      "i" = "Target groups in the config: {.val {groups}}."
    ))
  }
  cfg$target_groups[[group]]
}

#' Fill in what a target group leaves out
#'
#' A group can name each of its variables once, in `group_vars`, with its
#' `duration` and `max_horizon` (and `long_name`, `description`, `latency`), and
#' leave out the `variable`, `duration` and `max_horizon` lists, which would
#' repeat it: they are made from `group_vars`, in its order. A group with neither
#' `targets_file` nor `targets_parquet_file`, and a `targets_script`, gets both,
#' named from the challenge: the parquet at
#' `https://<endpoint>/<targets_bucket>/project_id=<id>/duration=<D>/<theme>-targets.parquet`
#' and the CSV copy in the `<targets_bucket>-csv` tree with the same name ending
#' `.csv` (for a group with one duration; otherwise name the files). Settings that are
#' given are never changed, so a config that spells everything out is read as it
#' is. [read_config()], [config_problems()] and [target_variables()] do this.
#'
#' @inheritParams config_get
#' @return `cfg` with the groups filled in.
#' @export
resolve_target_groups <- function(cfg) {
  cfg <- implicit_target_group(cfg)
  for (name in names(cfg[["target_groups"]])) {
    group <- cfg[["target_groups"]][[name]]
    vars <- group$group_vars
    if (is.null(group$variable) && length(vars) > 0) {
      field <- function(f, as, na) {
        vapply(vars, function(v) {
          value <- unlist(v[[f]])[1]
          if (is.null(value)) na else as(value)
        }, FUN.VALUE = na)
      }
      group$variable <- names(vars)
      group$duration <- unname(field("duration", as.character, NA_character_))
      group$max_horizon <- unname(field("max_horizon", as.numeric, NA_real_))
    }
    # The baselines the variables name in `group_vars` become the group's `baselines`.
    if (is.null(group$baselines)) {
      named <- group_var_baselines(group)$baselines
      if (length(named) > 0) group$baselines <- named
    }
    # A baseline in the list form takes the mapping form's defaults: run daily, by the
    # method named like the model.
    if (length(group$baselines) > 0) group$baselines <- lapply(group$baselines, function(b) {
      if (!is.list(b)) return(b)
      b$schedule <- b$schedule %||% "daily"
      b$method <- b$method %||% b$model_id
      b
    })
    durations <- unique(as.character(unlist(group$duration)))
    can_name <- is.null(group$targets_file) && is.null(group$targets_parquet_file) &&
      !is.null(group$targets_script) && length(durations) == 1 && !is.na(durations) &&
      rlang::is_string(cfg$endpoint) && rlang::is_string(cfg$targets_bucket) &&
      rlang::is_string(cfg$project_id)
    if (can_name) {
      folder <- paste0("project_id=", cfg$project_id, "/duration=", durations, "/",
                       group$theme %||% tolower(name), "-targets")
      bucket <- sub("/+$", "", cfg$targets_bucket)
      group$targets_parquet_file <- paste0("https://", cfg$endpoint, "/", bucket, "/", folder,
                                           ".parquet")
      group$targets_file <- paste0("https://", cfg$endpoint, "/", bucket, "-csv/", folder, ".csv")
    }
    cfg[["target_groups"]][[name]] <- group
  }
  cfg
}

# A challenge with one targets unit may list its variables at the top level
# (`variables:`, in the `group_vars` form) with the group's settings beside them
# (`targets_script`, `focal_sites`, ...), instead of naming a group. They are read
# as one group named `targets`. A config with `target_groups` is left as it is.
implicit_group_keys <- c("targets_script", "targets_large_runner", "focal_sites", "sites_column",
                         "baselines", "targets_file", "targets_parquet_file", "thumbnail_link",
                         "thumbnail_title", "grid", "theme")

implicit_target_group <- function(cfg) {
  if (length(cfg[["target_groups"]]) > 0 || length(cfg[["variables"]]) == 0) return(cfg)
  group <- c(list(group_vars = cfg[["variables"]]),
             purrr::compact(cfg[intersect(implicit_group_keys, names(cfg))]))
  cfg[["target_groups"]] <- list(targets = group)
  cfg
}

# The baselines named in the variables' `group_vars` entries, as the group's `baselines`
# list (see baselines.R), and the problems with them. A variable lists its baselines as a
# mapping from model_id to settings:
#
# nolint start
#   group_vars:
#     chla:
#       baselines:
#         climatology: {}
#         persistenceRW: {method: persistence_rw, transform: log}
# nolint end
#
# (`climatology: {}` is the method named climatology, run daily.)
#
# A model that several variables list is one baseline over those variables: it runs once, with
# their `transform`s by variable, and its other settings (`method`, `schedule` and any argument of
# the method) must agree. A model every variable lists runs on all of them.
group_var_baselines <- function(group) {
  vars <- group$group_vars
  variables <- names(vars)
  by_model <- list()
  problems <- character()
  note <- function(...) problems <<- c(problems, paste0(...))
  for (v in variables) {
    entries <- vars[[v]]$baselines
    if (!is.null(entries) && is.null(names(entries))) {
      note("`", v, "`: `baselines` must map each model_id to its settings")
      next
    }
    for (id in names(entries)) {
      entry <- entries[[id]] %||% list()
      known <- by_model[[id]]
      method <- entry$method %||% id
      schedule <- entry$schedule %||% "daily"
      other <- entry[setdiff(names(entry), c("method", "schedule", "transform"))]
      if (is.null(known)) {
        known <- list(method = method, schedule = schedule, args = other, variables = character(),
                      transform = list())
      } else {
        if (!identical(known$method, method) || !identical(known$schedule, schedule) ||
              !identical(known$args, other)) {
          note("`", id, "`: its `method`, `schedule` and other settings must be the same for ",
               "every variable that lists it (`", v, "` differs)")
        }
      }
      if (!is.null(entry$transform)) known$transform[[v]] <- entry$transform
      known$variables <- c(known$variables, v)
      by_model[[id]] <- known
    }
  }
  baselines <- purrr::imap(by_model, function(b, id) {
    args <- b$args
    if (length(b$transform) > 0) args$transform <- b$transform
    if (!setequal(b$variables, variables)) args$variables <- b$variables
    out <- list(model_id = id, method = b$method, schedule = b$schedule)
    if (length(args) > 0) out$args <- args
    out
  })
  list(baselines = unname(baselines), problems = problems)
}

#' Every variable the challenge forecasts, as a tidy table
#'
#' Each target group lists `variable`, `duration` and `max_horizon` as parallel
#' arrays. This turns them into one row per variable and duration, and adds the
#' DOI and citation from the group's `group_vars` entry when there is one.
#'
#' @inheritParams config_get
#' @return A tibble with columns `group`, `variable`, `duration`,
#'   `max_horizon` (in days), `targets_file`, `var_doi`, `var_citation` and
#'   `theme` (the variable's own `theme`, else its group's; in a challenge that
#'   uses themes, a group without one is its own, its lower-case name; in one
#'   that uses none, `NA`; see [variable_themes()]).
#' @export
#' @examples
#' \dontrun{
#' target_variables(read_config())
#' }
target_variables <- function(cfg) {
  cfg <- resolve_target_groups(cfg)
  # `settings`, not `group`: tibble() would mask it with the `group` column.
  purrr::imap(cfg$target_groups, function(settings, group_name) {
    variables <- as.character(unlist(settings$variable))
    var_info <- function(field) {
      purrr::map_chr(variables, function(v) {
        as.character(purrr::pluck(settings, "group_vars", v, field, .default = NA))
      })
    }
    # A variable's theme: its own (`group_vars$<v>$theme`), else its group's
    # `theme`, else none (NA). Themes only organise the pages and the catalog.
    themes <- var_info("theme")
    group_theme <- if (rlang::is_string(settings$theme)) settings$theme else NA_character_
    themes[is.na(themes)] <- group_theme
    tibble::tibble(
      group = group_name,
      variable = variables,
      duration = as.character(unlist(settings$duration)),
      max_horizon = as.numeric(unlist(settings$max_horizon)),
      targets_file = settings$targets_file %||% NA_character_,
      var_doi = var_info("var_doi"),
      var_citation = var_info("var_citation"),
      theme = themes
    )
  }) |>
    purrr::list_rbind() |>
    fill_group_themes()
}

# In a challenge that uses themes, a group without one is its own theme (its
# lower-case name, as file names have always used): so a challenge's groups read
# as themes, as before. A challenge with no theme anywhere keeps none.
fill_group_themes <- function(vars) {
  if (nrow(vars) == 0 || all(is.na(vars$theme))) return(vars)
  missing <- is.na(vars$theme)
  vars$theme[missing] <- tolower(vars$group[missing])
  vars
}

#' Check a challenge configuration
#'
#' `config_problems()` lists every problem it finds. `validate_config()` stops
#' if any of them are errors and warns about the rest.
#'
#' Errors (the CI cannot run correctly):
#' * a required setting is missing or is not a single string;
#' * there are no target groups;
#' * a group's `variable`, `duration` and `max_horizon` arrays differ in length;
#' * a duration is not an ISO 8601 duration such as `P1D`, `P1W` or `PT30M`;
#' * a `max_horizon` is not a positive number;
#' * the same variable and duration appear twice, so its horizon is ambiguous;
#' * `catalog_config$catalog_branch` is not a branch name;
#' * a position setting is wrong: an unknown or unpaired column in
#'   `key_columns`, more than one horizontal system, a `key_column_rules` entry
#'   that is not allowed, x/y without a `crs`, a group `grid` that is incomplete
#'   or whose cell centres are not distinct at the column's `digits`, or a
#'   `rejected_columns` entry that is not a message or names a column the format
#'   needs (see [position_rules()]).
#'
#' Warnings (probably a mistake, but the CI still runs):
#' * i/j are used but no group describes its `grid`;
#' * a variable has no `group_vars` entry, or the `group_vars` entry gives a
#'   different `duration` or `max_horizon` from the group's arrays;
#' * a `group_vars` entry names a variable that is not in the group;
#' * the catalog would be committed to this repository's default branch
#'   (`catalog_repo` is this repository and there is no `catalog_branch`).
#'
#' @inheritParams config_get
#' @return `config_problems()`: a tibble with columns `severity` (`"error"` or
#'   `"warning"`), `key` and `message`, with one row per problem.
#'   `validate_config()`: `cfg`, invisibly.
#' @export
validate_config <- function(cfg) {
  problems <- config_problems(cfg)
  warnings <- problems[problems$severity == "warning", ]
  errors <- problems[problems$severity == "error", ]
  if (nrow(warnings) > 0) {
    cli::cli_warn(c(
      "The challenge configuration has {nrow(warnings)} inconsistenc{?y/ies}:",
      rlang::set_names(paste0(warnings$key, ": ", warnings$message), "!")
    ))
  }
  if (nrow(errors) > 0) {
    cli::cli_abort(c(
      "The challenge configuration has {nrow(errors)} error{?s}:",
      rlang::set_names(paste0(errors$key, ": ", errors$message), "x")
    ))
  }
  invisible(cfg)
}

#' @rdname validate_config
#' @export
config_problems <- function(cfg) {
  cfg <- resolve_target_groups(cfg)
  problems <- list()
  add <- function(severity, key, message) {
    problems[[length(problems) + 1]] <<- tibble::tibble(
      severity = severity, key = key, message = message
    )
  }

  required <- c("project_id", "endpoint", "forecasts_bucket",
                "scores_bucket", "targets_bucket")
  for (key in required) {
    if (!rlang::is_string(cfg[[key]]) || !nzchar(cfg[[key]])) {
      add("error", key, "required, and must be a single string")
    }
  }
  if (!is.null(cfg$public_read) && !rlang::is_bool(cfg$public_read)) {
    add("error", "public_read", "must be true or false")
  }
  destination <- cfg$submissions$baselines_destination
  if (!is.null(destination) && !destination %in% baseline_destinations) {
    add("error", "submissions$baselines_destination",
        paste0("must be one of ", paste(baseline_destinations, collapse = ", ")))
  }
  budget <- cfg$submissions$time_budget_minutes
  if (!is.null(budget) && !(is.numeric(budget) && length(budget) == 1 && budget > 0)) {
    add("error", "submissions$time_budget_minutes", "must be a number of minutes, more than 0")
  }
  late <- cfg$submissions$max_late_days
  if (!is.null(late) && !(is.numeric(late) && length(late) == 1 && !is.na(late) && late >= 0)) {
    add("error", "submissions$max_late_days", "must be a number of days, 0 or more")
  }
  reforecast <- reforecast_problems(cfg)
  for (key in names(reforecast)) add("error", key, reforecast[[key]])
  settle <- cfg$dashboard$settle_days
  if (!is.null(settle) && !(is.numeric(settle) && length(settle) == 1 && !is.na(settle) &&
                              settle >= 0 && settle <= 30 && settle == round(settle))) {
    add("error", "dashboard$settle_days", "must be a whole number of days from 0 to 30")
  }
  questions <- cfg[["model_questions"]]
  if (!is.null(questions)) {
    for (key in names(questions)) {
      q <- questions[[key]] %||% list()
      where <- paste0("model_questions$", key)
      if (!is.list(q)) {
        add("error", where, "must map `question`, `answers`, `strict`, `required` or `help`")
        next
      }
      for (field in setdiff(names(q), c("question", "answers", "strict", "required", "help"))) {
        add("warning", where, paste0("unknown setting `", field, "`"))
      }
      for (field in c("strict", "required")) {
        if (!is.null(q[[field]]) && !rlang::is_bool(q[[field]])) {
          add("error", paste0(where, "$", field), "must be true or false")
        }
      }
      answers <- q$answers
      if (!is.null(answers) && !(all(vapply(answers, rlang::is_string, logical(1))))) {
        add("error", paste0(where, "$answers"),
            "must be a list of text answers (quote Yes and No)")
      }
    }
  }
  menu_max <- cfg$dashboard$menu_max_variables
  if (!is.null(menu_max) && !(is.numeric(menu_max) && length(menu_max) == 1 && !is.na(menu_max) &&
                                menu_max >= 2 && menu_max == round(menu_max))) {
    add("error", "dashboard$menu_max_variables", "must be a whole number, 2 or more")
  }
  shown <- list(default_variable = cfg$dashboard$default_variable,
                priority_variables = cfg$dashboard$priority_variables)
  if (length(unlist(shown)) > 0) {
    known <- tryCatch(target_variables(cfg), error = function(e) NULL)
    for (key in names(shown)) {
      refs <- shown[[key]]
      where <- paste0("dashboard$", key)
      if (!is.null(refs) && !all(vapply(refs, rlang::is_string, logical(1)))) {
        add("error", where, "must be variable names or ids (a list of them for priority_variables)")
      } else if (key == "default_variable" && length(refs) > 1) {
        add("error", where, "must be one variable")
      } else if (!is.null(known)) {
        unknown <- setdiff(as.character(unlist(refs)),
                           c(known$variable, dashboard_variable_id(known$variable, known$duration)))
        for (u in unknown) {
          add("warning", where, paste0("`", u, "` is not a variable of the challenge"))
        }
      }
    }
  }
  ago <- cfg$dashboard$earlier_forecast_days
  if (!is.null(ago) && !(is.numeric(ago) && length(ago) == 1 && !is.na(ago) &&
                           ago >= 1 && ago <= 3650 && ago == round(ago))) {
    add("error", "dashboard$earlier_forecast_days", "must be a whole number of days from 1 to 3650")
  }
  for (where in list(c("citations"), c("dashboard", "citations"))) {
    citations <- purrr::pluck(cfg, !!!where)
    if (!is.null(citations) &&
          !(all(vapply(citations, rlang::is_string, logical(1))) && !anyNA(unlist(citations)))) {
      add("error", paste(where, collapse = "$"), "must be a list of strings, one citation each")
    }
  }
  horizons <- cfg$dashboard$horizons
  if (!is.null(horizons)) {
    days <- suppressWarnings(as.numeric(unlist(horizons)))
    if (length(days) < 1 || length(days) > 6 || anyNA(days) || any(days <= 0) ||
          any(days != round(days)) || anyDuplicated(days)) {
      add("error", "dashboard$horizons",
          "must be one to six different whole numbers of days, such as [1, 7, 14, 30]")
    }
  }
  strict_from <- cfg$submissions$bucket$strict_from
  if (!is.null(strict_from) &&
        is.na(tryCatch(as.Date(as.character(strict_from), format = "%Y-%m-%d"),
                       error = function(e) NA))) {
    add("error", "submissions$bucket$strict_from", "must be a date, YYYY-MM-DD")
  }
  max_rows <- cfg$submissions$max_rows
  if (!is.null(max_rows) && !(is.numeric(max_rows) && length(max_rows) == 1 && !is.na(max_rows) &&
                                max_rows >= 1)) {
    add("error", "submissions$max_rows", "must be a number of rows, 1 or more")
  }
  quantiles <- cfg$submissions$quantiles
  min_levels <- quantiles$min_levels
  if (!is.null(min_levels) && !(is.numeric(min_levels) && length(min_levels) == 1 &&
                                  !is.na(min_levels) && min_levels >= 2 &&
                                  min_levels == round(min_levels))) {
    add("error", "submissions$quantiles$min_levels", "must be a whole number, 2 or more")
  }
  required <- unlist(quantiles$required_levels)
  if (!is.null(required) && !(is.numeric(required) && !anyNA(required) &&
                                all(required > 0 & required < 1))) {
    add("error", "submissions$quantiles$required_levels",
        "must be a list of quantile levels, numbers between 0 and 1 (such as [0.5])")
  }
  targets_secrets <- cfg$ci$targets_secrets
  if (!is.null(targets_secrets) &&
        !(is.character(unlist(targets_secrets)) && all(is_secret_name(unlist(targets_secrets))))) {
    add("error", "ci$targets_secrets",
        "must be a list of secret names (letters, digits and `_`; not GITHUB_*), never the values")
  }
  for (flag in c("anonymous_access", "public")) {
    value <- cfg$submissions$bucket[[flag]]
    if (!is.null(value) && !rlang::is_bool(value)) {
      add("error", paste0("submissions$bucket$", flag), "must be true or false")
    }
  }
  if (!is.null(cfg$submissions$bucket$delete_processed) &&
        !rlang::is_bool(cfg$submissions$bucket$delete_processed)) {
    add("error", "submissions$bucket$delete_processed", "must be true or false")
  }
  # [["targets"]], not $targets: `$` would match the key targets_bucket of a config without one.
  grid <- cfg[["targets"]]$regular_grid
  if (!is.null(grid) && !rlang::is_bool(grid)) {
    add("error", "targets$regular_grid", "must be true or false")
  }
  every <- cfg[["targets"]]$snapshots$every
  every_ok <- c("none", "daily", "weekly", "monthly")
  if (!is.null(every) && !(rlang::is_string(every) && every %in% every_ok)) {
    add("error", "targets$snapshots$every",
        "must be \"none\", \"daily\", \"weekly\" or \"monthly\"")
  }
  pub <- cfg$submissions$repos$pub_datetime
  if (!is.null(pub) && !(rlang::is_string(pub) && pub %in% c("processed", "commit"))) {
    add("error", "submissions$repos$pub_datetime", "must be \"processed\" or \"commit\"")
  }
  hosts <- cfg$submissions$repos$allowed_hosts
  bad_hosts <- !is.character(hosts) || length(hosts) == 0 || anyNA(hosts) ||
    !all(grepl("^[a-z0-9.-]+$", hosts))
  if (!is.null(hosts) && bad_hosts) {
    add("error", "submissions$repos$allowed_hosts",
        "must be a list of lower-case host names such as github.com")
  }
  site_url <- cfg$sites$metadata_url %||% cfg$catalog_config$site_metadata_url
  if (!rlang::is_string(site_url)) {
    add("error", "catalog_config$site_metadata_url",
        "required (or sites$metadata_url), and must be a single string")
  }

  branch <- cfg$catalog_config$catalog_branch
  repo <- cfg$catalog_config$catalog_repo %||% cfg$github_repo
  if (!is.null(branch) && !(rlang::is_string(branch) && grepl("^[A-Za-z0-9._/-]+$", branch))) {
    add("error", "catalog_config$catalog_branch",
        "must be a branch name: letters, digits, dots, hyphens, underscores or slashes")
  } else if (!is.null(repo) && identical(repo, cfg$github_repo) &&
               (is.null(branch) || branch %in% c("main", "master"))) {
    # The catalog is committed to the repository it is written for: the code
    # branch would be filled with catalog files, and every run would commit to it.
    add("warning", "catalog_config$catalog_branch",
        paste0("the catalog is committed to the default branch of this repository (",
               "catalog_repo is ", repo, "); set catalog_branch (e.g. `catalog`) or a ",
               "catalog_repo of its own"))
  }

  for (message in supporting_data_problems(cfg)) add("error", "supporting_data", message)
  for (message in weather_problems(cfg)) add("error", "weather", message)

  # Position columns, their rules, grids and refused columns (positions.R).
  position <- position_problems(cfg)
  for (i in seq_len(nrow(position))) {
    add(position$severity[i], position$key[i], position$message[i])
  }

  groups <- cfg$target_groups
  if (length(groups) == 0) {
    add("error", "variables", paste("the challenge has no variables: list them in `variables`",
                                    "(one targets unit) or in `target_groups`"))
  }

  for (group_name in names(groups)) {
    group <- groups[[group_name]]
    key <- paste0("target_groups$", group_name)
    variables <- as.character(unlist(group$variable))
    durations <- as.character(unlist(group$duration))
    horizons <- unlist(group$max_horizon)

    if (length(variables) == 0) {
      add("error", key, "`variable` is missing or empty")
      next
    }
    lengths_differ <- length(durations) != length(variables) ||
      length(horizons) != length(variables)
    if (lengths_differ) {
      add("error", key, paste0(
        "`variable`, `duration` and `max_horizon` must have the same length ",
        "(", length(variables), ", ", length(durations), ", ",
        length(horizons), ")"
      ))
      next
    }
    if (anyNA(durations) || anyNA(horizons)) {
      add("error", key, paste("every variable needs a `duration` and a `max_horizon`: give them",
                              "in its `group_vars` entry (or in the group's lists)"))
      next
    }
    # Baselines named in group_vars: their methods and schedules must exist.
    named <- group_var_baselines(group)
    for (message in named$problems) add("error", paste0(key, "$group_vars"), message)
    if (!is.null(group$group_vars) && !identical(group$baselines, named$baselines) &&
          length(named$baselines) > 0) {
      add("warning", paste0(key, "$baselines"),
          "the group lists `baselines`, so the ones in `group_vars` are not used")
    }
    for (b in group$baselines) {
      if (!b$method %in% names(baseline_methods())) {
        add("error", paste0(key, "$baselines$", b$model_id),
            paste0("unknown method `", b$method, "`; methods: ",
                   paste(names(baseline_methods()), collapse = ", ")))
      }
      if (!b$schedule %in% c("daily", "weekly")) {
        add("error", paste0(key, "$baselines$", b$model_id), "`schedule` must be daily or weekly")
      }
    }
    bad_duration <- durations[!is_iso_duration(durations)]
    if (length(bad_duration) > 0) {
      add("error", paste0(key, "$duration"), paste0(
        "not an ISO 8601 duration: ", paste(bad_duration, collapse = ", ")
      ))
    }
    if (!is.numeric(horizons) || any(is.na(horizons) | horizons <= 0)) {
      add("error", paste0(key, "$max_horizon"),
          "every value must be a positive number of days")
    }

    # group_vars repeats per-variable settings; flag where the copies disagree.
    group_vars <- group$group_vars
    for (i in seq_along(variables)) {
      v <- variables[i]
      v_key <- paste0(key, "$group_vars$", v)
      info <- group_vars[[v]]
      if (is.null(info)) {
        add("warning", v_key, "no entry for this variable")
        next
      }
      if (!is.null(info$duration) && !durations[i] %in% unlist(info$duration)) {
        add("warning", v_key, paste0(
          "duration ", paste(unlist(info$duration), collapse = ", "),
          " differs from the group's ", durations[i]
        ))
      }
      for (field in c("long_name", "description", "latency")) {
        if (!is.null(info[[field]]) && !rlang::is_string(info[[field]])) {
          add("error", paste0(v_key, "$", field), "must be a single string")
        }
      }
      days <- info$latency_days
      if (!is.null(days) && !(is.numeric(days) && length(days) == 1 && !is.na(days) && days >= 0)) {
        add("error", paste0(v_key, "$latency_days"), "must be a number of days, 0 or more")
      }
      if (is.null(info$max_horizon)) {
        add("warning", v_key, "no max_horizon")
      } else if (!horizons[i] %in% unlist(info$max_horizon)) {
        add("warning", v_key, paste0(
          "max_horizon ", paste(unlist(info$max_horizon), collapse = ", "),
          " differs from the group's ", horizons[i]
        ))
      }
    }
    for (extra in setdiff(names(group_vars), variables)) {
      add("warning", paste0(key, "$group_vars$", extra),
          "names a variable that is not in the group's `variable` list")
    }
  }

  if (length(groups) > 0) {
    pairs <- purrr::map(groups, function(settings) {
      variables <- as.character(unlist(settings$variable))
      durations <- as.character(unlist(settings$duration))
      tibble::tibble(variable = variables,
                     duration = durations[seq_along(variables)])
    }) |>
      purrr::list_rbind()
    dupes <- pairs[duplicated(pairs), ]
    for (i in seq_len(nrow(dupes))) {
      add("error", "target_groups", paste0(
        "variable ", dupes$variable[i], " with duration ", dupes$duration[i],
        " appears more than once"
      ))
    }
  }

  if (length(problems) == 0) {
    return(tibble::tibble(severity = character(), key = character(),
                          message = character()))
  }
  purrr::list_rbind(problems)
}

#' Is a string an ISO 8601 duration?
#'
#' Accepts the single-unit durations the challenges use, such as `P1D`,
#' `P1W`, `P1M`, `PT1H` and `PT30M`.
#'
#' @param x Character vector.
#' @return Logical vector the same length as `x`.
#' @keywords internal
#' @noRd
is_iso_duration <- function(x) {
  grepl("^P([0-9]+[YMWD]|T[0-9]+[HMS])$", x)
}
