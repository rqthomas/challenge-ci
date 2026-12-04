# Machine-readable descriptions of the challenge, written beside the dashboard's data so that
# an ML pipeline or an AI agent can find the task without reading the pages:
#
#   data/task.json             what to forecast, where, how far, in what format, scored how, by when
#   data/forecast.schema.json  a JSON Schema for one forecast row
#   data/croissant.json        Croissant (MLCommons) metadata for the targets
#   llms.txt                   a short Markdown map of the above for language models (site root)
#
# All of them are made from the configuration and the dashboard's meta.json (see
# docs/dashboard-data.md), so they describe what the pages describe and no more.

#' The forecast families a challenge scores
#'
#' The families (`family` column) the scoring understands, with the names of the `parameter`
#' values each needs. `sample` (also written `ensemble`) takes any number of members, named
#' as you like; `quantile` takes one row per quantile level, the level (a number in (0, 1)) in
#' `parameter` (see [quantile_problems()]).
#'
#' @return A named list: family = character vector of parameter names (`NULL` for `sample` and
#'   `quantile`, whose parameters are member labels and levels).
#' @export
#' @examples
#' forecast_families()$normal
forecast_families <- function() {
  list(sample = NULL, normal = c("mu", "sigma"), lognormal = c("mu", "sigma"),
       uniform = c("min", "max"), logistic = c("location", "scale"), exponential = "rate",
       bernoulli = "prob", gamma = c("shape", "rate"), poisson = "lambda", quantile = NULL)
}

# The families whose parameters are named (not member labels or levels).
parametric_families <- function() {
  families <- forecast_families()
  names(families)[!vapply(families, is.null, logical(1))]
}

# What a family's `parameter` holds, in words, for the task description and the schema.
family_parameters_text <- function(family, parameters) {
  if (family == "sample") return("any distinct labels (ensemble members)")
  if (family == "quantile") return("the quantile level, a number in (0, 1) such as 0.025 or 0.5")
  parameters
}

# The site's address without a trailing slash, or NULL.
site_base <- function(cfg) {
  base <- cfg$challenge_url
  if (is.null(base) || !nzchar(base)) NULL else sub("/+$", "", base)
}

# An address on the dashboard site (relative when the challenge has no address).
site_address <- function(cfg, path) {
  base <- site_base(cfg)
  if (is.null(base)) path else paste0(base, "/", path)
}

# `x` without empty entries, for JSON.
drop_empty <- function(x) purrr::compact(x)

# The dataset of meta$datasets with this id, or NULL.
meta_dataset <- function(meta, id) {
  found <- Filter(function(d) identical(d$id, id), meta$datasets)
  if (length(found) == 0) NULL else found[[1]]
}

# The quantile family's rules and scoring, for task.json.
quantile_task <- function(cfg) {
  rules <- quantile_settings(cfg)
  list(
    min_levels = rules$min_levels,
    required_levels = as.list(rules$required_levels),
    crps = paste("Twice the quantile (pinball) scores at the submitted levels, each weighted by",
                 "its share of [0, 1]: an approximation of the CRPS, closer the more and the wider",
                 "the levels. No log score."),
    summaries = paste("From the quantile function, linear between levels with normal tails:",
                      "median and quantiles read from it, mean and sd its moments.")
  )
}

#' Describe the task for machines: `task.json`
#'
#' One file with what a modelling pipeline or an AI agent needs to take part: the variables and
#' how far ahead each is forecast, the sites, the forecast format and where the schema is, when a
#' forecast is due, every data address (targets as parquet and CSV, the regular grid and dated
#' snapshots when the challenge writes them, supporting data, the published forecasts and
#' scores), how scoring and skill work, and the tools. It is made from the configuration and the
#' dashboard's `meta.json`, and written to `data/task.json` by [write_machine_readable()].
#'
#' @inheritParams config_get
#' @param meta The dashboard's meta data (`meta.json`, as a list).
#' @return A list, ready to be written as JSON.
#' @export
task_json <- function(cfg, meta) {
  families <- forecast_families()
  positions <- position_rules(cfg)
  settle <- meta$settle_days %||% 2
  groups <- meta$groups
  variables <- purrr::map(meta$variables, function(v) {
    drop_empty(list(
      id = v$id, variable = v$variable, duration = v$duration, group = v$group, theme = v$theme,
      long_name = v$long_name, description = v$description,
      max_horizon_days = v$max_horizon,
      skill_baseline_model = v$baseline,
      leaderboard_windows_days = v$windows
    ))
  })
  targets <- purrr::map(unique(purrr::map_chr(meta$variables, "group")), function(g) {
    urls <- tryCatch(list(
      parquet = targets_url(cfg, g, "parquet"), csv = targets_url(cfg, g, "csv"),
      regular_grid = if (isTRUE(targets_settings(cfg)$regular_grid)) targets_url(cfg, g, "grid"),
      snapshots = if (!identical(targets_settings(cfg)$snapshots$every, "none")) {
        parts <- extra_parts(cfg, g, "snapshots")
        paste0(parts$root, parts$folder, "pub_date=<YYYY-MM-DD>/", parts$file)
      }
    ), error = function(e) list())
    drop_empty(c(list(group = g), urls))
  })
  forecasts <- meta_dataset(meta, "forecasts")
  scores <- meta_dataset(meta, "scores")
  supporting <- Filter(function(d) startsWith(d$id, "supporting-"), meta$datasets)
  bucket_route <- isTRUE(config_get(cfg, "submissions", "bucket", "public", default = TRUE)) &&
    isTRUE(config_get(cfg, "submissions", "use_bucket", default = TRUE))
  drop_empty(list(
    schema = 1L,
    kind = "forecasting-challenge-task",
    updated = meta$updated,
    challenge = drop_empty(list(
      id = cfg$project_id, name = meta$challenge$name, url = site_base(cfg),
      tagline = meta$challenge$tagline, license = "CC0-1.0",
      citations = meta$challenge$citations
    )),
    forecast = drop_empty(list(
      reference_datetime = paste("The time the forecast starts, in UTC. A forecast for",
                                 "reference date D can be submitted until about the end of day",
                                 "D plus the settle days (see `deadline`); `datetime` values",
                                 "must be at or after it."),
      deadline = list(settle_days = settle,
                      text = paste0("A forecast for reference date D is used as the 'latest ",
                                    "forecast' from the update on day D + ", settle, ".")),
      file_types = list("csv", "csv.gz", "parquet"),
      required_columns = list("model_id", "reference_datetime", "datetime", "duration",
                              "site_id", "variable", "family", "parameter", "prediction"),
      position_columns = as.list(names(positions)),
      families = purrr::imap(families, function(p, name) {
        list(family = name, parameters = as.list(family_parameters_text(name, p)))
      }) |> unname(),
      max_ensemble_members = 500L,
      quantiles = quantile_task(cfg),
      max_rows_per_file = config_get(cfg, "submissions", "max_rows", default = 5e6),
      schema_url = site_address(cfg, "data/forecast.schema.json"),
      routes = drop_empty(list(
        git_repository = isTRUE(meta$challenge$github_submissions),
        bucket = bucket_route
      )),
      example_repository = meta$challenge$example_submission_repo,
      instructions_url = site_address(cfg, "instructions.html")
    )),
    variables = variables,
    sites = purrr::map(meta$sites, function(s) {
      drop_empty(list(site_id = s$site_id, site_name = s$site_name, latitude = s$latitude,
                      longitude = s$longitude, groups = s$groups))
    }),
    data = drop_empty(list(
      targets = targets,
      sites_csv = site_address(cfg, "data/sites.csv"),
      forecasts = if (!is.null(forecasts)) list(urls = forecasts$urls, format = forecasts$format),
      scores = if (!is.null(scores)) list(urls = scores$urls, format = scores$format),
      supporting = purrr::map(supporting, function(d) {
        list(id = d$id, name = d$name, urls = d$urls)
      }),
      public_read = meta$access$public_read,
      endpoint = meta$access$endpoint,
      catalog_url = meta$challenge$catalog_url
    )),
    scoring = list(
      primary = "crps", secondary = list("logs"), lower_is_better = TRUE,
      skill = paste("1 - mean CRPS of a model / mean CRPS of the variable's baseline, over",
                    "the forecasts both made (same site, reference time and valid time)."),
      leaderboard_max_horizon_days = meta$leaderboard_max_horizon,
      observations = paste("A forecast is scored when its observation is in the targets; rows",
                           "beyond a variable's `max_horizon_days` are dropped.")
    ),
    reforecasts = if (length(cfg[["reforecasts"]]) > 0) {
      list(index_url = site_address(cfg, "data/reforecasts.json"),
           about = paste("Past dates with the data that existed on each (train), the observations",
                         "scored (eval) and the weather forecast then: a test bed before real",
                         "time. Submit under reforecasts/<id>/ with a reforecast_id column",
                         "naming the set in every row."),
           ids = as.list(vapply(cfg[["reforecasts"]], function(e) as.character(e$id), "")))
    },
    tools = list(
      python = paste0("pip install \"challenge-tools[s3,parquet] @ ",
                      "git+https://github.com/rqthomas/challenge-ci#subdirectory=tools/python\""),
      r = "remotes::install_github(\"rqthomas/challenge-ci\", subdir = \"tools/r\")",
      commands = list(
        "challenge check-forecast FILE", "challenge score FILE --reference MODEL_ID",
        "challenge read-results scores|forecasts --variable V --model-id M --out FILE",
        "challenge weather list|history|forecast", "challenge check-model", "challenge settings",
        "challenge reforecast tasks|get|score ID ..."
      )
    )
  ))
}

#' A JSON Schema for a forecast row: `forecast.schema.json`
#'
#' The schema of one row of a forecast file (a CSV or parquet row read as an object), made from
#' the challenge's configuration: the variables, durations, sites and families it accepts, the
#' required columns, its position columns with their ranges, and the columns it refuses. Rules
#' that span rows or columns (a variable with its own duration, the maximum horizon, one family
#' and one model per file, no duplicate rows) are given in `description`s and by `anyOf` where
#' JSON Schema can say them; `challenge check-forecast` is the full check.
#'
#' @inheritParams task_json
#' @return A list, ready to be written as JSON.
#' @export
forecast_json_schema <- function(cfg, meta) {
  variables <- meta$variables
  names_of <- function(field) sort(unique(purrr::map_chr(variables, field)))
  sites <- sort(unique(purrr::map_chr(meta$sites, "site_id")))
  moment <- list(anyOf = list(list(type = "string", format = "date"),
                              list(type = "string", format = "date-time")))
  properties <- list(
    project_id = list(type = list("string", "null"),
                      description = paste0("Optional label of the challenge the row is for; ",
                                           "rows labelled for another challenge are ignored. ",
                                           "This challenge: ",
                                           cfg$project_id, ".")),
    model_id = list(type = "string", minLength = 1L,
                    description = paste("One model_id per file; it must be registered with",
                                        "the challenge.")),
    reference_datetime = c(moment, list(description = "When the forecast starts (UTC).")),
    datetime = c(moment, list(description = paste("The time being forecast (UTC), at or after",
                                                  "reference_datetime."))),
    duration = list(enum = as.list(names_of("duration")),
                    description = "Time step as an ISO 8601 duration."),
    site_id = if (length(sites) > 0 && length(sites) <= 2000) {
      list(enum = as.list(sites))
    } else {
      list(type = "string")
    },
    variable = list(enum = as.list(names_of("variable"))),
    family = list(enum = as.list(c(names(forecast_families()), "ensemble")),
                  description = paste("One family per file. `sample` and `ensemble` are the same:",
                                      "one row per member, `parameter` is the member label.",
                                      "`quantile`: one row per level, `parameter` is the level.")),
    parameter = list(type = list("string", "integer", "number"),
                     description = paste("Ensemble member label, the quantile level (a number in",
                                         "(0, 1)), or the distribution's parameter:",
                                         paste(vapply(parametric_families(), function(f) {
                                           paste0(f, " (",
                                                  paste(forecast_families()[[f]], collapse = ", "),
                                                  ")")
                                         }, ""), collapse = "; "))),
    prediction = list(type = "number", description = "The forecast value.")
  )
  for (column in names(position_rules(cfg))) {
    rule <- position_rules(cfg)[[column]]
    limits <- if (length(rule$range) == 2) {
      list(minimum = rule$range[[1]], maximum = rule$range[[2]])
    }
    properties[[column]] <- switch(
      rule$type,
      character = if (is.null(rule$values)) list(type = list("string", "null")) else
        list(enum = c(as.list(rule$values), list(NULL))),
      integer = c(list(type = list("integer", "null")), limits),
      c(list(type = list("number", "null")), limits)
    )
    properties[[column]]$description <- rule$description
  }
  for (column in names(cfg$rejected_columns %||% list())) {
    properties[[column]] <- FALSE
  }
  pairs <- unique(purrr::map(variables, function(v) c(v$variable, v$duration)))
  title <- meta$challenge$name
  if (is.null(title)) title <- cfg$project_id
  description <- paste("One row of a forecast file, as an object keyed by column name. Each",
                       "(variable, duration) is forecast by one target group; a site is valid",
                       "only for the groups that forecast the variable. A file has one model_id",
                       "and one family, no duplicate rows, and no row beyond a variable's",
                       "maximum horizon (see task.json). Other columns are ignored.")
  list(
    `$schema` = "https://json-schema.org/draft/2020-12/schema",
    `$id` = site_address(cfg, "data/forecast.schema.json"),
    title = paste(title, "forecast row"),
    description = description,
    type = "object",
    required = list("model_id", "reference_datetime", "datetime", "duration", "site_id",
                    "variable", "family", "parameter", "prediction"),
    properties = properties,
    anyOf = purrr::map(pairs, function(p) {
      list(properties = list(variable = list(const = p[1]), duration = list(const = p[2])))
    })
  )
}

# The date of the data as a semantic version (year.month.day), as Croissant asks for.
croissant_version <- function(updated) {
  day <- as.Date(substr(updated, 1, 10))
  paste(as.integer(format(day, "%Y")), as.integer(format(day, "%m")), as.integer(format(day, "%d")),
        sep = ".")
}

# The JSON-LD context of a Croissant 1.0 file (the standard one).
croissant_context <- function() {
  plain <- c("column", "extract", "field", "fileProperty", "fileObject", "fileSet", "format",
             "includes", "isLiveDataset", "jsonPath", "key", "md5", "parentField", "path",
             "recordSet", "references", "regex", "repeated", "replace", "separator", "source",
             "subField", "transform", "equivalentProperty", "samplingRate")
  json <- function(term) list(`@id` = paste0("cr:", term), `@type` = "@json")
  c(
    list(`@language` = "en", `@vocab` = "https://schema.org/", citeAs = "cr:citeAs",
         conformsTo = "dct:conformsTo", cr = "http://mlcommons.org/croissant/",
         rai = "http://mlcommons.org/croissant/RAI/", sc = "https://schema.org/",
         dct = "http://purl.org/dc/terms/"),
    rlang::set_names(as.list(paste0("cr:", plain)), plain),
    list(data = json("data"), examples = json("examples"),
         dataType = list(`@id` = "cr:dataType", `@type` = "@vocab"))
  )
}

#' Croissant metadata for the targets: `croissant.json`
#'
#' [Croissant](https://docs.mlcommons.org/croissant/) is the MLCommons metadata format that
#' dataset hubs and ML libraries read. This describes each target group's targets file (a
#' parquet file with its columns and types), the site list and any supporting data, with the
#' challenge's license (CC0) and citations. The forecasts and scores are partitioned datasets
#' and are described in `task.json`.
#'
#' @inheritParams task_json
#' @return A list, ready to be written as JSON.
#' @export
croissant_json <- function(cfg, meta) {
  groups <- unique(purrr::map_chr(meta$variables, "group"))
  targets <- meta_dataset(meta, "targets")
  columns <- targets$columns
  type_of <- c(text = "sc:Text", datetime = "sc:DateTime", number = "sc:Float")
  files <- list()
  record_sets <- list()
  for (g in groups) {
    url <- tryCatch(targets_url(cfg, g, "parquet"), error = function(e) NULL)
    if (is.null(url)) next
    id <- paste0("targets-", dashboard_slug(g))
    files[[length(files) + 1]] <- list(
      `@type` = "cr:FileObject", `@id` = id, name = basename(url), contentUrl = url,
      encodingFormat = "application/x-parquet",
      description = paste("The observations the", g, "group's forecasts are scored against.")
    )
    record_sets[[length(record_sets) + 1]] <- list(
      `@type` = "cr:RecordSet", `@id` = paste0(id, "-records"), name = paste0(id, "-records"),
      description = paste("One row per site, time and variable observed in the", g, "group."),
      field = purrr::map(columns, function(col) {
        list(`@type` = "cr:Field", `@id` = paste0(id, "-records/", col$name),
             name = col$name, description = col$text, dataType = type_of[[col$type]] %||% "sc:Text",
             source = list(fileObject = list(`@id` = id), extract = list(column = col$name)))
      })
    )
  }
  sites_url <- site_address(cfg, "data/sites.csv")
  files[[length(files) + 1]] <- list(
    `@type` = "cr:FileObject", `@id` = "sites", name = "sites.csv", contentUrl = sites_url,
    encodingFormat = "text/csv", description = "The sites with their coordinates and groups."
  )
  citations <- unlist(meta$challenge$citations)
  title <- meta$challenge$name
  if (is.null(title)) title <- cfg$project_id
  description <- paste0(title, ": observations (targets) to forecast. ", meta$challenge$tagline,
                        " The published forecasts of every model and their scores are described ",
                        "in task.json.")
  drop_empty(list(
    `@context` = croissant_context(),
    `@type` = "sc:Dataset",
    name = cfg$project_id,
    conformsTo = "http://mlcommons.org/croissant/1.0",
    description = description,
    url = site_base(cfg) %||% cfg$github_repo,
    license = "https://creativecommons.org/publicdomain/zero/1.0/",
    isLiveDataset = TRUE,
    datePublished = if (!is.null(meta$updated)) substr(meta$updated, 1, 10),
    version = if (!is.null(meta$updated)) croissant_version(meta$updated),
    citeAs = if (length(citations) > 0) citations[[1]],
    distribution = files,
    recordSet = record_sets
  ))
}

#' A short map for language models: `llms.txt`
#'
#' A Markdown page in the [llms.txt](https://llmstxt.org) format: what the challenge is, and
#' links to the machine-readable task, the forecast schema, the data and the instructions.
#'
#' @inheritParams task_json
#' @return A string.
#' @export
llms_txt <- function(cfg, meta) {
  name <- meta$challenge$name %||% cfg$project_id
  link <- function(title, path, about) {
    paste0("- [", title, "](", site_address(cfg, path), "): ", about)
  }
  example <- meta$challenge$example_submission_repo
  groups <- unique(purrr::map_chr(meta$variables, "group"))
  targets <- purrr::map(groups, function(g) {
    url <- tryCatch(targets_url(cfg, g, "parquet"), error = function(e) NULL)
    if (!is.null(url)) paste0("- [", g, " targets](", url, "): observations (parquet)")
  }) |>
    purrr::compact() |>
    unlist()
  vars <- vapply(meta$variables, function(v) {
    paste0(v$variable, " (", v$duration, ", up to ", v$max_horizon, " days ahead)")
  }, "")
  about <- meta$challenge$tagline
  if (is.null(about)) {
    about <- paste(name, "is an open forecasting challenge: forecast the targets, submit",
                   "probabilistic forecasts, and have them scored against observations.")
  }
  paste(c(
    paste0("# ", name),
    "",
    paste0("> ", about),
    "",
    paste0("Variables: ", paste(vars, collapse = "; "), "."),
    paste("Forecasts are probabilistic (an ensemble of samples, or a distribution such as normal",
          "with mu and sigma), scored with CRPS and the log score; skill is measured against a",
          "baseline model."),
    "",
    "## Start here",
    link("Task description", "data/task.json",
         "variables, horizons, sites, format, deadline, data addresses, scoring, tools (JSON)"),
    link("Forecast row schema", "data/forecast.schema.json", "JSON Schema for one forecast row"),
    link("Instructions", "instructions.html", "how to build, check and submit a forecast"),
    if (length(cfg[["reforecasts"]]) > 0) {
      link("Reforecasts", "data/reforecasts.json",
           "past dates with train, eval and weather files cut at each date: a test bed (JSON)")
    },
    if (!is.null(example)) {
      paste0("- [Example submission](", example, "): a working repository, with an AGENTS.md")
    },
    "",
    "## Data",
    targets,
    link("Sites", "data/sites.csv", "site ids, names and coordinates"),
    link("Dataset metadata", "data/croissant.json", "Croissant metadata for the targets"),
    link("Data page", "data.html", "the forecasts, summaries and scores of every model"),
    "",
    "## Tools",
    "- `challenge check-forecast FILE`: check a forecast before submitting it",
    "- `challenge score FILE`: score a forecast against the targets with the challenge's formulas",
    "- `challenge read-results scores|forecasts`: every model's published results, filtered",
    "- `challenge weather`: NOAA GEFS weather at your sites",
    "  Install: see `tools.python` in task.json.",
    "",
    "## Optional",
    link("Leaderboard", "leaderboard.html", "current skill of every model")
  ), collapse = "\n")
}

#' Write the machine-readable descriptions
#'
#' Writes `task.json`, `forecast.schema.json` and `croissant.json` to the dashboard's data
#' folder (see [task_json()], [forecast_json_schema()] and [croissant_json()]).
#' [render_dashboard()] writes `llms.txt` ([llms_txt()]) at the site root.
#'
#' @inheritParams task_json
#' @param out_dir The dashboard's data folder.
#' @return `out_dir`, invisibly.
#' @export
write_machine_readable <- function(cfg, meta, out_dir) {
  write_dashboard_json(task_json(cfg, meta), file.path(out_dir, "task.json"))
  write_dashboard_json(forecast_json_schema(cfg, meta), file.path(out_dir, "forecast.schema.json"))
  write_dashboard_json(croissant_json(cfg, meta), file.path(out_dir, "croissant.json"))
  invisible(out_dir)
}
