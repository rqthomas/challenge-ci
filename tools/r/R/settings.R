# Where a submitting repository finds its challenge: challenge.yaml names the challenge's
# configuration file, and the addresses of the targets, the sites and the challenge's published
# results are read from it. The same rules, in the same words, as the Python package
# (challenge_tools.settings); tools/fixtures/settings_cases.yaml holds cases both must agree on, and
# the engine's own R code (resolve_target_groups(), targets_url()) is tested against them too.

`%||%` <- function(a, b) if (is.null(a)) b else a

is_url <- function(x) grepl("^https?://", x)

# `name`, written relative to the file at `source`, as an address.
relative_to <- function(source, name) {
  if (is_url(name) || grepl("^[/~]", name)) return(name)
  if (is_url(source)) return(paste0(sub("[^/]*$", "", source), name))
  file.path(dirname(normalizePath(source)), name)
}

#' The challenge a repository submits to
#'
#' Reads `challenge.yaml` from the current folder (or the file named by `CHALLENGE_SETTINGS`):
#' the challenge's `project_id`, `config` (its configuration file, a path or an address) and,
#' for a challenge with several target groups, which one: `group` (its name), `theme` or
#' `variable`. The environment variable `CHALLENGE_CONFIG` replaces `config`.
#'
#' @param path The settings file. Default: `challenge.yaml` in the current folder.
#' @return A list.
#' @export
challenge_settings <- function(path = NULL) {
  env <- Sys.getenv("CHALLENGE_SETTINGS")
  path <- path %||% if (nzchar(env)) env else file.path(getwd(), "challenge.yaml")
  if (!file.exists(path)) {
    stop(path, " not found: run this from the repository's top folder, which has challenge.yaml ",
         "(project_id and the challenge's configuration file).", call. = FALSE)
  }
  found <- yaml::read_yaml(path)
  if (nzchar(Sys.getenv("CHALLENGE_CONFIG"))) found$config <- Sys.getenv("CHALLENGE_CONFIG")
  found
}

# The challenge's configuration file, from a path or an address. A bare `y` or `n` stays text
# (YAML 1.1 would make it a boolean), as in the engine and Python: `key_columns: [x, y]`.
challenge_config <- function(source) {
  keep_letter <- function(letters, value) {
    force(value)
    function(x) if (x %in% letters) x else value
  }
  yaml::yaml.load(paste(readLines(source, warn = FALSE), collapse = "\n"),
                  handlers = list("bool#yes" = keep_letter(c("y", "Y"), TRUE),
                                  "bool#no" = keep_letter(c("n", "N"), FALSE)))
}

# The group settings a configuration may give at the top level beside `variables` (one targets
# unit, read as the group `targets`), as the engine reads them.
implicit_group_keys <- c("targets_script", "targets_large_runner", "focal_sites", "sites_column",
                         "baselines", "targets_file", "targets_parquet_file", "thumbnail_link",
                         "thumbnail_title", "grid", "theme")

# The configuration's target groups: `target_groups`, or the one group `targets` of a
# configuration that lists its `variables` at the top level.
config_groups <- function(config) {
  if (length(config$target_groups) > 0 || length(config[["variables"]]) == 0) {
    return(config$target_groups)
  }
  list(targets = c(list(group_vars = config[["variables"]]),
                   config[intersect(implicit_group_keys, names(config))]))
}

# The target group challenge.yaml means (the engine's find_target_group()): `group` (its name),
# else `theme`, else `variable` (the group with that variable), else the only group.
# list(name, group). Names are compared without regard to case.
target_group <- function(config, settings) {
  groups <- config_groups(config)
  same <- function(a, b) tolower(as.character(a)) == tolower(as.character(b))
  variables_of <- function(g) as.character(unlist(g$variable %||% names(g$group_vars)))
  if (!is.null(settings$group)) {
    found <- names(groups)[same(names(groups), settings$group)]
    what <- paste0("the name '", settings$group, "'")
  } else if (!is.null(settings$theme)) {
    found <- Filter(function(n) same(groups[[n]]$theme %||% tolower(n), settings$theme),
                    names(groups))
    what <- paste0("the theme '", settings$theme, "'")
  } else if (!is.null(settings$variable)) {
    found <- Filter(function(n) any(same(variables_of(groups[[n]]), settings$variable)),
                    names(groups))
    what <- paste0("the variable '", settings$variable, "'")
  } else if (length(groups) == 1) {
    found <- names(groups)
  } else {
    stop("The challenge has ", length(groups), " target groups (", toString(names(groups)),
         "): say which in challenge.yaml with `group` (or `variable`).", call. = FALSE)
  }
  if (length(found) == 0) {
    stop("The challenge's configuration has no target group with ", what, ".", call. = FALSE)
  }
  list(name = found[1], group = groups[[found[1]]])
}

#' An address the challenge publishes
#'
#' The address of the challenge's targets, its site list or where it publishes what it did with
#' each file. From the environment (`TARGETS_URL`, `SITES_URL`, `RESULTS_URL`), else
#' `challenge.yaml`, else the challenge's configuration file:
#'
#' * `targets_url`: the group's `targets_parquet_file`, else its `targets_file`, else the file the
#'   engine names from the challenge: `https://<endpoint>/<targets_bucket>/project_id=<id>/duration=<D>/<theme>-targets.parquet`;
#' * `sites_url`: `sites$metadata_url`, written relative to the configuration file's folder;
#' * `results_url`: `https://<endpoint>/<forecasts_bucket>/submission_results`;
#' * `forecasts_url` and `scores_url`: the bundled parquet datasets of every model's forecasts and
#'   scores, `https://<endpoint>/<forecasts_bucket or scores_bucket>/bundled-parquet` (see [read_forecasts()]).
#'
#' @param name `"targets_url"`, `"sites_url"`, `"results_url"`, `"forecasts_url"` or `"scores_url"`.
#' @param path The settings file, see [challenge_settings()].
#' @return A string, an address or a path.
#' @export
challenge_url <- function(name = c("targets_url", "sites_url", "results_url", "forecasts_url", "scores_url"),
                          path = NULL) {
  name <- match.arg(name)
  chosen <- Sys.getenv(toupper(name))
  if (nzchar(chosen)) return(chosen)
  settings <- challenge_settings(path)
  if (!is.null(settings[[name]])) return(settings[[name]])
  if (is.null(settings$config)) {
    stop("No ", name, ": set `config` (the challenge's configuration file) or `", name,
         "` in challenge.yaml, or ", toupper(name), " in the environment.", call. = FALSE)
  }
  config <- challenge_config(settings$config)
  address <- switch(
    name,
    targets_url = {
      found <- target_group(config, settings)
      group <- found$group
      # Not named: the engine's rule for where a group's native targets are.
      durations <- unique(unlist(group$duration %||% lapply(group$group_vars, `[[`, "duration")))
      group$targets_parquet_file %||% group$targets_file %||% paste0(
        "https://", config$endpoint, "/", sub("^/+|/+$", "", config$targets_bucket),
        "/project_id=", config$project_id, "/duration=", durations[1], "/",
        group$theme %||% tolower(found$name), "-targets.parquet")
    },
    sites_url = {
      sites <- config$sites$metadata_url %||% config$catalog_config$site_metadata_url
      if (!is.null(sites)) relative_to(settings$config, sites)
    },
    results_url = paste0("https://", config$endpoint, "/",
                         sub("^/+|/+$", "", config$forecasts_bucket), "/submission_results"),
    forecasts_url = if (!is.null(config$forecasts_bucket)) {
      paste0("https://", config$endpoint, "/", sub("^/+|/+$", "", config$forecasts_bucket),
             "/bundled-parquet")
    },
    scores_url = if (!is.null(config$scores_bucket)) {
      paste0("https://", config$endpoint, "/", sub("^/+|/+$", "", config$scores_bucket),
             "/bundled-parquet")
    }
  )
  if (is.null(address)) stop("The challenge's configuration does not give a ", name, ".", call. = FALSE)
  address
}
