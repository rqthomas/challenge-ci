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
#' the challenge's `project_id`, the `theme` (the prefix of file names) and `config`, its
#' configuration file, a path or an address. The environment variable `CHALLENGE_CONFIG`
#' replaces `config`.
#'
#' @param path The settings file. Default: `challenge.yaml` in the current folder.
#' @return A list.
#' @export
challenge_settings <- function(path = NULL) {
  env <- Sys.getenv("CHALLENGE_SETTINGS")
  path <- path %||% if (nzchar(env)) env else file.path(getwd(), "challenge.yaml")
  if (!file.exists(path)) {
    stop(path, " not found: run this from the repository's top folder, which has challenge.yaml ",
         "(project_id, theme and the challenge's configuration file).", call. = FALSE)
  }
  found <- yaml::read_yaml(path)
  if (nzchar(Sys.getenv("CHALLENGE_CONFIG"))) found$config <- Sys.getenv("CHALLENGE_CONFIG")
  found
}

# The challenge's configuration file, from a path or an address.
challenge_config <- function(source) {
  yaml::yaml.load(paste(readLines(source, warn = FALSE), collapse = "\n"))
}

# The target group whose theme (or lower-cased name) is `theme`: list(name, group).
target_group <- function(config, theme) {
  groups <- config$target_groups
  found <- Filter(function(n) identical(tolower(groups[[n]]$theme %||% tolower(n)), tolower(theme)),
                  names(groups))
  if (length(found) == 0) {
    stop("The challenge's configuration has no target group with the theme '", theme, "'.",
         call. = FALSE)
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
#' * `results_url`: `https://<endpoint>/<forecasts_bucket>/submission_results`.
#'
#' @param name `"targets_url"`, `"sites_url"` or `"results_url"`.
#' @param path The settings file, see [challenge_settings()].
#' @return A string, an address or a path.
#' @export
challenge_url <- function(name = c("targets_url", "sites_url", "results_url"), path = NULL) {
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
      found <- target_group(config, settings$theme)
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
                         sub("^/+|/+$", "", config$forecasts_bucket), "/submission_results")
  )
  if (is.null(address)) stop("The challenge's configuration does not give a ", name, ".", call. = FALSE)
  address
}
