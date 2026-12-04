# The checks, the clean-up and the weather reader are the same for every challenge and every
# language, so they live in the Python package challenge-tools (tools/python in challenge-ci). These
# functions run its `challenge` command with the Python that has it, so R users get the same rules
# as everyone else, and there is one copy of them to keep right.

#' The Python that has challenge-tools
#'
#' The `PYTHON` environment variable, else `python3`. It must have the package installed
#' (see [install_tools()]).
#'
#' @param python The Python to use.
#' @return The path or name of the Python, checked.
#' @export
tools_python <- function(python = Sys.getenv("PYTHON", "python3")) {
  ok <- suppressWarnings(system2(python, c("-c", shQuote("import challenge_tools")),
                                 stdout = FALSE, stderr = FALSE))
  if (!identical(as.integer(ok), 0L)) {
    stop("`", python, "` does not have the challenge-tools package. Run challengetools::install_tools(), ",
         "or set PYTHON to the Python that has it.", call. = FALSE)
  }
  python
}

#' Install the Python package challenge-tools
#'
#' Runs `pip install` for the package, from the challenge-ci repository.
#'
#' @param extras The optional parts: `"s3"` (a private bucket), `"parquet"` (parquet targets) and
#'   `"weather"` (NOAA GEFS weather; Python 3.11 or newer).
#' @param ref The branch or release tag of challenge-ci, e.g. `"v0.2.0"`.
#' @param repo The GitHub repository, `owner/name`.
#' @param python The Python to install into.
#' @return The exit status of pip, invisibly.
#' @export
install_tools <- function(extras = c("s3", "parquet", "weather"), ref = "main",
                          repo = "rqthomas/challenge-ci", python = Sys.getenv("PYTHON", "python3")) {
  spec <- sprintf("challenge-tools[%s] @ git+https://github.com/%s@%s#subdirectory=tools/python",
                  paste(extras, collapse = ","), repo, ref)
  status <- system2(python, c("-m", "pip", "install", shQuote(spec)))
  invisible(status)
}

# Run `challenge <args>`; returns the exit status, with the output left to show.
run_challenge <- function(args, python = tools_python(), ...) {
  as.integer(suppressWarnings(system2(python, c("-m", "challenge_tools", args), ...)))
}

#' Check a forecast file before you push it
#'
#' Runs `challenge check-forecast`: the columns the challenge needs, one model, dates, the family's
#' parameters, duplicates, and the rows the challenge would keep and drop. The report is printed.
#'
#' @param file The forecast file (`.csv`, `.csv.gz` or `.parquet`; parquet needs pyarrow).
#' @param challenge The challenge's configuration (a path or an address), repeated for each challenge
#'   the file goes to. Default: the one in `challenge.yaml`.
#' @param python The Python to use, see [tools_python()].
#' @return `TRUE` if no problem was found, `FALSE` if there was one, invisibly.
#' @export
check_forecast <- function(file, challenge = NULL, python = tools_python()) {
  args <- c("check-forecast", shQuote(file), unlist(lapply(challenge, function(c) c("--challenge", shQuote(c)))))
  invisible(run_challenge(args, python) == 0L)
}

#' Check a forecast and upload it to the challenge's submissions bucket
#'
#' Runs `challenge submit`: the file is checked as by [check_forecast()] and, if no problem is
#' found, uploaded under its own name to the challenge's `submissions_bucket` on
#' `submissions_endpoint`. The key comes from the environment variables the challenge's
#' configuration names (`credentials: submissions:`). A challenge that does not read a bucket is
#' refused. For a challenge's bucket route, such as organizers' models; participants of a challenge
#' that reads repositories commit their files instead. Needs the Python package's `s3` extra.
#'
#' @param file The forecast file (`.csv`, `.csv.gz` or `.parquet`).
#' @param challenge The challenge's configuration (a path or an address). Default: the one in
#'   `challenge.yaml`.
#' @param dry_run Check, but upload nothing (also when `DRY_RUN=true` in the environment).
#' @param reforecast A reforecast set's id: the file is a reforecast of it, checked against the set
#'   and uploaded under `reforecasts/<id>/` (see [reforecast_get()]).
#' @inheritParams check_forecast
#' @return `TRUE` if the file was uploaded (or would be, in a dry run), `FALSE` if not, invisibly.
#' @export
submit_forecast <- function(file, challenge = NULL, dry_run = FALSE, reforecast = NULL,
                            python = tools_python()) {
  args <- c("submit", shQuote(file), if (!is.null(challenge)) c("--challenge", shQuote(challenge)),
            if (dry_run) "--dry-run", if (!is.null(reforecast)) c("--reforecast", shQuote(reforecast)))
  invisible(run_challenge(args, python) == 0L)
}

#' Check the model description in challenge-model.yaml
#'
#' Runs `challenge check-model`: each answer against the challenge's own questions and valid answers
#' (read from its dashboard, so it is what the challenge will check), the keys, the model id and path.
#' The report is printed.
#'
#' @param file The model description.
#' @param offline Use the default questions, without reading the challenge's.
#' @param questions Print the questions and their valid answers instead.
#' @inheritParams check_forecast
#' @return `TRUE` if no error was found, `FALSE` if there was one, invisibly.
#' @export
check_model <- function(file = "challenge-model.yaml", offline = FALSE, questions = FALSE,
                        python = tools_python()) {
  args <- c("check-model", shQuote(file), if (offline) "--offline", if (questions) "--questions")
  invisible(run_challenge(args, python) == 0L)
}

#' Delete forecast files the challenge has already processed
#'
#' Runs `challenge cleanup`: a file is deleted only when the challenge says it handled exactly that
#' file. Use `dry_run = TRUE` first.
#'
#' @param dry_run Only say what would be deleted.
#' @param keep Keep the newest this many forecasts the challenge has.
#' @param keep_days Keep every forecast from the last this many days.
#' @inheritParams check_forecast
#' @return `TRUE` if it ran without error, invisibly.
#' @export
cleanup_forecasts <- function(dry_run = TRUE, keep = 0, keep_days = 0, python = tools_python()) {
  args <- c("cleanup", if (dry_run) "--dry-run", "--keep", keep, "--keep-days", keep_days)
  invisible(run_challenge(args, python) == 0L)
}

#' NOAA GEFS weather at your sites
#'
#' Runs `challenge weather` (from dynamical.org, any of GEFS's 27 variables) and reads back the
#' CSV it writes. `weather_history()` is the weather the sites had, from the GEFS analysis;
#' `weather_forecast()` is each ensemble member's forecast, which can be asked for only when its run
#' is complete: an error of class `challengetools_not_ready` says it is not yet, so try again later.
#'
#' @param sites A data frame with `site_id`, `latitude` and `longitude`, or the path of a CSV.
#' @param date The last day (history) or the run date (forecast).
#' @param variables GEFS variable names (see `weather_variables()`), optionally with `:mean`,
#'   `:min`, `:max` or `:sum`.
#' @param days History: how many days back.
#' @param horizon Forecast: days ahead.
#' @param max_back Forecast: use an earlier run, up to this many days before `date`, if its run
#'   is not complete (0: only that run).
#' @param hourly Hourly values instead of daily: `datetime` (UTC) instead of `date`, plus the
#'   `latitude` and `longitude` of the grid cell used. Instant variables are interpolated in time;
#'   averages (precipitation, radiation, cloud cover) are averages over the hour ending at
#'   `datetime`, with short-wave radiation shaped by the sun's angle. Plain variable names only.
#'   See `challenge weather --help`.
#' @param with_start Hourly forecast: also the run's start time (hour 0), as FLARE's gefs4cast
#'   stage files had: instant variables' values then, averages from the first step.
#' @inheritParams check_forecast
#' @return A tibble.
#' @export
weather_history <- function(sites, date, days = 365, variables = "temperature_2m",
                            hourly = FALSE, python = tools_python()) {
  weather("history", sites, date, python, c("--days", days, if (hourly) "--hourly"), variables)
}

#' @rdname weather_history
#' @export
weather_forecast <- function(sites, date, horizon = 30, variables = "temperature_2m", max_back = 3,
                             hourly = FALSE, with_start = FALSE, python = tools_python()) {
  weather("forecast", sites, date, python,
          c("--horizon", horizon, "--max-back", max_back, if (hourly) "--hourly",
            if (hourly && with_start) "--with-start"), variables)
}

#' @rdname weather_history
#' @export
weather_variables <- function(python = tools_python()) {
  run_challenge(c("weather", "list"), python)
  invisible(NULL)
}

weather <- function(mode, sites, date, python, extra, variables) {
  if (is.data.frame(sites)) {
    path <- tempfile(fileext = ".csv")
    on.exit(unlink(path), add = TRUE)
    utils::write.csv(sites[c("site_id", "latitude", "longitude")], path, row.names = FALSE)
  } else {
    path <- sites
  }
  out <- tempfile(fileext = ".csv")
  on.exit(unlink(out), add = TRUE)
  status <- run_challenge(c("weather", mode, shQuote(path), shQuote(out), "--date", format(date),
                            extra, "--variables", variables), python)
  if (identical(status, 75L)) {
    stop(structure(class = c("challengetools_not_ready", "error", "condition"),
                   list(message = paste0("The GEFS run for ", format(date),
                                         " is not complete yet; try again later."), call = NULL)))
  }
  if (status != 0L || !file.exists(out)) {
    stop("`challenge weather ", mode, "` failed (status ", status, "): see the messages above.",
         call. = FALSE)
  }
  readr::read_csv(out, show_col_types = FALSE, progress = FALSE)
}

#' Score a forecast against the challenge's targets
#'
#' Runs `challenge score`: each forecast row with an observation gets its CRPS and log score, from
#' the same formulas as the challenge's scoring (the numbers match the leaderboard's). A summary by
#' variable and model is printed, with skill against `reference` (a model's `model_id`; give its
#' forecast file as well) when you name one. The families `sample`/`ensemble`, `normal`,
#' `lognormal`, `uniform`, `logistic`, `exponential`, `bernoulli` and `quantile` (the CRPS
#' approximated from the levels; no log score) are supported.
#'
#' @param files The forecast files (`.csv`, `.csv.gz` or `.parquet`).
#' @param targets The targets, an address or a path. Default: the challenge's, see [challenge_url()].
#' @param reference The `model_id` skill is measured against.
#' @param by_horizon Summarise by horizon (days) as well.
#' @inheritParams check_forecast
#' @return A tibble with one row per scored forecast row: the identifying columns, `observation`,
#'   `crps` and `logs`.
#' @export
score_forecast <- function(files, targets = NULL, reference = NULL, by_horizon = FALSE,
                           python = tools_python()) {
  out <- tempfile(fileext = ".csv")
  on.exit(unlink(out), add = TRUE)
  args <- c("score", shQuote(files), if (!is.null(targets)) c("--targets", shQuote(targets)),
            if (!is.null(reference)) c("--reference", shQuote(reference)),
            if (by_horizon) "--by-horizon", "--out", shQuote(out))
  status <- run_challenge(args, python)
  if (status != 0L || !file.exists(out)) {
    stop("`challenge score` failed (status ", status, "): see the messages above.", call. = FALSE)
  }
  readr::read_csv(out, show_col_types = FALSE, progress = FALSE)
}

#' Read the published forecasts or scores of every model
#'
#' Runs `challenge read-results`: the challenge's published forecasts or scores, filtered before
#' they are downloaded (a model's scores for one variable are a small download, not the archive).
#' A public store is read anonymously; with `S3_KEY` and `S3_SECRET` set, with the key. Needs
#' pyarrow in the Python that has challenge-tools (`install_tools()`) and the nanoparquet package.
#'
#' @param project_id,duration,variable,model_id,site_id Keep these values (one or several).
#' @param start,end The first and last reference date (inclusive).
#' @param columns Keep only these columns (forecasts are large: ask for what you use).
#' @param url The dataset's address or folder. Default: the challenge's, see [challenge_url()].
#' @inheritParams check_forecast
#' @return A tibble. Forecasts have one row per parameter (a sample member, or a distribution's
#'   `mu` and `sigma`) as submitted; scores have one row per scored forecast row.
#' @export
read_forecasts <- function(project_id = NULL, duration = NULL, variable = NULL, model_id = NULL,
                           site_id = NULL, start = NULL, end = NULL, columns = NULL, url = NULL,
                           python = tools_python()) {
  read_results("forecasts", python, url, project_id, duration, variable, model_id, site_id,
               start, end, columns)
}

#' @rdname read_forecasts
#' @export
read_scores <- function(project_id = NULL, duration = NULL, variable = NULL, model_id = NULL,
                        site_id = NULL, start = NULL, end = NULL, columns = NULL, url = NULL,
                        python = tools_python()) {
  read_results("scores", python, url, project_id, duration, variable, model_id, site_id,
               start, end, columns)
}

read_results <- function(kind, python, url, project_id, duration, variable, model_id, site_id,
                         start, end, columns) {
  if (!requireNamespace("nanoparquet", quietly = TRUE)) {
    stop("Reading results needs the nanoparquet package: install.packages(\"nanoparquet\").",
         call. = FALSE)
  }
  repeated <- function(flag, values) {
    unlist(lapply(values, function(v) c(flag, shQuote(v))))
  }
  out <- tempfile(fileext = ".parquet")
  on.exit(unlink(out), add = TRUE)
  args <- c("read-results", kind, if (!is.null(url)) c("--url", shQuote(url)),
            repeated("--project-id", project_id), repeated("--duration", duration),
            repeated("--variable", variable), repeated("--model-id", model_id),
            repeated("--site-id", site_id),
            if (!is.null(start)) c("--start", shQuote(format(start))),
            if (!is.null(end)) c("--end", shQuote(format(end))),
            if (!is.null(columns)) c("--columns", shQuote(columns)), "--out", shQuote(out))
  status <- run_challenge(args, python)
  if (status != 0L || !file.exists(out)) {
    stop("`challenge read-results` failed (status ", status, "): see the messages above.",
         call. = FALSE)
  }
  tibble::as_tibble(nanoparquet::read_parquet(out))
}

#' Reforecasts: get one reference date's files, and score forecasts against them
#'
#' A reforecast set is a list of past reference dates for which the challenge publishes, for each,
#' the targets known then (`train`), the observations a forecast from then is scored on (`eval`),
#' the GEFS weather forecast initialised then (`weather_forecast`) and the weather before it
#' (`weather_history`). `reforecast_get()` runs `challenge reforecast get` and reads the files back;
#' `reforecast_score()` runs `challenge reforecast score` (same formulas as the challenge) and
#' returns the scored rows. Put the forecasts under `reforecasts/<id>/` in your repository to
#' submit them. Needs pyarrow in the Python that has challenge-tools, and nanoparquet.
#'
#' @param id The set's id (the challenge's `reforecasts` block).
#' @param reference_date The reference date, a date.
#' @param out Where to keep the files.
#' @param files Forecast files or folders.
#' @param reference A model to measure skill against (its forecast among `files`).
#' @inheritParams check_forecast
#' @return `reforecast_get()`: a list of tibbles named by kind (a kind the reference date lacks is
#'   absent). `reforecast_score()`: a tibble of scored rows.
#' @export
reforecast_get <- function(id, reference_date, out = "reforecast-data", python = tools_python()) {
  if (!requireNamespace("nanoparquet", quietly = TRUE)) {
    stop("Reading reforecast files needs the nanoparquet package: install.packages(\"nanoparquet\").",
         call. = FALSE)
  }
  status <- run_challenge(c("reforecast", "get", shQuote(id),
                            "--reference-date", format(as.Date(reference_date)),
                            "--out", shQuote(out)), python)
  if (status != 0L) stop("`challenge reforecast get` failed (status ", status, ").", call. = FALSE)
  folder <- file.path(out, id, format(as.Date(reference_date)))
  kinds <- c("train", "eval", "weather_forecast", "weather_history")
  found <- kinds[file.exists(file.path(folder, paste0(kinds, ".parquet")))]
  lapply(rlang_set_names(found), function(k) {
    tibble::as_tibble(nanoparquet::read_parquet(file.path(folder, paste0(k, ".parquet"))))
  })
}

#' @rdname reforecast_get
#' @export
reforecast_score <- function(id, files, reference = NULL, python = tools_python()) {
  out <- tempfile(fileext = ".csv")
  on.exit(unlink(out), add = TRUE)
  status <- run_challenge(c("reforecast", "score", shQuote(id), shQuote(files),
                            if (!is.null(reference)) c("--reference", shQuote(reference)),
                            "--out", shQuote(out)), python)
  if (status != 0L || !file.exists(out)) {
    stop("`challenge reforecast score` failed (status ", status, ").", call. = FALSE)
  }
  readr::read_csv(out, show_col_types = FALSE, progress = FALSE)
}

rlang_set_names <- function(x) stats::setNames(x, x)
