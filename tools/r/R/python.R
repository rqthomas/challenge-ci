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
#' @inheritParams check_forecast
#' @return `TRUE` if the file was uploaded (or would be, in a dry run), `FALSE` if not, invisibly.
#' @export
submit_forecast <- function(file, challenge = NULL, dry_run = FALSE, python = tools_python()) {
  args <- c("submit", shQuote(file), if (!is.null(challenge)) c("--challenge", shQuote(challenge)),
            if (dry_run) "--dry-run")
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
