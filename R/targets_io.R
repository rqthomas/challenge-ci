# The shared last steps of every targets script: format_targets() puts the
# targets in the standard format, check_targets() compares them with the
# published file, and write_targets() uploads them.
#
# The native format of the targets is parquet: typed, sorted, compact, and what
# every stage of the engine reads. A CSV of the same rows is written beside it
# for people (a spreadsheet opens it), and optionally a regular grid and dated
# snapshots, see write_targets().
#
# Downloading and cleaning the data stays in each challenge's targets/*.R
# scripts, because it is specific to the data source.

# The location of a group's files ---------------------------------------------------

# Each kind of file has its own folder tree, so that reading a folder (arrow's
# open_dataset(), DuckDB's globs) never meets a file of another kind, which a CSV
# would break and a grid or a snapshot would count twice:
#   <targets_bucket>/project_id=P/duration=D/lakes-targets.parquet     native
#                    (`targets_parquet_file`; by default beside the CSV)
#   <targets_bucket>-grid/project_id=P/duration=D/lakes-targets-grid.parquet
#   <targets_bucket>-snapshots/project_id=P/duration=D/pub_date=<date>/lakes-targets.parquet
#   wherever `targets_file` says                                       the CSV
# (the CSV is a copy for people; point `targets_file` at a folder of its own,
# such as <targets_bucket>-csv). The grid and snapshot trees are named from
# `targets_bucket`, so the native file must be under it.
targets_stem <- function(url) sub("(\\.csv(\\.gz)?|\\.parquet)$", "", url)

#' The URL of one of a group's targets files
#'
#' @inheritParams group_config
#' @param format `"parquet"` (the native file), `"csv"` (the group's
#'   `targets_file`) or `"grid"` (the regular grid, see [write_targets()]; in
#'   the `<targets_bucket>-grid` folder).
#' @return The URL, or `NULL` when the group has no `targets_file`.
#' @export
targets_url <- function(cfg, group, format = c("parquet", "csv", "grid")) {
  format <- match.arg(format)
  settings <- group_config(cfg, group)
  csv <- settings$targets_file
  native <- settings$targets_parquet_file
  if (!rlang::is_string(csv) && !rlang::is_string(native)) return(NULL)
  switch(format,
    csv = csv,
    parquet = native %||% paste0(targets_stem(csv), ".parquet"),
    grid = {
      parts <- extra_parts(cfg, group, "grid")
      paste0(parts$root, parts$folder, sub("\\.parquet$", "-grid.parquet", parts$file))
    }
  )
}

# Where a group's grid and snapshots go: the native file's place under
# `targets_bucket`, in the folder tree `<targets_bucket>-<kind>`. Returns the
# `root` of that tree, the `folder` of the file inside it (`project_id=.../`)
# and its `file` name.
extra_parts <- function(cfg, group, kind) {
  native <- targets_url(cfg, group, "parquet")
  base <- paste0("https://", config_get(cfg, "endpoint"), "/",
                 sub("/+$", "", config_get(cfg, "targets_bucket")), "/")
  if (!startsWith(native, base)) {
    cli::cli_abort(c(
      paste("The {kind} of {.val {group}} is stored beside the native targets file,",
            "which must be under {.field targets_bucket}."),
      "x" = "{.url {native}} does not start with {.url {base}}."
    ))
  }
  relative <- substring(native, nchar(base) + 1)
  folder <- if (grepl("/", relative)) sub("[^/]*$", "", relative) else ""
  list(root = paste0(sub("/$", "", base), "-", kind, "/"), folder = folder,
       file = basename(relative))
}

# A group's snapshot for `date`: in the `-snapshots` tree, under a `pub_date`
# partition (`.../duration=P1D/pub_date=2026-11-30/lakes-targets.parquet`), so that
# opening the tree as a dataset gives every snapshot with its `pub_date`.
snapshot_url <- function(cfg, group, date) {
  parts <- extra_parts(cfg, group, "snapshots")
  paste0(parts$root, parts$folder, "pub_date=", date, "/", parts$file)
}

# A store path for a URL on the main store's endpoint.
store_object <- function(cfg, url, group, alias = "main", field = "targets_file") {
  prefix <- paste0("https://", config_get(cfg, "endpoint"), "/")
  if (!rlang::is_string(url) || !startsWith(url, prefix)) {
    cli::cli_abort(
      "{.field target_groups${group}${field}} must be a URL starting {.url {prefix}}."
    )
  }
  paste0(alias, "/", substring(url, nchar(prefix) + 1))
}

#' Where a target group's targets file is stored
#'
#' The group's `targets_file` setting is a public URL on the main store's
#' endpoint, and the other files are named from it (see [targets_url()]). This
#' returns the same object as a remote path.
#'
#' @inheritParams group_config
#' @param alias Remote connection (alias) of the main store.
#' @param format Which file: `"parquet"` (the default, the native one),
#'   `"csv"` or `"grid"`.
#' @return A remote path.
#' @export
targets_object <- function(cfg, group, alias = "main", format = "parquet") {
  field <- if (format == "parquet" && !is.null(group_config(cfg, group)$targets_parquet_file)) {
    "targets_parquet_file"
  } else {
    "targets_file"
  }
  store_object(cfg, targets_url(cfg, group, format), group, alias, field)
}

#' The targets files to read
#'
#' Every target group's native (parquet) targets file, once each; a group whose
#' parquet has not been written yet (the targets stage has not run since the
#' parquet was introduced) is read from its CSV instead. In a dry run, a file
#' that an earlier dry run wrote (with [write_targets()], into the same
#' `DRY_RUN_DIR`) is read from there instead of from the store. Later stages
#' can then be dry-run on targets that are not published yet, as when
#' launching a challenge.
#'
#' When the main store is private (`public_read: false`) a URL cannot be read
#' directly, so each file is downloaded with the store's key into a temporary
#' folder and its local path is returned instead.
#'
#' @inheritParams config_get
#' @param files The groups' `targets_file` settings (the CSV addresses, which
#'   name the groups). Defaults to every group's.
#' @return A character vector of URLs or local paths, parquet where it exists.
#'   Read them with [read_targets_data()].
#' @export
targets_files <- function(cfg, files = target_variables(cfg)$targets_file) {
  files <- unique(stats::na.omit(files))
  purrr::map_chr(files, function(url) {
    group <- targets_group(cfg, url)
    # A file outside the store (e.g. a local path) is read as it is.
    object <- tryCatch(targets_object(cfg, group), error = function(e) NULL)
    if (is.null(object)) return(url)
    local <- if (is_dry_run()) file.path(dry_run_dir(), object)
    if (!is.null(local) && file.exists(local)) {
      cli::cli_inform("DRY RUN: reading {.path {local}} instead of the published file.")
      return(local)
    }
    format <- published_format(cfg, group)
    object <- targets_object(cfg, group, format = format)
    if (anonymous_reads(cfg)) targets_url(cfg, group, format) else download_targets(cfg, object)
  })
}

# "parquet" when the group's native file is published, else "csv" (a store that
# cannot be asked is taken to have the parquet).
published_format <- function(cfg, group) {
  tryCatch({
    remote_connect(cfg, "main", alias = "main_public", anonymous = anonymous_reads(cfg))
    if (remote_exists(targets_object(cfg, group, alias = "main_public"))) "parquet" else "csv"
  }, error = function(e) "parquet")
}

# The target group whose `targets_file` is `url`.
targets_group <- function(cfg, url) {
  urls <- purrr::map_chr(cfg$target_groups, \(g) g$targets_file %||% NA_character_)
  names(cfg$target_groups)[urls %in% url][1]
}

# Download a targets file from the private main store into a temporary folder.
download_targets <- function(cfg, object) {
  remote_connect(cfg, "main")
  dir <- file.path(tempdir(), "targets", gsub("[^A-Za-z0-9]+", "_", dirname(object)))
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dest <- file.path(dir, basename(object))
  remote_download(object, dest)
  dest
}

#' Read targets files into one table
#'
#' Reads the files [targets_files()] returns, parquet or CSV (told by the file
#' name), and stacks them.
#'
#' @param files Paths or URLs.
#' @param columns Columns to keep (all when `NULL`).
#' @return A tibble.
#' @export
read_targets_data <- function(files, columns = NULL) {
  purrr::map(files, function(file) {
    if (grepl("\\.parquet$", file)) {
      conn <- local_duckdb()
      data <- duckdbfs::open_dataset(file, format = "parquet", recursive = FALSE, conn = conn)
      if (!is.null(columns)) data <- dplyr::select(data, dplyr::any_of(columns))
      dplyr::collect(data)
    } else {
      read <- function(...) {
        readr::read_csv(file, ..., guess_max = 1e6, show_col_types = FALSE, progress = FALSE)
      }
      if (is.null(columns)) read() else read(col_select = dplyr::any_of(columns))
    }
  }) |>
    purrr::list_rbind()
}

# The targets as a lazy duckdb table, for a stage that filters before it reads.
# Files of one kind are opened directly; a mix (some groups' parquet not written
# yet) is read and copied in.
open_targets_dataset <- function(files, conn) {
  parquet <- grepl("\\.parquet$", files)
  # Groups' files can differ in columns (one group with position columns, another
  # without): several files are read by column name, a missing column empty.
  by_name <- length(files) > 1
  if (all(parquet)) {
    duckdbfs::open_dataset(files, format = "parquet", recursive = FALSE, conn = conn,
                           unify_schemas = by_name)
  } else if (!any(parquet)) {
    duckdbfs::open_dataset(files, format = "csv", recursive = FALSE, conn = conn,
                           unify_schemas = by_name, parser_options = list(nullstr = "NA"))
  } else {
    dplyr::copy_to(conn, read_targets_data(files), "targets_all", overwrite = TRUE)
  }
}

#' Put targets in the standard format
#'
#' @param targets A data frame with `site_id`, `datetime`, `variable` and
#'   `observation`.
#' @inheritParams config_get
#' @param duration ISO 8601 duration of the targets, e.g. `"P1D"`.
#' @return A tibble with columns `project_id`, `site_id`, `datetime` (POSIXct,
#'   UTC), `duration`, the challenge's position columns (see
#'   [apply_position_rules()]: checked, rounded, empty when the data have none),
#'   `variable` and `observation`, sorted, with `NaN` observations as `NA`.
#'   Position rule errors stop with the reasons.
#' @export
format_targets <- function(targets, cfg, duration) {
  missing <- setdiff(c("site_id", "datetime", "variable", "observation"), names(targets))
  if (length(missing) > 0) cli::cli_abort("Targets are missing column{?s} {.field {missing}}.")
  # The challenge's position columns, checked and rounded as forecasts are.
  positioned <- apply_position_rules(targets, cfg)
  errors <- positioned$problems$message[positioned$problems$severity == "error"]
  if (length(errors) > 0) {
    cli::cli_abort(c("Targets break the position rules:", rlang::set_names(errors, "x")))
  }
  targets <- positioned$data
  positions <- position_columns(cfg)
  targets |>
    dplyr::mutate(
      project_id = cfg$project_id,
      site_id = as.character(.data$site_id),
      datetime = lubridate::as_datetime(.data$datetime),
      duration = duration,
      variable = as.character(.data$variable),
      observation = dplyr::if_else(is.nan(.data$observation), NA_real_,
                                   as.numeric(.data$observation))
    ) |>
    dplyr::select(dplyr::all_of(targets_columns(cfg))) |>
    dplyr::arrange(.data$variable, .data$site_id,
                   dplyr::across(dplyr::all_of(positions)), .data$datetime)
}

# The columns of a challenge's targets, in order: the position columns come
# after `duration`, as in VERA's targets.
targets_columns <- function(cfg) {
  c("project_id", "site_id", "datetime", "duration", position_columns(cfg), "variable",
    "observation")
}

#' Read the targets file currently published for a group
#'
#' The native parquet, or the CSV for a group that has not published its parquet
#' yet.
#'
#' @inheritParams group_config
#' @return The targets as a tibble, or `NULL` when no file has been published
#'   yet. Read errors are raised, never taken to mean "no file".
#' @export
read_published_targets <- function(cfg, group) {
  remote_connect(cfg, "main", alias = "main_public", anonymous = anonymous_reads(cfg))
  for (format in c("parquet", "csv")) {
    object <- targets_object(cfg, group, alias = "main_public", format = format)
    if (!remote_exists(object)) next
    # A private store's file cannot be fetched by its URL.
    path <- if (anonymous_reads(cfg)) {
      targets_url(cfg, group, format)
    } else {
      download_targets(cfg, object)
    }
    return(read_targets_data(path))
  }
  NULL
}

#' Check new targets before they replace the published ones
#'
#' Stops, so nothing is uploaded, when the new targets:
#' * lack a standard column or contain duplicate site/datetime/variable rows;
#' * hold variables the group does not have in the config;
#' * have fewer than `min_fraction` of the published file's rows; or
#' * have lost sites or variables the published file had.
#'
#' A failed or partial download usually shows up as one of the last two, so
#' this check stops a bad run from overwriting good targets.
#'
#' @param targets New targets from [format_targets()].
#' @inheritParams group_config
#' @param published The currently published targets, or `NULL` if there are
#'   none. Defaults to [read_published_targets()].
#' @param min_fraction Smallest allowed size of the new targets relative to the
#'   published ones.
#' @return `targets`, invisibly, if they pass.
#' @export
check_targets <- function(targets, cfg, group, published = read_published_targets(cfg, group),
                          min_fraction = 0.95) {
  problems <- character()
  standard <- targets_columns(cfg)
  if (!identical(names(targets), standard)) {
    problems <- c(problems, "columns are not the standard ones; use format_targets()")
  }
  key <- intersect(c("site_id", "datetime", "duration", "variable", position_columns(cfg)),
                   names(targets))
  n_dup <- sum(duplicated(targets[key]))
  if (n_dup > 0) {
    problems <- c(problems, paste(n_dup, "duplicated rows (same", paste(key, collapse = "/"), ")"))
  }
  rules <- apply_position_rules(targets, cfg)$problems
  problems <- c(problems, rules$message[rules$severity == "error"])
  # A day or longer starts at midnight UTC, as forecasts are dated: a target at another time
  # of day would never match a forecast.
  long_step <- grepl("^P[0-9]+[DWMY]", targets[["duration"]] %||% character())
  off_midnight <- long_step & !is.na(targets$datetime) &
    format(targets$datetime, "%H:%M:%S", tz = "UTC") != "00:00:00"
  if (any(off_midnight)) {
    problems <- c(problems, paste0(
      sum(off_midnight), " rows of a day or longer are not at 00:00 UTC (",
      toString(utils::head(unique(targets$variable[off_midnight]), 3)),
      "); forecasts are dated at the start of the day, so these would never match"
    ))
  }

  config_vars <- dplyr::filter(target_variables(cfg), .data$group == !!group)$variable
  extra <- setdiff(unique(targets$variable), config_vars)
  if (length(extra) > 0) {
    problems <- c(problems, paste("variables not in the config:", toString(extra)))
  }

  if (!is.null(published) && nrow(published) > 0) {
    n_old <- nrow(published)
    n_new <- nrow(targets)
    log_step("{group} targets: {n_old} rows published, {n_new} new ",
             "({sprintf('%+.1f%%', 100 * (n_new - n_old) / n_old)}), ",
             "latest {max(targets$datetime, na.rm = TRUE)}")
    if (n_new < min_fraction * n_old) {
      problems <- c(problems, paste0(n_new, " rows, fewer than ", 100 * min_fraction,
                                     "% of the ", n_old, " published"))
    }
    lost_sites <- setdiff(unique(published$site_id), unique(targets$site_id))
    if (length(lost_sites) > 0) {
      problems <- c(problems, paste("sites missing:", toString(lost_sites)))
    }
    lost_vars <- setdiff(unique(published$variable), unique(targets$variable))
    if (length(lost_vars) > 0) {
      problems <- c(problems, paste("variables missing:", toString(lost_vars)))
    }
  }

  if (length(problems) > 0) {
    cli::cli_abort(c("{group} targets failed their checks; not uploading:",
                     rlang::set_names(problems, "x")))
  }
  invisible(targets)
}

#' Upload a group's targets
#'
#' Writes the targets in their native format, parquet, and a CSV of the same
#' rows, and uploads them to the locations named by the group's settings (see
#' [targets_url()]), or to [dry_run_dir()] in a dry run. The parquet is typed
#' (a UTC timestamp, a numeric observation with real nulls), sorted by variable,
#' site and time, compressed with zstd, and carries the challenge, group,
#' duration, time of writing and variable names as file metadata.
#' The CSV is not compressed (a spreadsheet opens it) unless the group's
#' `targets_file` ends in `.csv.gz`.
#'
#' Two more outputs are optional, from the `targets` block of the config:
#'
#' * `targets$regular_grid`: also write `<name>-grid.parquet`, in the
#'   `<targets_bucket>-grid` folder tree, in which every series (site and
#'   variable) has a row for each time step from its first observation to its
#'   last, the observation missing (null) where there was none. Time series
#'   libraries that need evenly spaced data read it directly.
#' * `targets$snapshots$every` (`daily`, `weekly` or `monthly`): when the
#'   current period has no snapshot yet, also keep a dated copy of the native
#'   file in the `<targets_bucket>-snapshots` folder tree, see
#'   [write_targets_snapshot()].
#'
#' @param targets Targets that passed [check_targets()].
#' @inheritParams group_config
#' @param today The time of the run, which names a snapshot.
#' @return The native file's destination, invisibly.
#' @export
write_targets <- function(targets, cfg, group, today = Sys.time()) {
  settings <- targets_settings(cfg)
  folder <- tempfile("targets")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))
  if (!is_dry_run()) remote_connect(cfg, "main")

  put <- function(format, write) {
    dest <- targets_object(cfg, group, format = format)
    file <- file.path(folder, basename(dest))
    write(file)
    upload_file(file, dest)
  }
  duration <- targets$duration[1]
  native <- put("parquet", function(file) write_targets_parquet(targets, file, cfg, group))
  put("csv", function(file) readr::write_csv(targets, file))
  if (isTRUE(settings$regular_grid)) {
    put("grid", function(file) {
      write_targets_parquet(regular_grid(targets, duration), file, cfg, group, grid = TRUE)
    })
  }
  if (!identical(settings$snapshots$every, "none")) {
    write_targets_snapshot(cfg, group, today = today, native = file.path(folder, basename(native)))
  }
  invisible(native)
}

# The `targets` block of the config, with its defaults.
targets_settings <- function(cfg) {
  defaults <- list(regular_grid = FALSE, snapshots = list(every = "none"))
  utils::modifyList(defaults, cfg[["targets"]] %||% list())
}

# Write targets as a parquet file: sorted by variable, site and time so that
# one series is read without the rest, with file metadata saying what it is.
write_targets_parquet <- function(targets, path, cfg, group, grid = FALSE) {
  conn <- local_duckdb()
  duckdb::duckdb_register(conn, "targets_out", as.data.frame(targets))
  vars <- dplyr::filter(target_variables(cfg), .data$group == !!group)
  metadata <- c(
    challengeci_schema = "targets-1",
    challenge = as.character(cfg$project_id),
    group = group,
    duration = as.character(targets$duration[1]),
    generated_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    regular_grid = tolower(as.character(grid)),
    variables = as.character(jsonlite::toJSON(vars$variable))
  )
  # One series (variable, site, position) after another, each in time order.
  positions <- intersect(names(builtin_position_rules()), names(targets))
  order_by <- paste(DBI::dbQuoteIdentifier(conn, c("variable", "site_id", positions, "datetime")),
                    collapse = ", ")
  pairs <- paste0(DBI::dbQuoteIdentifier(conn, names(metadata)), ": ",
                  vapply(metadata, DBI::dbQuoteString, character(1), conn = conn),
                  collapse = ", ")
  DBI::dbExecute(conn, paste0(
    "COPY (SELECT * FROM targets_out ORDER BY ", order_by, ") TO ",
    DBI::dbQuoteString(conn, path),
    " (FORMAT parquet, COMPRESSION zstd, ROW_GROUP_SIZE 122880, KV_METADATA {", pairs, "})"
  ))
  invisible(path)
}

# Seconds in an ISO 8601 duration made of weeks, days, hours, minutes and
# seconds ("P1D", "P1W", "PT1H", "PT30M"). Months and years are not a fixed
# length, so they are refused.
duration_seconds <- function(duration) {
  pattern <- paste0("^P(?:([0-9]+)W)?(?:([0-9]+)D)?",
                    "(?:T(?:([0-9]+)H)?(?:([0-9]+)M)?(?:([0-9]+)S)?)?$")
  m <- regmatches(duration, regexec(pattern, duration))[[1]]
  n <- suppressWarnings(as.numeric(m[-1]))
  n[is.na(n)] <- 0
  seconds <- sum(n * c(604800, 86400, 3600, 60, 1))
  if (length(m) == 0 || seconds <= 0) {
    cli::cli_abort(c("A regular grid needs a duration of weeks, days, hours, minutes or seconds.",
                     "x" = "Not supported: {.val {duration}}."))
  }
  seconds
}

#' Targets on a regular grid
#'
#' For every series (site and variable), a row for each time step from its
#' first row to its last, the observation `NA` where the targets have none.
#' The result has the standard columns, sorted.
#'
#' @param targets Targets from [format_targets()].
#' @param duration ISO 8601 duration of one step, e.g. `"P1D"`.
#' @return A tibble like `targets`, with the missing steps added.
#' @export
regular_grid <- function(targets, duration) {
  step <- duration_seconds(duration)
  # A series is a site, a variable and (when the targets have them) a position.
  positions <- intersect(names(builtin_position_rules()), names(targets))
  series <- c("site_id", "variable", positions)
  spans <- targets |>
    dplyr::summarise(first = min(.data$datetime), last = max(.data$datetime),
                     .by = dplyr::all_of(series))
  grid <- spans |>
    dplyr::reframe(datetime = seq(.data$first, .data$last, by = step),
                   .by = dplyr::all_of(series))
  grid |>
    dplyr::left_join(targets[c(series, "datetime", "observation")],
                     by = c(series, "datetime"), na_matches = "na") |>
    dplyr::mutate(project_id = targets$project_id[1], duration = duration) |>
    dplyr::select("project_id", "site_id", "datetime", "duration", dplyr::all_of(positions),
                  "variable", "observation") |>
    dplyr::arrange(.data$variable, .data$site_id, dplyr::across(dplyr::all_of(positions)),
                   .data$datetime)
}

# Snapshots ----------------------------------------------------------------------------

# The period a date belongs to, as a label: the day, the Monday that starts its
# week, or the month.
snapshot_period <- function(date, every) {
  date <- as.Date(date)
  switch(every,
    daily = format(date),
    weekly = format(date - (as.integer(format(date, "%u")) - 1L)),
    monthly = format(date, "%Y-%m"),
    cli::cli_abort("Unknown snapshot interval {.val {every}}.")
  )
}

#' Keep a dated copy of a group's targets
#'
#' A snapshot is a copy of the native parquet as it was on a day, kept so that a
#' model can be rebuilt or compared on the targets it was given, since targets
#' are revised as late data arrive. It is written to its own folder tree,
#' `<targets_bucket>-snapshots/project_id=.../duration=.../pub_date=<YYYY-MM-DD>/<name>.parquet`
#' (the date is the run's, UTC), so opening that tree as a dataset gives every
#' snapshot with a `pub_date` column. With `targets$snapshots$every` set to `daily`,
#' `weekly` or `monthly`, the first run in a day, week (starting Monday) or month
#' writes one and the rest of that period write none, so a run that is late or
#' repeated does not add copies and one that is skipped is made up by the next.
#' Nothing is ever deleted; limit the tree's size with a lifecycle rule on the
#' bucket if needed. A snapshot is a full copy: a year of daily snapshots is 365
#' times the size of the parquet.
#'
#' @inheritParams group_config
#' @param today The time of the run.
#' @param native Local path of the native parquet to copy.
#' @return The snapshot's destination, or `NULL` when none was due, invisibly.
#' @export
write_targets_snapshot <- function(cfg, group, today = Sys.time(), native) {
  every <- targets_settings(cfg)$snapshots$every
  date <- as.Date(format(today, "%Y-%m-%d", tz = "UTC"))
  dest <- store_object(cfg, snapshot_url(cfg, group, date), group)
  remote_connect(cfg, "main", alias = "main_public", anonymous = anonymous_reads(cfg))
  # The group's snapshots so far: its file in every pub_date=<date>/ folder of its series.
  parts <- extra_parts(cfg, group, "snapshots")
  tree <- store_object(cfg, paste0(parts$root, parts$folder), group, alias = "main_public")
  have <- remote_files(tree)$path
  have <- have[basename(have) == parts$file]
  found <- regmatches(have, regexpr("pub_date=[0-9]{4}-[0-9]{2}-[0-9]{2}/", have))
  dates <- as.Date(sub("^pub_date=([0-9-]{10})/$", "\\1", found))
  if (snapshot_period(date, every) %in% snapshot_period(dates, every)) {
    log_step("{group} targets: a {every} snapshot exists for this period")
    return(invisible(NULL))
  }
  upload_file(native, dest)
  invisible(dest)
}
