# Position columns: where in space a forecast or a target is, besides its site.
#
# A challenge lists the standard position columns it uses in `key_columns`
# (`[z, z_ref]` for depths, `[lat, lon]` for a grid, ...). Their meaning and
# rules are built in (inst/extdata/position_columns.yaml); `key_column_rules`
# may override `digits`, `values` and `crs`. Every stage that joins, groups or
# stores forecasts, targets or scores uses position_columns(), so a position is
# never averaged away or matched to the wrong place.

# The rule fields a challenge may override.
position_rule_overrides <- c("digits", "values", "crs")

#' The built-in rules of the standard position columns
#'
#' Read from `inst/extdata/position_columns.yaml`, which the tools packages
#' share. See [position_rules()] for a challenge's rules.
#'
#' @return A named list: one entry per column (`z`, `z_ref`, `lat`, `lon`, `x`,
#'   `y`, `i`, `j`) with `type`, `pair`, `system` and, where they apply,
#'   `digits`, `range`, `values`, `wrap`, `needs_crs` and `description`.
#' @export
builtin_position_rules <- function() {
  path <- system.file("extdata", "position_columns.yaml", package = "challengeci",
                      mustWork = TRUE)
  rules <- read_config_yaml(path)   # keeps the column name `y` as text
  lapply(rules, function(rule) {
    if (!is.null(rule$range)) rule$range <- as.numeric(unlist(rule$range))
    if (!is.null(rule$values)) rule$values <- as.character(unlist(rule$values))
    rule
  })
}

#' The position columns a challenge uses
#'
#' @inheritParams config_get
#' @return The names in `key_columns`, in the standard order (`z`, `z_ref`,
#'   `lat`, `lon`, `x`, `y`, `i`, `j`); `character(0)` for a challenge without
#'   positions. Unknown names are left out (see [config_problems()]).
#' @export
#' @examples
#' position_columns(list(key_columns = c("z_ref", "z")))
position_columns <- function(cfg) {
  wanted <- as.character(unlist(cfg$key_columns))
  standard <- names(builtin_position_rules())
  standard[standard %in% wanted]
}

#' A challenge's rules for its position columns
#'
#' The built-in rules of each column in `key_columns`, with the challenge's
#' `key_column_rules` applied: `digits` (numeric columns), `values` (`z_ref`) and
#' `crs` (`x` or `y`; it applies to the pair).
#'
#' @inheritParams config_get
#' @return A named list of rules, one per position column, as in
#'   [builtin_position_rules()].
#' @export
position_rules <- function(cfg) {
  builtin <- builtin_position_rules()
  columns <- position_columns(cfg)
  overrides <- cfg$key_column_rules %||% list()
  rules <- builtin[columns]
  for (column in columns) {
    given <- overrides[[column]] %||% list()
    for (field in intersect(names(given), position_rule_overrides)) {
      value <- given[[field]]
      rules[[column]][[field]] <- if (field == "values") as.character(unlist(value)) else value
    }
  }
  # A coordinate reference system belongs to the x/y pair: given on either, it applies to both.
  if (all(c("x", "y") %in% columns)) {
    crs <- rules$x$crs %||% rules$y$crs
    rules$x$crs <- crs
    rules$y$crs <- crs
  }
  rules
}

# The horizontal system a challenge uses ("lonlat", "xy", "ij"), or NA.
position_horizontal_system <- function(cfg) {
  systems <- unique(vapply(position_rules(cfg), `[[`, character(1), "system"))
  systems <- setdiff(systems, "vertical")
  if (length(systems) == 1) systems else NA_character_
}

# Centres of the first `n` cells of a grid along one axis (GDAL convention: the
# origin is the outer corner of the first cell; x increases east, y decreases south).
grid_centres <- function(origin, size, n, direction = 1) {
  origin + direction * (seq_len(n) - 0.5) * size
}

# The problems with a challenge's position settings, for config_problems().
position_problems <- function(cfg) {
  problems <- list()
  add <- function(severity, key, message) {
    problems[[length(problems) + 1]] <<- tibble::tibble(
      severity = severity, key = key, message = message
    )
  }
  builtin <- builtin_position_rules()
  standard <- names(builtin)

  given <- cfg$key_columns
  if (!is.null(given) && !(is.list(given) || is.character(given))) {
    add("error", "key_columns", "must be a list of position column names")
    given <- NULL
  }
  given <- as.character(unlist(given))
  unknown <- setdiff(given, standard)
  if (length(unknown) > 0) {
    add("error", "key_columns", paste0(
      "unknown position column", if (length(unknown) > 1) "s", ": ", toString(unknown),
      ". The standard ones are ", toString(standard)
    ))
  }
  if (anyDuplicated(given) > 0) {
    add("error", "key_columns", paste("listed twice:", toString(unique(given[duplicated(given)]))))
  }
  columns <- position_columns(cfg)
  for (column in columns) {
    partner <- builtin[[column]]$pair
    if (!partner %in% columns) {
      add("error", "key_columns", paste0("`", column, "` needs `", partner, "` as well: ",
                                         "the two are always given together"))
    }
  }
  systems <- setdiff(unique(vapply(builtin[columns], `[[`, character(1), "system")), "vertical")
  if (length(systems) > 1) {
    add("error", "key_columns", paste0(
      "use one horizontal system (lat/lon, x/y or i/j), not ", length(systems),
      ": the same place written two ways would never match"
    ))
  }

  # Overrides.
  overrides <- cfg$key_column_rules
  if (!is.null(overrides) && (!is.list(overrides) || is.null(names(overrides)))) {
    add("error", "key_column_rules", "must map position column names to their settings")
    overrides <- NULL
  }
  for (column in names(overrides)) {
    key <- paste0("key_column_rules$", column)
    rule <- overrides[[column]]
    if (!column %in% columns) {
      add("error", key, "is not one of the challenge's `key_columns`")
      next
    }
    if (!is.list(rule) || is.null(names(rule))) {
      add("error", key, "must map `digits`, `values` or `crs` to a value")
      next
    }
    other <- setdiff(names(rule), position_rule_overrides)
    if (length(other) > 0) {
      add("error", key, paste0("only `digits`, `values` and `crs` can be changed, not ",
                               toString(paste0("`", other, "`"))))
    }
    type <- builtin[[column]]$type
    digits <- rule$digits
    digits_ok <- type == "numeric" && is.numeric(digits) && length(digits) == 1 &&
      !is.na(digits) && digits == round(digits) && digits >= 0 && digits <= 12
    if (!is.null(digits) && !digits_ok) {
      add("error", paste0(key, "$digits"),
          if (type == "numeric") "must be a whole number from 0 to 12" else
            paste0("only numeric columns are rounded; `", column, "` is ", type))
    }
    values <- rule$values
    values_ok <- type == "character" && length(unlist(values)) > 0 && is.character(unlist(values))
    if (!is.null(values) && !values_ok) {
      add("error", paste0(key, "$values"),
          if (type == "character") "must be a list of strings" else
            paste0("only text columns have a list of values; `", column, "` is ", type))
    }
    crs <- rule$crs
    crs_ok <- isTRUE(builtin[[column]]$needs_crs) && rlang::is_string(crs) && nzchar(crs)
    if (!is.null(crs) && !crs_ok) {
      add("error", paste0(key, "$crs"),
          if (isTRUE(builtin[[column]]$needs_crs)) "must be a string such as EPSG:32617" else
            paste0("only x/y take a crs; `", column, "` has a fixed meaning"))
    }
  }
  rules <- position_rules(cfg)
  if ("x" %in% columns && !rlang::is_string(rules$x$crs)) {
    add("error", "key_column_rules$x$crs",
        "x/y need the coordinate reference system they are in, e.g. `x: {crs: EPSG:32617}`")
  }

  # Grids.
  system <- if (length(systems) == 1) systems else NA_character_
  for (group_name in names(cfg$target_groups)) {
    grid <- cfg$target_groups[[group_name]]$grid
    if (is.null(grid)) next
    key <- paste0("target_groups$", group_name, "$grid")
    for (p in grid_problems(grid, system, rules)) add("error", key, p)
  }
  if (identical(system, "ij") &&
        !any(vapply(cfg$target_groups, function(g) !is.null(g$grid), logical(1)))) {
    add("warning", "key_columns",
        paste("i/j are grid cells, but no target group describes its grid (`grid`);",
              "maps and the catalog need it"))
  }

  # Columns refused with a message.
  rejected <- cfg$rejected_columns
  if (!is.null(rejected)) {
    ok <- is.list(rejected) && !is.null(names(rejected)) &&
      all(vapply(rejected, rlang::is_string, logical(1)))
    if (!ok) {
      add("error", "rejected_columns",
          "must map column names to the message shown when a file has one")
    } else {
      clash <- intersect(names(rejected), c(standard_forecast_columns(), columns))
      if (length(clash) > 0) {
        add("error", "rejected_columns", paste("cannot refuse a column the format needs:",
                                               toString(clash)))
      }
    }
  }

  if (length(problems) == 0) {
    return(tibble::tibble(severity = character(), key = character(), message = character()))
  }
  purrr::list_rbind(problems)
}

# The columns every forecast has, whatever the challenge's positions.
standard_forecast_columns <- function() {
  c("project_id", "model_id", "reference_datetime", "datetime", "duration", "site_id",
    "variable", "family", "parameter", "prediction")
}

# The problems with one group's `grid` (GDAL convention), as messages.
grid_problems <- function(grid, system, rules) {
  problems <- character()
  if (!is.list(grid) || is.null(names(grid))) {
    return("must map `crs`, `origin`, `dx`, `dy`, `nx` and `ny`")
  }
  missing <- setdiff(c("crs", "origin", "dx", "dy", "nx", "ny"), names(grid))
  if (length(missing) > 0) {
    return(paste0("needs ", toString(paste0("`", missing, "`")),
                  " (origin is the outer corner of the first cell: the west and north edges)"))
  }
  if (is.na(system)) {
    problems <- c(problems,
                  "a grid needs a horizontal system in `key_columns` (lat/lon, x/y or i/j)")
  }
  if (!rlang::is_string(grid$crs) || !nzchar(grid$crs)) {
    problems <- c(problems, "`crs` must be a string such as EPSG:4326")
  } else if (identical(system, "lonlat") && !identical(toupper(grid$crs), "EPSG:4326")) {
    problems <- c(problems, "a grid for lat/lon must be in EPSG:4326")
  } else if (identical(system, "xy") && rlang::is_string(rules$x$crs) &&
               !identical(toupper(grid$crs), toupper(rules$x$crs))) {
    problems <- c(problems, paste0("`crs` (", grid$crs, ") differs from the x/y crs (",
                                   rules$x$crs, ")"))
  }
  origin <- suppressWarnings(as.numeric(unlist(grid$origin)))
  if (length(origin) != 2 || anyNA(origin)) {
    problems <- c(problems, "`origin` must be two numbers: [west edge, north edge]")
  }
  positive <- function(v) is.numeric(v) && length(v) == 1 && !is.na(v) && v > 0
  whole <- function(v) positive(v) && v == round(v)
  if (!positive(grid$dx) || !positive(grid$dy)) {
    problems <- c(problems, "`dx` and `dy` must be positive numbers (cell width and height)")
  }
  if (!whole(grid$nx) || !whole(grid$ny)) {
    problems <- c(problems, "`nx` and `ny` must be positive whole numbers (columns and rows)")
  }
  if (length(problems) > 0 || identical(system, "ij")) return(problems)

  # Cell centres must stay distinct after rounding, or two cells would match as one.
  axes <- if (identical(system, "lonlat")) c("lon", "lat") else c("x", "y")
  n <- c(min(grid$nx, 10000), min(grid$ny, 10000))
  centres <- list(grid_centres(origin[1], grid$dx, n[1], 1),
                  grid_centres(origin[2], grid$dy, n[2], -1))
  for (k in 1:2) {
    digits <- rules[[axes[k]]]$digits
    if (anyDuplicated(round(centres[[k]], digits)) > 0) {
      problems <- c(problems, paste0(
        "cell centres along ", axes[k], " are not distinct at ", digits,
        " decimals; raise `key_column_rules$", axes[k], "$digits`"
      ))
    }
  }
  problems
}

#' Apply a challenge's position rules to forecast or target rows
#'
#' Used on every forecast that is submitted and every targets file that is
#' written, so both sides store positions the same way:
#' * a position column the challenge uses but the data leave out is added,
#'   empty (rows with no position);
#' * standard position columns the challenge does not use are dropped, with a
#'   warning; a column in `rejected_columns` is an error with its message;
#' * values must have the column's type and lie in its `range`; `z_ref` must be
#'   one of its `values`;
#' * each pair is given together or left empty together (`z_ref` is required
#'   whenever `z` is given, and must be empty when `z` is empty);
#' * `lon` from 180 to 360 becomes `lon - 360`, with a warning;
#' * numeric columns are rounded to their `digits`, so equal positions match.
#'
#' @param df Forecast or target rows.
#' @inheritParams config_get
#' @return A list: `data`, the rows with the challenge's position columns in the
#'   standard order after the other columns (unchanged when there are errors),
#'   and `problems`, a tibble of `severity` and `message` like
#'   [validate_forecast()]'s.
#' @export
apply_position_rules <- function(df, cfg) {
  problems <- character()
  severity <- character()
  add <- function(sev, msg) {
    severity <<- c(severity, sev)
    problems <<- c(problems, msg)
  }
  result <- function(data) {
    list(data = data, problems = tibble::tibble(severity = severity, message = problems))
  }
  rules <- position_rules(cfg)
  columns <- names(rules)
  rows <- function(n) paste0(n, " row", if (n != 1) "s")

  # Columns refused by the challenge.
  rejected <- cfg$rejected_columns %||% list()
  for (name in intersect(names(df), names(rejected))) {
    add("error", paste0("column `", name, "`: ", rejected[[name]]))
  }
  # Standard position columns the challenge does not use.
  unused <- setdiff(intersect(names(df), names(builtin_position_rules())), columns)
  if (length(unused) > 0) {
    add("warning", paste0("position column", if (length(unused) > 1) "s", " ",
                          toString(unused), " not used by this challenge; ignored"))
    df <- df[setdiff(names(df), unused)]
  }
  if (length(columns) == 0) return(result(df))

  # Missing columns are rows with no position.
  for (column in setdiff(columns, names(df))) {
    df[[column]] <- if (rules[[column]]$type == "character") NA_character_ else NA_real_
  }

  for (column in columns) {
    rule <- rules[[column]]
    value <- df[[column]]
    if (rule$type == "character") {
      value <- as.character(value)
      if (!is.null(rule$values)) {
        bad <- !is.na(value) & !value %in% rule$values
        if (any(bad)) {
          add("error", paste0("`", column, "` must be ", paste(rule$values, collapse = " or "),
                              " (", rows(sum(bad)), " have ",
                              toString(utils::head(unique(value[bad]), 3)), ")"))
        }
      }
    } else {
      numeric <- suppressWarnings(as.numeric(value))
      not_number <- !is.na(value) & is.na(numeric)
      if (any(not_number)) {
        add("error", paste0("`", column, "` must be a number (", rows(sum(not_number)),
                            " are not)"))
      }
      value <- numeric
      if (rule$type == "integer") {
        fraction <- !is.na(value) & value != round(value)
        if (any(fraction)) {
          add("error", paste0("`", column, "` must be a whole number (", rows(sum(fraction)),
                              " are not)"))
        }
      }
      if (isTRUE(rule$wrap)) {
        wrapped <- !is.na(value) & value > 180
        if (any(wrapped)) {
          value[wrapped] <- value[wrapped] - 360
          add("warning", paste0("`", column, "` above 180 read as west longitude (",
                                rows(sum(wrapped)), ")"))
        }
      }
      range <- rule$range
      if (!is.null(range)) {
        if (isTRUE(rule$wrap)) range[2] <- 180
        outside <- !is.na(value) & (value < range[1] | value > range[2])
        if (any(outside)) {
          add("error", paste0("`", column, "` must be from ", range[1], " to ", range[2], " (",
                              rows(sum(outside)), " are not)"))
        }
      }
      if (!is.null(rule$digits)) value <- round(value, rule$digits)
    }
    df[[column]] <- value
  }

  # Pairs: both given or both empty.
  done <- character()
  for (column in columns) {
    partner <- rules[[column]]$pair
    if (column %in% done || !partner %in% columns) next
    done <- c(done, column, partner)
    only_first <- !is.na(df[[column]]) & is.na(df[[partner]])
    only_second <- is.na(df[[column]]) & !is.na(df[[partner]])
    if (column == "z") {
      if (any(only_first)) {
        add("error", paste0("`z_ref` is required whenever `z` is given (", rows(sum(only_first)),
                            " have `z` without `z_ref`)"))
      }
      if (any(only_second)) {
        add("error", paste0("leave `z_ref` empty when `z` is empty: a variable with no position ",
                            "has neither (", rows(sum(only_second)), " have `z_ref` alone)"))
      }
    } else if (any(only_first | only_second)) {
      add("error", paste0("`", column, "` and `", partner, "` are given together or left empty ",
                          "together (", rows(sum(only_first | only_second)), " have only one)"))
    }
  }

  if (any(severity == "error")) return(result(df))
  others <- setdiff(names(df), columns)
  result(df[c(others, columns)])
}

# Helpers for the stages ------------------------------------------------------

# The standard position columns a data frame or lazy table has.
present_positions <- function(x) {
  intersect(names(builtin_position_rules()), colnames(x))
}

#' Give a table the challenge's position columns
#'
#' Adds each of the challenge's position columns that `x` lacks, empty and of
#' the column's type: older files, and groups whose variables have no position,
#' then join and stack with the rest. Works on data frames and on lazy duckdb
#' tables (as typed `NULL`s).
#'
#' @param x A data frame or a lazy duckdb table.
#' @inheritParams config_get
#' @return `x` with every position column of the challenge.
#' @export
with_position_columns <- function(x, cfg) {
  rules <- position_rules(cfg)
  lazy <- inherits(x, "tbl_lazy")
  for (column in setdiff(names(rules), colnames(x))) {
    character <- rules[[column]]$type == "character"
    value <- if (lazy) {
      dplyr::sql(if (character) "CAST(NULL AS VARCHAR)" else "CAST(NULL AS DOUBLE)")
    } else if (character) {
      NA_character_
    } else {
      NA_real_
    }
    x <- dplyr::mutate(x, !!column := !!value)
  }
  x
}
