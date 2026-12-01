# The challenge's STAC catalog: a tree of JSON files describing the forecasts,
# summaries, scores, NOAA drivers, targets and sites, committed to the catalog
# repository (`catalog_config$catalog_repo`) by the catalog workflow.
#
#   catalog.json
#   forecasts|summaries|scores/collection.json            everything
#     <group>/collection.json                             one target group
#       <Duration>_<Variable>/collection.json             one variable
#         models/<model_id>.json                          one model (STAC item)
#   noaa_forecasts/collection.json, <product>/collection.json
#   targets/collection.json, sites/collection.json
#
# The dates and sites in the forecasts, summaries and scores collections come
# from catalog_inventory(): one grouped duckdb scan of the bundled summaries
# and one of the bundled scores, shared by all three collections.

catalog_parts <- c("metadata", "catalog", "forecasts", "summaries", "scores",
                   "noaa", "sites", "targets")

#' Build the challenge's STAC catalog
#'
#' Builds the requested parts and writes them under `out_dir`. Each part runs
#' even if an earlier one fails; failures are reported together at the end.
#'
#' Parts:
#' * `metadata`: model metadata JSON, uploaded to `model_metadata_bucket`
#'   (see [write_model_metadata()]).
#' * `catalog`: the root `catalog.json`.
#' * `forecasts`, `summaries`, `scores`: a collection per kind, target group
#'   and variable, and an item per registered model.
#' * `noaa`, `sites`, `targets`: one collection each. `noaa` is left out of
#'   the default parts when the config has no `noaa_forecasts`.
#'
#' @inheritParams config_get
#' @param parts Parts to build. Defaults to all of them.
#' @param out_dir Root of the catalog. Defaults to [catalog_dir()].
#' @return The parts built, invisibly.
#' @export
run_catalog <- function(cfg, parts = default_catalog_parts(cfg), out_dir = catalog_dir(cfg)) {
  parts <- rlang::arg_match(parts, catalog_parts, multiple = TRUE)
  log_step("Building catalog parts {.val {parts}} in {.path {out_dir}}")
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  model_kinds <- intersect(parts, c("forecasts", "summaries", "scores"))

  # Inputs shared by several parts are read once, and only if a part needs
  # them. The two inventories are the slow step (a few minutes each).
  sites <- read_sites(cfg)
  registered <- variables <- inventory <- targets <- NULL
  if (length(model_kinds) > 0 || "metadata" %in% parts) registered <- read_registered_models(cfg)
  if (length(model_kinds) > 0) {
    variables <- catalog_variables(cfg)
    duckdb_connect(cfg, "main", anonymous = anonymous_reads(cfg))
    inventory <- list(scores = catalog_inventory(cfg, "scores_bucket", "bundled-parquet"))
    if (any(c("forecasts", "summaries") %in% model_kinds)) {
      inventory$summaries <- catalog_inventory(cfg, "summaries_bucket", "bundled-summaries")
    }
  }
  if (any(c("sites", "targets") %in% parts)) targets <- targets_summary(cfg)

  build <- function(part) {
    switch(part,
      metadata = write_model_metadata(cfg, registered),
      catalog = build_root_catalog(cfg, out_dir),
      noaa = build_noaa_collection(cfg, sites, out_dir),
      sites = build_sites_collection(cfg, targets, out_dir),
      targets = build_targets_collection(cfg, targets, out_dir),
      build_model_collection(part, cfg, inventory, sites, registered, variables, out_dir)
    )
  }
  results <- purrr::map(rlang::set_names(parts), function(part) {
    log_step("Catalog: {part}")
    purrr::safely(build)(part)
  })
  failed <- purrr::keep(results, function(r) !is.null(r$error))
  if (length(failed) > 0) {
    cli::cli_abort(c(
      "{length(failed)} catalog part{?s} failed:",
      rlang::set_names(purrr::imap_chr(failed, function(r, part) {
        paste0(part, ": ", conditionMessage(r$error))
      }), "x")
    ))
  }
  invisible(parts)
}

# Every part, except NOAA drivers for a challenge without them.
default_catalog_parts <- function(cfg) {
  if (is.null(cfg$noaa_forecasts)) setdiff(catalog_parts, "noaa") else catalog_parts
}

#' Where the catalog is written
#'
#' The catalog workflow clones the catalog repository next to this one, so the
#' default is `../<catalog_config$catalog_path>`. In a dry run it is a
#' `catalog` folder under [dry_run_dir()].
#'
#' @inheritParams config_get
#' @return A folder path.
#' @export
catalog_dir <- function(cfg) {
  if (is_dry_run()) return(file.path(dry_run_dir(), "catalog"))
  file.path("..", config_get(cfg, "catalog_config", "catalog_path"))
}

#' Folder of one part of the catalog
#'
#' The config's `catalog_config$*_path` settings start with the catalog folder
#' name (e.g. `neon4cast-catalog/forecasts`); this returns the part inside the
#' catalog (`forecasts`), as used in catalog URLs.
#'
#' @inheritParams config_get
#' @param key Name of the `catalog_config` setting, e.g. `"summaries_path"`.
#' @param default Folder to use when the setting is missing.
#' @return A relative folder path.
#' @export
#' @examples
#' cfg <- list(catalog_config = list(catalog_path = "cat", scores_path = "cat/scores"))
#' catalog_subdir(cfg, "scores_path", "scores")
catalog_subdir <- function(cfg, key, default) {
  path <- cfg$catalog_config[[key]] %||% default
  path <- sub("/+$", "", path)
  prefix <- paste0(cfg$catalog_config$catalog_path, "/")
  if (startsWith(path, prefix)) substring(path, nchar(prefix) + 1) else path
}

#' Readable names for durations
#'
#' Used to name variables in the catalog, e.g. `Daily_Chlorophyll_a`.
#' Override or add labels in `catalog_config$duration_labels`.
#'
#' @param duration ISO 8601 durations.
#' @inheritParams config_get
#' @return Character vector of labels; durations without a label are
#'   returned unchanged.
#' @export
#' @examples
#' duration_label(c("P1D", "PT30M", "P1M"))
duration_label <- function(duration, cfg = list()) {
  labels <- c(P1D = "Daily", PT1H = "Hourly", PT30M = "30min", P1W = "Weekly")
  overrides <- unlist(cfg$catalog_config$duration_labels)
  labels[names(overrides)] <- overrides
  out <- unname(labels[duration])
  ifelse(is.na(out), duration, out)
}

#' The challenge's variables with their catalog names
#'
#' @inheritParams config_get
#' @param metadata Variable descriptions from [read_variable_metadata()].
#' @return [target_variables()] plus `long_name`, `description`, `label`
#'   (from [duration_label()]) and `catalog_name`, e.g. `Daily_Chlorophyll_a`.
#' @export
catalog_variables <- function(cfg, metadata = read_variable_metadata(cfg)) {
  vars <- target_variables(cfg) |>
    dplyr::left_join(metadata, by = c("variable", "duration"))
  missing <- vars[is.na(vars$long_name), ]
  missing_names <- paste(missing$variable, missing$duration)
  if (nrow(missing) > 0) {
    cli::cli_warn(c(
      "No `long_name` for {.val {missing_names}}.",
      "i" = paste("Set it in the variable's `group_vars` entry in the config (or add a row to the",
                  "target metadata sheet). The catalog name uses the variable name instead.")
    ))
  }
  vars |>
    dplyr::mutate(
      long_name = dplyr::coalesce(.data$long_name, .data$variable),
      label = duration_label(.data$duration, cfg),
      catalog_name = paste0(.data$label, "_", .data$long_name)
    )
}

#' Dates and sites of every model's bundled forecasts or scores
#'
#' One grouped scan of a bundled dataset, restricted to this challenge's
#' project and durations.
#'
#' @inheritParams bucket_uri
#' @param folder Folder of the bundled dataset in the bucket.
#' @param conn duckdb connection with read access to the bucket.
#' @return A tibble with one row per model, variable, duration and site:
#'   `first` and `last` (forecasted datetimes), `last_reference`
#'   (latest reference datetime) and `last_pub` (latest submission time).
#' @export
catalog_inventory <- function(cfg, key, folder, conn = duckdbfs::cached_connection()) {
  durations <- unique(target_variables(cfg)$duration)
  uri <- bucket_uri(cfg, key, folder, paste0("project_id=", cfg$project_id))
  t0 <- Sys.time()
  dataset <- open_dataset_if_any(uri, conn = conn)
  if (is.null(dataset)) {
    # A new challenge: nothing bundled yet.
    log_step("Inventory of {.path {uri}}: no data yet")
    time <- as.POSIXct(character(), tz = "UTC")
    return(tibble::tibble(model_id = character(), variable = character(),
                          duration = character(), site_id = character(),
                          first = time, last = time, last_reference = time,
                          last_pub = time))
  }
  inventory <- dataset |>
    dplyr::filter(.data$duration %in% !!durations, !is.na(.data$model_id)) |>
    dplyr::summarise(
      first = min(.data$datetime, na.rm = TRUE),
      last = max(.data$datetime, na.rm = TRUE),
      last_reference = max(.data$reference_datetime, na.rm = TRUE),
      last_pub = max(.data$pub_datetime, na.rm = TRUE),
      .by = c("model_id", "variable", "duration", "site_id")
    ) |>
    dplyr::collect()
  log_step("Inventory of {.path {uri}}: {nrow(inventory)} model/variable/site rows ",
           "in {round(as.numeric(difftime(Sys.time(), t0, units = 'secs')))}s")
  inventory
}

# Settings that differ between the forecasts, summaries and scores collections.
catalog_kind <- function(kind, cfg) {
  challenge <- cfg$challenge_long_name %||% cfg$project_id
  access <- paste(
    "You can access the %s at the top level of the dataset where all models, variables,",
    "and dates that forecasts were produced (reference_datetime) are available. The code",
    "to access the entire dataset is provided as an asset. Given the size of the dataset,",
    "it can be time-consuming to access the data at the full dataset level. For quicker",
    "access to a particular model (model_id), we also provide the code to access the data",
    "at the model_id level as an asset for each model."
  )
  switch(kind,
    forecasts = list(
      dir = catalog_subdir(cfg, "forecast_path", "forecasts"),
      id = "daily-forecasts", title = "Forecasts", keyword = "Forecasts", suffix = "forecast",
      bucket = "forecasts_bucket", folder = "bundled-parquet", inventory = "summaries",
      thumbnail = "forecasts_thumbnail",
      description = paste(
        "Forecasts are the raw forecasts that include all ensemble members or distribution",
        "parameters. Due to the size of the raw forecasts, we recommend accessing the scores",
        "(summaries of the forecasts) to analyze forecasts (unless you need the individual",
        "ensemble members).", sprintf(access, "forecasts")
      ),
      model_note = paste(
        "Forecasts are the raw forecasts that include all ensemble members or distribution",
        "parameters. Due to the size of the raw forecasts, we recommend accessing the",
        "forecast summaries or scores to analyze forecasts (unless you need the individual",
        "ensemble members)."
      )
    ),
    summaries = list(
      dir = catalog_subdir(cfg, "summaries_path", "summaries"),
      id = "summaries", title = "Forecast Summaries", keyword = "Summaries",
      suffix = "summaries", bucket = "summaries_bucket", folder = "bundled-summaries",
      inventory = "summaries", thumbnail = "summaries_thumbnail",
      description = paste(
        "Summaries are the forecast statistics of the raw forecasts (i.e., mean, median,",
        "confidence intervals).", sprintf(access, "summaries")
      ),
      model_note = paste(
        "Summaries are the forecast statistics of the raw forecasts (i.e., mean, median,",
        "confidence intervals)."
      )
    ),
    scores = list(
      dir = catalog_subdir(cfg, "scores_path", "scores"),
      id = "daily-scores", title = "Scores", keyword = "Scores", suffix = "scores",
      bucket = "scores_bucket", folder = "bundled-parquet", inventory = "scores",
      thumbnail = "scores_thumbnail",
      description = paste(
        "The catalog contains scores for the", paste0(challenge, "."), "The scores are",
        "summaries of the forecasts (i.e., mean, median, confidence intervals), matched",
        "observations (if available), and scores (metrics of how well the model",
        "distribution compares to observations).", sprintf(access, "scores")
      ),
      model_note = paste(
        "Scores are metrics that describe how well forecasts compare to observations. The",
        "scores catalog includes summaries of the forecasts (i.e., mean, median, confidence",
        "intervals), matched observations (if available), and scores (metrics of how well",
        "the model distribution compares to observations)."
      )
    ),
    cli::cli_abort("Unknown catalog kind {.val {kind}}.")
  )
}

#' Build the forecasts, summaries or scores collections
#'
#' Replaces the previous build of `kind`, so variables and models that no
#' longer have data, or are no longer registered, disappear.
#'
#' @param kind `"forecasts"`, `"summaries"` or `"scores"`.
#' @inheritParams config_get
#' @param inventory A list with `scores` and (for forecasts and summaries)
#'   `summaries`, each from [catalog_inventory()].
#' @param sites Site metadata from [read_sites()].
#' @param registered Registered models from [read_registered_models()].
#' @param variables Variables from [catalog_variables()].
#' @param out_dir Root of the catalog.
#' @param schema Columns of the bundled dataset, as a tibble with `name` and
#'   `type`. Defaults to reading the dataset's schema from the bucket, or to no
#'   columns when the inventory is empty (nothing bundled yet).
#' @return The target groups written, invisibly.
#' @export
build_model_collection <- function(kind, cfg, inventory, sites, registered, variables, out_dir,
                                   schema = NULL) {
  spec <- catalog_kind(kind, cfg)
  inv <- inventory[[spec$inventory]]
  # A model's first date and latest submission time come from either
  # inventory: summaries were bundled later than scores, but some reach back
  # further, and older scores lack pub_datetime.
  keys <- c("model_id", "variable", "duration")
  both <- dplyr::bind_rows(inv, inventory$scores)
  models <- if (nrow(inv) == 0) {
    # A new challenge: no models yet (summarise would warn on zero rows).
    dplyr::mutate(inv[keys], last = inv$last, last_reference = inv$last_reference,
                  first = inv$first, last_pub = inv$last_pub)
  } else {
    first <- dplyr::summarise(both, first = min(.data$first), .by = dplyr::all_of(keys))
    pub <- both |>
      dplyr::filter(!is.na(.data$last_pub)) |>
      dplyr::summarise(last_pub = max(.data$last_pub), .by = dplyr::all_of(keys))
    inv |>
      dplyr::summarise(last = max(.data$last), last_reference = max(.data$last_reference),
                       .by = dplyr::all_of(keys)) |>
      dplyr::left_join(first, by = keys) |>
      dplyr::left_join(pub, by = keys)
  }
  model_sites <- inv |>
    dplyr::filter(.data$site_id %in% sites$site_id) |>
    dplyr::distinct(.data$model_id, .data$variable, .data$duration, .data$site_id) |>
    dplyr::arrange(.data$site_id)

  data_path <- c(spec$bucket, spec$folder)
  if (is.null(schema)) {
    schema <- if (nrow(inv) == 0) {
      # No data bundled yet (a new challenge, or no scores before the first
      # scoring run): there is no dataset to read the columns from, and opening it
      # would fail. The columns appear at the next run once data exist.
      tibble::tibble(name = character(), type = list())
    } else {
      bucket <- arrow_bucket(cfg, spec$bucket, spec$folder, anonymous = anonymous_reads(cfg))
      arrow_schema(arrow::open_dataset(bucket)$schema)
    }
  }
  ctx <- list(
    kind = kind, spec = spec, cfg = cfg, models = models, model_sites = model_sites,
    sites = sites, registered = registered, data_path = data_path,
    columns = stac_columns(schema, column_descriptions(kind)),
    root = file.path(out_dir, spec$dir)
  )
  unlink(list.dirs(ctx$root, recursive = FALSE), recursive = TRUE)

  # One collection per theme (for a challenge whose groups are its themes, as
  # before: one per group); with no themes, the variables' collections sit
  # directly under this one.
  sections <- catalog_sections(cfg, variables)
  groups <- if (is.null(sections)) {
    purrr::compact(purrr::map(seq_len(nrow(variables)), function(i) {
      build_variable_collection(variables[i, ], NULL, ctx)
    }))
  } else {
    purrr::keep(names(sections), function(id) build_group_collection(sections[[id]], ctx))
  }

  all_sites <- unique(model_sites$site_id)
  collection <- stac_collection(
    id = spec$id, title = spec$title, description = spec$description,
    links = c(
      purrr::map(groups, function(g) stac_link("child", paste0(g, "/collection.json"), title = g)),
      stac_standard_links(cfg, parent = "../catalog.json", root = "../catalog.json")
    ),
    # With no models yet: every site, and an open-ended date range.
    bbox = stac_bbox(sites, all_sites) %||% stac_bbox(sites),
    start = if (nrow(models) > 0) min(models$first),
    end = if (nrow(models) > 0) max(models$last),
    columns = ctx$columns,
    assets = purrr::compact(list(
      data = parquet_asset(public_s3_uri(cfg, spec$bucket, spec$folder,
                                         paste0("project_id=", cfg$project_id)),
                           paste("all", kind, "for the challenge")),
      thumbnail = thumbnail_asset(cfg$catalog_config[[spec$thumbnail]],
                                  cfg$catalog_config[[paste0(spec$thumbnail, "_title")]])
    ))
  )
  write_stac(collection, file.path(ctx$root, "collection.json"))
  log_step("{spec$title}: {length(groups)} group{?s}, ",
           "{length(list.files(ctx$root, recursive = TRUE))} files")
  invisible(groups)
}

# The catalog's sections: one per theme, named by the theme's title (see
# variable_themes()), with its variables and thumbnail; `noun` says how the
# collection describes itself ("group" for a theme that is one group's, as
# before, else "theme"). NULL for a challenge without themes. Variables without a
# theme in a challenge that has themes go to a section "Other".
catalog_sections <- function(cfg, variables) {
  themes <- variable_themes(cfg)
  if (nrow(themes) == 0) return(NULL)
  sections <- purrr::map(seq_len(nrow(themes)), function(i) {
    th <- themes[i, ]
    list(id = th$title, title = th$title, noun = if (is.na(th$group)) "theme" else "group",
         thumbnail_link = th$thumbnail_link, thumbnail_title = th$thumbnail_title,
         variables = variables[variables$theme %in% th$theme, ])
  })
  other <- variables[is.na(variables$theme), ]
  if (nrow(other) > 0) {
    sections <- c(sections, list(list(id = "Other", title = "Other", noun = "theme",
                                      thumbnail_link = NA, thumbnail_title = NA,
                                      variables = other)))
  }
  rlang::set_names(sections, purrr::map_chr(sections, "id"))
}

# One section's collection (a theme, or a group that is its own theme), with its
# variables and models. Returns whether it had any data (and so was written).
build_group_collection <- function(section, ctx) {
  cfg <- ctx$cfg
  group <- section$id
  variables <- section$variables
  group_models <- dplyr::filter(ctx$models, .data$variable %in% variables$variable)
  if (nrow(group_models) == 0) {
    log_step("{ctx$spec$title}: no data for {group}")
    return(FALSE)
  }
  written <- purrr::map(seq_len(nrow(variables)), function(i) {
    build_variable_collection(variables[i, ], group, ctx)
  }) |>
    purrr::compact()
  written_vars <- dplyr::filter(variables, .data$catalog_name %in% unlist(written))

  sites <- ctx$model_sites |>
    dplyr::filter(.data$variable %in% variables$variable) |>
    dplyr::pull("site_id") |>
    unique()
  var_list <- paste0("\"", unique(variables$variable), "\"", collapse = ", ")
  collection <- stac_collection(
    id = group, title = group,
    description = paste0("All variables for the ", group, " ", section$noun, "."),
    `sci:doi` = challenge_citations(cfg)$doi[1],
    `sci:publications` = publications(cfg, written_vars),
    extensions = c("scientific", "table"),
    links = c(
      purrr::map(written_vars$catalog_name, function(v) {
        stac_link("child", paste0(v, "/collection.json"))
      }),
      stac_standard_links(cfg, parent = "../collection.json", root = "../../catalog.json")
    ),
    bbox = stac_bbox(ctx$sites, sites),
    start = min(group_models$first), end = max(group_models$last),
    columns = ctx$columns,
    assets = purrr::compact(list(
      data = parquet_asset(
        public_s3_uri(cfg, ctx$data_path[1], ctx$data_path[2],
                      paste0("project_id=", cfg$project_id)),
        paste(ctx$kind, "for the", group, "variables"),
        filter = paste0("dplyr::filter(variable %in% c(", var_list, "))")
      ),
      thumbnail = thumbnail_asset(na_to_null(section$thumbnail_link),
                                  na_to_null(section$thumbnail_title))
    ))
  )
  write_stac(collection, file.path(ctx$root, group, "collection.json"))
  TRUE
}

na_to_null <- function(x) if (is.null(x) || length(x) == 0 || is.na(x)) NULL else x

# The organisation hosting the challenge, from the identity settings `host_url` and
# `host_name` (the older `catalog_config$host_url` and `host_name` are read too).
challenge_host <- function(cfg) {
  list(url = cfg[["host_url"]] %||% cfg[["catalog_config"]]$host_url,
       name = cfg[["host_name"]] %||% cfg[["catalog_config"]]$host_name)
}

# The challenge's citations that have a DOI plus those of the variables, for
# sci:publications. The config marks variables without a paper with var_doi "None".
publications <- function(cfg, variables) {
  own <- challenge_citations(cfg)
  pubs <- dplyr::distinct(
    tibble::tibble(doi = c(own$doi, variables$var_doi),
                   citation = c(own$text, variables$var_citation)),
    .data$doi, .keep_all = TRUE
  )
  pubs <- pubs[!is.na(pubs$doi) & !pubs$doi %in% c("", "None"), ]
  purrr::map2(pubs$doi, pubs$citation, function(doi, citation) list(doi = doi, citation = citation))
}

# One variable's collection and its model items, in a section (`group`, a
# theme's collection) or, with `group = NULL`, directly under the kind's
# collection. Returns the variable's catalog name, or NULL if it has no data.
build_variable_collection <- function(var, group, ctx) {
  cfg <- ctx$cfg
  models <- dplyr::filter(ctx$models, .data$variable == var$variable,
                          .data$duration == var$duration)
  if (nrow(models) == 0) return(NULL)
  registered <- sort(intersect(models$model_id, ctx$registered$model_id))
  # Dates cover the registered models, or all models if none is registered.
  dated <- models
  if (length(registered) > 0) dated <- dplyr::filter(models, .data$model_id %in% registered)
  sites <- ctx$model_sites |>
    dplyr::filter(.data$variable == var$variable, .data$duration == var$duration) |>
    dplyr::pull("site_id") |>
    unique()
  dir <- do.call(file.path, as.list(c(ctx$root, group, var$catalog_name)))
  up <- function(n) paste0(strrep("../", n + length(group)), "catalog.json")
  partition <- c(paste0("project_id=", cfg$project_id), paste0("duration=", var$duration),
                 paste0("variable=", var$variable))

  collection <- stac_collection(
    id = var$catalog_name, title = var$catalog_name,
    description = paste0("All models for the ", var$catalog_name, " variable. ",
                         "The variable description is as follows: ", var$description),
    links = c(
      purrr::map(registered, function(m) {
        list(rel = "item", type = "application/json", href = paste0("./models/", m, ".json"))
      }),
      stac_standard_links(cfg, parent = "../collection.json", root = up(2))
    ),
    bbox = stac_bbox(ctx$sites, sites),
    start = min(dated$first), end = max(dated$last),
    columns = ctx$columns,
    assets = purrr::compact(list(
      data = parquet_asset(public_s3_uri(cfg, ctx$data_path[1], ctx$data_path[2], partition),
                           paste(ctx$kind, "of this variable by every model")),
      # The thumbnail of the variable's targets group, as before.
      thumbnail = thumbnail_asset(group_config(cfg, var$group)$thumbnail_link, "Thumbnail Image")
    ))
  )
  write_stac(collection, file.path(dir, "collection.json"))

  purrr::walk(registered, function(m) {
    item <- model_item(m, dplyr::filter(models, .data$model_id == m), var, group, partition, ctx)
    write_stac(item, file.path(dir, "models", paste0(m, ".json")))
  })
  var$catalog_name
}

# The STAC item for one model's forecasts (or summaries, or scores) of one
# variable.
# The repository and branch the catalog is committed to: `catalog_repo`
# (default: this repository) and `catalog_branch` (default: `main`, the default
# branch of a repository of its own). A catalog kept in a branch of the
# challenge's own repository sets `catalog_branch`, e.g. `catalog`.
catalog_repo <- function(cfg) {
  config_get(cfg, "catalog_config", "catalog_repo", default = cfg$github_repo)
}

catalog_branch <- function(cfg) {
  config_get(cfg, "catalog_config", "catalog_branch", default = "main")
}

# Where a file of the catalog (a path inside the catalog repository) can be
# fetched as it is: GitHub's raw address, which STAC Browser can read.
catalog_raw_url <- function(cfg, path) {
  paste("https://raw.githubusercontent.com", catalog_repo(cfg), catalog_branch(cfg), path,
        sep = "/")
}

# Who the catalog names as the producer of a model: the submitter's name when they let it be
# listed (`public_contact`), else, for a model described in a repository, the owner's public user
# name with the address of their page, else the challenge.
model_producer <- function(cfg, reg, code_url) {
  repo <- reg$repo %||% NA_character_
  username <- repo_username(repo)
  if (identical(reg$public_contact, "Yes")) {
    name <- reg$contact_name
    list(url = code_url, name = if (is.null(name) || is.na(name)) username else name)
  } else if (!is.na(username)) {
    list(url = repo_profile_url(repo), name = username)
  } else {
    list(url = cfg$challenge_url, name = cfg$challenge_long_name)
  }
}

model_item <- function(m, dates, var, group, partition, ctx) {
  cfg <- ctx$cfg
  cc <- cfg$catalog_config
  reg <- as.list(ctx$registered[ctx$registered$model_id == m, ])
  sites <- ctx$model_sites |>
    dplyr::filter(.data$model_id == m, .data$variable == var$variable,
                  .data$duration == var$duration) |>
    dplyr::pull("site_id")
  site_rows <- ctx$sites[match(sites, ctx$sites$site_id), ]
  code_url <- if (is.na(reg$code_url)) cfg$challenge_url else reg$code_url
  # `group` is the item's section (theme), or NULL for a challenge without themes.
  item_path <- paste(c(ctx$spec$dir, group, var$catalog_name, "models", paste0(m, ".json")),
                     collapse = "/")
  raw_url <- catalog_raw_url(cfg, item_path)
  metadata_url <- bucket_uri(cfg, "model_metadata_bucket", paste0(m, ".json"), scheme = "https")
  data_uri <- public_s3_uri(cfg, ctx$data_path[1], ctx$data_path[2], partition,
                            paste0("model_id=", m))
  s3_path <- sub("\\?.*$", "", sub("^s3://anonymous@", "s3://", data_uri))
  endpoint <- store_credentials(cfg, "main", anonymous = TRUE)$endpoint
  region <- store_region(cfg, "main")
  region_arg <- if (region == "us-east-1") "" else paste0(", REGION '", region, "'")
  producer <- model_producer(cfg, reg, code_url)
  host <- challenge_host(cfg)
  title <- paste(var$label, var$long_name)

  list(
    stac_version = "1.0.0",
    stac_extensions = list(stac_extension_urls[["table"]]),
    type = "Feature",
    id = paste(m, var$variable, var$duration, ctx$spec$suffix, sep = "_"),
    bbox = stac_bbox(site_rows),
    geometry = list(
      type = cc$site_type %||% "MultiPoint",
      coordinates = purrr::map2(site_rows$longitude, site_rows$latitude, c)
    ),
    properties = list(
      title = m,
      description = paste0(
        "All ", ctx$kind, " for the ", var$catalog_name, " variable for the ", m,
        " model. Information for the model is provided as follows: ", reg$description,
        ". The model predicts this variable at the following sites: ",
        paste(sites, collapse = ", "), ". ", ctx$spec$model_note
      ),
      datetime = stac_datetime(dates$last_reference),
      updated = stac_datetime(dplyr::coalesce(dates$last_pub, dates$last_reference)),
      start_datetime = stac_datetime(dates$first),
      end_datetime = stac_datetime(dates$last),
      providers = list(
        c(producer, list(roles = list("producer", "processor", "licensor"))),
        list(url = host$url, name = host$name, roles = list("host"))
      ),
      license = "CC0-1.0",
      keywords = as.list(c(ctx$spec$keyword, cfg$project_id, group, m, var$long_name,
                           var$variable, var$label, var$duration, sites)),
      `table:columns` = ctx$columns
    ),
    collection = ctx$kind,
    links = list(
      list(rel = "collection", href = "../collection.json", type = "application/json",
           title = var$catalog_name),
      list(rel = "root", href = paste0(strrep("../", 3 + length(group)), "catalog.json"),
           type = "application/json",
           title = "Forecast Catalog"),
      list(rel = "parent", href = "../collection.json", type = "application/json",
           title = var$catalog_name),
      list(rel = "self", href = paste0(m, ".json"), type = "application/json",
           title = "Model Forecast"),
      list(rel = "item", href = code_url, type = "text/html", title = "Link for Model Code"),
      list(rel = "item",
           href = paste0("https://radiantearth.github.io/stac-browser/#/external/",
                         sub("^https://", "", raw_url)),
           type = "text/html", title = "Link for rendered STAC item"),
      list(rel = "item", href = raw_url, type = "text/html", title = "Link for raw JSON file")
    ),
    assets = list(
      "1" = list(
        type = "application/json", title = "Model Metadata", href = metadata_url,
        description = paste0(
          "Use `jsonlite::fromJSON()` to download the model metadata JSON file. This R code ",
          "will return metadata provided during the model registration.\n\n### R\n\n```{r}\n",
          "# Use code below\n\nmodel_metadata <- jsonlite::fromJSON(\"", metadata_url, "\")\n```"
        )
      ),
      "2" = list(type = "text/html", title = "Link for Model Code", href = code_url,
                 description = "The link to the model code provided by the model submission team"),
      "3" = list(type = "text/plain", title = "Model Sites",
                 href = config_get(cfg, "sites", "metadata_url", default = cc$site_metadata_url),
                 description = paste(sites, collapse = ", ")),
      "4" = list(
        type = "application/x-parquet",
        title = paste("Database Access for", title),
        href = data_uri,
        description = paste0(
          "Use `R` or `Python` code for remote access to the database. This code will return ",
          "results for this variable and model combination.\n\n### R\n\n```{r}\n",
          "# Use code below\n\nall_results <- arrow::open_dataset(\"", data_uri, "\")\n",
          "df <- all_results |> dplyr::collect()\n```\n\n",
          "You can use dplyr operations before calling `dplyr::collect()` to `summarise`, ",
          "`select` columns, and/or `filter` rows prior to pulling the data into a local ",
          "`data.frame`. Reducing the data that is pulled locally will speed up the data ",
          "download speed and reduce your memory usage.\n\n### Python\n\n```{python}\n",
          "# Use code below\nimport ibis\ncon = ibis.duckdb.connect()\n",
          "con.raw_sql(\"CREATE OR REPLACE SECRET secret (TYPE S3, ENDPOINT '", endpoint,
          "', URL_STYLE 'path'", region_arg, ")\")\n",
          "df = con.read_parquet(\"", s3_path, "/**\")\n```"
        )
      )
    )
  )
}

#' Build the root catalog, NOAA, sites and targets collections
#'
#' @inheritParams config_get
#' @param out_dir Root of the catalog.
#' @param sites Site metadata from [read_sites()].
#' @param targets Output of [targets_summary()].
#' @return The path written, invisibly.
#' @export
build_root_catalog <- function(cfg, out_dir) {
  cc <- cfg$catalog_config
  child <- function(title, key, default) {
    stac_link("child", paste0(catalog_subdir(cfg, key, default), "/collection.json"), title = title)
  }
  catalog <- list(
    type = "Catalog",
    id = paste0(cfg$project_id, "-stac"),
    title = paste(cfg$challenge_long_name, "Catalog"),
    description = paste0("A STAC (Spatiotemporal Asset Catalog) describing forecasts and ",
                         "forecast scores for the ", cfg$project_id, " Forecasting Challenge"),
    stac_version = "1.0.0",
    links = purrr::compact(list(
      stac_link("self", "catalog.json"),
      stac_link("root", "catalog.json"),
      child("Forecasts", "forecast_path", "forecasts"),
      child("Scores", "scores_path", "scores"),
      if (!is.null(cfg$noaa_forecasts)) child("NOAA Forecasts", "noaa_path", "noaa_forecasts"),
      child("Targets", "targets_path", "targets"),
      child("Forecast Summaries", "summaries_path", "summaries"),
      child("Sites", "site_path", "sites"),
      stac_link("parent", cc$parent_catalog_url)
    ))
  )
  write_stac(catalog, file.path(out_dir, "catalog.json"))
}

#' @rdname build_root_catalog
#' @export
build_noaa_collection <- function(cfg, sites, out_dir) {
  cc <- cfg$catalog_config
  noaa <- config_get(cfg, "noaa_forecasts")
  products <- unlist(noaa$noaa_forecast_groups)
  paths <- unlist(noaa$noaa_forecast_group_paths)
  root <- file.path(out_dir, catalog_subdir(cfg, "noaa_path", "noaa_forecasts"))
  fs <- arrow_bucket(cfg, "noaa_forecast_bucket", anonymous = TRUE)
  schemas <- purrr::map(rlang::set_names(paths), function(p) {
    # Reads only the file's footer, not its data.
    reader <- arrow::ParquetFileReader$create(fs$OpenInputFile(first_parquet_file(fs, p)))
    stac_columns(arrow_schema(reader$GetSchema()), column_descriptions("noaa"))
  })
  start <- as.Date(noaa$start_date %||% "2020-09-24")
  end <- Sys.Date()
  description <- paste(
    "The catalog contains NOAA forecasts used for the", paste0(cfg$challenge_long_name, "."),
    "The forecasts are the raw forecasts that include all ensemble members (if a forecast",
    "represents uncertainty using an ensemble). You can access the forecasts at the top",
    "level of each product, where all dates that forecasts were produced",
    "(reference_datetime) and sites are available. The code to access the data is",
    "provided as an asset."
  )
  thumbnail <- thumbnail_asset(cc$noaa_thumbnail, cc$noaa_thumbnail_title)
  bbox <- stac_bbox(sites)

  purrr::walk2(products, paths, function(product, path) {
    collection <- stac_collection(
      id = product, title = product, description = description,
      extensions = c("scientific", "item_assets", "table"),
      links = stac_standard_links(cfg, parent = "../collection.json", root = "../../catalog.json"),
      bbox = bbox, start = start, end = end, columns = schemas[[path]],
      assets = purrr::compact(list(
        data = parquet_asset(public_s3_uri(cfg, "noaa_forecast_bucket", path),
                             paste("the", product, "NOAA forecasts")),
        thumbnail = thumbnail
      ))
    )
    write_stac(collection, file.path(root, product, "collection.json"))
  })

  # The top level shows the stage 2 columns: hourly forecasts, the product
  # most participants use.
  top_schema <- schemas[[if ("stage2" %in% paths) "stage2" else paths[1]]]
  collection <- stac_collection(
    id = "noaa-forecasts", title = "NOAA-Forecasts", description = description,
    links = c(
      purrr::map(products, function(p) {
        stac_link("child", paste0(p, "/collection.json"), title = p)
      }),
      stac_standard_links(cfg, parent = "../catalog.json", root = "../catalog.json")
    ),
    bbox = bbox, start = start, end = end, columns = top_schema,
    assets = purrr::compact(list(
      data = parquet_asset(public_s3_uri(cfg, "noaa_forecast_bucket", paths[1]),
                           "NOAA forecasts; change the folder to choose a product"),
      thumbnail = thumbnail
    ))
  )
  write_stac(collection, file.path(root, "collection.json"))
}

# The newest parquet file under `path`: descends through the last folder at
# each level, so only a few small listings are needed.
first_parquet_file <- function(fs, path) {
  for (depth in 1:10) {
    info <- fs$GetFileInfo(arrow::FileSelector$create(path, recursive = FALSE))
    listing <- tibble::tibble(
      path = purrr::map_chr(info, function(x) x$path),
      type = purrr::map_int(info, function(x) as.integer(x$type))
    ) |>
      dplyr::arrange(.data$path)
    files <- listing$path[listing$type == as.integer(arrow::FileType$File) &
                            grepl("\\.parquet$", listing$path)]
    if (length(files) > 0) return(files[length(files)])
    dirs <- listing$path[listing$type == as.integer(arrow::FileType$Directory)]
    if (length(dirs) == 0) break
    path <- dirs[length(dirs)]
  }
  cli::cli_abort("No parquet file found under {.path {path}}.")
}

#' Date range and columns of the published targets
#'
#' Reads only the `datetime` column of every group's targets file, and the
#' first rows of one file for its column types.
#'
#' @inheritParams config_get
#' @return A list with `start`, `end` and `schema` (from the first file).
#' @export
targets_summary <- function(cfg) {
  files <- targets_files(cfg)
  datetimes <- read_targets_data(files, "datetime")$datetime
  sample <- utils::head(read_targets_data(files[1]), 1000)
  list(start = min(datetimes, na.rm = TRUE), end = max(datetimes, na.rm = TRUE),
       schema = r_schema(sample))
}

#' @rdname build_root_catalog
#' @export
build_sites_collection <- function(cfg, targets, out_dir) {
  cc <- cfg$catalog_config
  url <- config_get(cfg, "sites", "metadata_url", default = cc$site_metadata_url)
  site_df <- readr::read_csv(url, show_col_types = FALSE, progress = FALSE)
  descriptions <- character()
  if (!is.null(cc$site_columns_file) && file.exists(cc$site_columns_file)) {
    d <- readr::read_csv(cc$site_columns_file, show_col_types = FALSE, progress = FALSE)
    descriptions <- rlang::set_names(d$description, d$column)
  }
  collection <- stac_collection(
    id = "sites", title = "Site Metadata",
    description = paste("The catalog contains site metadata for the", cfg$challenge_long_name),
    extensions = c("scientific", "item_assets", "table"),
    links = stac_standard_links(cfg, parent = "../catalog.json", root = "../catalog.json"),
    bbox = config_bbox(cfg), start = targets$start, end = targets$end,
    columns = stac_columns(r_schema(site_df), descriptions),
    assets = purrr::compact(list(
      data = csv_asset(url, "Site Metadata Access"),
      thumbnail = thumbnail_asset(cc$site_thumbnail, cc$site_thumbnail_title)
    ))
  )
  write_stac(collection, file.path(out_dir, catalog_subdir(cfg, "site_path", "sites"),
                                   "collection.json"))
}

#' @rdname build_root_catalog
#' @export
build_targets_collection <- function(cfg, targets, out_dir) {
  cc <- cfg$catalog_config
  groups <- names(cfg$target_groups)
  groups <- groups[!purrr::map_lgl(groups, \(g) is.null(targets_url(cfg, g)))]
  # The native parquet first, then the CSV copy of the same rows.
  assets <- c(
    list(thumbnail = thumbnail_asset(cc$targets_thumbnail, cc$targets_thumbnail_title)),
    purrr::map(rlang::set_names(groups), function(g) {
      parquet_file_asset(targets_url(cfg, g, "parquet"), paste(g, "Target Access (parquet)"))
    }),
    purrr::map(rlang::set_names(groups, paste0(groups, "_csv")), function(g) {
      csv_asset(targets_url(cfg, g, "csv"), paste(g, "Target Access (CSV)"))
    })
  )
  collection <- stac_collection(
    id = "targets", title = "Targets",
    description = paste("The targets are observations that can be used to evaluate and",
                        "build forecasts. We provide the code to access different targets",
                        "as an asset."),
    links = stac_standard_links(cfg, parent = "../catalog.json", root = "../catalog.json"),
    bbox = config_bbox(cfg), start = targets$start, end = targets$end,
    columns = stac_columns(targets$schema, column_descriptions("targets")),
    assets = purrr::compact(assets)
  )
  write_stac(collection, file.path(out_dir, catalog_subdir(cfg, "targets_path", "targets"),
                                   "collection.json"))
}

# The challenge's bounding box: catalog_config$bbox, or else that of all sites.
config_bbox <- function(cfg) {
  b <- cfg$catalog_config$bbox
  if (is.null(b)) return(stac_bbox(read_sites(cfg)))
  as.numeric(c(b$min_lon, b$min_lat, b$max_lon, b$max_lat))
}
