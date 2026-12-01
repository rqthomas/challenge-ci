# Themes are optional labels; a target group is the unit that makes a targets file.

themed_config <- function() {
  cfg <- test_config()
  # Lakes keeps its group theme `lakes`; Birds' variable gets a theme of its own.
  cfg$target_groups$Birds$group_vars$richness$theme <- "animals"
  cfg$themes <- list(animals = list(title = "Animals", thumbnail_link = "https://example.org/a.jpg"))
  cfg
}

no_theme_config <- function() {
  cfg <- test_config()
  cfg$target_groups$Lakes$theme <- NULL
  cfg
}

test_that("a variable takes its own theme, else its group's, titled as before for a group", {
  vars <- target_variables(themed_config())
  expect_equal(vars$theme, c("lakes", "lakes", "animals"))
  themes <- variable_themes(themed_config())
  expect_equal(themes$theme, c("lakes", "animals"))
  expect_equal(themes$title, c("Lakes", "Animals"))       # a group's own theme: the group's name
  expect_equal(themes$group, c("Lakes", NA))
  expect_equal(themes$thumbnail_link[2], "https://example.org/a.jpg")
})

test_that("in a challenge with themes, a group without one is its own theme", {
  vars <- target_variables(test_config())                 # Birds has no theme
  expect_equal(vars$theme, c("lakes", "lakes", "birds"))
  expect_equal(variable_themes(test_config())$title, c("Lakes", "Birds"))
})

test_that("a challenge without themes has none", {
  expect_true(all(is.na(target_variables(no_theme_config())$theme)))
  expect_equal(nrow(variable_themes(no_theme_config())), 0)
})

test_that("variables at the top level are one group, with every site", {
  path <- withr::local_tempfile(fileext = ".yaml")
  writeLines(c(
    "project_id: onecast", "endpoint: s3.example.org", "targets_bucket: b/targets",
    "forecasts_bucket: b/forecasts", "scores_bucket: b/scores", "summaries_bucket: b/forecasts",
    "submissions_bucket: b/sub", "submissions_endpoint: s3.example.org",
    "archive_bucket: b/archive", "model_metadata_bucket: b/meta",
    paste0("sites: {metadata_url: '", normalizePath(test_path("fixtures", "sites.csv")), "'}"),
    "targets_script: challenge/targets/all.R", "focal_sites: [AAAA]",
    "variables:", "  temperature: {duration: P1D, max_horizon: 30}",
    "  oxygen: {duration: P1D, max_horizon: 30}"
  ), path)
  cfg <- read_config(path, validate = FALSE)
  expect_equal(names(cfg$target_groups), "targets")
  vars <- target_variables(cfg)
  expect_equal(vars$variable, c("temperature", "oxygen"))
  expect_true(all(is.na(vars$theme)))
  expect_equal(unlist(cfg$target_groups$targets$focal_sites), "AAAA")
  expect_equal(nrow(read_sites(cfg, "targets")), nrow(read_sites(cfg)))   # no membership column
  expect_equal(find_target_group(cfg), "targets")
  expect_match(targets_url(cfg, "targets", "parquet"), "duration=P1D/targets-targets.parquet")
})

test_that("a config with neither groups nor variables says so", {
  cfg <- test_config()
  cfg$target_groups <- NULL
  expect_match(config_problems(cfg)$message, "has no variables", all = FALSE)
})

test_that("find_target_group() follows group, theme, variable, then the only group", {
  cfg <- test_config()
  expect_equal(find_target_group(cfg, group = "birds"), "Birds")
  expect_equal(find_target_group(cfg, theme = "lakes"), "Lakes")
  expect_equal(find_target_group(cfg, variable = "Richness"), "Birds")
  expect_error(find_target_group(cfg), "2 target groups")
  expect_error(find_target_group(cfg, variable = "nope"), "no target group with the variable")
})

test_that("the dashboard lists themes and each variable's theme", {
  cfg <- themed_config()
  meta <- dashboard_meta(cfg, dashboard_variables(cfg, metadata = tibble::tibble(
    variable = c("temperature", "oxygen", "richness"), duration = c("P1D", "P1D", "P1W"),
    long_name = c("T", "O", "R"), description = "d")),
    baselines = tibble::tibble(variable = character(), duration = character(),
                               baseline_model = character()),
    stats = list(), now = as.POSIXct("2024-03-10", tz = "UTC"))
  expect_equal(vapply(meta$themes, `[[`, "", "title"), c("Lakes", "Animals"))
  titles <- vapply(meta$variables, function(v) v$theme_title %||% "", "")
  expect_equal(titles, c("Lakes", "Lakes", "Animals"))
  plain <- dashboard_meta(no_theme_config(), dashboard_variables(no_theme_config(),
    metadata = tibble::tibble(variable = c("temperature", "oxygen", "richness"),
                              duration = c("P1D", "P1D", "P1W"), long_name = "x",
                              description = "d")),
    baselines = tibble::tibble(variable = character(), duration = character(),
                               baseline_model = character()),
    stats = list(), now = as.POSIXct("2024-03-10", tz = "UTC"))
  expect_length(plain$themes, 0)
  expect_true(all(vapply(plain$variables, function(v) is.null(v$theme_title), TRUE)))
})
