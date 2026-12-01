test_that("a complete challenge config is valid", {
  path <- test_path("fixtures", "full_config.yaml")
  cfg <- read_config(path)
  expect_equal(nrow(config_problems(cfg)), 0)
  expect_equal(cfg$project_id, "neon4cast")
})

test_that("read_config() honours CHALLENGE_CONFIG", {
  withr::local_envvar(CHALLENGE_CONFIG = test_path("fixtures", "minimal_config.yaml"))
  expect_equal(read_config()$project_id, "testcast")
})

test_that("read_config() explains a missing file", {
  expect_error(read_config("no-such-file.yaml"), "does not exist")
})

test_that("defaults fill gaps but never override the file", {
  cfg <- test_config()
  # Not in the fixture: comes from config_defaults().
  expect_equal(cfg$credentials$main$key_env, "S3_ACCESS_KEY_ID")
  # In the fixture: the file wins.
  expect_equal(cfg$scratch$bucket, "scratch-bucket/tmp")
})

test_that("a missing required key is an error", {
  cfg <- yaml::read_yaml(test_path("fixtures", "minimal_config.yaml"))
  cfg$forecasts_bucket <- NULL
  expect_error(read_config(write_config(cfg)), "forecasts_bucket")
})

test_that("arrays of different lengths are an error", {
  cfg <- yaml::read_yaml(test_path("fixtures", "minimal_config.yaml"))
  cfg$target_groups$Lakes$max_horizon <- list(35)
  problems <- config_problems(cfg)
  expect_equal(problems$severity, "error")
  expect_match(problems$message, "same length")
})

test_that("bad durations and horizons are errors", {
  cfg <- yaml::read_yaml(test_path("fixtures", "minimal_config.yaml"))
  cfg$target_groups$Lakes$duration <- list("P1D", "daily")
  cfg$target_groups$Lakes$max_horizon <- list(35, -1)
  problems <- config_problems(cfg)
  problems <- problems[problems$severity == "error", ]
  expect_setequal(problems$key, c("target_groups$Lakes$duration",
                                  "target_groups$Lakes$max_horizon"))
  expect_match(problems$message[1], "daily")
})

test_that("a variable/duration pair listed twice is an error", {
  cfg <- yaml::read_yaml(test_path("fixtures", "minimal_config.yaml"))
  cfg$target_groups$Birds$variable <- list("temperature")
  cfg$target_groups$Birds$duration <- list("P1D")
  cfg$target_groups$Birds$group_vars <- list(
    temperature = list(duration = "P1D", max_horizon = 730)
  )
  problems <- config_problems(cfg)
  expect_true(any(grepl("temperature with duration P1D appears more than once",
                        problems$message)))
})

test_that("group_vars that disagree with the arrays give warnings", {
  cfg <- yaml::read_yaml(test_path("fixtures", "minimal_config.yaml"))
  cfg$target_groups$Lakes$group_vars$oxygen$max_horizon <- 30
  cfg$target_groups$Lakes$group_vars$temperature$max_horizon <- NULL
  cfg$target_groups$Lakes$group_vars$chla <- list(duration = "P1D")
  problems <- config_problems(cfg)
  expect_true(all(problems$severity == "warning"))
  expect_equal(nrow(problems), 3)
  # Warnings do not stop read_config().
  expect_warning(read_config(write_config(cfg)), "3 inconsistencies")
})

test_that("length-one lists and scalars in group_vars are equivalent", {
  cfg <- yaml::read_yaml(test_path("fixtures", "minimal_config.yaml"))
  cfg$target_groups$Lakes$group_vars$oxygen$duration <- list("P1D")
  cfg$target_groups$Lakes$group_vars$oxygen$max_horizon <- list(35)
  expect_equal(nrow(config_problems(cfg)), 0)
})

test_that("target_variables() gives one tidy row per variable", {
  vars <- target_variables(test_config())
  expect_named(vars, c("group", "variable", "duration", "max_horizon",
                       "targets_file", "var_doi", "var_citation", "theme"))
  expect_equal(vars$variable, c("temperature", "oxygen", "richness"))
  expect_equal(vars$group, c("Lakes", "Lakes", "Birds"))
  expect_equal(vars$max_horizon, c(35, 35, 730))
  expect_equal(vars$var_doi, c("10.1/x", NA, NA))
  expect_true(is.na(vars$targets_file[3]))
})

test_that("config_get() returns values, defaults, or a named error", {
  cfg <- test_config()
  expect_equal(config_get(cfg, "scratch", "endpoint"), "scratch.example.org")
  expect_null(config_get(cfg, "ci", "docker_image", default = NULL))
  expect_error(config_get(cfg, "ci", "docker_image"), "ci\\$docker_image")
})

test_that("group_config() lists the valid groups when given a bad one", {
  cfg <- test_config()
  expect_equal(group_config(cfg, "Birds")$sites_column, "has_birds")
  expect_error(group_config(cfg, "Fish"), "Lakes")
})

test_that("the catalog branch is checked", {
  cfg <- test_config()
  cfg$github_repo <- "org/challenge"

  # The catalog would fill the code's default branch: a warning, not an error.
  cfg$catalog_config$catalog_repo <- "org/challenge"
  problems <- config_problems(cfg)
  expect_equal(problems$severity[problems$key == "catalog_config$catalog_branch"], "warning")
  # The same when catalog_repo is left out, since it defaults to this repository.
  cfg$catalog_config$catalog_repo <- NULL
  expect_true("catalog_config$catalog_branch" %in% config_problems(cfg)$key)
  cfg$catalog_config$catalog_branch <- "main"
  expect_true("catalog_config$catalog_branch" %in% config_problems(cfg)$key)

  # A branch of its own, or a repository of its own, is fine.
  cfg$catalog_config$catalog_branch <- "catalog"
  expect_false("catalog_config$catalog_branch" %in% config_problems(cfg)$key)
  cfg$catalog_config$catalog_branch <- NULL
  cfg$catalog_config$catalog_repo <- "org/challenge-catalog"
  expect_false("catalog_config$catalog_branch" %in% config_problems(cfg)$key)

  # A branch name must be one.
  cfg$catalog_config$catalog_branch <- "my catalog"
  problems <- config_problems(cfg)
  expect_equal(problems$severity[problems$key == "catalog_config$catalog_branch"], "error")
})

simple_config <- function() {
  list(
    project_id = "testcast", endpoint = "s3.example.org", targets_bucket = "bucket/targets",
    forecasts_bucket = "bucket/forecasts", scores_bucket = "bucket/scores",
    sites = list(metadata_url = "sites.csv"),
    target_groups = list(Lakes = list(
      targets_script = "challenge/targets/lakes.R", theme = "lakes",
      group_vars = list(
        temperature = list(duration = "P1D", max_horizon = 30, long_name = "Water_temperature"),
        chla = list(duration = "P1D", max_horizon = 14))))
  )
}

test_that("a group needs name each variable only once, in group_vars", {
  cfg <- resolve_target_groups(simple_config())
  group <- cfg$target_groups$Lakes
  # The lists are made from group_vars, in its order.
  expect_equal(group$variable, c("temperature", "chla"))
  expect_equal(group$duration, c("P1D", "P1D"))
  expect_equal(group$max_horizon, c(30, 14))
  vars <- target_variables(simple_config())
  expect_equal(vars$variable, c("temperature", "chla"))
  expect_equal(vars$max_horizon, c(30, 14))
  # The files are named from the challenge: parquet in targets_bucket, the CSV in a tree of its own.
  expect_equal(group$targets_parquet_file,
               "https://s3.example.org/bucket/targets/project_id=testcast/duration=P1D/lakes-targets.parquet")
  expect_equal(group$targets_file,
               "https://s3.example.org/bucket/targets-csv/project_id=testcast/duration=P1D/lakes-targets.csv")
  expect_equal(targets_object(cfg, "Lakes"),
               "main/bucket/targets/project_id=testcast/duration=P1D/lakes-targets.parquet")
  expect_equal(nrow(config_problems(simple_config())), 0)
  # Resolving again changes nothing.
  expect_identical(resolve_target_groups(cfg), cfg)
})

test_that("what a group gives is never replaced", {
  cfg <- simple_config()
  cfg$target_groups$Lakes$variable <- c("temperature", "chla")
  cfg$target_groups$Lakes$duration <- c("P1D", "P1D")
  cfg$target_groups$Lakes$max_horizon <- c(30, 14)
  cfg$target_groups$Lakes$targets_file <- "https://s3.example.org/bucket/x/lakes.csv.gz"
  out <- resolve_target_groups(cfg)$target_groups$Lakes
  expect_equal(out$targets_file, "https://s3.example.org/bucket/x/lakes.csv.gz")
  expect_null(out$targets_parquet_file)       # the parquet is then named beside the CSV
  # No script, or several durations: no names are made up.
  none <- simple_config()
  none$target_groups$Lakes$targets_script <- NULL
  expect_null(resolve_target_groups(none)$target_groups$Lakes$targets_file)
  mixed <- simple_config()
  mixed$target_groups$Lakes$group_vars$chla$duration <- "P1W"
  expect_null(resolve_target_groups(mixed)$target_groups$Lakes$targets_file)
})

test_that("a variable without a duration or max_horizon is an error that says where to put it", {
  cfg <- simple_config()
  cfg$target_groups$Lakes$group_vars$chla$max_horizon <- NULL
  p <- config_problems(cfg)
  expect_match(p$message[p$severity == "error"], "group_vars")
})

baseline_config <- function() {
  cfg <- simple_config()
  cfg$target_groups$Lakes$group_vars$temperature$baselines <- list(
    climatology = list(), persistenceRW = list(method = "persistence_rw"))
  cfg$target_groups$Lakes$group_vars$chla$baselines <- list(
    climatology = list(), persistenceRW = list(method = "persistence_rw", transform = "log"))
  cfg
}

test_that("a variable names its baselines in group_vars, and the group's list is made from them", {
  group <- resolve_target_groups(baseline_config())$target_groups$Lakes
  expect_equal(vapply(group$baselines, `[[`, "", "model_id"), c("climatology", "persistenceRW"))
  expect_equal(group$baselines[[1]], list(model_id = "climatology", method = "climatology",
                                          schedule = "daily"))
  # The per-variable transform becomes the method's `transform` by variable; every variable lists
  # the model, so it runs on all of them.
  expect_equal(group$baselines[[2]], list(model_id = "persistenceRW", method = "persistence_rw",
                                          schedule = "daily",
                                          args = list(transform = list(chla = "log"))))
  expect_equal(nrow(config_problems(baseline_config())), 0)
  # A model only some variables list runs on those variables.
  cfg <- baseline_config()
  cfg$target_groups$Lakes$group_vars$temperature$baselines$climatology <- NULL
  one <- resolve_target_groups(cfg)$target_groups$Lakes$baselines[[2]]
  expect_equal(one$model_id, "climatology")
  expect_equal(one$args$variables, "chla")
  # Settings other than transform are the method's: the same for every variable, and given once.
  cfg <- baseline_config()
  for (v in c("temperature", "chla")) {
    cfg$target_groups$Lakes$group_vars[[v]]$baselines$persistenceRW$n_members <- 50
    cfg$target_groups$Lakes$group_vars[[v]]$baselines$persistenceRW$schedule <- "weekly"
  }
  both <- resolve_target_groups(cfg)$target_groups$Lakes$baselines[[2]]
  expect_equal(both$schedule, "weekly")
  expect_equal(both$args$n_members, 50)
  # Nothing is made up for a group without any, and the group's own list is never replaced.
  expect_null(resolve_target_groups(simple_config())$target_groups$Lakes$baselines)
  own <- baseline_config()
  own$target_groups$Lakes$baselines <- list(list(model_id = "x", method = "mean", schedule = "weekly"))
  expect_equal(resolve_target_groups(own)$target_groups$Lakes$baselines[[1]]$model_id, "x")
  expect_match(config_problems(own)$message[config_problems(own)$severity == "warning"], "not used")
  # The group_vars list reaches the code that reads the group's baselines.
  expect_equal(baseline_model_ids(resolve_target_groups(baseline_config())),
               c("climatology", "persistenceRW"))
})

test_that("baselines in group_vars are checked", {
  problems <- function(cfg) {
    p <- config_problems(cfg)
    p$message[p$severity == "error"]
  }
  cfg <- baseline_config()
  cfg$target_groups$Lakes$group_vars$chla$baselines$persistenceRW$method <- "random_walk"
  expect_match(problems(cfg), "differs|unknown method", all = FALSE)
  cfg <- baseline_config()
  cfg$target_groups$Lakes$group_vars$chla$baselines$mystery <- list()
  expect_match(problems(cfg), "unknown method `mystery`")
  cfg <- baseline_config()
  for (v in c("temperature", "chla")) {
    cfg$target_groups$Lakes$group_vars[[v]]$baselines$persistenceRW$schedule <- "hourly"
  }
  expect_match(paste(problems(cfg), collapse = " "), "daily or weekly")
  cfg <- baseline_config()
  cfg$target_groups$Lakes$group_vars$chla$baselines <- list("climatology")
  expect_match(problems(cfg), "map each model_id")
})

test_that("a baseline in the list form runs daily by the method named like it, by default", {
  cfg <- test_config()
  cfg$target_groups$Lakes$baselines <- list(list(model_id = "climatology"),
                                            list(model_id = "rw", method = "persistence_rw",
                                                 schedule = "weekly"))
  group <- resolve_target_groups(cfg)$target_groups$Lakes
  expect_equal(group$baselines[[1]]$schedule, "daily")
  expect_equal(group$baselines[[1]]$method, "climatology")
  expect_equal(group$baselines[[2]]$schedule, "weekly")
  expect_false(any(grepl("schedule", config_problems(cfg)$message)))
})
