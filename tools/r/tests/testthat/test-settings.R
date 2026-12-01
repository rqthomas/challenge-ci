shared_cases <- test_path("..", "..", "..", "fixtures", "settings_cases.yaml")

test_that("the addresses match the cases shared with the Python package and the engine", {
  skip_if_not(file.exists(shared_cases), "the shared cases are in the repository, not the built package")
  cases <- yaml::read_yaml(shared_cases)
  for (case in cases) {
    dir <- local_repo(case$config, case$settings)
    for (name in names(case$expect)) {
      expected <- sub("{dir}", dir, case$expect[[name]], fixed = TRUE)
      actual <- challenge_url(name)
      if (!grepl("^[a-z]+://", actual)) {       # /var and /private/var are one folder on macOS
        actual <- normalizePath(actual, mustWork = FALSE)
        expected <- normalizePath(expected, mustWork = FALSE)
      }
      expect_equal(actual, expected, info = paste(case$name, name))
    }
  }
})

test_that("the addresses can be named in challenge.yaml or the environment, which wins", {
  dir <- local_repo()
  settings <- yaml::read_yaml("challenge.yaml")
  settings$targets_url <- "https://x/t.csv"
  yaml::write_yaml(settings, "challenge.yaml")
  expect_equal(challenge_url("targets_url"), "https://x/t.csv")
  withr::local_envvar(TARGETS_URL = "https://env/t.parquet")
  expect_equal(challenge_url("targets_url"), "https://env/t.parquet")
})

test_that("the configuration can be replaced by an environment variable", {
  dir <- local_repo()
  other <- file.path(dir, "other.yaml")
  writeLines(sub("bucket/targets", "other/targets", readLines("challenge_configuration.yaml")), other)
  withr::local_envvar(CHALLENGE_CONFIG = other)
  expect_match(challenge_url("targets_url"), "other/targets", fixed = TRUE)
})

test_that("a missing setting says what to set", {
  dir <- local_repo()
  yaml::write_yaml(list(project_id = "testcast", theme = "lakes"), "challenge.yaml")
  expect_error(challenge_url("targets_url"), "No targets_url: set `config`")
  yaml::write_yaml(list(project_id = "x", theme = "nothing",
                        config = file.path(dir, "challenge_configuration.yaml")), "challenge.yaml")
  expect_error(challenge_url("targets_url"), "no target group with the theme 'nothing'")
  unlink("challenge.yaml")
  expect_error(challenge_settings(), "challenge.yaml not found")
})

test_that("the settings file can be named", {
  withr::local_tempdir() -> dir
  yaml::write_yaml(list(project_id = "p", theme = "t"), file.path(dir, "elsewhere.yaml"))
  withr::local_envvar(CHALLENGE_SETTINGS = file.path(dir, "elsewhere.yaml"))
  expect_equal(challenge_settings()$project_id, "p")
})

test_that("with several groups and no choice it says what to set", {
  config <- list(target_groups = list(Insitu = list(group_vars = list(a = list())),
                                      Met = list(group_vars = list(b = list()))))
  expect_error(target_group(config, list()), "2 target groups .*`group`")
  expect_equal(target_group(config, list(variable = "B"))$name, "Met")
  expect_equal(target_group(config, list(group = "insitu"))$name, "Insitu")
})
