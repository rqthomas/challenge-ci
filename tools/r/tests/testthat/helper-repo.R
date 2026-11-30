# A submitting repository in a temporary folder: challenge.yaml, the challenge's configuration and
# its sites. `config` is the configuration's text.
local_repo <- function(config = NULL, settings = list(project_id = "testcast", theme = "lakes"),
                       env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  config <- config %||% paste(readLines(test_path("fixtures", "config.yaml")), collapse = "\n")
  writeLines(config, file.path(dir, "challenge_configuration.yaml"))
  writeLines("site_id\na", file.path(dir, "sites.csv"))
  yaml::write_yaml(c(settings, list(config = file.path(dir, "challenge_configuration.yaml"))),
                   file.path(dir, "challenge.yaml"))
  withr::local_dir(dir, .local_envir = env)
  withr::local_envvar(c(TARGETS_URL = NA, SITES_URL = NA, RESULTS_URL = NA, CHALLENGE_CONFIG = NA,
                        CHALLENGE_SETTINGS = NA, S3_KEY = NA, S3_SECRET = NA, S3_REGION = NA),
                      .local_envir = env)
  dir
}
