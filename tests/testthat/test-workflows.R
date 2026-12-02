# The trigger templates in inst/workflows are valid, and the pipeline runs the
# stages in the order that makes the dashboard see a day's forecasts.

read_workflow <- function(path) suppressWarnings(yaml::read_yaml(path))
# YAML's `on` key can be read as the logical TRUE.
triggers <- function(wf) wf[["on"]] %||% wf[["TRUE"]]

workflows_dir <- function(...) {
  path <- test_path("..", "..", ...)
  skip_if_not(dir.exists(path), "not running inside the repository")
  path
}

test_that("every trigger template is valid YAML and calls an engine workflow", {
  dir <- workflows_dir("inst", "workflows")
  for (f in list.files(dir, "\\.ya?ml$", full.names = TRUE)) {
    wf <- read_workflow(f)
    expect_true(!is.null(triggers(wf)), info = f)
    uses <- unlist(lapply(wf$jobs, function(j) j$uses))
    # Every job that calls a reusable workflow calls the engine's, at @main (the
    # release workflow rewrites that to the tag).
    expect_true(all(grepl("^eco4cast/challenge-ci/\\.github/(workflows/_[a-z0-9_-]+\\.yaml)@main$", uses)),
                info = f)
  }
})

# The jobs that must finish before `job`, directly or not.
ancestors <- function(jobs, job) {
  needs <- as.character(unlist(jobs[[job]]$needs))
  unique(c(needs, unlist(lapply(needs, function(n) ancestors(jobs, n)))))
}

test_that("the pipeline runs the stages in order, and a failure does not stop the rest", {
  wf <- read_workflow(file.path(workflows_dir("inst", "workflows"), "pipeline.yaml"))
  jobs <- wf$jobs
  stage_of <- function(job) sub("^.*/_([a-z0-9_-]+)\\.yaml@main$", "\\1", jobs[[job]]$uses)
  by_stage <- function(stage) names(jobs)[vapply(names(jobs), function(j) {
    !is.null(jobs[[j]]$uses) && identical(stage_of(j), stage)
  }, logical(1))]
  one <- function(stage) {
    found <- by_stage(stage)
    expect_length(found, if (stage == "baselines") 2 else 1)
    found
  }
  expect_setequal(c(by_stage("targets"), by_stage("baselines"), by_stage("submissions"),
                    by_stage("bundling"), by_stage("scoring"), by_stage("dashboard"),
                    by_stage("catalog")), setdiff(names(jobs), "calendar"))

  before <- function(first, second) {
    for (b in one(second)) for (a in one(first)) expect_true(a %in% ancestors(jobs, b), info = paste(a, "before", b))
  }
  before("targets", "baselines")
  before("baselines", "submissions")
  before("submissions", "bundling")
  before("bundling", "scoring")
  before("scoring", "dashboard")
  before("scoring", "catalog")
  # The weekly baselines are made before the day's submissions are read, only on Sunday.
  expect_true("baselines_weekly" %in% ancestors(jobs, "submissions"))
  expect_match(jobs$baselines_weekly$`if`, "sunday == 'true'", fixed = TRUE)
  expect_equal(jobs$baselines_weekly$with$schedule, "weekly")
  expect_equal(jobs$baselines$with$schedule, "daily")

  # Every stage after the first runs unless the run was cancelled, so one failing stage
  # (one bad repository, say) still leaves a dashboard built from what exists.
  for (job in setdiff(names(jobs), c("calendar", "targets"))) {
    expect_match(jobs[[job]]$`if`, "!cancelled()", fixed = TRUE, info = job)
  }
})

test_that("the pipeline passes only inputs its stages declare, and its cron avoids the hour", {
  dir <- workflows_dir("inst", "workflows")
  wf <- read_workflow(file.path(dir, "pipeline.yaml"))
  engine <- workflows_dir(".github", "workflows")
  for (job in names(wf$jobs)) {
    j <- wf$jobs[[job]]
    if (is.null(j$uses)) next
    called <- read_workflow(file.path(engine, sub("^.*/(_[a-z0-9_-]+\\.yaml)@main$", "\\1", j$uses)))
    declared <- names(triggers(called)$workflow_call$inputs)
    expect_true(all(names(j$with) %in% declared), info = job)
    # Secrets by name, not `inherit`, which reaches only the caller's own organization.
    expect_setequal(names(j$secrets),
                    setdiff(names(triggers(called)$workflow_call$secrets), "CHALLENGE_SECRETS"))
  }
  cron <- triggers(wf)$schedule[[1]]$cron
  expect_length(cron, 1)
  # Not on the hour: GitHub says the start of every hour is a high-load time.
  expect_false(startsWith(cron, "0 "))
  expect_equal(wf$permissions$contents, "write")
  expect_false(wf$concurrency$`cancel-in-progress`)
})

test_that("submissions run every four hours, in the pipeline's concurrency group", {
  dir <- workflows_dir("inst", "workflows")
  sub <- read_workflow(file.path(dir, "submissions.yaml"))
  pipe <- read_workflow(file.path(dir, "pipeline.yaml"))
  cron <- triggers(sub)$schedule[[1]]$cron
  expect_length(cron, 1)
  fields <- strsplit(cron, " ", fixed = TRUE)[[1]]
  expect_match(fields[1], "^[1-9][0-9]?$")      # a minute, and not 0: the hour is a busy time
  expect_equal(fields[2], "*/4")
  # They update the same record of processed files, so they must not overlap.
  expect_equal(sub$concurrency$group, pipe$concurrency$group)
  expect_false(sub$concurrency$`cancel-in-progress`)
})

test_that("matrix jobs are skipped, not failed, when their list is empty", {
  # GitHub refuses a job whose matrix has no values ("Matrix vector 'group' does not
  # contain any values"), e.g. a challenge with no weekly baselines on a Sunday.
  dir <- workflows_dir(".github", "workflows")
  baselines <- read_workflow(file.path(dir, "_baselines.yaml"))$jobs$baselines
  expect_match(baselines$`if`, "baselines_weekly", fixed = TRUE)
  expect_match(baselines$`if`, "baselines_daily", fixed = TRUE)
  expect_match(baselines$`if`, "!= '[]'", fixed = TRUE)
  targets <- read_workflow(file.path(dir, "_targets.yaml"))$jobs$targets
  expect_match(targets$`if`, "outputs.targets != '[]'", fixed = TRUE)
})

test_that("the config job finds baselines listed by variable in group_vars", {
  # The template lists its baselines under group_vars, with schedule defaulting to
  # daily; a query that read only a group's own `baselines` list found none.
  config <- read_workflow(file.path(workflows_dir(".github", "workflows"), "_config.yaml"))
  script <- paste(unlist(lapply(config$jobs$read$steps, function(s) s$run)), collapse = "\n")
  expect_match(script, ".value.group_vars", fixed = TRUE)
  expect_match(script, '(.value.schedule // \\"daily\\")', fixed = TRUE)
})

test_that("the targets workflow passes the secrets named in the config, and no fixed data key", {
  dir <- workflows_dir(".github", "workflows")
  config <- read_workflow(file.path(dir, "_config.yaml"))
  expect_true("targets_secrets" %in% names(triggers(config)$workflow_call$outputs))
  script <- paste(unlist(lapply(config$jobs$read$steps, function(s) s$run)), collapse = "\n")
  expect_match(script, ".ci.targets_secrets // []", fixed = TRUE)
  expect_match(script, '(.schedule // \\"daily\\") == ', fixed = TRUE)
  job <- read_workflow(file.path(dir, "_targets.yaml"))$jobs$targets
  step <- purrr::detect(job$steps, function(s) identical(s$name, "Pass the challenge's secrets"))
  expect_match(step$run, "challengeci::export_secrets()", fixed = TRUE)
  expect_equal(step$env$ALL_SECRETS, "${{ secrets.CHALLENGE_SECRETS }}")
  expect_null(job$env$EDI_ACCESS_KEY)
  # It runs before the scripts.
  names <- vapply(job$steps, function(s) s$name %||% "", "")
  expect_lt(which(names == "Pass the challenge's secrets"), which(names == "Generate targets"))
})

test_that("every trigger passes, by name, exactly the secrets its engine workflow declares", {
  # `secrets: inherit` passes nothing to a reusable workflow of another organization (a
  # challenge in LTREB-reservoirs calling the engine), so the triggers name each secret,
  # and each engine workflow declares every secret it reads.
  triggers_dir <- workflows_dir("inst", "workflows")
  engine <- workflows_dir(".github", "workflows")
  for (f in list.files(engine, "^_.*[.]yaml$", full.names = TRUE)) {
    text <- paste(readLines(f), collapse = "\n")
    read <- setdiff(unique(regmatches(text, gregexpr("(?<=secrets\\.)[A-Z0-9_]+", text, perl = TRUE))[[1]]),
                    c("GITHUB_TOKEN", "CHALLENGE_SECRETS"))
    declared <- names(triggers(read_workflow(f))$workflow_call$secrets)
    expect_true(all(read %in% declared), info = basename(f))
  }
  for (f in list.files(triggers_dir, "[.]yaml$", full.names = TRUE)) {
    wf <- read_workflow(f)
    for (job in names(wf$jobs)) {
      j <- wf$jobs[[job]]
      if (is.null(j$uses)) next
      expect_false(identical(j$secrets, "inherit"), info = paste(basename(f), job))
      called <- read_workflow(file.path(engine, sub("^.*/(_[a-z0-9_-]+\\.yaml)@main$", "\\1", j$uses)))
      # CHALLENGE_SECRETS is the challenge's own (its data keys): the templates leave it out.
      expect_setequal(names(j$secrets) %||% character(),
                      setdiff(names(triggers(called)$workflow_call$secrets) %||% character(),
                              "CHALLENGE_SECRETS"))
    }
  }
})

test_that("no workflow passes the whole secrets context", {
  # toJSON(secrets) handed to another organization's workflow makes GitHub hold the run for
  # approval (VERA's targets run, 2026-12-01); triggers build CHALLENGE_SECRETS from each secret.
  files <- c(list.files(workflows_dir("inst", "workflows"), "[.]yaml$", full.names = TRUE),
             list.files(workflows_dir(".github", "workflows"), "^_.*[.]yaml$", full.names = TRUE))
  for (f in files) {
    code <- sub("#.*$", "", readLines(f))
    expect_false(any(grepl("toJSON(secrets)", code, fixed = TRUE)), info = basename(f))
  }
})

test_that("the dashboard creates gh-pages on its first publish", {
  job <- read_workflow(file.path(workflows_dir(".github", "workflows"), "_dashboard.yaml"))$jobs
  step <- purrr::detect(unlist(lapply(job, `[[`, "steps"), recursive = FALSE),
                        function(s) identical(s$name, "Publish to gh-pages"))
  expect_match(step$run, "git ls-remote --exit-code --heads origin gh-pages", fixed = TRUE)
  expect_match(step$run, "git checkout --orphan gh-pages", fixed = TRUE)
  expect_match(step$run, "HEAD:gh-pages", fixed = TRUE)
})
