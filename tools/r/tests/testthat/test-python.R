# The wrappers run `python -m challenge_tools ...`; a stand-in Python records what it was asked.
fake_python <- function(status = 0, out_text = NULL, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  script <- file.path(dir, "fakepython")
  log <- file.path(dir, "args.txt")
  writeLines(c(
    "#!/bin/sh",
    if (identical(Sys.getenv("FAKE_CHECK"), "")) NULL,
    # `-c import challenge_tools` (the check that the package is there) succeeds
    'if [ "$1" = "-c" ]; then exit 0; fi',
    sprintf('echo "$@" > %s', shQuote(log)),
    if (!is.null(out_text)) {
      c('out=""', 'for a in "$@"; do prev="$cur"; cur="$a"; if [ "$prev" != "" ] && [ "$prev" = "OUT" ]; then :; fi; done',
        # the output file is the argument after the sites file: the 5th (-m challenge_tools weather forecast SITES OUT)
        sprintf('printf %%s %s > "$6"', shQuote(out_text)))
    },
    sprintf("exit %d", status)), script)
  Sys.chmod(script, "755")
  list(python = script, args = function() readLines(log))
}

test_that("the checks run the Python command and say whether it passed", {
  fake <- fake_python(0)
  expect_true(check_forecast("forecasts/f.csv.gz", python = fake$python))
  expect_equal(fake$args(), "-m challenge_tools check-forecast forecasts/f.csv.gz")
  expect_true(check_forecast("f.csv", challenge = c("a.yaml", "b.yaml"), python = fake$python))
  expect_match(fake$args(), "--challenge a.yaml --challenge b.yaml", fixed = TRUE)
  expect_true(check_model(offline = TRUE, python = fake$python))
  expect_equal(fake$args(), "-m challenge_tools check-model challenge-model.yaml --offline")
  expect_true(cleanup_forecasts(dry_run = TRUE, keep = 2, python = fake$python))
  expect_equal(fake$args(), "-m challenge_tools cleanup --dry-run --keep 2 --keep-days 0")
  failing <- fake_python(1)
  expect_false(check_forecast("f.csv", python = failing$python))
})

test_that("a Python without the package is explained", {
  expect_error(tools_python(python = "false"), "does not have the challenge-tools package")
})

test_that("the weather is read back from the CSV the command writes", {
  fake <- fake_python(0, out_text = "site_id,init_date,ensemble_member,date,temperature_2m\na,2026-11-28,0,2026-11-29,5.5\n")
  sites <- data.frame(site_id = "a", latitude = 37.3, longitude = -79.8, other = 1)
  out <- weather_forecast(sites, as.Date("2026-11-28"), horizon = 5, python = fake$python)
  expect_equal(out$temperature_2m, 5.5)
  expect_match(fake$args(), "weather forecast", fixed = TRUE)
  expect_match(fake$args(), "--date 2026-11-28 --horizon 5 --max-back 3 --variables temperature_2m", fixed = TRUE)
})

test_that("a run that is not complete yet is a condition to try again later", {
  fake <- fake_python(75)
  sites <- data.frame(site_id = "a", latitude = 1, longitude = 1)
  expect_error(weather_forecast(sites, as.Date("2026-11-28"), max_back = 0, python = fake$python),
               class = "challengetools_not_ready")
  failing <- fake_python(2)
  expect_error(weather_history(sites, as.Date("2026-11-28"), python = failing$python), "failed")
})

test_that("submit_forecast() runs challenge submit with the challenge and dry run", {
  fake <- fake_python(0)
  expect_true(submit_forecast("forecasts/f.parquet", challenge = "c.yaml", dry_run = TRUE,
                              python = fake$python))
  expect_equal(fake$args(),
               "-m challenge_tools submit forecasts/f.parquet --challenge c.yaml --dry-run")
  failing <- fake_python(1)
  expect_false(submit_forecast("f.csv", python = failing$python))
})

# A stand-in Python that writes `text` to the file named after --out and records its arguments.
fake_python_out <- function(text, status = 0, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  script <- file.path(dir, "fakepython")
  log <- file.path(dir, "args.txt")
  writeLines(c(
    "#!/bin/sh",
    'if [ "$1" = "-c" ]; then exit 0; fi',
    sprintf('echo "$@" > %s', shQuote(log)),
    'for a in "$@"; do if [ "$prev" = "--out" ]; then out="$a"; fi; prev="$a"; done',
    sprintf('printf %%s %s > "$out"', shQuote(text)),
    sprintf("exit %d", status)), script)
  Sys.chmod(script, "755")
  list(python = script, args = function() readLines(log))
}

test_that("scoring runs the Python command and reads the scores back", {
  fake <- fake_python_out("model_id,crps,logs\nm,0.5,1.2\n")
  scores <- score_forecast(c("a.csv", "b.csv"), targets = "t.csv", reference = "clim",
                           by_horizon = TRUE, python = fake$python)
  expect_equal(scores$crps, 0.5)
  expect_match(fake$args(), "-m challenge_tools score a.csv b.csv --targets t.csv --reference clim --by-horizon --out ",
               fixed = TRUE)
  expect_error(score_forecast("a.csv", python = fake_python_out("x", status = 1)$python), "failed")
})

test_that("published results are asked for with the filters and read from parquet", {
  skip_if_not_installed("nanoparquet")
  dir <- withr::local_tempdir()
  nanoparquet::write_parquet(data.frame(model_id = "m", crps = 0.5), file.path(dir, "r.parquet"))
  fake <- fake_python(0)
  # The stand-in writes nothing: a missing file is an error.
  expect_error(read_scores(variable = "temperature", python = fake$python), "failed")
  expect_match(fake$args(), "read-results scores --variable temperature", fixed = TRUE)
  expect_match(fake$args(), "--out ", fixed = TRUE)
  # With a stand-in that copies a parquet file to --out, the rows come back.
  script <- file.path(dir, "copypython")
  writeLines(c("#!/bin/sh", 'if [ "$1" = "-c" ]; then exit 0; fi',
               'for a in "$@"; do if [ "$prev" = "--out" ]; then out="$a"; fi; prev="$a"; done',
               sprintf('cp %s "$out"', shQuote(file.path(dir, "r.parquet")))), script)
  Sys.chmod(script, "755")
  scores <- read_forecasts(model_id = c("a", "b"), start = as.Date("2026-01-01"), python = script)
  expect_equal(scores$crps, 0.5)
})

test_that("reforecasts are got and scored through the Python command", {
  fake <- fake_python_out("model_id,crps,logs\nm,0.5,1.2\n")
  scores <- reforecast_score("s1", c("a.csv"), reference = "clim", python = fake$python)
  expect_equal(scores$crps, 0.5)
  expect_match(fake$args(), "-m challenge_tools reforecast score s1 a.csv --reference clim --out ", fixed = TRUE)
  skip_if_not_installed("nanoparquet")
  dir <- withr::local_tempdir()
  folder <- file.path(dir, "s1", "2024-02-01")
  dir.create(folder, recursive = TRUE)
  nanoparquet::write_parquet(data.frame(observation = 1), file.path(folder, "train.parquet"))
  got <- reforecast_get("s1", "2024-02-01", out = dir, python = fake_python(0)$python)
  expect_named(got, "train")
})

test_that("a reforecast is submitted with --reforecast", {
  fake <- fake_python(0)
  expect_true(submit_forecast("f.parquet", reforecast = "s1", dry_run = TRUE, python = fake$python))
  expect_equal(fake$args(), "-m challenge_tools submit f.parquet --dry-run --reforecast s1")
})
