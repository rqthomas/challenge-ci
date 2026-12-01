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
