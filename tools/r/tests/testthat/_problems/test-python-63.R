# Extracted from test-python.R:63

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "challengetools", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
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

# test -------------------------------------------------------------------------
fake <- fake_python()
expect_true(submit_forecast("forecasts/f.parquet", challenge = "c.yaml", dry_run = TRUE,
                              python = fake$python))
expect_equal(fake$calls(),
               "-m challenge_tools.cli submit forecasts/f.parquet --challenge c.yaml --dry-run")
