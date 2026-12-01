test_that("export_secrets() passes only the named secrets, multi-line values included", {
  env_file <- withr::local_tempfile()
  secrets <- jsonlite::toJSON(list(EDI_ACCESS_KEY = "abc123", OTHER = "keep-out",
                                   PEM = "line one\nline two"), auto_unbox = TRUE)
  out <- capture.output(
    expect_message(passed <- export_secrets('["EDI_ACCESS_KEY","PEM"]', secrets, env_file),
                   "EDI_ACCESS_KEY")
  )
  # Each value (each line of it) is masked in the logs before it is used.
  expect_setequal(out, c("::add-mask::abc123", "::add-mask::line one", "::add-mask::line two"))
  expect_equal(passed, c("EDI_ACCESS_KEY", "PEM"))
  lines <- readLines(env_file)
  expect_match(lines[1], "^EDI_ACCESS_KEY<<EOF_")
  expect_equal(lines[2], "abc123")
  expect_equal(lines[3], sub("^EDI_ACCESS_KEY<<", "", lines[1]))
  expect_equal(lines[5:6], c("line one", "line two"))
  expect_false(any(grepl("keep-out", lines)))
})

test_that("export_secrets() names a missing secret, never prints a value, and refuses bad names", {
  env_file <- withr::local_tempfile()
  secrets <- jsonlite::toJSON(list(EDI_ACCESS_KEY = "abc123"), auto_unbox = TRUE)
  out <- capture.output(
    expect_warning(export_secrets('["EDI_ACCESS_KEY","NOT_SET"]', secrets, env_file), "NOT_SET"),
    type = "message"
  )
  expect_false(any(grepl("abc123", out)))
  expect_error(export_secrets('["GITHUB_TOKEN"]', secrets, env_file), "secret's name")
  expect_error(export_secrets('["has space"]', secrets, env_file), "secret's name")
  # Nothing to pass: nothing written, and no GITHUB_ENV needed.
  expect_length(export_secrets("[]", secrets, ""), 0)
})

test_that("ci$targets_secrets must be names", {
  cfg <- test_config()
  cfg$ci$targets_secrets <- list("EDI_ACCESS_KEY")
  expect_false(any(config_problems(cfg)$key == "ci$targets_secrets"))
  cfg$ci$targets_secrets <- list("my key value!")
  expect_true(any(config_problems(cfg)$key == "ci$targets_secrets"))
})
