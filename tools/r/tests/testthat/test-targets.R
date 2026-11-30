test_that("targets are read from a parquet file, a CSV or a gzipped CSV, and columns can be chosen", {
  skip_if_not_installed("nanoparquet")
  dir <- withr::local_tempdir()
  data <- data.frame(site_id = c("a", "b"), datetime = as.POSIXct(c("2026-01-01", "2026-01-02"), tz = "UTC"),
                     variable = "temperature", observation = c(1.5, NA))
  nanoparquet::write_parquet(data, file.path(dir, "t.parquet"))
  readr::write_csv(data, file.path(dir, "t.csv"))
  readr::write_csv(data, file.path(dir, "t.csv.gz"))
  for (file in c("t.parquet", "t.csv", "t.csv.gz")) {
    out <- read_targets(file.path(dir, file))
    expect_s3_class(out, "tbl_df")
    expect_equal(out$site_id, c("a", "b"), info = file)
    expect_equal(out$observation, c(1.5, NA), info = file)
  }
  expect_named(read_targets(file.path(dir, "t.parquet"), c("site_id", "observation")),
               c("site_id", "observation"))
  expect_true(file.exists(file.path(dir, "t.parquet")))        # a path on this machine is not deleted
})

test_that("the default is the challenge's targets file", {
  skip_if_not_installed("nanoparquet")
  dir <- local_repo()
  nanoparquet::write_parquet(data.frame(site_id = "z"), file.path(dir, "t.parquet"))
  withr::local_envvar(TARGETS_URL = file.path(dir, "t.parquet"))
  expect_equal(read_targets()$site_id, "z")
})

test_that("the signing region comes from the setting, the endpoint, or a default", {
  withr::local_envvar(S3_REGION = NA)
  expect_equal(s3_region("https://s3.us-east-005.backblazeb2.com"), "us-east-005")
  expect_equal(s3_region("https://s3.us-west-2.amazonaws.com"), "us-west-2")
  expect_equal(s3_region("https://sdsc.osn.xsede.org"), "us-east-1")
  withr::local_envvar(S3_REGION = "eu-1")
  expect_equal(s3_region("https://s3.us-east-005.backblazeb2.com"), "eu-1")
})

test_that("a private bucket needs paws.storage, and a parquet file nanoparquet, said plainly", {
  withr::local_envvar(S3_KEY = "k", S3_SECRET = "s")
  local_mocked_bindings(requireNamespace = function(package, ...) FALSE, .package = "base")
  expect_error(read_targets("https://s3.example.org/b/t.csv"), "paws.storage")
  expect_error(read_targets("https://s3.example.org/b/t.parquet"), "nanoparquet")
})
