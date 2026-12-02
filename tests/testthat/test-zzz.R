test_that("loading the package picks duckdb's temporary home unless the user chose one", {
  withr::local_envvar(DUCKDB_R_HOME = NA)
  withr::local_options(duckdb.home = NULL)
  .onLoad("", "challengeci")
  expect_match(getOption("duckdb.home"), "duckdb$")

  options(duckdb.home = "/chosen")
  .onLoad("", "challengeci")
  expect_equal(getOption("duckdb.home"), "/chosen")

  options(duckdb.home = NULL)
  withr::local_envvar(DUCKDB_R_HOME = "/from-env")
  .onLoad("", "challengeci")
  expect_null(getOption("duckdb.home"))
})
