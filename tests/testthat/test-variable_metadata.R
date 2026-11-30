# The variables' long names, descriptions, horizons and latencies come from the config's
# group_vars; a Google Sheet is optional and fills in what the config leaves out.

metadata_config <- function() {
  cfg <- test_config()
  cfg$target_groups$Lakes$group_vars$temperature <- list(
    duration = "P1D", max_horizon = 35, long_name = "Water_temperature",
    description = "Daily mean water temperature (Celsius)", latency = "~ 9 days")
  cfg$target_groups$Lakes$group_vars$oxygen <- list(duration = "P1D", max_horizon = 35)
  cfg$target_groups$Birds$group_vars$richness <- list(
    duration = "P1W", max_horizon = 730, long_name = "Species_richness", description = "Species")
  cfg
}

test_that("the metadata comes from the config, and needs no sheet", {
  testthat::local_mocked_bindings(
    read_google_sheet = function(url) stop("the sheet must not be read"))
  meta <- read_variable_metadata(metadata_config())
  expect_named(meta, c("long_name", "variable", "description", "duration", "horizon", "latency"))
  expect_equal(meta$variable, c("temperature", "oxygen", "richness"))
  expect_equal(meta$long_name, c("Water_temperature", NA, "Species_richness"))
  expect_equal(meta$description[1], "Daily mean water temperature (Celsius)")
  expect_equal(meta$latency, c("~ 9 days", NA, NA))
  # The horizon is the group's max_horizon, in words.
  expect_equal(meta$horizon, c("35 days", "35 days", "2 years"))
  # The dashboard and the catalog use it; a variable without a long name falls back, with a warning.
  expect_warning(vars <- catalog_variables(metadata_config()), "oxygen")
  expect_equal(vars$long_name, c("Water_temperature", "oxygen", "Species_richness"))
})

test_that("horizons are written in days and years", {
  expect_equal(horizon_text(c(1, 30, 365, 730, 35)), c("1 day", "30 days", "1 year", "2 years", "35 days"))
})

sheet_fixture <- function() {
  tibble::tibble(
    `Variable name` = c("Oxygen", "Water temperature", "Other"),
    `"official" targets name` = c("oxygen", "temperature", "other"),
    Description = c("Dissolved oxygen (mg/L)", "From the sheet", "Not ours"),
    duration = "P1D", class = "aquatics", horizon = "40 days", Latency = "~ 3 days")
}

test_that("a sheet fills in what the config leaves out, and the config wins", {
  testthat::local_mocked_bindings(read_google_sheet = function(url) sheet_fixture())
  cfg <- metadata_config()
  cfg$target_metadata_gsheet <- "https://docs.google.com/spreadsheets/d/abc/edit"
  meta <- read_variable_metadata(cfg)
  row <- function(v) as.list(meta[meta$variable == v, ])
  # The config's values win ...
  expect_equal(row("temperature")$long_name, "Water_temperature")
  expect_equal(row("temperature")$description, "Daily mean water temperature (Celsius)")
  expect_equal(row("temperature")$latency, "~ 9 days")
  expect_equal(row("temperature")$horizon, "35 days")
  # ... the sheet fills the rest.
  expect_equal(row("oxygen")$long_name, "Oxygen")
  expect_equal(row("oxygen")$description, "Dissolved oxygen (mg/L)")
  expect_equal(row("oxygen")$latency, "~ 3 days")
  expect_equal(row("oxygen")$class, "aquatics")
  # A variable the challenge does not have is still listed; the catalog joins on its own.
  expect_true("other" %in% meta$variable)
  expect_no_warning(catalog_variables(cfg))
})

test_that("a sheet without the expected columns is an error naming them", {
  testthat::local_mocked_bindings(read_google_sheet = function(url) tibble::tibble(x = 1))
  cfg <- metadata_config()
  cfg$target_metadata_gsheet <- "https://docs.google.com/spreadsheets/d/abc/edit"
  expect_error(read_variable_metadata(cfg), "no column")
})

test_that("group_vars long_name, description and latency must be strings", {
  errors <- function(field, value) {
    cfg <- test_config()
    cfg$target_groups$Lakes$group_vars$temperature[[field]] <- value
    p <- config_problems(cfg)
    p$key[p$severity == "error" & grepl(field, p$key, fixed = TRUE)]
  }
  for (field in c("long_name", "description", "latency")) {
    expect_length(errors(field, "text"), 0)
    expect_length(errors(field, c("a", "b")), 1)
    expect_length(errors(field, 3), 1)
  }
})
