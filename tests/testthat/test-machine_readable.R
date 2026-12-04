# task.json, forecast.schema.json, croissant.json and llms.txt, made from the config and meta.json.

machine_meta <- function(cfg = dashboard_test_config(), ...) {
  cfg$targets <- list(regular_grid = TRUE, snapshots = list(every = "weekly"))
  cfg$target_groups$Lakes$targets_file <- "https://s3.example.org/test-bucket/challenges/targets/project_id=testcast/duration=P1D/lakes-targets.csv.gz"
  cfg$submissions <- list(repos = list(registry = "r.csv"))
  cfg$dashboard$example_submission_repo <- "https://github.com/org/example"
  # What meta.json holds, read back from JSON as the dashboard build reads it.
  meta <- dashboard_meta(cfg, dashboard_test_variables(cfg), skill_baselines(cfg), list(),
                         utc("2024-06-30"))
  list(cfg = cfg, meta = jsonlite::fromJSON(jsonlite::toJSON(meta, auto_unbox = TRUE, null = "null"),
                                            simplifyVector = FALSE))
}

test_that("task.json says what to forecast, how, where the data are and how it is scored", {
  m <- machine_meta()
  task <- task_json(m$cfg, m$meta)
  expect_equal(task$challenge$id, "testcast")
  ids <- vapply(task$variables, `[[`, "", "id")
  expect_equal(ids, c("temperature_P1D", "oxygen_P1D", "richness_P1W"))
  expect_equal(task$variables[[1]]$max_horizon_days, 35)
  expect_equal(task$variables[[1]]$skill_baseline_model, "climatology")
  expect_equal(vapply(task$sites, `[[`, "", "site_id")[1:2], c("AAAA", "BBBB"))
  expect_true(all(c("model_id", "prediction") %in% unlist(task$forecast$required_columns)))
  expect_equal(task$forecast$deadline$settle_days, 2)
  expect_true(task$forecast$routes$git_repository)
  expect_equal(task$forecast$schema_url, "https://example.org/challenge/data/forecast.schema.json")
  families <- vapply(task$forecast$families, `[[`, "", "family")
  expect_true(all(c("sample", "normal") %in% families))
  expect_equal(unlist(task$forecast$families[[2]]$parameters), c("mu", "sigma"))
  # Quantile forecasts: the level in `parameter`, and the challenge's rules.
  quantile <- Filter(function(f) f$family == "quantile", task$forecast$families)[[1]]
  expect_match(unlist(quantile$parameters), "quantile level")
  expect_equal(task$forecast$quantiles$min_levels, 9)
  expect_equal(unlist(task$forecast$quantiles$required_levels), 0.5)
  # The targets: parquet and csv, the grid and the snapshot pattern the challenge asked for.
  lakes <- task$data$targets[[1]]
  expect_match(lakes$parquet, "lakes-targets.parquet$")
  expect_match(lakes$csv, "lakes-targets.csv.gz$")
  expect_match(lakes$regular_grid, "-grid/")
  expect_match(lakes$snapshots, "pub_date=<YYYY-MM-DD>/lakes-targets.parquet$", fixed = FALSE)
  expect_match(task$data$forecasts$urls[[1]], "project_id=testcast", fixed = TRUE)
  expect_true(task$scoring$lower_is_better)
  expect_match(task$tools$commands[[2]], "challenge score")
})

test_that("task.json leaves out what the challenge does not have", {
  m <- machine_meta()
  m$cfg$targets <- NULL
  task <- task_json(m$cfg, m$meta)
  expect_null(task$data$targets[[1]]$regular_grid)
  expect_null(task$data$targets[[1]]$snapshots)
})

test_that("the forecast schema accepts valid rows and refuses the others", {
  skip_if_not_installed("jsonvalidate")
  m <- machine_meta()
  schema <- forecast_json_schema(m$cfg, m$meta)
  expect_equal(schema$`$schema`, "https://json-schema.org/draft/2020-12/schema")
  json <- jsonlite::toJSON(schema, auto_unbox = TRUE, null = "null")
  validate <- jsonvalidate::json_validator(json, engine = "ajv")
  row <- list(model_id = "m", reference_datetime = "2024-03-01", datetime = "2024-03-02",
              duration = "P1D", site_id = "AAAA", variable = "temperature", family = "normal",
              parameter = "mu", prediction = 10)
  ok <- function(r) validate(jsonlite::toJSON(r, auto_unbox = TRUE))
  expect_true(ok(row))
  expect_true(ok(utils::modifyList(row, list(reference_datetime = "2024-03-01 12:00:00"))))
  expect_false(ok(utils::modifyList(row, list(variable = "salinity"))))          # not a variable
  expect_false(ok(utils::modifyList(row, list(site_id = "ZZZZ"))))               # not a site
  expect_false(ok(utils::modifyList(row, list(duration = "P1W"))))               # not this variable's
  expect_false(ok(utils::modifyList(row, list(family = "weibull"))))
  # A quantile row, its level as text or a number.
  expect_true(ok(utils::modifyList(row, list(family = "quantile", parameter = "0.025"))))
  expect_true(ok(utils::modifyList(row, list(family = "quantile", parameter = 0.025))))
  expect_false(ok(row[setdiff(names(row), "prediction")]))                       # missing column
  expect_false(ok(utils::modifyList(row, list(prediction = "ten"))))
})

test_that("the schema carries the position columns and the refused columns", {
  skip_if_not_installed("jsonvalidate")
  m <- machine_meta()
  m$cfg$key_columns <- c("z", "z_ref")
  m$cfg$rejected_columns <- list(depth_m = "use z and z_ref")
  schema <- forecast_json_schema(m$cfg, m$meta)
  expect_true(all(c("z", "z_ref") %in% names(schema$properties)))
  validate <- jsonvalidate::json_validator(jsonlite::toJSON(schema, auto_unbox = TRUE, null = "null"),
                                           engine = "ajv")
  row <- list(model_id = "m", reference_datetime = "2024-03-01", datetime = "2024-03-02",
              duration = "P1D", site_id = "AAAA", variable = "temperature", family = "sample",
              parameter = 1, prediction = 10, z = 1.5, z_ref = "depth_m")
  ok <- function(r) validate(jsonlite::toJSON(r, auto_unbox = TRUE))
  expect_true(ok(row))
  expect_false(ok(utils::modifyList(row, list(z_ref = "up"))))
  expect_false(ok(c(row, list(depth_m = 1))))
})

test_that("croissant.json describes the targets files and their columns", {
  m <- machine_meta()
  croissant <- croissant_json(m$cfg, m$meta)
  expect_equal(croissant$`@type`, "sc:Dataset")
  expect_equal(croissant$conformsTo, "http://mlcommons.org/croissant/1.0")
  expect_match(croissant$license, "publicdomain/zero")
  expect_equal(croissant$version, "2024.6.30")                  # a semantic version, from the update date
  files <- vapply(croissant$distribution, `[[`, "", "contentUrl")
  expect_true(any(grepl("lakes-targets.parquet$", files)))
  records <- croissant$recordSet[[1]]
  fields <- vapply(records$field, `[[`, "", "name")
  expect_true(all(c("site_id", "datetime", "variable", "observation") %in% fields))
  types <- rlang::set_names(vapply(records$field, `[[`, "", "dataType"), fields)
  expect_equal(types[["observation"]], "sc:Float")
  expect_equal(types[["datetime"]], "sc:DateTime")
})

test_that("llms.txt links the task, the schema, the data and the tools", {
  m <- machine_meta()
  text <- llms_txt(m$cfg, m$meta)
  expect_match(text, "^# Test Challenge")
  for (path in c("data/task.json", "data/forecast.schema.json", "instructions.html", "data/croissant.json")) {
    expect_match(text, paste0("https://example.org/challenge/", path), fixed = TRUE)
  }
  expect_match(text, "https://github.com/org/example", fixed = TRUE)
  expect_match(text, "challenge score", fixed = TRUE)
})

test_that("write_machine_readable() writes the three JSON files", {
  m <- machine_meta()
  out <- withr::local_tempdir()
  write_machine_readable(m$cfg, m$meta, out)
  expect_setequal(list.files(out), c("croissant.json", "forecast.schema.json", "task.json"))
  expect_equal(jsonlite::read_json(file.path(out, "task.json"))$kind, "forecasting-challenge-task")
})
