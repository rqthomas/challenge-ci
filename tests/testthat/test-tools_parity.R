# The submitter tools (tools/python and tools/r) find a challenge's addresses with their own code;
# tools/fixtures/settings_cases.yaml holds cases all of them, and the engine, must agree on.
shared_cases <- test_path("..", "..", "tools", "fixtures", "settings_cases.yaml")

test_that("the engine finds the addresses the submitter tools expect", {
  skip_if_not(file.exists(shared_cases), "tools/ is not in the built package")
  for (case in yaml::read_yaml(shared_cases)) {
    if (identical(case$engine, FALSE)) next
    path <- withr::local_tempfile(fileext = ".yaml")
    writeLines(case$config, path)
    cfg <- read_config(path, validate = FALSE)       # the cases hold only what the addresses need
    wanted <- tolower(case$settings$theme)
    group <- names(Filter(function(g) tolower(g$theme %||% "") == wanted, cfg$target_groups))
    if (length(group) == 0) group <- names(cfg$target_groups)[tolower(names(cfg$target_groups)) == wanted]
    expect_length(group, 1)
    expect_equal(targets_url(cfg, group, "parquet"), case$expect$targets_url, info = case$name)
    expect_equal(bucket_uri(cfg, "forecasts_bucket", "submission_results", scheme = "https"),
                 case$expect$results_url, info = case$name)
  }
})
