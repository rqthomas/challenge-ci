# The addresses in a challenge's config are checked: a page that is not there is an error,
# a site that cannot be reached or refuses a robot is a warning, a private store is skipped.

url_config <- function() {
  list(
    project_id = "testcast", endpoint = "s3.example.org", public_read = FALSE,
    challenge_url = "https://example.org/challenge/", host_url = "https://example.org/host",
    github_repo = "owner/challenge",
    catalog_config = list(
      about_string = "https://example.org/about", host_url = "https://example.org/old-host",
      citation_doi_link = "https://doi.org/10.1/a",
      citation_text = "A paper. https://doi.org/10.1/a. See also https://example.org/paper.",
      forecasts_thumbnail = "https://example.org/forecasts.png"),
    dashboard = list(registration_form_url = "https://forms.example.org/x",
                     example_submission_repo = "owner/example",
                     citations = list("Another https://doi.org/10.2/b.")),
    model_metadata_gsheet = "https://docs.google.com/spreadsheets/d/abc123/edit?usp=sharing",
    target_groups = list(Lakes = list(
      thumbnail_link = "https://example.org/lakes.jpg",
      targets_script = "x.R",
      targets_file = "https://s3.example.org/bucket/targets-csv/lakes.csv",
      targets_parquet_file = "https://s3.example.org/bucket/targets/lakes.parquet"))
  )
}

test_that("the addresses are collected once each, with the settings that give them", {
  urls <- challenge_urls(url_config())
  expect_false(any(grepl("s3.example.org", urls$url)))              # a private store is skipped
  expect_equal(sum(urls$url == "https://doi.org/10.1/a"), 1)
  expect_equal(urls$key[urls$url == "https://doi.org/10.1/a"],
               "catalog_config$citation_doi_link, citations")
  expect_true(all(c("https://example.org/challenge/", "https://github.com/owner/challenge",
                    "https://github.com/owner/example", "https://forms.example.org/x",
                    "https://example.org/lakes.jpg", "https://example.org/forecasts.png",
                    "https://example.org/paper", "https://doi.org/10.2/b") %in% urls$url))
  # The sheet is requested as its CSV export, which is how the engine reads it.
  sheet <- urls[urls$kind == "sheet", ]
  expect_equal(sheet$check, "https://docs.google.com/spreadsheets/d/abc123/export?format=csv")
  # A public store's files are checked, as data.
  public <- url_config()
  public$public_read <- TRUE
  data <- challenge_urls(public)
  expect_equal(sort(data$url[data$kind == "data"]),
               c("https://s3.example.org/bucket/targets-csv/lakes.csv",
                 "https://s3.example.org/bucket/targets/lakes.parquet"))
  # Nothing but strings that are web addresses: a path, a number or nothing is not one.
  expect_equal(nrow(challenge_urls(list(challenge_url = "docs/index.html", sites = list(metadata_url = "sites.csv")))), 0)
})

test_that("answers are classified: not found is an error, an unreachable or fussy site a warning", {
  ok <- function(status) classify_url(list(status = status, final = "x", error = NA))
  expect_null(ok(200))
  expect_null(ok(302))
  expect_equal(ok(404)$severity, "error")
  expect_equal(ok(410)$severity, "error")
  for (status in c(401, 403, 429, 500, 503)) expect_equal(ok(status)$severity, "warning")
  expect_equal(classify_url(list(status = NA, error = "Could not resolve host: nope.example"))$severity, "error")
  expect_equal(classify_url(list(status = NA, error = "Timeout was reached"))$severity, "warning")
  # A file in a public store may not be published yet.
  expect_equal(classify_url(list(status = 404, final = "x", error = NA), "data")$severity, "warning")
  # A sheet that asks for a login, or is not one, is an error: the engine could not read it.
  expect_equal(classify_url(list(status = 200, final = "https://accounts.google.com/ServiceLogin"), "sheet")$severity, "error")
  expect_equal(classify_url(list(status = 403, final = "x"), "sheet")$severity, "error")
  expect_equal(classify_url(list(status = 400, final = "x"), "sheet")$severity, "error")
  expect_null(classify_url(list(status = 200, final = "https://docs.google.com/export"), "sheet"))
})

test_that("check_challenge_urls() reports what does not resolve, and the setting that names it", {
  root <- withr::local_tempdir()
  yaml::write_yaml(url_config(), file.path(root, "challenge_configuration.yaml"))
  testthat::local_mocked_bindings(
    read_config = function(path, validate = TRUE) yaml::read_yaml(path),
    url_status = function(url, timeout = 15, follow = TRUE) {
      status <- if (grepl("/about$", url)) 404L else if (grepl("doi.org/10.2", url)) 403L else 200L
      list(status = status, final = url, error = NA_character_)
    })
  out <- check_challenge_urls(root)
  expect_equal(out$severity, c("error", "warning"))
  expect_match(out$key[1], "about_string", fixed = TRUE)
  expect_match(out$message[1], "not found (404): https://example.org/about", fixed = TRUE)
  expect_equal(out$key[2], "citations")
  # Everything fine: no rows.
  testthat::local_mocked_bindings(
    url_status = function(url, timeout = 15, follow = TRUE) list(status = 200L, final = url, error = NA))
  expect_equal(nrow(check_challenge_urls(root)), 0)
})

test_that("with no network one warning is given, not an error for every address", {
  root <- withr::local_tempdir()
  yaml::write_yaml(url_config(), file.path(root, "challenge_configuration.yaml"))
  testthat::local_mocked_bindings(
    read_config = function(path, validate = TRUE) yaml::read_yaml(path),
    url_status = function(url, timeout = 15, follow = TRUE) {
      list(status = NA_integer_, final = url, error = "Could not resolve host")
    })
  out <- check_challenge_urls(root)
  expect_equal(out$severity, "warning")
  expect_match(out$message, "no network")
})

test_that("a HEAD that is refused is tried again as a GET", {
  methods <- character()
  httr2::local_mocked_responses(function(req) {
    methods <<- c(methods, req$method)
    httr2::response(status_code = if (req$method == "HEAD") 405L else 200L, url = req$url)
  })
  out <- url_status("https://example.org/x")
  expect_equal(out$status, 200)
  expect_equal(methods, c("HEAD", "GET"))
})
