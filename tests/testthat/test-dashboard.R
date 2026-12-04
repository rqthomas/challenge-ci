test_that("dashboard settings have defaults the config can override", {
  s <- dashboard_settings(dashboard_test_config())
  expect_equal(s$n_plot_sites, 2)
  expect_equal(s$leaderboard_max_horizon, 35)
  expect_equal(s$excluded_models$all, "bad")
})

test_that("extra pages from the config reach the navigation", {
  cfg <- dashboard_test_config()
  cfg$dashboard$extra_pages <- list(list(href = "learn-more.qmd"),
                                    list(href = "about.qmd", title = "About us"))
  nav <- dashboard_nav(cfg)
  expect_equal(vapply(nav, `[[`, "", "href")[7:8], c("learn-more.html", "about.html"))
  expect_equal(vapply(nav, `[[`, "", "title")[7:8], c("Learn more", "About us"))
  dir <- withr::local_tempdir()
  # The page's own title is used when the config gives none.
  writeLines(c("---", "title: \"Learn more about us\"", "---", "Text"), file.path(dir, "learn-more.qmd"))
  expect_equal(dashboard_nav(cfg, dir)[[7]]$title, "Learn more about us")
  write_dashboard_shell(cfg, dir, banner = TRUE)
  header <- paste(readLines(file.path(dir, "_header.html")), collapse = "\n")
  expect_match(header, "learn-more.html", fixed = TRUE)
  expect_match(header, "Learn more about us", fixed = TRUE)
  expect_match(header, "Test Challenge", fixed = TRUE)
  expect_match(header, "hub-banner", fixed = TRUE)
  expect_match(paste(readLines(file.path(dir, "_footer.html")), collapse = "\n"),
               "https://github.com/org/challenge", fixed = TRUE)
})

test_that("weekly variables look back a year, others 30 days", {
  expect_equal(dashboard_lookback_days(c("P1D", "PT30M", "P1W", "P1M")), c(30, 30, 365, 365))
})

test_that("plot_sites() takes the first focal sites of each group", {
  sites <- plot_sites(dashboard_test_config())
  expect_equal(unique(sites$site_id), c("BBBB", "AAAA"))
  expect_setequal(sites$variable, c("temperature", "oxygen"))
})

test_that("latest_forecasts() keeps the newest settled forecast at plot sites", {
  skip_if_not_installed("arrow")
  now <- utc("2024-06-10")
  summaries <- tidyr::expand_grid(
    model_id = "m", site_id = c("AAAA", "ZZZZ"), variable = "temperature",
    reference_datetime = utc(c("2024-06-01", "2024-06-05", "2024-06-09")),
    lead = 0:2
  ) |>
    dplyr::mutate(datetime = reference_datetime + lead * 86400, mean = 1,
                  quantile02.5 = 0, quantile97.5 = 2) |>
    dplyr::select(-lead)
  sites <- tibble::tibble(variable = "temperature", site_id = "AAAA")
  out <- latest_forecasts(lazy_table(summaries), sites, now)
  # 2024-06-09 is too recent (less than two days old); horizon 0 is dropped.
  expect_equal(unique(as.Date(out$reference_datetime)), as.Date("2024-06-05"))
  expect_equal(unique(out$site_id), "AAAA")
  expect_equal(nrow(out), 2)
})

test_that("settle_days sets how old the latest forecast must be", {
  skip_if_not_installed("arrow")
  summaries <- tidyr::expand_grid(
    model_id = "m", site_id = "AAAA", variable = "temperature",
    reference_datetime = utc(c("2024-06-01", "2024-06-05", "2024-06-08", "2024-06-09")),
    lead = 0:2
  ) |>
    dplyr::mutate(datetime = reference_datetime + lead * 86400, mean = 1,
                  quantile02.5 = 0, quantile97.5 = 2) |>
    dplyr::select(-lead)
  sites <- tibble::tibble(variable = "temperature", site_id = "AAAA")
  newest <- function(now, days) {
    out <- latest_forecasts(lazy_table(summaries), sites, utc(now), days)
    format(max(as.Date(out$reference_datetime)))
  }
  expect_equal(newest("2024-06-10", 0), "2024-06-09")    # nothing to wait for
  expect_equal(newest("2024-06-10", 2), "2024-06-05")    # the default
  expect_equal(newest("2024-06-10", 6), "2024-06-01")
  # A forecast for reference date D is shown by the first update on day D + settle_days,
  # whatever the hour (an update is never exactly at midnight): D = 8 June, 2 days.
  expect_equal(newest("2024-06-10 03:17:00", 2), "2024-06-08")
  expect_equal(newest("2024-06-09 23:59:00", 2), "2024-06-05")   # the day before: not yet
  expect_equal(newest("2024-06-10 03:17:00", 3), "2024-06-05")   # a longer wait: one day later
  # The default is 2, as before the setting existed.
  expect_equal(dashboard_settings(list())$settle_days, 2)
})

test_that("dashboard$settle_days is a whole number of days and reaches the meta file", {
  cfg <- test_config()
  errors <- function(x) {
    cfg$dashboard$settle_days <- x
    p <- config_problems(cfg)
    p$message[p$severity == "error" & p$key == "dashboard$settle_days"]
  }
  for (ok in list(NULL, 0, 2, 3, 30)) expect_length(errors(ok), 0)
  for (bad in list(-1, 1.5, 31, "two", c(2, 3), NA)) {
    expect_match(errors(bad), "whole number of days", info = deparse(bad))
  }
  cfg <- dashboard_test_config()
  cfg$dashboard$settle_days <- 3
  meta <- dashboard_meta(cfg, dashboard_test_variables(cfg), skill_baselines(cfg),
                         list(), utc("2024-06-30"))
  expect_equal(meta$settle_days, 3)
  cfg$dashboard$settle_days <- NULL
  expect_equal(dashboard_meta(cfg, dashboard_test_variables(cfg), skill_baselines(cfg),
                              list(), utc("2024-06-30"))$settle_days, 2)
})

test_that("latest_forecasts() falls back to the newest forecast for a new challenge", {
  skip_if_not_installed("arrow")
  now <- utc("2024-06-10")
  summaries <- tidyr::expand_grid(
    model_id = "m", site_id = "AAAA", variable = c("temperature", "oxygen"),
    reference_datetime = utc(c("2024-06-09", "2024-06-10")), lead = 1:2
  ) |>
    dplyr::mutate(datetime = reference_datetime + lead * 86400, mean = 1,
                  quantile02.5 = 0, quantile97.5 = 2) |>
    dplyr::select(-lead)
  # Temperature also has an old forecast; oxygen has only recent ones.
  old <- dplyr::filter(summaries, variable == "temperature") |>
    dplyr::mutate(reference_datetime = utc("2024-06-01"), datetime = reference_datetime + 86400)
  summaries <- dplyr::bind_rows(summaries, old)
  sites <- tibble::tibble(variable = c("temperature", "oxygen"), site_id = "AAAA")
  out <- latest_forecasts(lazy_table(summaries), sites, now)
  newest <- dplyr::summarise(out, ref = format(as.Date(max(reference_datetime))), .by = variable)
  expect_equal(newest$ref[newest$variable == "temperature"], "2024-06-01")  # the settled one
  expect_equal(newest$ref[newest$variable == "oxygen"], "2024-06-10")       # nothing older: newest
})

test_that("scored_forecasts() picks the latest forecast old enough to have observations", {
  skip_if_not_installed("arrow")
  now <- utc("2024-06-30")
  scores <- tibble::tibble(
    model_id = "m", site_id = "AAAA", variable = "temperature",
    reference_datetime = utc(c("2024-05-01", "2024-05-25", "2024-06-20")),
    datetime = reference_datetime + 86400, mean = 1, quantile02.5 = 0, quantile97.5 = 2,
    observation = c(1, 1, NA)
  )
  sites <- tibble::tibble(variable = "temperature", site_id = "AAAA")
  out <- scored_forecasts(lazy_table(scores), sites, now, lookback = 30)
  expect_equal(as.Date(out$reference_datetime), as.Date("2024-05-25"))
})

test_that("model types group differently written answers", {
  expect_equal(model_type_label(c("empirical (a statistical model)",
                                  "Empirical (a statistical model)", NA, "Process based")),
               c("Empirical", "Empirical", "Not described", "Process based"))
})

test_that("dashboard_sites() marks which groups each site belongs to", {
  sites <- dashboard_sites(dashboard_test_config())
  expect_equal(sites$Lakes, c(TRUE, TRUE, FALSE))
  expect_equal(sites$Birds, c(FALSE, TRUE, TRUE))
})

test_that("the Quarto site settings come from the config", {
  path <- withr::local_tempfile(fileext = ".yml")
  write_quarto_metadata(dashboard_test_config(), path)
  expect_equal(yaml::read_yaml(path)$format$html$css, "styles.css")
  site <- yaml::read_yaml(path)$website
  expect_equal(site$title, "Test Challenge")
  expect_equal(site$`repo-url`, "https://github.com/org/challenge")
  expect_equal(site$`site-url`, "https://example.org/challenge")
})

test_that("stac_browser_url() points at the catalog repository", {
  cfg <- list(catalog_config = list(catalog_repo = "org/cat"))
  expect_equal(stac_browser_url(cfg, "sites/collection.json"),
               paste0("https://radiantearth.github.io/stac-browser/#/external/",
                      "raw.githubusercontent.com/org/cat/main/sites/collection.json"))
})

test_that("the catalog is linked on the branch it is committed to", {
  # A catalog branch of the challenge's own repository.
  cfg <- list(github_repo = "org/challenge", catalog_config = list(catalog_branch = "catalog"))
  expect_equal(catalog_raw_url(cfg, "forecasts/collection.json"),
               "https://raw.githubusercontent.com/org/challenge/catalog/forecasts/collection.json")
  expect_equal(stac_browser_url(cfg),
               paste0("https://radiantearth.github.io/stac-browser/#/external/",
                      "raw.githubusercontent.com/org/challenge/catalog/catalog.json"))
  # A repository of its own keeps its default branch, `main`.
  own <- list(catalog_config = list(catalog_repo = "org/cat"))
  expect_equal(catalog_raw_url(own, "catalog.json"),
               "https://raw.githubusercontent.com/org/cat/main/catalog.json")
  # Both can be set.
  both <- list(catalog_config = list(catalog_repo = "org/cat", catalog_branch = "stac"))
  expect_equal(catalog_raw_url(both, "catalog.json"),
               "https://raw.githubusercontent.com/org/cat/stac/catalog.json")
})

test_that("dashboard pages call only exported functions", {
  # Pages run with library(challengeci); internal functions work under
  # pkgload but fail on the installed package.
  dir <- system.file("dashboard", package = "challengeci")
  files <- list.files(dir, "[.](qmd|R)$", recursive = TRUE, full.names = TRUE, all.files = TRUE)
  text <- unlist(lapply(files, readLines))
  calls <- unique(unlist(regmatches(
    text, gregexpr("\\b[A-Za-z_][A-Za-z0-9_.]*(?=\\()", text, perl = TRUE)
  )))
  internal <- setdiff(intersect(calls, ls(asNamespace("challengeci"), all.names = TRUE)),
                      getNamespaceExports("challengeci"))
  expect_equal(internal, character(0))
})

test_that("empty dashboard tables bind with real ones", {
  for (part in c("forecasts", "analysis")) {
    expect_equal(nrow(empty_dashboard_table(part)), 0)
  }
  expect_true("observation" %in% names(empty_dashboard_table("analysis")))
  expect_s3_class(empty_dashboard_table("forecasts")$reference_datetime, "POSIXct")
})

test_that("the browser modules never write HTML and every import resolves", {
  dir <- system.file("dashboard", "js", package = "challengeci")
  files <- list.files(dir, "[.]js$", recursive = TRUE, full.names = TRUE)
  expect_gt(length(files), 5)
  for (f in files) {
    code <- paste(readLines(f), collapse = "\n")
    # Data from the files (model names, reasons) must only ever become text.
    expect_false(grepl("innerHTML|outerHTML|insertAdjacentHTML|document\\.write|eval\\(|new Function",
                       code), info = f)
    imports <- regmatches(code, gregexpr("from '(\\.[^']+)'", code))[[1]]
    for (i in sub("from '(.*)'", "\\1", imports)) {
      expect_true(file.exists(normalizePath(file.path(dirname(f), i), mustWork = FALSE)),
                  info = paste(basename(f), "imports", i))
    }
  }
})

test_that("every page module has a Quarto page, and no page is left without one", {
  dir <- system.file("dashboard", package = "challengeci")
  modules <- sub("[.]js$", "", list.files(file.path(dir, "js", "pages"), "[.]js$"))
  pages <- list.files(dir, "[.]qmd$")
  used <- unlist(lapply(file.path(dir, pages), function(f) {
    text <- paste(readLines(f), collapse = "\n")
    sub(".*js/pages/([a-z]+)[.]js.*", "\\1", regmatches(text, regexpr("js/pages/[a-z]+[.]js", text)))
  }))
  expect_setequal(used, modules)
  # Every page the navigation links to is rendered from a .qmd.
  hrefs <- sub("[.]html$", ".qmd", vapply(dashboard_pages, `[[`, "", "href"))
  expect_true(all(hrefs %in% pages))
})

test_that("the dashboard shows the challenge's citation and any further ones, linked", {
  cfg <- list(
    catalog_config = list(citation_text = "Carey, C. 2026. A paper. https://doi.org/10.1/a."),
    dashboard = list(citations = list(
      "Thomas, R.Q. and C. Boettiger. 2026. Ecosphere 17:e70682 https://doi.org/10.1002/ecs2.70682.",
      "  ", "Carey, C. 2026. A paper. https://doi.org/10.1/a."))
  )
  # The challenge's own first, then the others; blank and repeated ones dropped.
  expect_equal(dashboard_citations(cfg), c(
    "Carey, C. 2026. A paper. https://doi.org/10.1/a.",
    "Thomas, R.Q. and C. Boettiger. 2026. Ecosphere 17:e70682 https://doi.org/10.1002/ecs2.70682."))
  md <- citations_markdown(cfg)
  expect_equal(strsplit(md, "\n")[[1]], c(
    "- Carey, C. 2026. A paper. <https://doi.org/10.1/a>.",
    "- Thomas, R.Q. and C. Boettiger. 2026. Ecosphere 17:e70682 <https://doi.org/10.1002/ecs2.70682>."))
  # Only the first, or none.
  expect_equal(dashboard_citations(list(catalog_config = list(citation_text = "One."))), "One.")
  expect_equal(dashboard_citations(list(dashboard = list(citations = list("Two.")))), "Two.")
  expect_equal(dashboard_citations(list()), character())
  expect_equal(citations_markdown(list()), "")
})

test_that("the citations reach meta.json, and must be strings", {
  cfg <- dashboard_test_config()
  cfg$catalog_config$citation_text <- "First."
  cfg$dashboard$citations <- list("Second.")
  meta <- dashboard_meta(cfg, dashboard_test_variables(cfg), skill_baselines(cfg),
                         list(), utc("2024-06-30"))
  expect_equal(unlist(meta$challenge$citations), c("First.", "Second."))
  expect_equal(meta$challenge$citation, "First.")

  errors <- function(x) {
    cfg <- test_config()
    cfg$dashboard$citations <- x
    p <- config_problems(cfg)
    p$message[p$severity == "error" & p$key == "dashboard$citations"]
  }
  for (ok in list(NULL, list("A."), list("A.", "B."))) expect_length(errors(ok), 0)
  for (bad in list(list(1), list("A", NA), list(list("A")))) {
    expect_match(errors(bad), "list of strings", info = deparse(bad))
  }
})

earlier_summaries <- function() {
  one <- function(model, reference, variable = "temperature") {
    tibble::tibble(model_id = model, site_id = "fcre", variable = variable,
                   reference_datetime = utc(reference),
                   datetime = utc(reference) + 86400 * 1:3,
                   mean = 1, `quantile02.5` = 0, `quantile97.5` = 2)
  }
  dplyr::bind_rows(
    one("a", "2024-05-31"), one("b", "2024-05-31"),     # 30 days before 30 June
    one("a", "2024-06-27"), one("b", "2024-06-28"),     # the latest and the one before
    one("a", "2024-05-30", "oxygen"))                   # oxygen: a day too early
}

test_that("earlier_forecasts() takes what each variable made exactly `days` ago", {
  sites <- tibble::tibble(variable = c("temperature", "oxygen"), site_id = "fcre")
  now <- utc("2024-06-30") + 3600 * 15
  out <- earlier_forecasts(earlier_summaries(), sites, now, c(temperature = 30, oxygen = 30))
  # Temperature: every model that forecast on 31 May, and only that day. Oxygen: nothing then.
  expect_equal(sort(unique(out$model_id)), c("a", "b"))
  expect_equal(unique(out$variable), "temperature")
  expect_equal(unique(out$reference_datetime), utc("2024-05-31"))
  expect_true(all(out$datetime > out$reference_datetime))
  # Each variable has its own number of days.
  mixed <- earlier_forecasts(earlier_summaries(), sites, now, c(temperature = 3, oxygen = 31))
  expect_equal(mixed$reference_datetime[mixed$variable == "temperature"] |> unique(),
               utc("2024-06-27"))
  expect_equal(mixed$reference_datetime[mixed$variable == "oxygen"] |> unique(), utc("2024-05-30"))
  # No forecast from that day: an empty table with the right columns.
  none <- earlier_forecasts(earlier_summaries(), sites, now, c(temperature = 10, oxygen = 10))
  expect_equal(nrow(none), 0)
  expect_named(none, summary_columns)
  # A lazy duckdb table gives the same.
  conn <- local_duckdb()
  lazy <- dplyr::copy_to(conn, earlier_summaries(), "summaries", overwrite = TRUE)
  expect_equal(nrow(earlier_forecasts(lazy, sites, now, c(temperature = 30, oxygen = 30))), nrow(out))
})

test_that("the earlier forecast defaults to each variable's max horizon", {
  variables <- data.frame(variable = c("temperature", "oxygen"), max_horizon = c(30, 35))
  expect_equal(earlier_forecast_days(list(), variables), c(temperature = 30, oxygen = 35))
  expect_equal(earlier_forecast_days(list(dashboard = list(earlier_forecast_days = 14)), variables),
               c(temperature = 14, oxygen = 14))
  cfg <- test_config()
  errors <- function(x) {
    cfg$dashboard$earlier_forecast_days <- x
    p <- config_problems(cfg)
    p$message[p$severity == "error" & p$key == "dashboard$earlier_forecast_days"]
  }
  for (ok in list(NULL, 1, 30, 365)) expect_length(errors(ok), 0)
  for (bad in list(0, -3, 2.5, "30", c(7, 30), NA, 4000)) {
    expect_match(errors(bad), "whole number of days", info = deparse(bad))
  }
})

test_that("the forecast file offers the earlier forecast, unless it is not there or is the latest", {
  variable_row <- tibble::tibble(id = "temperature_P1D", variable = "temperature",
                                 duration = "P1D", max_horizon = 30)
  now <- utc("2024-06-30") + 3600 * 15
  sites <- tibble::tibble(variable = "temperature", site_id = "fcre")
  summaries <- earlier_summaries()
  latest <- latest_forecasts(summaries, sites, now, 2)
  earlier <- earlier_forecasts(summaries, sites, now, c(temperature = 30))
  observations <- tibble::tibble(site_id = "fcre", variable = "temperature", duration = "P1D",
                                 datetime = utc("2024-06-01") + 86400 * 0:20, observation = 5)
  ids <- function(file) vapply(file$sets, `[[`, "", "id")

  file <- forecast_json(variable_row, "fcre", latest, empty_dashboard_table("analysis"),
                        observations, now, earlier = earlier, earlier_days = 30)
  expect_equal(ids(file), c("latest", "earlier"))
  made <- file$sets[[2]]
  expect_equal(made$days, 30)
  expect_equal(made$reference, "2024-05-31T00:00:00Z")
  expect_setequal(names(made$models), c("a", "b"))
  # Without a forecast from that day, only the latest.
  nothing <- earlier_forecasts(summaries, sites, now, c(temperature = 10))
  expect_equal(ids(forecast_json(variable_row, "fcre", latest, empty_dashboard_table("analysis"),
                                 observations, now, earlier = nothing, earlier_days = 10)), "latest")
  # The earlier forecast replaces the scored one when it is the same, and is dropped when it is
  # the latest.
  scored <- dplyr::mutate(dplyr::filter(summaries, reference_datetime == utc("2024-05-31")),
                          observation = 1)
  both <- forecast_json(variable_row, "fcre", latest, scored, observations, now,
                        earlier = earlier, earlier_days = 30)
  expect_equal(ids(both), c("latest", "earlier"))
  same <- earlier_forecasts(summaries, sites, now, c(temperature = 2))   # 28 June = the latest
  expect_equal(ids(forecast_json(variable_row, "fcre", latest, empty_dashboard_table("analysis"),
                                 observations, now, earlier = same, earlier_days = 3)), "latest")
})

test_that("one citations list is the place to give citations; the older settings are still read", {
  cfg <- list(citations = list("Carey, C. 2026. A paper. https://doi.org/10.1/a.",
                               "Thomas, R.Q. 2026. Ecosphere. https://doi.org/10.1002/ecs2.70682."))
  expect_equal(dashboard_citations(cfg), unlist(cfg$citations))
  # The DOI of each citation is found in it, without the full stop after it.
  own <- challenge_citations(cfg)
  expect_equal(own$doi, c("10.1/a", "10.1002/ecs2.70682"))
  expect_equal(own$doi_link, c("https://doi.org/10.1/a", "https://doi.org/10.1002/ecs2.70682"))
  expect_true(is.na(challenge_citations(list(citations = list("No address.")))$doi))
  expect_equal(nrow(challenge_citations(list())), 0)
  # The older settings come after `citations`, with no repeats, and may name the first DOI.
  old <- c(cfg, list(catalog_config = list(citation_text = "Older.", citation_doi = "10.9/x",
                                           citation_doi_link = "https://doi.org/10.9/x"),
                     dashboard = list(citations = list("Newer than that."))))
  expect_equal(dashboard_citations(old), c(unlist(cfg$citations), "Older.", "Newer than that."))
  expect_equal(challenge_citations(old)$doi[1:2], c("10.9/x", "10.1002/ecs2.70682"))
  # The catalog gets the first citation's DOI, and every citation that has one is a publication.
  expect_equal(vapply(publications(cfg, list(var_doi = character(), var_citation = character())),
                      `[[`, "", "doi"), c("10.1/a", "10.1002/ecs2.70682"))
  link <- stac_standard_links(cfg, "../c.json", "../c.json")
  expect_equal(link[[which(vapply(link, `[[`, "", "rel") == "cite-as")]]$href, "https://doi.org/10.1/a")
  # They reach meta.json, and must be strings (the top-level list, and the older dashboard one).
  c2 <- dashboard_test_config()
  c2$citations <- cfg$citations
  meta <- dashboard_meta(c2, dashboard_test_variables(c2), skill_baselines(c2), list(), utc("2024-06-30"))
  expect_equal(unlist(meta$challenge$citations), unlist(cfg$citations))
  expect_equal(meta$challenge$citation, cfg$citations[[1]])
  errors <- function(where, value) {
    x <- test_config()
    if (where == "top") x$citations <- value else x$dashboard$citations <- value
    p <- config_problems(x)
    p$key[p$severity == "error" & grepl("citations", p$key)]
  }
  expect_length(errors("top", list("A.", "B.")), 0)
  expect_equal(errors("top", list(1)), "citations")
  expect_equal(errors("dashboard", list(NA)), "dashboard$citations")
})

test_that("the default and priority variables reach meta.json, and are checked", {
  cfg <- dashboard_test_config()
  vars <- dashboard_test_variables(cfg)
  ids <- vars$id
  meta <- function(cfg) dashboard_meta(cfg, vars, skill_baselines(cfg), list(), utc("2024-06-30"))
  expect_null(meta(cfg)$default_variable)
  expect_equal(meta(cfg)$menu_max_variables, 20)

  # A name or an id; the priority list's order is kept, and the first is the default.
  cfg$dashboard$priority_variables <- list(vars$variable[2], ids[1])
  m <- meta(cfg)
  expect_equal(m$default_variable, ids[2])
  expect_equal(vapply(m$variables, function(v) v$priority %||% NA_integer_, integer(1))[1:2],
               c(2L, 1L))
  cfg$dashboard$default_variable <- ids[1]
  expect_equal(meta(cfg)$default_variable, ids[1])

  problems <- function(cfg) config_problems(cfg)
  expect_false(any(grepl("default_variable|priority_variables", problems(cfg)$key)))
  cfg$dashboard$default_variable <- "nope"
  cfg$dashboard$priority_variables <- list(ids[1], "also_nope")
  p <- problems(cfg)
  expect_match(p$message[p$key == "dashboard$default_variable"], "not a variable")
  expect_match(p$message[p$key == "dashboard$priority_variables"], "also_nope")
  cfg$dashboard$menu_max_variables <- 1
  expect_true("dashboard$menu_max_variables" %in% problems(cfg)$key)
})

test_that("every script gets a versioned address, so a cached old module never runs with a new one", {
  dir <- withr::local_tempdir()
  template <- system.file("dashboard", package = "challengeci", mustWork = TRUE)
  file.copy(file.path(template, c("_head.html", "js")), dir, recursive = TRUE)
  write_dashboard_shell(dashboard_test_config(), dir)
  head <- paste(readLines(file.path(dir, "_head.html")), collapse = "\n")
  expect_match(head, '<script type="importmap">', fixed = TRUE)
  map <- jsonlite::fromJSON(sub("(?s).*<script type=\"importmap\">(.*?)</script>.*", "\\1", head,
                                perl = TRUE))$imports
  scripts <- list.files(file.path(dir, "js"), "[.]js$", recursive = TRUE)
  expect_setequal(names(map), paste0("./js/", scripts))
  hash <- substr(unname(tools::md5sum(file.path(dir, "js", "data.js"))), 1, 10)
  expect_equal(map[["./js/data.js"]], paste0("./js/data.js?v=", hash))
  expect_true("./js/pages/reforecasts.js" %in% names(map))
  # The classic script in the head is versioned in its tag, after the map.
  expect_match(head, 'src="js/shell.js?v=', fixed = TRUE)
  expect_lt(regexpr("importmap", head), regexpr("shell.js", head))
  # A change to a module changes its address.
  cat("// changed\n", file = file.path(dir, "js", "data.js"), append = TRUE)
  file.copy(file.path(template, "_head.html"), dir, overwrite = TRUE)
  write_dashboard_shell(dashboard_test_config(), dir)
  again <- paste(readLines(file.path(dir, "_head.html")), collapse = "\n")
  expect_false(grepl(paste0("data.js?v=", hash), again, fixed = TRUE))
})
