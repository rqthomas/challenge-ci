# Checks that the addresses a challenge's config gives lead somewhere: the
# challenge's site, the links in the catalog, the registration form, the sheets,
# the repositories and the DOIs in the citations. Run by the `check` stage, so on
# every push to the challenge repository. A page that is certainly not there is an
# error; a site that is down, slow or refuses a robot is only a warning, so a
# third party's bad day does not stop work. Private S3 addresses are skipped.

#' Check that the addresses in a challenge's config resolve
#'
#' Requests every address the config gives for the challenge (`challenge_url`,
#' the catalog's about and documentation links, the host, the DOI links, the
#' thumbnails, the registration form, the Google Sheets, the repositories and the
#' addresses written in the citations) and reports the ones that do not lead to a
#' page. A HEAD request is tried first and a GET after it, since some servers
#' refuse HEAD.
#'
#' * **error:** the page does not exist (404 or 410), the host does not exist, or
#'   a Google Sheet the engine reads does not exist or is not shared with anyone who
#'   has the link.
#' * **warning:** the address could not be reached (a timeout, a refused
#'   connection), or answered something that may be a robot filter (401, 403, 429)
#'   or a server error. A file in a public store that is not there is a warning
#'   too: the targets stage may not have run yet.
#'
#' Addresses on the main store are skipped when it is private (`public_read:
#' false`), and when no address can be reached at all, one warning says that the
#' network is not available.
#'
#' @param root The challenge repository's root folder.
#' @param config Path of its config file.
#' @param timeout Seconds to wait for each address.
#' @return A tibble with columns `severity`, `key` and `message`, one row per
#'   problem (none when every address resolves).
#' @export
#' @examples
#' \dontrun{
#' check_challenge_urls(".")
#' }
check_challenge_urls <- function(root = ".",
                                 config = file.path(root, "challenge_configuration.yaml"),
                                 timeout = 15) {
  cfg <- read_config(config, validate = FALSE)
  urls <- challenge_urls(cfg)
  none <- tibble::tibble(severity = character(), key = character(), message = character())
  if (nrow(urls) == 0) return(none)

  # A DOI is checked at doi.org, not at the publisher it redirects to, which often refuses
  # robots: a 302 means the DOI is registered, a 404 that it is not.
  follow <- !grepl("^https?://(dx\\.)?doi\\.org/", urls$check)
  answers <- purrr::map2(urls$check, follow, \(u, f) url_status(u, timeout = timeout, follow = f))
  reached <- purrr::map_lgl(answers, \(a) !is.na(a$status))
  if (!any(reached)) {
    nowhere <- "no address could be reached, so none was checked (no network?)"
    return(tibble::tibble(severity = "warning", key = "urls", message = nowhere))
  }
  problems <- purrr::map(seq_len(nrow(urls)), function(i) {
    found <- classify_url(answers[[i]], urls$kind[i])
    if (is.null(found)) return(NULL)
    tibble::tibble(severity = found$severity, key = urls$key[i],
                   message = paste0(found$message, ": ", urls$url[i]))
  })
  dplyr::bind_rows(none, problems)
}

# The addresses to check, one row each: `key` (the settings that give it),
# `url`, `check` (what is requested) and `kind` ("page", "sheet" or "data").
challenge_urls <- function(cfg) {
  cc <- cfg$catalog_config
  repo_url <- function(repo) {
    if (rlang::is_string(repo) && grepl("^[[:alnum:]_.-]+/[[:alnum:]_.-]+$", repo)) {
      paste0("https://github.com/", repo)
    }
  }
  found <- list(
    list("challenge_url", cfg$challenge_url, "page"),
    list("github_repo", repo_url(cfg$github_repo), "page"),
    list("catalog_config$catalog_repo", repo_url(cc$catalog_repo), "page"),
    list("catalog_config$about_string", cc$about_string, "page"),
    list("catalog_config$documentation_url", cc$documentation_url, "page"),
    list("host_url", cfg$host_url, "page"),
    list("catalog_config$host_url", cc$host_url, "page"),
    list("catalog_config$citation_doi_link", cc$citation_doi_link, "page"),
    list("catalog_config$parent_catalog_url", cc$parent_catalog_url, "page"),
    list("catalog_config$site_metadata_url", cc$site_metadata_url, "page"),
    list("dashboard$registration_form_url", cfg$dashboard$registration_form_url, "page"),
    list("dashboard$key_request_url", cfg$dashboard$key_request_url, "page"),
    list("dashboard$example_submission_repo", repo_url(cfg$dashboard$example_submission_repo),
         "page"),
    list("sites$metadata_url", cfg$sites$metadata_url, "page"),
    list("submissions$repos$registry", cfg$submissions$repos$registry, "page"),
    list("model_metadata_gsheet", cfg$model_metadata_gsheet, "sheet"),
    list("target_metadata_gsheet", cfg$target_metadata_gsheet, "sheet")
  )
  for (key in grep("_thumbnail$", names(cc), value = TRUE)) {
    found <- c(found, list(list(paste0("catalog_config$", key), cc[[key]], "page")))
  }
  for (group in names(cfg$target_groups)) {
    found <- c(found, list(list(paste0("target_groups$", group, "$thumbnail_link"),
                                cfg$target_groups[[group]]$thumbnail_link, "page")))
    for (key in c("targets_parquet_file", "targets_file")) {
      found <- c(found, list(list(paste0("target_groups$", group, "$", key),
                                  cfg$target_groups[[group]][[key]], "data")))
    }
  }
  # Addresses written in the citations.
  text <- dashboard_citations(cfg)
  web_address <- "https?://[^[:space:]<>\"]*[^[:space:].,;:)<>\"]"
  written <- unlist(regmatches(text, gregexpr(web_address, text)))
  for (url in unique(written)) found <- c(found, list(list("citations", url, "page")))

  urls <- purrr::map(found, function(x) {
    if (!rlang::is_string(x[[2]]) || !grepl("^https?://", x[[2]])) return(NULL)
    tibble::tibble(key = x[[1]], url = x[[2]], kind = x[[3]])
  }) |>
    dplyr::bind_rows()
  if (nrow(urls) == 0) return(tibble::tibble(key = character(), url = character(),
                                             kind = character(), check = character()))
  # A private store cannot be read without a key: skip its addresses.
  if (isFALSE(cfg$public_read) && rlang::is_string(cfg$endpoint)) {
    urls <- urls[!startsWith(urls$url, paste0("https://", cfg$endpoint, "/")), ]
  }
  # Each address once, with every setting that gives it.
  urls <- urls |>
    dplyr::summarise(key = paste(unique(.data$key), collapse = ", "), kind = .data$kind[1],
                     .by = "url") |>
    dplyr::relocate("key")
  # A Google Sheet is read as its CSV export, so that is what is requested.
  export <- function(u) {
    id <- regmatches(u, regexpr("(?<=/spreadsheets/d/)[^/]+", u, perl = TRUE))
    if (length(id) == 0) u else paste0("https://docs.google.com/spreadsheets/d/", id,
                                       "/export?format=csv")
  }
  urls$check <- ifelse(urls$kind == "sheet", purrr::map_chr(urls$url, export), urls$url)
  urls
}

# Request an address: HEAD, then GET if HEAD does not give a page. Returns the
# final `status` (`NA` when there was no answer), the `final` address after
# redirects and the `error` of a request that failed.
url_status <- function(url, timeout = 15, follow = TRUE) {
  ask <- function(method) {
    req <- httr2::request(url) |>
      httr2::req_method(method) |>
      httr2::req_options(followlocation = follow) |>
      httr2::req_user_agent("challengeci link check (https://github.com/eco4cast/challenge-ci)") |>
      httr2::req_timeout(timeout) |>
      httr2::req_retry(max_tries = 2, backoff = function(i) 2) |>
      httr2::req_error(is_error = function(resp) FALSE)
    if (method == "GET") req <- httr2::req_headers(req, Range = "bytes=0-0")
    tryCatch({
      resp <- httr2::req_perform(req)
      list(status = httr2::resp_status(resp), final = httr2::resp_url(resp), error = NA_character_)
    }, error = function(e) {
      list(status = NA_integer_, final = url, error = conditionMessage(e))
    })
  }
  out <- ask("HEAD")
  if (is.na(out$status) || out$status >= 400) {
    again <- ask("GET")
    if (!is.na(again$status) || is.na(out$status)) out <- again
  }
  out
}

# The problem an answer is, or NULL when the address leads to a page.
classify_url <- function(answer, kind = "page") {
  status <- answer$status
  if (is.na(status)) {
    gone <- grepl("resolve host|Could not resolve|getaddrinfo|Name or service not known",
                  answer$error %||% "", ignore.case = TRUE)
    return(list(severity = if (gone) "error" else "warning",
                message = if (gone) "the host does not exist"
                else paste0("could not be reached (", sub("\n.*$", "", answer$error %||% ""), ")")))
  }
  if (kind == "sheet") {
    login <- grepl("accounts\\.google\\.com", answer$final %||% "")
    if (login || status %in% c(401, 403)) {
      return(list(severity = "error",
                  message = "the sheet is not shared with anyone who has the link"))
    }
  }
  if (status < 400) return(NULL)
  # Google answers 400 for a sheet id that is not one.
  if (kind == "sheet" && status %in% c(400, 404, 410)) {
    return(list(severity = "error",
                message = paste0("not a Google Sheet that exists (", status, ")")))
  }
  if (status %in% c(404, 410)) {
    if (kind == "data") return(list(severity = "warning", message = "not published yet (404)"))
    return(list(severity = "error", message = paste0("not found (", status, ")")))
  }
  list(severity = "warning", message = paste0("answered ", status))
}
