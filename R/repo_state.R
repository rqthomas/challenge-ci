# What the CI last read from each registered repository, so a repository that
# has not changed is not cloned again (only asked for its commit, with
# `git ls-remote`): an idle repository, whose owner has stopped submitting,
# costs almost nothing, and needs no action from anyone. A CSV beside the
# processed-submissions record, `<processed_submissions>_repos.csv`, with a row
# per repository:
#
#   repo             host/owner/name
#   commit           the commit whose files have all been handled; a repository at
#                    this commit has nothing new (empty until a run reads all of them)
#   checked          when the repository was last read
#   model_sha        the blob SHA of its challenge-model.yaml
#   model_text       that file's text, used instead of cloning (model pages, ids)
#   unreadable_since when it first could not be read (private, deleted), or empty
#
# Lost or unreadable, it is rebuilt: every repository is cloned once.

repo_state_columns <- c("repo", "commit", "checked", "model_sha", "model_text",
                        "unreadable_since")

empty_repo_state <- function() {
  tibble::as_tibble(rlang::set_names(rep(list(character()), length(repo_state_columns)),
                                     repo_state_columns))
}

repo_state_remote <- function(cfg) {
  remote <- bucket_uri(cfg, "processed_submissions", scheme = "remote")
  if (endsWith(remote, ".csv")) {
    sub("\\.csv$", "_repos.csv", remote)
  } else {
    paste0(remote, "_repos.csv")
  }
}

#' What the CI last read from each registered repository
#'
#' See `R/repo_state.R`. A record that does not exist, or cannot be read, is
#' empty: every repository is then cloned, and the record rebuilt.
#'
#' @inheritParams config_get
#' @param quiet Log, rather than warn, when the record cannot be read (for the
#'   stages that only read it).
#' @return A tibble with `repo`, `commit`, `checked`, `model_sha`, `model_text`
#'   and `unreadable_since` (all text).
#' @export
read_repo_state <- function(cfg, quiet = FALSE) {
  remote <- repo_state_remote(cfg)
  tryCatch({
    if (!remote_exists(remote)) return(empty_repo_state())
    local <- tempfile(fileext = ".csv")
    on.exit(unlink(local))
    remote_download(remote, local)
    state <- readr::read_csv(local, col_types = readr::cols(.default = "c"), progress = FALSE)
    for (col in setdiff(repo_state_columns, names(state))) state[[col]] <- NA_character_
    state[repo_state_columns]
  }, error = function(e) {
    say <- if (quiet) log_step else cli::cli_warn
    say("Could not read the repository record ({conditionMessage(e)}); reading every repository.")
    empty_repo_state()
  })
}

#' @rdname read_repo_state
#' @param state The record to write.
#' @export
write_repo_state <- function(cfg, state) {
  local <- tempfile(fileext = ".csv")
  on.exit(unlink(local))
  readr::write_csv(state[repo_state_columns], local, na = "")
  upload_file(local, repo_state_remote(cfg))
}

# One repository's row of the record (a one-row tibble; empty when there is none).
repo_state_row <- function(state, repo) {
  row <- state[state$repo %in% repo, ]
  if (nrow(row) == 0) {
    empty <- as.list(rep(NA_character_, length(repo_state_columns)))
    row <- tibble::as_tibble(rlang::set_names(empty, repo_state_columns))
    row$repo <- repo
  }
  row[1, ]
}

# The record with one repository's row replaced by `row`.
repo_state_put <- function(state, row) {
  dplyr::bind_rows(state[!state$repo %in% row$repo, ], row[repo_state_columns])
}

# Repositories that could not be read for at least `days` days.
repos_unreadable_for <- function(state, days = 14, now = Sys.time()) {
  since <- as.POSIXct(state$unreadable_since, tz = "UTC", format = "%Y-%m-%dT%H:%M:%SZ")
  state$repo[!is.na(since) & difftime(now, since, units = "days") >= days]
}
