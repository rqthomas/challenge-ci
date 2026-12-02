#' Pass a challenge's own secrets to its targets scripts
#'
#' Run by the targets workflow before the scripts: of the repository's secrets,
#' the ones the config names in `ci$targets_secrets` (for example a data
#' portal's key) are made environment variables of the rest of the job, by
#' appending them to the file GitHub reads them from (`GITHUB_ENV`). Only their
#' names are ever printed; GitHub also masks secret values in the logs. A name
#' with no repository secret is reported and skipped, so a script that needs it
#' fails with its own message.
#'
#' @param names JSON list of the secret names (`ci$targets_secrets`).
#' @param secrets JSON object of those secrets, `CHALLENGE_SECRETS` from the
#'   challenge's trigger workflow.
#' @param env_file File to append the variables to.
#' @return The names passed, invisibly.
#' @export
export_secrets <- function(names = Sys.getenv("SECRET_NAMES"),
                           secrets = Sys.getenv("ALL_SECRETS"),
                           env_file = Sys.getenv("GITHUB_ENV")) {
  wanted <- unlist(jsonlite::fromJSON(if (nzchar(names)) names else "[]"))
  if (length(wanted) == 0) return(invisible(character()))
  bad <- wanted[!is_secret_name(wanted)]
  if (length(bad) > 0) {
    cli::cli_abort("Not usable as a secret's name: {.val {bad}}.")
  }
  if (!nzchar(env_file)) cli::cli_abort("{.envvar GITHUB_ENV} is not set.")
  available <- jsonlite::fromJSON(if (nzchar(secrets)) secrets else "{}", simplifyVector = FALSE)
  missing <- setdiff(wanted, names(available))
  if (length(missing) > 0) {
    cli::cli_warn(c(
      "Not passed: {.val {missing}}.",
      "i" = "Not in the trigger's CHALLENGE_SECRETS, or not a secret; see ?export_secrets."
    ))
  }
  passed <- intersect(wanted, names(available))
  for (name in passed) {
    value <- as.character(available[[name]])
    # Hide the value in the logs, line by line: GitHub masks a secret it passed whole, but
    # this one arrives inside a JSON bundle.
    for (line in strsplit(value, "\n", fixed = TRUE)[[1]]) {
      if (nzchar(line)) cat("::add-mask::", line, "\n", sep = "")
    }
    # A multi-line value needs a delimiter that is not in it.
    repeat {
      delimiter <- paste0("EOF_", paste(sample(c(letters, 0:9), 20, TRUE), collapse = ""))
      if (!grepl(delimiter, value, fixed = TRUE)) break
    }
    cat(name, "<<", delimiter, "\n", value, "\n", delimiter, "\n",
        sep = "", file = env_file, append = TRUE)
  }
  if (length(passed) > 0) cli::cli_inform("Passed to the targets scripts: {.val {passed}}.")
  invisible(passed)
}

# A name GitHub accepts for an environment variable a job may set: letters, digits and
# `_`, not starting with a digit, and not one of GitHub's own (`GITHUB_*`, `RUNNER_*`).
is_secret_name <- function(x) {
  is.character(x) & grepl("^[A-Za-z_][A-Za-z0-9_]*$", x) &
    !grepl("^(GITHUB_|RUNNER_|ACTIONS_)", toupper(x))
}
