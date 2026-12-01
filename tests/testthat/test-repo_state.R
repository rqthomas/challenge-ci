# Idle repositories: a repository whose commit has not changed is not cloned again.

counting_git <- function(head, env = parent.frame()) {
  calls <- new.env()
  calls$clones <- 0L
  calls$heads <- 0L
  mock_git(env = env)
  testthat::local_mocked_bindings(
    git_head = function(url, timeout = 30) {
      calls$heads <- calls$heads + 1L
      if (is.null(head)) stop("the repository could not be read anonymously") else head
    },
    git_open = function(url, timeout = 120) {
      calls$clones <- calls$clones + 1L
      list(dir = NULL, branch = "main", commit = "abc")
    },
    .env = env
  )
  calls
}

stored_state <- function(commit = "abc", unreadable_since = NA_character_) {
  tibble::tibble(repo = "github.com/alice/forecasts", commit = commit,
                 checked = "2026-11-30T00:00:00Z", model_sha = "sha-yaml",
                 model_text = model_yaml("    long_name: M\n    description: D\n"),
                 unreadable_since = unreadable_since)
}

test_that("an unchanged repository is read from the record's copy, not cloned", {
  calls <- counting_git(head = "abc")
  registry <- load_registry(github_cfg(), repo_row("github.com/alice/forecasts"),
                            state = stored_state())
  expect_equal(calls$clones, 0L)
  expect_equal(calls$heads, 1L)
  expect_equal(registry$models$model_id, "my-model")          # the model and its page are kept
  expect_length(registry$entries, 0)                          # no files to read
  expect_equal(registry$registrations$status, "registered")
})

test_that("a changed repository is cloned and its commit is pending until its files are read", {
  calls <- counting_git(head = "def")
  registry <- load_registry(github_cfg(), repo_row("github.com/alice/forecasts"),
                            state = stored_state(commit = "old"))
  expect_equal(calls$clones, 1L)
  expect_equal(registry$pending[["github.com/alice/forecasts"]], "abc")
  expect_equal(registry$state$commit, "old")                   # not yet
  expect_length(registry$entries, 1)
})

test_that("with no copy the repository is cloned without asking for its commit", {
  calls <- counting_git(head = "abc")
  registry <- load_registry(github_cfg(), repo_row("github.com/alice/forecasts"),
                            state = empty_repo_state())
  expect_equal(calls$heads, 0L)
  expect_equal(calls$clones, 1L)
  expect_match(registry$state$model_text, "my-model")          # the copy is kept for next time
})

test_that("a repository that is gone keeps its models from the copy, warned once", {
  calls <- counting_git(head = NULL)
  expect_warning(registry <- load_registry(github_cfg(), repo_row("github.com/alice/forecasts"),
                                           state = stored_state()), "last read")
  expect_equal(calls$clones, 0L)
  expect_equal(registry$models$model_id, "my-model")
  since <- registry$state$unreadable_since
  expect_false(is.na(since))
  # The next run: no warning again, and the date it was first unreadable stays.
  expect_no_warning(again <- load_registry(github_cfg(), repo_row("github.com/alice/forecasts"),
                                           state = registry$state))
  expect_equal(again$state$unreadable_since, since)
  expect_equal(repos_unreadable_for(again$state, days = 14, now = Sys.time() + 15 * 86400),
               "github.com/alice/forecasts")
  expect_length(repos_unreadable_for(again$state, days = 14), 0)
})

test_that("the commit is recorded only when every file at it was handled", {
  written <- NULL
  testthat::local_mocked_bindings(write_repo_state = function(cfg, state) written <<- state)
  registry <- list(state = stored_state(commit = "old"),
                   pending = list("github.com/alice/forecasts" = "new"))
  ok <- tibble::tibble(source = "github.com/alice/forecasts", status = "processed")
  update_repo_state(github_cfg(), registry, character(), ok)
  expect_equal(written$commit, "new")
  update_repo_state(github_cfg(), registry, "github.com/alice/forecasts", ok)    # cut short
  expect_equal(written$commit, "old")
  failed <- tibble::tibble(source = "github.com/alice/forecasts", status = "failed")
  update_repo_state(github_cfg(), registry, character(), failed)                  # to retry
  expect_equal(written$commit, "old")
})

test_that("more new files than one run reads leave the repository incomplete", {
  mock_git()
  cfg <- github_cfg()
  cfg$submissions$repos$max_files_per_repo <- 1
  registry <- load_registry(cfg, repo_row("github.com/alice/forecasts"))
  listing <- list_repo_submissions(cfg, character(), registry)
  expect_equal(nrow(listing$files), 1)
  expect_equal(listing$incomplete, "github.com/alice/forecasts")
})

test_that("the record keeps a challenge-model.yaml with its line breaks", {
  path <- withr::local_tempfile(fileext = ".csv")
  readr::write_csv(stored_state(), path, na = "")
  back <- readr::read_csv(path, col_types = readr::cols(.default = "c"))
  expect_equal(back$model_text, stored_state()$model_text)
  expect_true(is.na(back$unreadable_since))
})

test_that("git_head() gives a real repository's commit without cloning it", {
  skip_if(!nzchar(Sys.which("git")), "git is not installed")
  src <- withr::local_tempdir()
  git <- function(...) system2("git", c("-C", src, "-c", "user.name=t", "-c", "user.email=t@t", ...),
                               stdout = TRUE, stderr = FALSE)
  git("init", "-q", "-b", "main")
  writeLines("challenge: testcast", file.path(src, "challenge-model.yaml"))
  git("add", ".")
  git("commit", "-q", "-m", "first")
  commit <- git("rev-parse", "HEAD")
  withr::local_options(challengeci.git_protocols = c("https", "file"))
  expect_equal(git_head(paste0("file://", src)), commit)
  writeLines("changed", file.path(src, "challenge-model.yaml"))
  git("commit", "-q", "-am", "second")
  expect_false(identical(git_head(paste0("file://", src)), commit))
  expect_error(git_head(paste0("file://", file.path(src, "nothing"))), "could not be read")
})
