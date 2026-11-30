# The questions a model description answers, their valid answers, and the checks on a
# challenge-model.yaml.

q_cfg <- function(...) utils::modifyList(list(project_id = "testcast"), list(...))

test_that("the EFI questions are the default, with answers, strictness and help", {
  q <- default_model_questions()
  expect_true(all(c("model_type", "has_parameters", "assimilation", "process_uncertainty",
                    "long_name") %in% names(q)))
  expect_equal(q$public_contact$answers, c("No", "Yes"))
  expect_equal(q$has_parameters$answers,
               c("No", "Yes and at least one is estimated from data",
                 "Yes and none are estimated from data"))
  expect_equal(q$obs_uncertainty$answers[3:4],
               c("Yes and estimated from data", "Yes and not estimated from data"))
  expect_true(q$dynamic$strict)
  expect_false(q$model_type$strict)            # the categories are suggestions
  expect_null(q$description$answers)           # free text
  expect_false(q$description$strict)
  expect_true(all(vapply(q, \(x) nzchar(x$help), logical(1))))
})

test_that("the challenge can change a question, or add its own", {
  cfg <- q_cfg(model_questions = list(
    model_type = list(answers = c("statistical", "mechanistic"), strict = TRUE),
    dynamic = list(required = FALSE, help = "Our own advice."),
    lake_depth = list(question = "Depth of the lake the model is for?", answers = c("shallow", "deep"))))
  q <- model_questions(cfg)
  expect_equal(q$model_type$answers, c("statistical", "mechanistic"))
  expect_true(q$model_type$strict)
  expect_false(q$dynamic$required)
  expect_equal(q$dynamic$help, "Our own advice.")
  expect_true(q$dynamic$strict)                 # what is not changed stays
  # A question of its own: text, answers, strict because it has answers, known to the registry.
  expect_equal(q$lake_depth$question, "Depth of the lake the model is for?")
  expect_true(q$lake_depth$strict)
  expect_true("lake_depth" %in% names(registration_columns(cfg)))
  # An EFI question's text comes from the registration columns unless the challenge words it.
  expect_equal(q$long_name$question, "Long name of the model")
  cfg$model_questions$long_name <- list(question = "Name your model")
  expect_equal(model_questions(cfg)$long_name$question, "Name your model")
})

test_that("answers are checked: an error when registering, a warning when reading", {
  answers <- list(dynamic = "maybe", has_parameters = "yes and AT least one is estimated from data",
                  model_type = "Process based (a lake model)", ic_uncertainty = "No")
  strict <- model_answer_problems(answers, q_cfg(), strict = TRUE)
  errors <- strict$message[strict$severity == "error"]
  expect_length(errors, 1)
  expect_match(errors, "`dynamic: maybe` is not one of the answers: `No`, `Yes`")
  # Case and spaces do not matter; a model type outside the list is a warning (it is a suggestion).
  warned <- strict$message[strict$severity == "warning"]
  expect_match(paste(warned, collapse = " "), "`model_type: Process based \\(a lake model\\)`")
  expect_false(any(grepl("has_parameters", c(errors, warned))))     # case does not matter
  # Reading an existing repository: the same problems, as warnings only.
  lenient <- model_answer_problems(answers, q_cfg(), strict = FALSE)
  expect_false("error" %in% lenient$severity)
  expect_match(paste(lenient$message, collapse = " "), "recorded as given")
  # A model type is compared without its parenthesis and case.
  ok <- model_answer_problems(list(model_type = "Empirical (a regression)"), q_cfg(), strict = TRUE)
  expect_false(any(grepl("model_type: ", ok$message)))
})

test_that("a model that leaves questions out is told they will be Unknown", {
  none <- model_answer_problems(list(long_name = "n", description = "d"), q_cfg())
  expect_match(none$message, "without `model_type` every uncertainty answer is Unknown", all = FALSE)
  some <- model_answer_problems(list(long_name = "n", description = "d", model_type = "empirical"),
                                q_cfg())
  expect_match(some$message, "`dynamic`.*shown as Unknown", all = FALSE)
  full <- as.list(rlang::set_names(
    c("n", "d", "empirical", "No", "No", "No", "No", "No", "No", "No", "No", "No", "No", "No"),
    c("long_name", "description", "model_type", "dynamic", "ic_uncertainty", "has_parameters",
      "parameter_uncertainty", "assimilation", "uses_drivers", "driver_uncertainty",
      "process_uncertainty", "obs_uncertainty", "structural_uncertainty",
      "random_effects_uncertainty")))
  expect_equal(nrow(model_answer_problems(full, q_cfg(), strict = TRUE)), 0)
})

test_that("answers that contradict each other are warned about", {
  base <- list(long_name = "n", description = "d", model_type = "empirical")
  msgs <- function(extra) {
    paste(model_answer_problems(c(base, extra), q_cfg(), strict = TRUE)$message, collapse = " | ")
  }
  expect_match(msgs(list(has_parameters = "No", parameter_uncertainty = "Yes")),
               "`has_parameters` is No but `parameter_uncertainty` is Yes")
  expect_match(msgs(list(uses_drivers = "No", driver_uncertainty = "Yes")),
               "`uses_drivers` is No but `driver_uncertainty` is not No")
  expect_match(msgs(list(assimilation = "No", assimilation_method = "EnKF")),
               "`assimilation_method` is given but `assimilation` is No")
  expect_match(msgs(list(assimilation = "parameters")), "say how in `assimilation_method`")
  expect_match(msgs(list(public_contact = "Yes")), "no `contact_name`")
})

test_that("a challenge-model.yaml's answers are checked when it is parsed", {
  text <- paste0("challenge: testcast\nmodels:\n  - model_id: a\n    long_name: A\n    description: D\n",
                 "    model_type: empirical\n    dynamic: Yes and estimated from data\n",
                 "    has_parameters: true\n    assimilation: false\n")
  lenient <- parse_challenge_model(text, q_cfg())
  expect_equal(nrow(lenient$models), 1)                 # still usable
  expect_false("error" %in% lenient$problems$severity)
  expect_match(lenient$problems$message[lenient$problems$severity == "warning"],
               "a: `dynamic: Yes and estimated from data`", all = FALSE)
  strict <- parse_challenge_model(text, q_cfg(), strict = TRUE)
  expect_equal(nrow(strict$models), 0)                  # refused
  errors <- strict$problems$message[strict$problems$severity == "error"]
  expect_match(errors, "`dynamic: Yes and estimated from data` is not one of the answers",
               all = FALSE)
  # A plain Yes does not say whether parameters are estimated, so it is not an answer to has_parameters.
  expect_match(errors, "`has_parameters: Yes` is not one of the answers", all = FALSE)
  # true and false are Yes and No: assimilation: false is the answer No.
  expect_false(any(grepl("assimilation", errors)))
})

test_that("the registration bot refuses a wrong answer but reading a registered repository does not", {
  yaml_text <- paste0("challenge: testcast\nmodels:\n  - model_id: my-model\n    long_name: M\n",
                      "    description: D\n    model_type: empirical\n    dynamic: sometimes\n")
  mock_git(yaml = yaml_text)
  testthat::local_mocked_bindings(
    read_forecast_repos = function(cfg) tibble::tibble(repo = character(), location = character(),
                                                       registered = character()),
    read_repo_models = function(cfg, repos) tibble::tibble(model_id = character(), repo = character()),
    read_sheet_models = function(cfg, sheet = NULL) tibble::tibble(model_id = character()),
    public_model_ids = function(cfg) character())
  cfg <- github_cfg()
  cfg$github_repo <- "owner/challenge"
  res <- check_registration(cfg, "github.com/alice/forecasts")
  expect_equal(res$status, "invalid")
  expect_match(res$message, "`dynamic: sometimes` is not one of the answers")
  # Reading the same repository for its forecasts: usable, with the problem as a warning.
  registry <- load_registry(cfg, tibble::tibble(repo = "github.com/alice/forecasts",
                                                location = "repo", registered = NA_character_))
  withr::defer(close_registry(registry))
  expect_equal(registry$models$model_id, "my-model")
  expect_match(registry$registrations$warnings[registry$registrations$status == "registered"],
               "dynamic: sometimes", all = FALSE)
})

test_that("the questions are published as json and as a table", {
  cfg <- q_cfg(model_questions = list(
    lake_depth = list(question = "Depth?", answers = c("shallow", "deep"), help = "Pick one.")))
  json <- model_questions_json(cfg)
  keys <- vapply(json$questions, `[[`, "", "key")
  expect_true(all(c("model_type", "lake_depth") %in% keys))
  depth <- json$questions[[which(keys == "lake_depth")]]
  expect_equal(unlist(depth$answers), c("shallow", "deep"))
  expect_true(depth$strict)
  expect_equal(depth$help, "Pick one.")
  free <- json$questions[[which(keys == "description")]]
  expect_null(free$answers)
  # The table has a row for each question, the answers on separate lines, text for free text.
  md <- strsplit(model_questions_markdown(cfg), "\n")[[1]]
  expect_equal(length(md), 2 + length(keys))
  expect_match(md[grepl("`lake_depth`", md)], "`shallow`<br>`deep`")
  expect_match(md[grepl("`description`", md)], "\\| text \\|")
})

test_that("model_questions in the config are checked", {
  problems <- function(value) {
    cfg <- test_config()
    cfg$model_questions <- value
    p <- config_problems(cfg)
    p[grepl("^model_questions", p$key), ]
  }
  expect_equal(nrow(problems(list(dynamic = list(required = FALSE, answers = c("No", "Yes"))))), 0)
  expect_match(problems(list(dynamic = "x"))$message, "must map")
  expect_match(problems(list(dynamic = list(strict = "yes")))$message, "true or false")
  expect_match(problems(list(dynamic = list(colour = "red")))$message, "unknown setting `colour`")
  # YAML reads an unquoted No or Yes as true or false.
  expect_match(problems(list(dynamic = list(answers = list(FALSE, TRUE))))$message,
               "quote Yes and No")
})

test_that("a model's page shows the answers to the challenge's own questions, labelled", {
  registered <- tibble::tibble(model_id = "a", long_name = "A", description = "d",
                               model_type = "Empirical", lake_depth = "deep", dynamic = "No",
                               baseline = FALSE)
  page <- model_json("a", registered, "x", own = c(lake_depth = "Depth of the lake?"))
  expect_equal(page$answers$lake_depth, "deep")
  expect_equal(page$labels$lake_depth, "Depth of the lake?")
  expect_null(model_json("a", registered, "x")$labels)
})

test_that("the Python tools carry the engine's default questions", {
  copy <- test_path("..", "..", "tools", "python", "src", "challenge_tools", "data", "model_questions.yaml")
  skip_if_not(file.exists(copy), "not running inside the repository")
  expect_identical(readLines(copy), readLines(system.file("extdata", "model_questions.yaml",
                                                           package = "challengeci")))
})
