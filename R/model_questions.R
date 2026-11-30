# The questions a model description answers: what they are, which answers are valid, and how
# to choose. The challenge's `model_questions` setting adjusts them; what it leaves out is the
# EFI set below. The same list is
#   * checked when a repository is registered (a wrong answer is an error) and whenever a
#     repository is read (a wrong answer is a warning in the model's published results, so a
#     model that registered with other wording keeps submitting),
#   * written to the dashboard as data/model_questions.json, which the example submission's
#     check reads, and
#   * shown as a table on the Instructions page.

# One question: `key` (the key in challenge-model.yaml), `question`, `answers` (NULL for free
# text), `strict` (a wrong answer is an error at registration; otherwise only a warning),
# `required` (a missing answer is reported, and recorded as Unknown), `help` (how to choose).
model_question <- function(key, answers = NULL, strict = !is.null(answers), required = FALSE,
                           help = "") {
  list(key = key, answers = answers, strict = strict, required = required, help = help)
}

#' The EFI model description questions
#'
#' The questions of the registration form that the challenge builds a model's page and its
#' EFI metadata record from, with their valid answers and how to choose, read from
#' `inst/extdata/model_questions.yaml`. A challenge changes some, or adds its own, in the
#' `model_questions` setting; see [model_questions()].
#'
#' @return A named list, one entry per key, each with `key`, `answers` (`NULL` for free text),
#'   `strict`, `required` and `help`.
#' @export
#' @examples
#' names(default_model_questions())
#' default_model_questions()$has_parameters$answers
default_model_questions <- function() {
  file <- system.file("extdata", "model_questions.yaml", package = "challengeci")
  entries <- yaml::read_yaml(file)
  questions <- lapply(entries, function(e) {
    answers <- if (is.null(e$answers)) NULL else as.character(unlist(e$answers))
    model_question(e$key, answers, strict = e$strict %||% !is.null(answers),
                   required = isTRUE(e$required), help = e$help %||% "")
  })
  rlang::set_names(questions, vapply(questions, `[[`, "", "key"))
}

#' The questions of a challenge's model description
#'
#' The EFI questions ([default_model_questions()]) changed by the config's
#' `model_questions`, which maps a key to what to change: `question` (the text), `answers`
#' (the valid answers; `null` for free text), `strict` (a wrong answer is an error when a
#' repository registers, not only a warning), `required` and `help`. A key that is not one of
#' the EFI questions is a question of the challenge's own, shown on the model's page. The
#' metadata record is still built from the EFI answers, so an answer to a question of
#' your own is shown but does not change it.
#'
#' @inheritParams config_get
#' @return A named list of questions, each with `key`, `question`, `answers`, `strict`,
#'   `required` and `help`.
#' @export
model_questions <- function(cfg) {
  questions <- default_model_questions()
  text <- registration_columns(cfg)
  changes <- cfg[["model_questions"]] %||% list()
  for (key in names(changes)) {
    change <- changes[[key]] %||% list()
    current <- questions[[key]] %||% model_question(key)
    for (field in intersect(names(change), c("answers", "strict", "required", "help"))) {
      current[field] <- list(if (field == "answers" && !is.null(change$answers)) {
        as.character(unlist(change$answers))
      } else {
        change[[field]]
      })
    }
    # An answer list given for a question of your own is checked strictly unless said otherwise.
    if (is.null(questions[[key]]) && is.null(change$strict)) {
      current$strict <- !is.null(current$answers)
    }
    questions[[key]] <- current
  }
  for (key in names(questions)) {
    questions[[key]]$question <- changes[[key]]$question %||% unname(text[key]) %||% key
    if (is.na(questions[[key]]$question)) questions[[key]]$question <- key
  }
  questions
}

# An answer compared as the challenge reads it: case, extra spaces, and for a model type any
# text in parentheses do not matter.
answer_key <- function(x, key = NULL) {
  x <- tolower(trimws(gsub("\\s+", " ", as.character(x))))
  if (identical(key, "model_type")) x <- trimws(sub("\\s*\\(.*\\)$", "", x))
  x
}

#' Problems with a model's answers
#'
#' Checks the answers of one model in a `challenge-model.yaml` against the challenge's
#' questions ([model_questions()]): an answer that is not one of the valid ones, questions
#' left out (recorded as Unknown), and answers that contradict each other.
#'
#' @param answers The model's answers, a named list of text (yes and no already as
#'   `"Yes"` and `"No"`).
#' @inheritParams config_get
#' @param strict `TRUE` makes a wrong answer to a strict question an error (as when a
#'   repository registers); `FALSE` makes every problem a warning, so a model that
#'   registered earlier keeps working.
#' @return A tibble with `severity` and `message`.
#' @export
model_answer_problems <- function(answers, cfg, strict = FALSE) {
  questions <- model_questions(cfg)
  found <- list()
  note <- function(severity, message) {
    found[[length(found) + 1]] <<- tibble::tibble(severity = severity, message = message)
  }
  given <- function(key) {
    v <- answers[[key]]
    if (is.null(v) || length(v) != 1 || is.na(v) || !nzchar(trimws(v))) NULL else as.character(v)
  }

  for (key in names(questions)) {
    q <- questions[[key]]
    v <- given(key)
    if (is.null(v) || is.null(q$answers)) next
    if (!answer_key(v, key) %in% answer_key(q$answers, key)) {
      severity <- if (strict && isTRUE(q$strict)) "error" else "warning"
      suffix <- if (identical(severity, "error")) "" else " (it is recorded as given)"
      note(severity, paste0("`", key, ": ", v, "` is not one of the answers: ",
                            paste0("`", q$answers, "`", collapse = ", "), suffix))
    }
  }
  missing <- Filter(function(q) isTRUE(q$required) && is.null(given(q$key)), questions)
  if (length(missing) > 0) {
    keys <- vapply(missing, `[[`, "", "key")
    why <- if (is.null(given("model_type"))) {
      " (without `model_type` every uncertainty answer is Unknown)"
    } else {
      " (shown as Unknown)"
    }
    note("warning", paste0("no answer for ", paste0("`", keys, "`", collapse = ", "), why))
  }

  yes <- function(key) identical(answer_key(given(key) %||% ""), "yes")
  no <- function(key) identical(answer_key(given(key) %||% ""), "no")
  if (no("has_parameters") && yes("parameter_uncertainty")) {
    note("warning", "`has_parameters` is No but `parameter_uncertainty` is Yes")
  }
  if (no("uses_drivers") && !is.null(given("driver_uncertainty")) && !no("driver_uncertainty")) {
    note("warning", "`uses_drivers` is No but `driver_uncertainty` is not No")
  }
  if (no("assimilation") && !is.null(given("assimilation_method"))) {
    note("warning", "`assimilation_method` is given but `assimilation` is No")
  }
  if (!is.null(given("assimilation")) && !no("assimilation") &&
        is.null(given("assimilation_method"))) {
    note("warning", "`assimilation` is not No: say how in `assimilation_method`")
  }
  if (yes("public_contact") && is.null(given("contact_name"))) {
    note("warning", paste("`public_contact` is Yes but there is no `contact_name`",
                          "(your user name is listed)"))
  }
  dplyr::bind_rows(tibble::tibble(severity = character(), message = character()), found)
}

# The questions as the dashboard publishes them (data/model_questions.json), so that a tool
# outside R, such as the example submission's check, reads the challenge's own rules.
model_questions_json <- function(cfg) {
  list(
    schema = dashboard_data_schema,
    questions = unname(purrr::map(model_questions(cfg), function(q) {
      answers <- if (!is.null(q$answers)) as.list(q$answers)
      purrr::compact(list(key = q$key, question = q$question, answers = answers,
                          strict = isTRUE(q$strict), required = isTRUE(q$required),
                          help = if (nzchar(q$help %||% "")) q$help))
    }))
  )
}

#' The questions as a Markdown table
#'
#' For the Instructions page: each question's key, the question, its valid answers and how to
#' choose.
#'
#' @inheritParams config_get
#' @return A string, a pipe table.
#' @export
model_questions_markdown <- function(cfg) {
  questions <- model_questions(cfg)
  cell <- function(x) gsub("\\|", "\\\\|", gsub("\n", " ", x))
  rows <- vapply(questions, function(q) {
    answers <- if (is.null(q$answers)) "text" else paste0("`", q$answers, "`", collapse = "<br>")
    paste0("| `", q$key, "` | ", cell(q$question), " | ", answers, " | ",
           cell(q$help %||% ""), " |")
  }, "")
  paste(c("| Key | Question | Answers | How to choose |", "|---|---|---|---|", rows),
        collapse = "\n")
}
