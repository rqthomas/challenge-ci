# Themes: optional labels that organise a challenge's variables on the dashboard
# and in the catalog, when there are many. A target group is the unit that makes a
# targets file (its script, sites and baselines); a theme only groups variables
# for people. A variable takes its own `theme` (`group_vars$<v>$theme`), else its
# group's `theme`; a challenge may have none, and its variables are then listed
# directly.

#' The themes of a challenge, with their titles
#'
#' One row per theme, in the order its first variable appears. The title is
#' `themes$<theme>$title` when the config's optional `themes` block gives one;
#' otherwise, for a theme set by one group's `theme` and used only by its
#' variables, the group's name (so a challenge whose groups are its themes reads
#' as before); otherwise the theme itself. The thumbnail comes from the `themes`
#' block, else from that group.
#'
#' @inheritParams config_get
#' @return A tibble with `theme`, `title`, `group` (the group that defines it, or
#'   `NA`), `thumbnail_link` and `thumbnail_title`; no rows for a challenge
#'   without themes.
#' @export
variable_themes <- function(cfg) {
  vars <- target_variables(cfg)
  themes <- unique(stats::na.omit(vars$theme))
  settings <- cfg[["themes"]] %||% list()
  rows <- purrr::map(themes, function(theme) {
    mine <- vars[vars$theme %in% theme, ]
    groups <- unique(mine$group)
    # A group's own theme, covering only that group's variables.
    # A group's own theme (given, or its lower-case name), covering only its variables.
    own_theme <- if (length(groups) == 1) {
      cfg$target_groups[[groups]]$theme %||% tolower(groups)
    }
    from_group <- if (identical(own_theme, theme)) groups else NA_character_
    group_settings <- if (is.na(from_group)) list() else cfg$target_groups[[from_group]]
    own <- settings[[theme]] %||% list()
    tibble::tibble(
      theme = theme,
      title = own$title %||% (if (is.na(from_group)) theme else from_group),
      group = from_group,
      thumbnail_link = own$thumbnail_link %||% group_settings$thumbnail_link %||% NA_character_,
      thumbnail_title = own$thumbnail_title %||% group_settings$thumbnail_title %||% NA_character_
    )
  })
  if (length(rows) == 0) {
    return(tibble::tibble(theme = character(), title = character(), group = character(),
                          thumbnail_link = character(), thumbnail_title = character()))
  }
  purrr::list_rbind(rows)
}

#' Find the target group a submitting repository means
#'
#' A repository's `challenge.yaml` says which targets it works with, so the
#' tools can find the targets file. The same rule in the engine, `tools/python`
#' and `tools/r` (checked against `tools/fixtures/settings_cases.yaml`):
#' 1. `group`: the group of that name;
#' 2. `theme`: the group whose `theme` (or, without one, lower-case name) it is;
#' 3. `variable`: the group with that variable;
#' 4. none of them: the challenge's only group (also the one made from a
#'    top-level `variables` list).
#' Names are compared without regard to case.
#'
#' @inheritParams config_get
#' @param group,theme,variable What `challenge.yaml` gives (`NULL` when not).
#' @return The group's name. An error says what to set when it cannot be found.
#' @export
find_target_group <- function(cfg, group = NULL, theme = NULL, variable = NULL) {
  cfg <- implicit_target_group(cfg)
  groups <- cfg[["target_groups"]]
  names_ <- names(groups)
  same <- function(a, b) tolower(as.character(a)) == tolower(as.character(b))
  pick <- function(found, what) {
    if (length(found) == 0) cli::cli_abort("The challenge has no target group with {what}.")
    found[1]
  }
  if (!is.null(group)) return(pick(names_[same(names_, group)], paste0("the name '", group, "'")))
  if (!is.null(theme)) {
    found <- names_[vapply(names_, function(n) same(groups[[n]]$theme %||% tolower(n), theme),
                           logical(1))]
    return(pick(found, paste0("the theme '", theme, "'")))
  }
  if (!is.null(variable)) {
    vars <- target_variables(cfg)
    return(pick(unique(vars$group[same(vars$variable, variable)]),
                paste0("the variable '", variable, "'")))
  }
  if (length(names_) == 1) return(names_)
  cli::cli_abort(c(
    "The challenge has {length(names_)} target groups ({.val {names_}}).",
    "i" = "Say which in challenge.yaml with `group` (or `variable`)."
  ))
}
