#' @title DTARule Class
#' @description
#' Represents a single rule for validating data tables, of type
#' `col_condition`, `col_range`, `col_unique` or `group_condition`.
#'
#' @import S7
#' @importFrom cli cli_abort
#'
#' @param id Character. A unique identifier for the rule.
#' @param type Character. The type of the rule (e.g., "col_range",
#'   "col_unique").
#' @param description Character or NULL. Free-text description of the rule.
#' @return An object of class `DTARule`.
#'
#' @examples
#' rule <- DTARuleFactory("rule1", "col_unique", columns = "SUBJID")
#' rule
#' @export
DTARule <- S7::new_class(
  "DTARule",

  # Constructor for the DTARule class
  constructor = function(
    id,
    type,
    description = NULL
  ) {
    # Create the class object
    new_object(
      S7_object(),
      id = id,
      type = type,
      description = description
    )
  },

  # Define the properties of the class
  properties = list(
    id = class_character, # Unique identifier for the rule
    type = class_character, # Type of the rule
    description = class_character_or_null
  ),
  validator = function(self) {
    if (!is.null(dta_id_problem(self@id))) {
      cli_abort(dta_id_problem(self@id), class = "dta_rule_invalid_id")
    }

    # description can be NULL or a character of length 1
    if (
      !is.null(self@description) &&
        (!is.character(self@description) || length(self@description) != 1)
    ) {
      cli_abort("'description' must be NULL or a character of length 1.")
    }
  }
)


#' @importFrom stringr str_glue
#' @importFrom cli cli_alert cli_text cli_div
#' @name print
#' @export
method(print, DTARule) <- function(x, ...) {
  cli::cli_div(theme = list(span.emph = list(color = "orange")))
  cli::cli_text("<{.emph DTARule}> : {.field {x@id}}")
  cli::cli_alert("type: {x@type}")
  invisible(x)
}


# The `check` generic is declared and documented in 00_helpers.R; this file
# only guards against it being missing, and registers the base method below.
#
# `inherits = FALSE` for the same reason as the guard in 00_helpers.R, which
# see: unscoped, an attached devtools makes this find devtools::check and skip
# creating the generic. 00_helpers.R is collated first and always defines it,
# so in practice this branch is not taken -- but it must not be able to take
# the WRONG branch either.
if (!exists("check", mode = "function", inherits = FALSE)) {
  check <- new_generic("check", "x")
}

#' @export
method(check, DTARule) <- function(x, index = 1) {
  # nolint
  cli::cli_abort(
    "{.fn check} is not implemented for rules; use {.fn validate_table} on a table instead.",
    class = "dta_rule_check_not_implemented"
  )
}


#' Create a DTARule Object
#'
#' Factory function to create a DTARule object of a specified type.
#'
#' @param id A character string specifying the rule identifier. Each run of
#'   whitespace in it is replaced by one underscore, so `"check age"` names the
#'   rule `check_age`.
#' @param type A character string specifying the type of rule to create.
#'   Supported types are \code{"col_condition"}, \code{"col_range"},
#'   \code{"col_unique"}, and \code{"group_condition"}.
#' @param ... Additional arguments passed to the specific DTARule constructor.
#'   Every argument name, \code{id} and \code{type} included, is read exactly as
#'   written: an abbreviation (\code{ty}) or a name the rule type does not take
#'   is an error of class \code{dta_rule_unknown_argument}.
#'
#' @return An object of class \code{DTARuleColCondition}, \code{DTARuleColRange},
#'   \code{DTARuleColUnique}, or \code{DTARuleGroupCondition}, depending on
#'   \code{type}.
#' @export
#'
#' @examples
#' DTARuleFactory(
#'   "rule1",
#'   "col_condition",
#'   condition = list(age = list(equals = 18)),
#'   then = list(status = list(equals = "adult"))
#' )
#' DTARuleFactory("rule2", "col_range", columns = "score", min = 0, max = 100)
#' DTARuleFactory("rule3", "col_unique", columns = "id")
DTARuleFactory <- function(id, type, ...) {
  # The names as written, before `id` is read: R completes `ty` to `type`, and a
  # misspelt `tpye` would fail only as a missing argument. A type that picks a
  # constructor narrows the names to that constructor's, so one error names
  # every argument refused.
  ctors <- list(
    col_condition = DTAtools::DTARuleColCondition, col_range = DTAtools::DTARuleColRange,
    col_unique = DTAtools::DTARuleColUnique, group_condition = DTAtools::DTARuleGroupCondition
  )
  kind <- if (!missing(type)) as.character(type)
  known <- length(kind) == 1L && kind %in% names(ctors)
  takes <- unique(c("id", "type", unlist(
    lapply(if (known) ctors[kind] else ctors, function(f) names(formals(f))),
    use.names = FALSE
  )))
  unknown <- setdiff(dta_written_names(sys.call(), parent.frame()), c("", takes))
  if (length(unknown) > 0L) {
    rule <- if (known) paste("a", encodeString(kind, quote = "\""), "rule") else "a rule"
    dta_abort_unknown_rule_arguments(unknown, takes, rule)
  }
  if (missing(id)) {
    cli::cli_abort("A rule needs an {.arg id}.", class = "dta_rule_no_id")
  }

  id <- if (!is.null(id)) {
    gsub("[[:space:]]+", "_", as.character(id))
  } else {
    id
  }

  if (length(kind) != 1L) {
    cli::cli_abort("A rule takes one {.arg type}, not {length(kind)}. Supported types: {names(ctors)}.")
  }
  type <- kind
  if (!known) {
    cli::cli_abort("Unknown rule type: {type}. Supported types: {names(ctors)}.")
  }
  ctor <- ctors[[type]]

  # Exact names only: R would otherwise partially match an abbreviation such as
  # `column` onto `columns` and let it through unnoticed. Unnamed elements fail
  # too -- rules come from named YAML keys.
  dots <- list(...)
  given <- names(dots) %||% rep("", length(dots))
  accepted <- setdiff(names(formals(ctor)), c("id", "type"))
  bad <- unique(given[!given %in% accepted])
  if (length(bad) > 0) {
    dta_abort_unknown_rule_arguments(bad, accepted, paste("a", encodeString(type, quote = "\""), "rule"))
  }

  ctor(id = id, ...)
}

# Only the NAME of an unknown argument is ever printed, never its value.
#' @keywords internal
dta_abort_unknown_rule_arguments <- function(unknown, accepted, rule) {
  shown <- ifelse(nzchar(unknown), unknown, "(no name)")
  cli::cli_abort(
    c(
      "Unknown argument(s) for {rule}: {.val {shown}}.",
      i = "Accepted: {.val {accepted}}; a name is not completed from its first letters."
    ),
    class = "dta_rule_unknown_argument",
    keys = unknown
  )
}

#' @export
#' @name as.list
#' @usage NULL
method(as.list, DTARule) <- function(x, ...) {
  list(
    id = x@id,
    type = x@type
  )
}
